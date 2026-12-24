(in-package #:cl-stack-pathlib)

;;; Conditions + interactive/programmatic restarts (CL style, not status codes).
;;;
;;; Typical recoveries:
;;;   create-parents  — mkdir -p missing parents, then retry
;;;   create-file     — touch empty file, then retry (reads / open)
;;;   create-directory— mkdir the missing path, then retry
;;;   overwrite       — treat path-exists as replace/exist-ok, then retry
;;;   ignore-missing  — treat path-not-found as success (unlink-style)
;;;   use-current     — CAS mismatch: keep the current content, write nothing
;;;   retry           — re-run the enclosing path operation
;;;   use-value       — supply an alternate return value (CL standard name)

(define-condition path-error (error)
  ((path :initarg :path :reader path-error-path :initform nil)
   (filesystem :initarg :filesystem :reader path-error-filesystem :initform nil)
   (message :initarg :message :reader path-error-message :initform nil)
   (cause :initarg :cause :reader path-error-cause :initform nil
          :documentation "The condition the OS call signalled (a FILE-ERROR, say a
permission error), or NIL."))
  (:report (lambda (c s)
             (format s "~@[~A~%~]path=~S fs=~S~@[~%cause: ~A~]"
                     (path-error-message c)
                     (path-error-path c)
                     (path-error-filesystem c)
                     (path-error-cause c)))))

(define-condition path-not-found (path-error) ())
(define-condition symlink-loop (path-error) ()
  (:documentation "Too many levels of symbolic links (ELOOP): following a link
at PATH, or in one of its parent directories, does not end. Signalled by the
probes that need the target (FILE-SIZE, LAST-MODIFIED, STAT, reads); the
predicates (EXISTS-P, FILE-P, DIRECTORY-P) answer NIL instead, as stat(2)
failing does.")
  (:report (lambda (c s)
             (format s "too many levels of symbolic links: ~S" (path-error-path c)))))
(define-condition missing-parent (path-not-found) ()
  (:documentation "Parent directory of PATH does not exist."))
(define-condition path-exists-error (path-error) ())
(define-condition not-relative-error (path-error) ())
(define-condition unsupported-operation (path-error)
  ((operation :initarg :operation :reader unsupported-operation-operation :initform nil
              :documentation "The generic function FS does not support, e.g. FS-MKDIR.")))
(define-condition directory-not-empty (path-error) ())

(define-condition content-hash-mismatch (path-error)
  ((expected :initarg :expected :reader content-hash-mismatch-expected :initform nil
             :documentation "The EXPECTED-HASH the caller passed: a digest string or :ABSENT.")
   (actual :initarg :actual :reader content-hash-mismatch-actual :initform nil
           :documentation "Digest of the current content, or NIL when PATH does not exist."))
  (:documentation "Compare-and-swap write refused: PATH changed since it was read.
Signalled by FS-WRITE-ATOMIC (and WRITE-BYTES / WRITE-TEXT with :EXPECTED-HASH)
with restarts OVERWRITE (write anyway) and USE-CURRENT (keep the current
content, write nothing).")
  (:report (lambda (c s)
             (format s "content of ~S changed: expected ~S, found ~S"
                     (path-error-path c)
                     (content-hash-mismatch-expected c)
                     (content-hash-mismatch-actual c)))))

(defun %unsupported (fs op path)
  (error 'unsupported-operation
         :filesystem fs :path path :operation op
         :message (format nil "~A does not support ~A" fs op)))

;;; --- restart helpers -------------------------------------------------------

(defun %report-path (stream format-control &rest args)
  (apply #'format stream format-control args))

(defun call-with-path-restarts (thunk)
  "Establish RETRY around THUNK. Recovery restarts (CREATE-PARENTS, …)
invoke RETRY after mutating the filesystem."
  (tagbody
   :retry
     (return-from call-with-path-restarts
       (restart-case (funcall thunk)
         (retry ()
           :report "Retry the path operation"
           (go :retry))))))

(defmacro with-path-restarts (&body body)
  `(call-with-path-restarts (lambda () ,@body)))

(define-condition retry-unavailable (control-error) ()
  (:documentation "A recovery restart ran outside WITH-PATH-RESTARTS: there is no RETRY to
re-run the operation.")
  (:report "RETRY restart not active; wrap the call in WITH-PATH-RESTARTS"))

(defun %invoke-retry (condition)
  "Invoke the RETRY visible for CONDITION (a RETRY that belongs to another
signal is skipped)."
  (let ((r (find-restart 'retry condition)))
    (if r
        (invoke-restart r)
        (error 'retry-unavailable))))

(defun %reject-into-self (fs source op)
  "Signal PATH-ERROR: OP (\"copy\" / \"rename\") of the directory SOURCE into
itself or one of its descendants. Callers check before any change."
  (error 'path-error :filesystem fs :path source
         :message (format nil "cannot ~A directory into itself or its descendant" op)))

(defun %reject-file-onto-directory (fs target)
  "Signal PATH-ERROR: a copy would replace the directory TARGET with a file
or link. Callers check before any change (#54)."
  (error 'path-error :filesystem fs :path target
         :message "copy target is a directory"))

(defun %ensure-parent-dirs (fs path)
  (let* ((pn (if (pathnamep path) path (fs-parse fs path)))
         (parent (fs-parent fs pn)))
    (unless (or (null parent) (%pathname-root-p parent))
      (fs-mkdir fs parent :parents t :exist-ok t))
    parent))

(defun %restart-create-parents (fs path)
  "Signal MISSING-PARENT; CREATE-PARENTS makes parents then RETRY. When the
parent is still no directory after that, PATH-ERROR instead of a retry, so
WITH-AUTO-CREATE-PARENTS cannot loop."
  (let ((condition (make-condition 'missing-parent
                                   :filesystem fs :path path
                                   :message "parent directory does not exist")))
    (restart-case (error condition)
      (create-parents ()
        :report (lambda (s)
                  (%report-path s "Create missing parent directories for ~A and retry" path))
        (let ((parent (%ensure-parent-dirs fs path)))
          (unless (or (null parent) (fs-directory-p fs parent))
            (error 'path-error :filesystem fs :path path
                               :message "parent directory could not be created")))
        (%invoke-retry condition)))))

(defun %restart-path-not-found (fs path &key message
                                          (allow-create-file t)
                                          (allow-create-directory t)
                                          (allow-ignore nil))
  "Signal PATH-NOT-FOUND with CREATE-FILE / CREATE-DIRECTORY / IGNORE-MISSING / USE-VALUE."
  (let ((condition (make-condition 'path-not-found
                                   :filesystem fs :path path
                                   :message message)))
    (restart-case (error condition)
      (create-file ()
        :report (lambda (s) (%report-path s "Create empty file ~A and retry" path))
        :test (lambda (c) (declare (ignore c)) allow-create-file)
        (%ensure-parent-dirs fs path)
        (fs-touch fs path :exist-ok t)
        (%invoke-retry condition))
      (create-directory ()
        :report (lambda (s) (%report-path s "Create directory ~A and retry" path))
        :test (lambda (c) (declare (ignore c)) allow-create-directory)
        (fs-mkdir fs path :parents t :exist-ok t)
        (%invoke-retry condition))
      (ignore-missing ()
        :report (lambda (s) (%report-path s "Ignore missing path ~A" path))
        :test (lambda (c) (declare (ignore c)) allow-ignore)
        nil)
      (use-value (value)
        :report "Use a supplied value instead"
        :interactive (lambda ()
                       (format *query-io* "Value to use: ")
                       (force-output *query-io*)
                       (list (read *query-io*)))
        value))))
;;; --- handler sugar ---------------------------------------------------------

(defun invoke-create-parents (&optional condition)
  (let ((r (find-restart 'create-parents condition)))
    (when r (invoke-restart r))))

(defun invoke-create-file (&optional condition)
  (let ((r (find-restart 'create-file condition)))
    (when r (invoke-restart r))))

(defun invoke-create-directory (&optional condition)
  (let ((r (find-restart 'create-directory condition)))
    (when r (invoke-restart r))))

(defun invoke-overwrite (&optional condition)
  (let ((r (find-restart 'overwrite condition)))
    (when r (invoke-restart r))))

(defun invoke-ignore-missing (&optional condition)
  (let ((r (find-restart 'ignore-missing condition)))
    (when r (invoke-restart r))))

(defun invoke-use-current (&optional condition)
  (let ((r (find-restart 'use-current condition)))
    (when r (invoke-restart r))))

(defun invoke-retry (&optional condition)
  (let ((r (find-restart 'retry condition)))
    (when r (invoke-restart r))))

(defun auto-create-parents (condition)
  "HANDLER-BIND function: invoke CREATE-PARENTS when available, else decline."
  (invoke-create-parents condition))

(defun auto-create-file (condition)
  "HANDLER-BIND function: invoke CREATE-FILE when available, else decline."
  (invoke-create-file condition))

(defun auto-overwrite (condition)
  "HANDLER-BIND function: invoke OVERWRITE (replace the target) when
available, else decline."
  (invoke-overwrite condition))

(defun auto-ignore-missing (condition)
  "HANDLER-BIND function: invoke IGNORE-MISSING when available, else decline."
  (invoke-ignore-missing condition))

(defmacro with-auto-create-parents (&body body)
  "On MISSING-PARENT with CREATE-PARENTS, create parents + retry."
  `(handler-bind ((missing-parent #'auto-create-parents))
     (with-path-restarts ,@body)))

(defmacro with-auto-create-file (&body body)
  `(handler-bind ((path-not-found #'auto-create-file))
     (with-path-restarts ,@body)))

(defmacro with-auto-overwrite (&body body)
  `(handler-bind ((path-exists-error #'auto-overwrite))
     (with-path-restarts ,@body)))

(defmacro with-auto-ignore-missing (&body body)
  `(handler-bind ((path-not-found #'auto-ignore-missing))
     (with-path-restarts ,@body)))
