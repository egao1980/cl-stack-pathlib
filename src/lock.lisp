(in-package #:cl-stack-pathlib)

;;; Advisory whole-file locks (#52). LOCK-FILE → a FILE-LOCK from the
;;; backend's FS-LOCK-FILE. Each lock owns its OS handle (or table entry):
;;; two locks on one file in one image exclude each other as two processes
;;; do. Not reentrant.
;;;
;;; Two families (#142): :FLOCK (default, flock(2)) and :RECORD (fcntl record
;;; locks; FileChannel on ABCL). Record locks belong to the process and drop
;;; when it closes any fd of the file, so the image keeps one fd per file
;;; while it holds record locks on it, and the in-image table, keyed by file
;;; identity, decides between its own record locks. The fd of a released
;;; :FLOCK lock on such a file is parked on the table entry: the next :FLOCK
;;; lock of the file takes it, the last record release closes it.
;;;
;;; Opens, closes and fcntl calls that must not interleave run under the path
;;; lock (path-lock.lisp) of the key; the table's own guard covers table
;;; access only. No error is signalled while either is held.
;;;
;;; A FILE-LOCK carries a releaser closure; FS-UNLOCK-FILE runs it once,
;;; from any thread (an atomic flag decides which call does). Backends share
;;; one wait loop, %WAIT-FOR-LOCK, over a try-once function.

(defclass file-lock ()
  ((path :initarg :path :reader file-lock-path
         :documentation "The PATH locked, as given to LOCK-FILE.")
   (mode :initarg :mode :reader file-lock-mode
         :documentation ":SHARED or :EXCLUSIVE.")
   (family :initarg :family :reader file-lock-family
           :documentation "The lock family asked for: :FLOCK or :RECORD (#142).")
   (filesystem :initarg :filesystem :reader %file-lock-filesystem)
   (released :initform (stack-atomic:make-atomic-flag) :reader %file-lock-released)
   (releaser :initarg :releaser :reader %file-lock-releaser :type function
             :documentation "Drops the lock and closes its handle; run once."))
  (:documentation "An advisory lock on a whole file, from LOCK-FILE. Held until
UNLOCK-FILE (or the end of WITH-FILE-LOCK, or the process)."))

(defmethod print-object ((lock file-lock) stream)
  (print-unreadable-object (lock stream :type t :identity t)
    (format stream "~(~A ~A~) ~A~:[ (released)~;~]" (file-lock-family lock)
            (file-lock-mode lock) (as-posix (file-lock-path lock))
            (file-lock-held-p lock))))

(defun file-lock-p (x)
  "True when X is a FILE-LOCK."
  (typep x 'file-lock))

(defun file-lock-held-p (lock)
  "T until LOCK is released."
  (check-type lock file-lock)
  (not (stack-atomic:atomic-flag-value (%file-lock-released lock))))

(defgeneric fs-lock-file (fs pathname mode timeout family)
  (:documentation "Lock the file PATHNAME on FS in MODE (:SHARED or :EXCLUSIVE)
with the lock family FAMILY (:FLOCK or :RECORD, one of FS-LOCK-FAMILIES):
create it when missing (empty), never truncate or write it; a directory is a
PATH-ERROR. TIMEOUT NIL waits forever, 0 tries once, a positive real waits
that many seconds. → a FILE-LOCK, or NIL when TIMEOUT expired."))

(defgeneric fs-lock-families (fs)
  (:documentation "The lock families FS can take now: a list of :FLOCK and
:RECORD, in that order, possibly empty."))

(defgeneric fs-unlock-file (fs lock)
  (:documentation "Release LOCK and close its handle. → T, or NIL when LOCK was
already released."))

(defmethod fs-lock-file ((fs filesystem) pathname mode timeout family)
  (declare (ignore mode timeout family))
  (%unsupported fs 'fs-lock-file pathname))

(defmethod fs-lock-families ((fs filesystem))
  nil)

(defmethod fs-unlock-file ((fs filesystem) (lock file-lock))
  (unless (stack-atomic:atomic-flag-test-and-set (%file-lock-released lock))
    (funcall (%file-lock-releaser lock))
    t))

(defconstant +lock-poll-cap+ 0.05
  "Longest pause between two tries of a waiting lock, in seconds.")

(defun %wait-for-lock (try timeout)
  "Call TRY (no arguments) until it returns true; that value. TIMEOUT NIL:
no limit; 0: one call; a positive real: give up after that many seconds and
return NIL. Pauses start at 1 ms and double up to +LOCK-POLL-CAP+."
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (ceiling (* timeout internal-time-units-per-second))))))
    (loop for pause = 0.001 then (min +lock-poll-cap+ (* 2 pause))
          for result = (funcall try)
          when result
            return result
          do (let ((left (and deadline
                              (/ (float (- deadline (get-internal-real-time)))
                                 internal-time-units-per-second))))
               (when (and left (<= left 0))
                 (return nil))
               (sleep (if left (min pause left) pause))))))

(defun %check-lock-target (fs pathname)
  "Signal when PATHNAME is a directory, or when its parent is missing."
  (when (fs-directory-p fs pathname)
    (error 'path-error :filesystem fs :path (%wrap fs pathname)
                       :message "cannot lock a directory"))
  (let ((parent (fs-parent fs pathname)))
    (unless (or (null parent) (fs-directory-p fs parent))
      (%restart-create-parents fs pathname))))

(defun %make-file-lock (fs pathname mode family releaser)
  (make-instance 'file-lock :path (%wrap fs pathname) :mode mode :family family
                            :filesystem fs :releaser releaser))

;;; --- in-image lock table (memory backend; ABCL) ------------------------------

(defvar *image-locks* (make-hash-table :test 'equal)
  "KEY → (mode count data parked): the locks this image holds through the
table. PARKED: idle handles of the file, closed with the last release.")

(defvar *image-locks-guard* (stack-atomic:make-atomic-flag))

(defun %call-with-image-locks (thunk)
  (let ((acquired nil))
    (unwind-protect
         (progn
           (loop for spins of-type fixnum from 0
                 until (setf acquired (not (stack-atomic:atomic-flag-test-and-set
                                            *image-locks-guard*)))
                 do (%path-lock-backoff spins))
           (funcall thunk))
      (when acquired (stack-atomic:atomic-flag-clear *image-locks-guard*)))))

(defmacro %with-image-locks (&body body)
  `(%call-with-image-locks (lambda () ,@body)))

(defun %image-lock-try (key mode &optional (data t))
  "Take KEY in MODE when no lock in the table excludes it; the first holder
leaves DATA there. → T or NIL."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (cond ((null entry)
             (setf (gethash key *image-locks*) (list mode 1 data nil))
             t)
            ((and (eq mode :shared) (eq (first entry) :shared))
             (incf (second entry))
             t)
            (t nil)))))

(defun %image-lock-held-p (key)
  (%with-image-locks (and (gethash key *image-locks*) t)))

(defun %image-lock-release (key)
  "Drop one hold of KEY. → for the last one (values T data parked), else NIL."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (when (and entry (zerop (decf (second entry))))
        (remhash key *image-locks*)
        (values t (third entry) (fourth entry))))))

(defun %image-lock-park (key handle)
  "Leave the idle HANDLE with the entry of KEY. → T, or NIL without an entry."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (when entry
        (push handle (fourth entry))
        t))))

(defun %image-lock-unpark (key)
  "A handle parked with KEY, now the caller's, or NIL."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (and entry (pop (fourth entry))))))

;;; --- memory backend ------------------------------------------------------------

(defmethod fs-lock-file ((fs memory-filesystem) pathname mode timeout family)
  (let ((pn (fs-parse fs pathname)))
    (%check-lock-target fs pn)
    (unless (fs-exists-p fs pn)
      (fs-touch fs pn :exist-ok t))
    ;; One table for both families: they exclude each other.
    (let ((key (list fs (%mem-real-key fs pn))))
      (when (%wait-for-lock (lambda () (%image-lock-try key mode)) timeout)
        (%make-file-lock fs pathname mode family
                         (lambda () (%image-lock-release key)))))))

(defmethod fs-lock-families ((fs memory-filesystem))
  (list :flock :record))

;;; --- local backend -------------------------------------------------------------

#+(or (and (or sbcl ccl ecl) unix) (and sbcl win32))
(defmethod fs-lock-families ((fs local-filesystem))
  (list :flock :record))

#+(and (or sbcl ccl ecl) unix)
(progn
  ;; A :FLOCK handle and a record lock's data are streams.
  (defun %open-lock-stream (fs pn direction read-only-ok)
    "PN open for DIRECTION, or, when that fails and READ-ONLY-OK, for reading."
    (handler-case (%os-open-lock-stream pn direction)
      (file-error (e)
        (or (and read-only-ok
                 (handler-case (%os-open-lock-stream pn :input)
                   (file-error () nil)))
            (error 'path-error :filesystem fs :path pn :cause e
                               :message "cannot open the lock file")))))

  (defun %create-lock-file (fs pn)
    (close (%open-lock-stream fs pn :output nil)))

  ;; flock(2) takes both modes on any descriptor.
  (defun %open-flock-handle (fs pn) (%open-lock-stream fs pn :output t))
  (defun %flock-handle-fd (stream) (%os-stream-fd stream))
  (defun %close-flock-handle (stream) (close stream))

  (defun %acquire-record (fs pn mode)
    "Open PN and fcntl(F_SETLK) it in MODE. → the stream, kept open while the
image holds record locks on PN, or NIL when another process holds it."
    ;; F_RDLCK needs a readable descriptor, F_WRLCK a writable one.
    (let ((stream (%open-lock-stream fs pn :io (eq mode :shared)))
          (taken nil))
      (unwind-protect
           (let ((r (%os-record-lock (%os-stream-fd stream) mode)))
             (when (integerp r)
               (error 'path-error :filesystem fs :path pn
                                  :message (format nil "fcntl(F_SETLK) failed (errno ~D)" r)))
             (setf taken r))
        ;; No table entry for PN: no record lock of ours rides on this file.
        (unless taken (close stream)))
      (and taken stream)))

  (defun %drop-record (stream)
    (unwind-protect (%os-record-lock (%os-stream-fd stream) :unlock)
      (close stream))))

#+(and sbcl win32)
(defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout family)
  ;; Both families are LockFileEx; the lock records the family asked for.
  (let ((pn (fs-parse fs pathname)))
    (%check-lock-target fs pn)
    (let ((handle (or (%os-create-file (%native pn) #xC0000000 4)   ; OPEN_ALWAYS
                      (let ((code (%os-last-error)))
                        ;; A read-only file: LockFileEx takes a read handle.
                        (or (%os-create-file (%native pn) #x80000000 3) ; OPEN_EXISTING
                            (error 'path-error
                                   :filesystem fs :path pn
                                   :message (format nil "cannot open the lock file (error ~D)"
                                                    code))))))
          (lock nil))
      (unwind-protect
           (when (%wait-for-lock
                  (lambda ()
                    (let ((r (%os-lock-handle handle (eq mode :exclusive))))
                      (if (integerp r)
                          (error 'path-error :filesystem fs :path pn
                                             :message (format nil "LockFileEx failed (error ~D)" r))
                          r)))
                  timeout)
             (setf lock (%make-file-lock fs pathname mode family
                                         (lambda ()
                                           (unwind-protect (%os-unlock-handle handle)
                                             (%os-close-handle handle))))))
        (unless lock (%os-close-handle handle)))
      lock)))

;;; ABCL: FileChannel#tryLock. The JVM refuses a second FileLock on a file
;;; it already locks (OverlappingFileLockException), shared ones included,
;;; so the in-image table decides between the locks of this image: the
;;; first holder owns the OS lock, later shared holders count on it.
#+abcl
(progn
  ;; A :FLOCK handle is an fd from open(2), a record lock's data
  ;; (RandomAccessFile . FileLock).
  (defun %abcl-open-raf (fs pn read-only-ok)
    "RandomAccessFile on PN, created when missing; for reading only when that
fails and READ-ONLY-OK."
    (flet ((raf (how) (java:jnew "java.io.RandomAccessFile" (%native pn) how)))
      (handler-case (raf "rw")
        (java:java-exception (e)
          (or (and read-only-ok
                   (handler-case (raf "r")
                     (java:java-exception () nil)))
              (error 'path-error :filesystem fs :path pn :cause e
                                 :message "cannot open the lock file"))))))

  ;; Created from the JVM: open(2) with O_CREAT is variadic.
  (defun %create-lock-file (fs pn)
    (java:jcall "close" (%abcl-open-raf fs pn nil)))

  (defun %open-flock-handle (fs pn)
    (let ((fd (%os-open-fd (%native pn) t)))
      (when (minusp fd)
        (let ((errno (%os-errno)))
          (setf fd (%os-open-fd (%native pn) nil))
          (when (minusp fd)
            (error 'path-error :filesystem fs :path pn
                               :message (format nil "cannot open the lock file (errno ~D)"
                                                errno)))))
      fd))
  (defun %flock-handle-fd (fd) fd)
  (defun %close-flock-handle (fd) (%os-close-fd fd))

  (defun %acquire-record (fs pn mode)
    "(RandomAccessFile . FileLock) of PN in MODE, or NIL when another process
holds it."
    (let ((raf (%abcl-open-raf fs pn (eq mode :shared)))
          (taken nil))
      (unwind-protect
           (setf taken
                 (handler-case
                     (java:jcall "tryLock" (java:jcall "getChannel" raf) 0 (1- (expt 2 63))
                                 (if (eq mode :shared) java:+true+ java:+false+))
                   (java:java-exception (e)
                     (if (java:jinstance-of-p (java:java-exception-cause e)
                                              "java.nio.channels.OverlappingFileLockException")
                         nil
                         (error 'path-error :filesystem fs :path pn :cause e
                                            :message "FileChannel#tryLock failed")))))
        (unless taken (java:jcall "close" raf)))
      (and taken (cons raf taken))))

  (defun %drop-record (data)
    (unwind-protect (java:jcall "release" (cdr data))
      (java:jcall "close" (car data))))

  (defvar *abcl-flock-usable* :unknown
    "Whether CFFI reaches flock(2): T, NIL, or :UNKNOWN before the first probe.")

  (defun %abcl-flock-usable-p ()
    (when (eq *abcl-flock-usable* :unknown)
      (setf *abcl-flock-usable*
            (handler-case (and (cffi:foreign-symbol-pointer "flock") t)
              (java:java-exception () nil))))
    *abcl-flock-usable*)

  (defmethod fs-lock-families ((fs local-filesystem))
    (if (%abcl-flock-usable-p) (list :flock :record) (list :record))))

#+(or (and (or sbcl ccl ecl) unix) abcl)
(progn
  (defun %local-lock-key (fs pn)
    "The in-image table key of the local file PN, a string: its identity, so
every name of one file is one key; the resolved name without an identity."
    (let ((identity (%local-file-identity (%native pn) t)))
      (if identity
          (format nil "id~{ ~D~}" identity)
          (concatenate 'string "name " (%path-lock-name fs pn)))))

  (defun %ensure-lock-file (fs pn)
    "Create PN when it is missing. Under the path lock of its name, so the
creating descriptor is closed before a record lock of this image rides on PN."
    (%call-with-path-lock-quietly
     (%path-lock-name fs pn)
     (lambda ()
       (unless (fs-exists-p fs pn)
         (%create-lock-file fs pn)))))

  (defun %close-or-park (key handle)
    "Close HANDLE, or park it while a record lock rides on another descriptor
of the file: any close would drop that lock."
    (%call-with-path-lock-quietly
     key (lambda ()
           (or (%image-lock-park key handle)
               (%close-flock-handle handle)))))

  (defun %local-lock-flock (fs pathname pn mode timeout)
    (%ensure-lock-file fs pn)
    (let* ((key (%local-lock-key fs pn))
           (handle (or (%image-lock-unpark key) (%open-flock-handle fs pn)))
           (lock nil))
      (flet ((try ()
               (let ((r (%os-flock (%flock-handle-fd handle)
                                   (logior +lock-nb+
                                           (if (eq mode :shared) +lock-sh+ +lock-ex+)))))
                 (if (integerp r)
                     (error 'path-error :filesystem fs :path pn
                                        :message (format nil "flock failed (errno ~D)" r))
                     r)))
             (release ()
               (unwind-protect (%os-flock (%flock-handle-fd handle) +lock-un+)
                 (%close-or-park key handle))))
        (unwind-protect
             (when (%wait-for-lock #'try timeout)
               (setf lock (%make-file-lock fs pathname mode :flock #'release)))
          (unless lock (%close-or-park key handle))))
      lock))

  (defun %try-record (fs pn mode)
    "One try at a record lock on PN. → its table key, or NIL."
    (%ensure-lock-file fs pn)
    (let ((key (%local-lock-key fs pn)))
      (%call-with-path-lock-quietly
       key (lambda ()
             (if (%image-lock-held-p key)
                 (and (%image-lock-try key mode) key)
                 (let ((data (%acquire-record fs pn mode)))
                   (and data (%image-lock-try key mode data) key)))))))

  (defun %release-record (key)
    (%call-with-path-lock-quietly
     key (lambda ()
           (multiple-value-bind (last data parked) (%image-lock-release key)
             (when last
               (unwind-protect (%drop-record data)
                 (mapc #'%close-flock-handle parked)))))))

  (defun %local-lock-record (fs pathname pn mode timeout)
    (let ((key (%wait-for-lock (lambda () (%try-record fs pn mode)) timeout)))
      (and key
           (%make-file-lock fs pathname mode :record (lambda () (%release-record key))))))

  (defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout family)
    (let ((pn (fs-absolute fs (fs-parse fs pathname))))
      (%check-lock-target fs pn)
      (ecase family
        (:flock (%local-lock-flock fs pathname pn mode timeout))
        (:record (%local-lock-record fs pathname pn mode timeout))))))

;;; --- facade --------------------------------------------------------------------

(defun %checked-lock-family (fs pn family)
  "FAMILY when FS can take it; else signal FILE-LOCK-FAMILY-UNAVAILABLE with
USE-VALUE (a family), checked again."
  (loop
    (check-type family (member :flock :record))
    (let ((available (fs-lock-families fs)))
      (when (member family available)
        (return family))
      (setf family
            (restart-case
                (error 'file-lock-family-unavailable
                       :filesystem fs :path (%wrap fs pn) :operation 'fs-lock-file
                       :family family :available available
                       :message "the lock family is not available")
              (use-value (value)
                :report "Lock with another family."
                :interactive (lambda ()
                               (format *query-io* "Family (:FLOCK or :RECORD): ")
                               (force-output *query-io*)
                               (list (read *query-io*)))
                value))))))

(defun lock-file (designator &key (mode :exclusive) timeout (family :flock))
  "Lock the file DESIGNATOR names (advisory, whole file) in MODE, :SHARED or
:EXCLUSIVE: shared locks coexist, an exclusive one excludes every other lock,
in this image or another process. FAMILY: :FLOCK (flock(2), the default) or
:RECORD (fcntl record locks, what lockf, the JVM and most databases take);
whether the two families see each other depends on the OS. A family the
filesystem cannot take (FILE-LOCK-FAMILIES) signals
FILE-LOCK-FAMILY-UNAVAILABLE, with USE-VALUE to lock with another family.
The file is created when missing (empty) and never truncated or written; a
directory is a PATH-ERROR. TIMEOUT NIL waits forever, 0 tries once, a positive
real waits that many seconds; then FILE-LOCK-TIMEOUT, with RETRY to wait
again. → a FILE-LOCK. Not reentrant."
  (check-type mode (member :shared :exclusive))
  (check-type timeout (or null (real 0)))
  (check-type family (member :flock :record))
  (with-path-parts ((fs pn) designator)
    (with-path-restarts
      (let ((family (%checked-lock-family fs pn family)))
        (or (fs-lock-file fs pn mode timeout family)
            (error 'file-lock-timeout :filesystem fs :path (%wrap fs pn)
                                      :mode mode :timeout timeout
                                      :message "the file is locked"))))))

(defun unlock-file (lock)
  "Release LOCK and close its handle. → T, or NIL when it was already released."
  (check-type lock file-lock)
  (fs-unlock-file (%file-lock-filesystem lock) lock))

(defun file-lock-families (&optional (filesystem *filesystem*))
  "The lock families FILESYSTEM can take now: (:FLOCK :RECORD) minus the
missing ones, NIL for a backend without locks."
  (fs-lock-families filesystem))

(defmacro with-file-lock ((var designator &rest keys &key mode timeout family) &body body)
  "Bind VAR to (LOCK-FILE DESIGNATOR . KEYS), run BODY, release the lock on
every exit. BODY's values."
  (declare (ignore mode timeout family))
  `(let ((,var (lock-file ,designator ,@keys)))
     (unwind-protect (progn ,@body)
       (unlock-file ,var))))
