(in-package #:cl-stack-pathlib)

;;; Advisory whole-file locks (#52). LOCK-FILE → a FILE-LOCK from the
;;; backend's FS-LOCK-FILE. Each lock owns its OS handle (or table entry):
;;; two locks on one file in one image exclude each other as two processes
;;; do. Not reentrant.
;;;
;;; Two families (#142): :FLOCK (default, flock(2)) and :RECORD (fcntl record
;;; locks; FileChannel on ABCL). Record locks belong to the process and drop
;;; when it closes any fd of the file, so the image keeps one fd per file
;;; while it holds record locks on it, and the in-image table decides between
;;; its own record locks. A close of a :FLOCK fd of such a file is parked on
;;; the table entry and runs with the last record release.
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

(defun %refuse-lock-directory (fs pathname)
  (when (fs-directory-p fs pathname)
    (error 'path-error :filesystem fs :path (%wrap fs pathname)
                       :message "cannot lock a directory")))

(defun %make-file-lock (fs pathname mode family releaser)
  (make-instance 'file-lock :path (%wrap fs pathname) :mode mode :family family
                            :filesystem fs :releaser releaser))

;;; --- in-image lock table (memory backend; ABCL) ------------------------------

(defvar *image-locks* (make-hash-table :test 'equal)
  "KEY → (mode count data parked): the locks this image holds through the
table. PARKED: closers of other fds of the file, run with the last release.")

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

(defun %image-lock-try (key mode acquire)
  "Take KEY in MODE when no lock in the table excludes it. ACQUIRE (NIL, or a
function of no arguments → data or NIL) runs for the first holder; NIL from
it refuses. → T or NIL."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (cond ((null entry)
             (let ((data (if acquire (funcall acquire) t)))
               (when data
                 (setf (gethash key *image-locks*) (list mode 1 data nil))
                 t)))
            ((and (eq mode :shared) (eq (first entry) :shared))
             (incf (second entry))
             t)
            (t nil)))))

(defun %image-lock-release (key release)
  "Drop one hold of KEY; the last one calls RELEASE (NIL or a function of the
first holder's data), then the parked closers."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (when (and entry (zerop (decf (second entry))))
        (remhash key *image-locks*)
        (unwind-protect (when release (funcall release (third entry)))
          (mapc #'funcall (reverse (fourth entry))))))))

(defun %image-lock-close-or-park (key closer)
  "CLOSER (no arguments) closes an fd of the file KEY names. Run it now, or,
while the table holds KEY (a record lock rides on another fd of that file,
which any close would drop), with KEY's last release."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (if entry
          (push closer (fourth entry))
          (funcall closer)))))

;;; --- memory backend ------------------------------------------------------------

(defmethod fs-lock-file ((fs memory-filesystem) pathname mode timeout family)
  (let ((pn (fs-parse fs pathname)))
    (%refuse-lock-directory fs pn)
    (unless (fs-exists-p fs pn)
      (fs-touch fs pn :exist-ok t))
    ;; One table for both families: they exclude each other.
    (let ((key (list fs (%mem-real-key fs pn))))
      (when (%wait-for-lock (lambda () (%image-lock-try key mode nil)) timeout)
        (%make-file-lock fs pathname mode family
                         (lambda () (%image-lock-release key nil)))))))

(defmethod fs-lock-families ((fs memory-filesystem))
  (list :flock :record))

;;; --- local backend -------------------------------------------------------------

#+(or (and (or sbcl ccl ecl) unix) abcl)
(progn
  (defun %local-lock-key (fs pn)
    "The in-image table key of the local file PN: its native absolute name.
Two names of one file (links) are two keys."
    (list :local (%native (fs-absolute fs pn))))

  (defun %local-try-flock (fs pn fd mode)
    (let ((r (%os-flock fd (logior +lock-nb+ (if (eq mode :shared) +lock-sh+ +lock-ex+)))))
      (if (integerp r)
          (error 'path-error :filesystem fs :path pn
                             :message (format nil "flock failed (errno ~D)" r))
          r))))

#+(or (and (or sbcl ccl ecl) unix) (and sbcl win32))
(defmethod fs-lock-families ((fs local-filesystem))
  (list :flock :record))

#+(and (or sbcl ccl ecl) unix)
(progn
  (defun %local-open-lock-stream (fs pn &optional (direction :output))
    (handler-case (%os-open-lock-stream pn direction)
      (file-error (e)
        (let ((parent (fs-parent fs pn)))
          (if (not (or (null parent) (fs-directory-p fs parent)))
              (%restart-create-parents fs pn)
              (error 'path-error :filesystem fs :path pn :cause e
                                 :message "cannot open the lock file"))))))

  (defun %local-lock-flock (fs pathname pn mode timeout)
    (let* ((stream (%local-open-lock-stream fs pn))
           (fd (%os-stream-fd stream))
           (key (%local-lock-key fs pn))
           (closer (lambda () (close stream)))
           (lock nil))
      (unwind-protect
           (when (%wait-for-lock (lambda () (%local-try-flock fs pn fd mode)) timeout)
             (setf lock (%make-file-lock fs pathname mode :flock
                                         (lambda ()
                                           (unwind-protect (%os-flock fd +lock-un+)
                                             (%image-lock-close-or-park key closer))))))
        (unless lock (%image-lock-close-or-park key closer)))
      lock))

  (defun %local-record-acquire (fs pn mode)
    "Under the table guard, for the image's first record lock on PN: open it
and fcntl(F_SETLK) it in MODE. → the stream, kept open while the image holds
record locks on PN, or NIL when another process holds it."
    (let ((stream (%local-open-lock-stream fs pn :io))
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

  (defun %local-record-release (stream)
    (unwind-protect (%os-record-lock (%os-stream-fd stream) :unlock)
      (close stream)))

  (defun %local-lock-record (fs pathname pn mode timeout)
    ;; A missing parent is signalled here, outside the table guard.
    (let ((parent (fs-parent fs pn)))
      (unless (or (null parent) (fs-directory-p fs parent))
        (%restart-create-parents fs pn)))
    (let ((key (%local-lock-key fs pn)))
      (when (%wait-for-lock
             (lambda ()
               (%image-lock-try key mode (lambda () (%local-record-acquire fs pn mode))))
             timeout)
        (%make-file-lock fs pathname mode :record
                         (lambda () (%image-lock-release key #'%local-record-release))))))

  (defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout family)
    (let ((pn (fs-parse fs pathname)))
      (%refuse-lock-directory fs pn)
      (ecase family
        (:flock (%local-lock-flock fs pathname pn mode timeout))
        (:record (%local-lock-record fs pathname pn mode timeout))))))

#+(and sbcl win32)
(defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout family)
  ;; Both families are LockFileEx; the lock records the family asked for.
  (let ((pn (fs-parse fs pathname)))
    (%refuse-lock-directory fs pn)
    (let ((handle (or (%os-create-file (%native pn) #xC0000000 4)   ; OPEN_ALWAYS
                      (error 'path-error :filesystem fs :path pn
                                         :message (format nil "cannot open the lock file (error ~D)"
                                                          (%os-last-error)))))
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
  (defun %abcl-try-file-lock (fs pn name mode)
    "(RandomAccessFile . FileLock) of NAME in MODE, or NIL when another
process holds it."
    (let ((raf (handler-case (java:jnew "java.io.RandomAccessFile" name "rw")
                 (java:java-exception (e)
                   (error 'path-error :filesystem fs :path pn :cause e
                                      :message "cannot open the lock file"))))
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

  (defun %abcl-lock-record (fs pathname pn mode timeout)
    (let ((name (%native (fs-absolute fs pn)))
          (key (%local-lock-key fs pn)))
      (when (%wait-for-lock
             (lambda ()
               (%image-lock-try key mode (lambda () (%abcl-try-file-lock fs pn name mode))))
             timeout)
        (%make-file-lock fs pathname mode :record
                         (lambda ()
                           (%image-lock-release
                            key (lambda (data)
                                  (unwind-protect (java:jcall "release" (cdr data))
                                    (java:jcall "close" (car data))))))))))

  (defun %abcl-open-lock-fd (fs pn name key)
    "An fd from open(2) on NAME, which is created first (from the JVM: open(2)
with O_CREAT is variadic) when missing."
    (unless (java:jcall "exists" (java:jnew "java.io.File" name))
      (let ((raf (handler-case (java:jnew "java.io.RandomAccessFile" name "rw")
                   (java:java-exception (e)
                     (let ((parent (fs-parent fs pn)))
                       (if (not (or (null parent) (fs-directory-p fs parent)))
                           (%restart-create-parents fs pn)
                           (error 'path-error :filesystem fs :path pn :cause e
                                              :message "cannot create the lock file")))))))
        (%image-lock-close-or-park key (lambda () (java:jcall "close" raf)))))
    (let ((fd (%os-open-fd name)))
      (when (minusp fd)
        (error 'path-error :filesystem fs :path pn
                           :message (format nil "cannot open the lock file (errno ~D)"
                                            (%os-errno))))
      fd))

  (defun %abcl-lock-flock (fs pathname pn mode timeout)
    (let* ((name (%native (fs-absolute fs pn)))
           (key (%local-lock-key fs pn))
           (fd (%abcl-open-lock-fd fs pn name key))
           (closer (lambda () (%os-close-fd fd)))
           (lock nil))
      (unwind-protect
           (when (%wait-for-lock (lambda () (%local-try-flock fs pn fd mode)) timeout)
             (setf lock (%make-file-lock fs pathname mode :flock
                                         (lambda ()
                                           (unwind-protect (%os-flock fd +lock-un+)
                                             (%image-lock-close-or-park key closer))))))
        (unless lock (%image-lock-close-or-park key closer)))
      lock))

  (defvar *abcl-flock-usable* :unknown
    "Whether CFFI reaches flock(2): T, NIL, or :UNKNOWN before the first probe.")

  (defun %abcl-flock-usable-p ()
    (when (eq *abcl-flock-usable* :unknown)
      (setf *abcl-flock-usable*
            (handler-case (and (cffi:foreign-symbol-pointer "flock") t)
              (java:java-exception () nil))))
    *abcl-flock-usable*)

  (defmethod fs-lock-families ((fs local-filesystem))
    (if (%abcl-flock-usable-p) (list :flock :record) (list :record)))

  (defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout family)
    (let ((pn (fs-parse fs pathname)))
      (%refuse-lock-directory fs pn)
      (ecase family
        (:flock (%abcl-lock-flock fs pathname pn mode timeout))
        (:record (%abcl-lock-record fs pathname pn mode timeout))))))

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
