(in-package #:cl-stack-pathlib)

;;; Advisory whole-file locks (#52). LOCK-FILE → a FILE-LOCK from the
;;; backend's FS-LOCK-FILE. Each lock owns its OS handle (or table entry):
;;; two locks on one file in one image exclude each other as two processes
;;; do (flock semantics). Not reentrant.
;;;
;;; A FILE-LOCK carries a releaser closure; FS-UNLOCK-FILE runs it once,
;;; from any thread (an atomic flag decides which call does). Backends share
;;; one wait loop, %WAIT-FOR-LOCK, over a try-once function.

(defclass file-lock ()
  ((path :initarg :path :reader file-lock-path
         :documentation "The PATH locked, as given to LOCK-FILE.")
   (mode :initarg :mode :reader file-lock-mode
         :documentation ":SHARED or :EXCLUSIVE.")
   (filesystem :initarg :filesystem :reader %file-lock-filesystem)
   (released :initform (stack-atomic:make-atomic-flag) :reader %file-lock-released)
   (releaser :initarg :releaser :reader %file-lock-releaser :type function
             :documentation "Drops the lock and closes its handle; run once."))
  (:documentation "An advisory lock on a whole file, from LOCK-FILE. Held until
UNLOCK-FILE (or the end of WITH-FILE-LOCK, or the process)."))

(defmethod print-object ((lock file-lock) stream)
  (print-unreadable-object (lock stream :type t :identity t)
    (format stream "~(~A~) ~A~:[ (released)~;~]" (file-lock-mode lock)
            (as-posix (file-lock-path lock)) (file-lock-held-p lock))))

(defun file-lock-p (x)
  "True when X is a FILE-LOCK."
  (typep x 'file-lock))

(defun file-lock-held-p (lock)
  "T until LOCK is released."
  (check-type lock file-lock)
  (not (stack-atomic:atomic-flag-value (%file-lock-released lock))))

(defgeneric fs-lock-file (fs pathname mode timeout)
  (:documentation "Lock the file PATHNAME on FS in MODE (:SHARED or :EXCLUSIVE):
create it when missing (empty), never truncate or write it; a directory is a
PATH-ERROR. TIMEOUT NIL waits forever, 0 tries once, a positive real waits
that many seconds. → a FILE-LOCK, or NIL when TIMEOUT expired."))

(defgeneric fs-unlock-file (fs lock)
  (:documentation "Release LOCK and close its handle. → T, or NIL when LOCK was
already released."))

(defmethod fs-lock-file ((fs filesystem) pathname mode timeout)
  (declare (ignore mode timeout))
  (%unsupported fs 'fs-lock-file pathname))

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

(defun %make-file-lock (fs pathname mode releaser)
  (make-instance 'file-lock :path (%wrap fs pathname) :mode mode
                            :filesystem fs :releaser releaser))

;;; --- in-image lock table (memory backend; ABCL) ------------------------------

(defvar *image-locks* (make-hash-table :test 'equal)
  "KEY → (mode count data): the locks this image holds through the table.")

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
                 (setf (gethash key *image-locks*) (list mode 1 data))
                 t)))
            ((and (eq mode :shared) (eq (first entry) :shared))
             (incf (second entry))
             t)
            (t nil)))))

(defun %image-lock-release (key release)
  "Drop one hold of KEY; the last one calls RELEASE (NIL or a function of the
first holder's data)."
  (%with-image-locks
    (let ((entry (gethash key *image-locks*)))
      (when (and entry (zerop (decf (second entry))))
        (remhash key *image-locks*)
        (when release (funcall release (third entry)))))))

;;; --- memory backend ------------------------------------------------------------

(defmethod fs-lock-file ((fs memory-filesystem) pathname mode timeout)
  (let ((pn (fs-parse fs pathname)))
    (%refuse-lock-directory fs pn)
    (unless (fs-exists-p fs pn)
      (fs-touch fs pn :exist-ok t))
    (let ((key (list fs (%mem-real-key fs pn))))
      (when (%wait-for-lock (lambda () (%image-lock-try key mode nil)) timeout)
        (%make-file-lock fs pathname mode
                         (lambda () (%image-lock-release key nil)))))))

;;; --- local backend -------------------------------------------------------------

#+(and (or sbcl ccl ecl) unix)
(progn
  (defun %local-open-lock-stream (fs pn)
    (handler-case (%os-open-lock-stream pn)
      (file-error (e)
        (let ((parent (fs-parent fs pn)))
          (if (not (or (null parent) (fs-directory-p fs parent)))
              (%restart-create-parents fs pn)
              (error 'path-error :filesystem fs :path pn :cause e
                                 :message "cannot open the lock file"))))))

  (defun %local-try-flock (fs pn fd mode)
    (let ((r (%os-flock fd (logior +lock-nb+ (if (eq mode :shared) +lock-sh+ +lock-ex+)))))
      (if (integerp r)
          (error 'path-error :filesystem fs :path pn
                             :message (format nil "flock failed (errno ~D)" r))
          r)))

  (defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout)
    (let ((pn (fs-parse fs pathname)))
      (%refuse-lock-directory fs pn)
      (let* ((stream (%local-open-lock-stream fs pn))
             (fd (%os-stream-fd stream))
             (lock nil))
        (unwind-protect
             (when (%wait-for-lock (lambda () (%local-try-flock fs pn fd mode)) timeout)
               (setf lock (%make-file-lock fs pathname mode
                                           (lambda ()
                                             (unwind-protect (%os-flock fd +lock-un+)
                                               (close stream))))))
          (unless lock (close stream)))
        lock))))

#+(and sbcl win32)
(defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout)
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
             (setf lock (%make-file-lock fs pathname mode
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

  (defmethod fs-lock-file ((fs local-filesystem) pathname mode timeout)
    (let* ((pn (fs-parse fs pathname))
           (name (%native (fs-absolute fs pn)))
           (key (list :local name)))
      (%refuse-lock-directory fs pn)
      (when (%wait-for-lock
             (lambda ()
               (%image-lock-try key mode (lambda () (%abcl-try-file-lock fs pn name mode))))
             timeout)
        (%make-file-lock fs pathname mode
                         (lambda ()
                           (%image-lock-release
                            key (lambda (data)
                                  (unwind-protect (java:jcall "release" (cdr data))
                                    (java:jcall "close" (car data)))))))))))

;;; --- facade --------------------------------------------------------------------

(defun lock-file (designator &key (mode :exclusive) timeout)
  "Lock the file DESIGNATOR names (advisory, whole file) in MODE, :SHARED or
:EXCLUSIVE: shared locks coexist, an exclusive one excludes every other lock,
in this image or another process. The file is created when missing (empty)
and never truncated or written; a directory is a PATH-ERROR. TIMEOUT NIL
waits forever, 0 tries once, a positive real waits that many seconds; then
FILE-LOCK-TIMEOUT, with RETRY to wait again. → a FILE-LOCK. Not reentrant."
  (check-type mode (member :shared :exclusive))
  (check-type timeout (or null (real 0)))
  (with-path-parts ((fs pn) designator)
    (with-path-restarts
      (or (fs-lock-file fs pn mode timeout)
          (error 'file-lock-timeout :filesystem fs :path (%wrap fs pn)
                                    :mode mode :timeout timeout
                                    :message "the file is locked")))))

(defun unlock-file (lock)
  "Release LOCK and close its handle. → T, or NIL when it was already released."
  (check-type lock file-lock)
  (fs-unlock-file (%file-lock-filesystem lock) lock))

(defmacro with-file-lock ((var designator &rest keys &key mode timeout) &body body)
  "Bind VAR to (LOCK-FILE DESIGNATOR . KEYS), run BODY, release the lock on
every exit. BODY's values."
  (declare (ignore mode timeout))
  `(let ((,var (lock-file ,designator ,@keys)))
     (unwind-protect (progn ,@body)
       (unlock-file ,var))))
