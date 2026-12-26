(in-package #:cl-stack-pathlib)

;;; Per-path locks for compare-and-swap writes (#51). A fixed table of
;;; striped spin locks on atomic-protocol flags, keyed by the target's real
;;; path without case (%PATH-LOCK-NAME, #159), so every spelling of a path
;;; takes one lock: the hash check and the write of one path never interleave
;;; with another locked write of that path in this image. Hard links are
;;; separate names, as a write replaces the name. Other processes are not
;;; locked out: across processes CAS stays best-effort.

(defconstant +path-lock-stripes+ 64)

(defvar *path-locks*
  (let ((v (make-array +path-lock-stripes+)))
    (dotimes (i +path-lock-stripes+ v)
      (setf (svref v i) (stack-atomic:make-atomic-flag)))))

(defvar *held-path-locks* '()
  "Stripes this thread holds (a dynamic binding is per thread): a nested
locked write on a held stripe goes straight through.")

(defun %path-lock-backoff (spins)
  (if (< spins 64)
      nil
      (sleep (if (< spins 256) 0 0.0005))))

(defun %call-with-path-lock (name thunk)
  "Call THUNK holding the stripe lock of NAME (a string); its values."
  (declare (type string name) (type function thunk))
  (let ((flag (svref *path-locks* (mod (sxhash name) +path-lock-stripes+))))
    (if (member flag *held-path-locks* :test #'eq)
        (funcall thunk)
        (let ((acquired nil))
          (unwind-protect
               (progn
                 (loop for spins of-type fixnum from 0
                       until (setf acquired (not (stack-atomic:atomic-flag-test-and-set flag)))
                       do (%path-lock-backoff spins))
                 (let ((*held-path-locks* (cons flag *held-path-locks*)))
                   (funcall thunk)))
            (when acquired (stack-atomic:atomic-flag-clear flag)))))))

(defgeneric %path-lock-name (fs pathname)
  (:documentation "The path lock name (a string) of the file PATHNAME on FS, the
same for every spelling of its path. Two files may share one.")
  (:method (fs pathname)
    (declare (ignore fs))
    (if (pathnamep pathname) (namestring pathname) (princ-to-string pathname))))

(defmacro %with-path-lock ((name) &body body)
  `(%call-with-path-lock ,name (lambda () ,@body)))

(defun %call-with-path-lock-quietly (name thunk)
  "The value of THUNK, called under the path lock of NAME. An error in it is
signalled again once the lock is free: no handler, and no debugger, runs
while it is held."
  (multiple-value-bind (value failure)
      (%with-path-lock (name)
        (handler-case (values (funcall thunk) nil)
          (error (e) (values nil e))))
    (if failure (error failure) value)))

(defun %cas-write (fs pathname lock-name expected-hash current-hash-fn write-fn)
  "Compare-and-swap gate for FS-WRITE-ATOMIC. Under the path lock of
LOCK-NAME: with EXPECTED-HASH NIL call WRITE-FN with no argument; otherwise
compare it with (FUNCALL CURRENT-HASH-FN) (a digest, or NIL when the file is
missing; :ABSENT expects NIL) and on a match call WRITE-FN with the second
value of CURRENT-HASH-FN (an inspection the check already made, if any). On
mismatch the lock is released and CONTENT-HASH-MISMATCH is signalled with
restarts OVERWRITE (call WRITE-FN with no argument under the lock) and
USE-CURRENT. Returns (values written-p current-hash)."
  (check-type expected-hash (or null string (eql :absent)))
  (multiple-value-bind (written actual)
      (%with-path-lock (lock-name)
        (if (null expected-hash)
            (progn (funcall write-fn) (values t nil))
            (multiple-value-bind (actual inspected)
                (funcall current-hash-fn)
              (if (if (eq expected-hash :absent)
                      (null actual)
                      (equal actual expected-hash))
                  (progn (funcall write-fn inspected) (values t actual))
                  (values nil actual)))))
    (if written
        (values t actual)
        (restart-case
            (error 'content-hash-mismatch
                   :filesystem fs :path pathname
                   :expected expected-hash :actual actual
                   :message "compare-and-swap write refused")
          (overwrite ()
            :report (lambda (s) (format s "Write ~A anyway" pathname))
            (%with-path-lock (lock-name) (funcall write-fn))
            (values t actual))
          (use-current ()
            :report (lambda (s) (format s "Keep the current content of ~A, write nothing"
                                        pathname))
            (values nil actual))))))
