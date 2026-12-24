(in-package #:cl-stack-pathlib/tests)

;;; #127: readable-p / writable-p / executable-p ask access(2); none opens or writes.

(defun %as-root-p ()
  #+(and sbcl unix) (zerop (sb-posix:geteuid))
  #-(and sbcl unix) nil)

(deftest readable-p-on-a-fifo-returns-at-once
  #-(and sbcl unix) (skip "mkfifo through sb-posix (SBCL on unix)")
  #+(and sbcl unix)
  (with-backend (root :local)
    (let* ((fifo (join root "pipe"))
           (name (namestring (path-pathname fifo))))
      (sb-posix:mkfifo name #o600)
      ;; Opening a FIFO for reading blocks until a writer comes: a hang here
      ;; means the probe opened it.
      (ok (eq t (readable-p fifo)))
      (ok (eq t (writable-p fifo))))))

(deftest executable-p-follows-access
  (if (or (not (unix-modes-p)) (%as-root-p))
      (skip "needs unix permission bits and a non-root user")
      (with-backend (root :local)
        (let ((group-only (join root "group-x"))
              (owner (join root "owner-x")))
          (write-text group-only "#!/bin/sh")
          (write-text owner "#!/bin/sh")
          (chmod group-only #o010)
          (chmod owner #o100)
          (unwind-protect
               (progn
                 (ng (executable-p group-only) "the owner has no x bit")
                 (ok (executable-p owner)))
            (chmod group-only #o644)
            (chmod owner #o644))))))

(deftest writable-p-writes-nothing
  (if (or (not (unix-modes-p)) (%as-root-p))
      (skip "needs unix permission bits and a non-root user")
      (with-backend (root :local)
        (mkdir (join root "box"))
        (let ((box (join root "box"))
              (old (encode-universal-time 0 0 0 1 1 2001 0)))
          (write-text (join box "f.txt") "x")
          (setf old (and (set-mtime box old) old))
          (ok (writable-p box))
          (ok (writable-p (join box "f.txt")))
          (ok (writable-p (join box "missing.txt")) "can be created")
          (ok (equal '("f.txt") (mapcar #'name (iterdir box))) "no probe file left")
          (when old                        ; NIL where set-mtime cannot (CCL directories)
            (ok (= old (file-stat-mtime (stat box))) "directory not touched"))
          (chmod box #o555)
          (unwind-protect
               (progn
                 (ng (writable-p box) "a read-only directory itself")
                 (ng (writable-p (join box "missing.txt")) "cannot be created there"))
            (chmod box #o755))))))
