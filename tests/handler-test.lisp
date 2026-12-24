(in-package #:cl-stack-pathlib/tests)

;;; #117: no catch-all handler turns a real failure into a quiet wrong answer.

(deftest walk-unreadable-directory-signals
  (if (not (unix-modes-p))
      (skip "needs unix permission bits")
      (with-backend (root :local)
        (make-tree root '(("ok/a.txt" "a") ("locked/b.txt" "b")))
        (let ((locked (subdir root "locked")))
          (chmod locked #o000)
          (unwind-protect
               (if (handler-case (progn (iterdir locked) t) (path-error () nil))
                   (skip "permissions are not enforced (root?)")
                   (progn
                     (ok (handler-case (progn (walk root) nil)
                           (path-error (c)
                             (and (not (typep c 'path-not-found))
                                  (path-error-cause c)
                                  (search "locked" (namestring (path-error-path c)))))))
                     (ok (handler-case (progn (iterdir locked) nil)
                           (path-error (c) (path-error-cause c))))
                     (let* ((seen 0)
                            (triples (handler-bind ((path-error
                                                      (lambda (c)
                                                        (incf seen)
                                                        (continue c))))
                                       (walk root)))
                            (files (loop for (nil fs nil) in triples
                                         append (mapcar #'name fs))))
                       (ok (= seen 1))
                       (ok (member "a.txt" files :test #'string=))
                       (ng (member "b.txt" files :test #'string=)))))
            (chmod locked #o755))))))

(deftest same-p-hard-links
  #-(and sbcl unix)
  (skip "hard links need sb-posix")
  #+(and sbcl unix)
  (with-backend (root :local)
    (make-tree root '(("a.txt" "a") ("c.txt" "c")))
    (sb-posix:link (uiop:native-namestring (path-pathname (join root "a.txt")))
                   (uiop:native-namestring (path-pathname (join root "b.txt"))))
    (ok (same-p (join root "a.txt") (join root "b.txt")))
    (ng (same-p (join root "a.txt") (join root "c.txt")))
    (ok (same-p (join root "missing") (join root "missing")))
    (ng (same-p (join root "a.txt") (join root "missing")))))

(deftest corrupt-archive-keeps-path-and-cause
  (clear-zip-filesystem-cache)
  (with-backend (root :local)
    (let ((zip (join root "bad.zip")))
      (write-bytes zip (utf8-encode "this is not a zip archive"))
      (let ((c (handler-case (progn (make-zip-filesystem (path-pathname zip) :cache nil) nil)
                 (path-error (c) c))))
        (ok c)
        (ok (and c (path-error-path c)))
        (ok (and c (path-error-cause c))))
      (ok (signals (make-zip-filesystem (path-pathname (join root "missing.zip")) :cache nil)
              'path-not-found)))))

(deftest auto-handlers-decline-by-returning
  ;; No restart to invoke: the handler returns, so SIGNAL returns NIL. A
  ;; handler that re-signalled with ERROR would reach the debugger instead.
  (flet ((outcome (handler)
           (catch 'debugger
             (let ((*debugger-hook* (lambda (c hook)
                                      (declare (ignore c hook))
                                      (throw 'debugger :debugger))))
               (handler-bind ((condition handler))
                 (signal (make-condition 'simple-condition :format-control "x")))))))
    (ok (null (outcome #'auto-create-file)))
    (ok (null (outcome #'auto-create-parents)))
    (ok (null (outcome #'auto-overwrite)))
    (ok (null (outcome #'auto-ignore-missing)))))

(deftest recovery-without-retry-is-a-control-error
  (with-memory-fs ()
    (let ((fs (path-filesystem (ensure-path "/"))))
      (ok (signals (handler-bind ((path-not-found #'invoke-create-file))
                     (fs-read-bytes fs (fs-parse fs "/missing.txt")))
                   'control-error)))))
