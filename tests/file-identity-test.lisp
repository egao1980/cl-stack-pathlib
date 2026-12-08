(in-package #:cl-stack-pathlib/tests)

;;; FILE-IDENTITY / SAME-FILE-P: the file itself (device + inode, or volume
;;; serial + file index on Windows), whatever path names it.

(defun %append-text (p text)
  (with-open-file (s (path-pathname p) :direction :output :if-exists :append)
    (write-string text s)))

(deftest file-identity-follows-the-file
  (with-backend (root :local)
    (let ((a (join root "a.txt"))
          (b (join root "b.txt")))
      (write-text a "one")
      (write-text b "two")
      (mkdir (join root "sub"))
      (let ((id (file-identity a)))
        (ok (equal id (file-identity a)) "stable")
        (ok (equal id (file-identity (join root "./a.txt"))) "another spelling")
        (ng (equal id (file-identity b)) "another file")
        (ok (same-file-p a (join root "sub/../a.txt")))
        (ng (same-file-p a b))
        (%append-text a "more")
        (ok (equal id (file-identity a)) "an in-place write keeps it")
        (rename-path a (join root "moved.txt"))
        (ok (equal id (file-identity (join root "moved.txt"))) "a rename keeps it")
        (rename-path b (join root "moved.txt"))
        (ng (equal id (file-identity (join root "moved.txt"))) "a file renamed over it is another file"))
      (mkdir (join root "d"))
      (ok (equal (file-identity (join root "d")) (file-identity (join root "d/"))))
      (ng (equal (file-identity (join root "d")) (file-identity root))))))

(deftest file-identity-of-a-missing-file
  (with-backend (root :local)
    (ok (signals (file-identity (join root "missing")) 'path-not-found))
    (ok (signals (same-file-p (join root "missing") root) 'path-not-found))))

(deftest file-identity-of-a-symlink
  (if (uiop:os-windows-p)
      (skip "local symlinks need unix")
      (with-backend (root :local)
        (let ((real (join root "real.txt"))
              (link (join root "link")))
          (write-text real "data")
          (if (handler-case (progn (create-symlink link real) t)
                (unsupported-operation () nil))
              (progn
                (ok (equal (file-identity real) (file-identity link)) "followed by default")
                (ok (same-file-p real link))
                (ng (equal (file-identity real) (file-identity link :follow-symlinks nil))
                    "the link itself"))
              (skip "the local backend makes no symlinks on this Lisp"))))))

(deftest file-identity-unsupported-on-memory
  (with-backend (root :memory)
    (let ((p (join root "f.txt")))
      (write-text p "x")
      (ok (signals (file-identity p) 'unsupported-operation)))))
