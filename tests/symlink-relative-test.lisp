(in-package #:cl-stack-pathlib/tests)

;;; #56: a relative symlink target is kept as given and read from the link's
;;; directory, as symlink(2) does; `..` goes up from the real directory
;;; reached so far. Same tree, same answers on memory and local.

(defmacro with-relative-link-tree ((root kind) &body body)
  `(if (and (eq ,kind :local) (uiop:os-windows-p))
       (skip "local symlinks need unix")
       (with-backend (,root ,kind)
         (make-tree ,root '(("src/a.txt" "alpha") ("top.txt" "top")
                            ("other/x.txt" "other x") "other/deep/"))
         (create-symlink (join ,root "src/link") "a.txt")
         (create-symlink (join ,root "src/up") "../top.txt")
         (create-symlink (join ,root "src/deep") "../other/deep")
         (create-symlink (join ,root "src/via") "deep/../x.txt")
         ,@body)))

(deftest-parametrize relative-symlink-target-kept-as-given
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-relative-link-tree (root kind)
    (ok (string= "a.txt" (as-posix (read-symlink (join root "src/link")))))
    (ok (string= "../top.txt" (as-posix (read-symlink (join root "src/up")))))))

(deftest-parametrize relative-symlink-resolves-from-the-link
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-relative-link-tree (root kind)
    (ok (string= "alpha" (read-text (join root "src/link"))) "same directory")
    (ok (string= "top" (read-text (join root "src/up"))) "parent directory")
    (ok (directory-p (join root "src/deep")) "relative link to a directory")
    (ok (string= "other x" (read-text (join root "src/via")))
        "`..` after a linked directory leaves its real parent")
    (ok (path-equal (resolve (join root "src/link")) (join root "src/a.txt")))))

(deftest-parametrize relative-symlink-moves-with-its-directory
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-relative-link-tree (root kind)
    (rename-path (subdir root "src") (join root "moved"))
    (ok (string= "a.txt" (as-posix (read-symlink (join root "moved/link")))))
    (ok (string= "alpha" (read-text (join root "moved/link"))))))

(deftest-parametrize dot-dot-in-a-path-goes-up-from-the-real-directory
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-relative-link-tree (root kind)
    (ok (string= "top" (read-text (join root "src/../top.txt"))) "plain directory")
    (ok (exists-p (join root "src/../top.txt")))
    (ok (string= "other x" (read-text (join root "src/deep/../x.txt")))
        "after a linked directory")))
