(in-package #:cl-stack-pathlib/tests)

;;; #41: a dangling symlink (relative or absolute target) is a directory
;;; entry like any other: listed, walked, snapshot, rescanned and deleted.
;;; #47: a ".." link inside a renamed directory does not stop an area
;;; discard.

(defmacro with-dangling-tree ((root kind) &body body)
  `(if (and (eq ,kind :local) (uiop:os-windows-p))
       (skip "local symlinks need unix")
       (with-backend (,root ,kind)
         (make-tree ,root '(("a.txt" "aaa") "d/"))
         (create-symlink (join ,root "rel") "missing.txt")
         (create-symlink (join ,root "abs") "/nonexistent-cl-stack-pathlib/zz")
         (create-symlink (join ,root "d/deep") "../gone/x")
         ,@body)))

(defun %entry-names (dir)
  (sort (mapcar #'name (iterdir dir)) #'string<))

(deftest-parametrize dangling-symlinks-are-listed
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-dangling-tree (root kind)
    (ok (equal '("a.txt" "abs" "d" "rel") (%entry-names root)))
    (ok (equal '("deep") (%entry-names (subdir root "d"))))
    (ok (symlink-p (join root "rel")))
    (ok (not (exists-p (join root "rel"))) "still dangling")
    (ok (equal '("a.txt" "abs" "d/deep" "rel") (walk-files root))
        "WALK lists them as files")))

(deftest-parametrize dangling-symlinks-in-snapshots
    ((kind store-kind) :ids ("local/memory" "memory/memory")
     (:local :memory) (:memory :memory))
  (if (and (eq kind :local) (uiop:os-windows-p))
      (skip "local symlinks need unix")
      (with-r4a (work store kind store-kind)
        (let ((root (subdir work "tree")))
          (make-tree root '(("a.txt" "aaa")))
          (create-symlink (join root "rel") "missing.txt")
          (create-symlink (join root "abs") "/nonexistent-cl-stack-pathlib/zz")
          (let ((entries (snapshot-entries (snapshot root :store store) :store store)))
            (ok (equal '("a.txt" "abs" "rel") (mapcar #'snapshot-entry-path entries)))
            (ok (equal '(:file :symlink :symlink) (mapcar #'snapshot-entry-mode entries))))))))

(deftest-parametrize dangling-symlink-area-rescan-and-discard
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (and (eq kind :local) (uiop:os-windows-p))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (multiple-value-bind (a base) (fresh-area work 1)
          (declare (ignore base))
          (let ((r (area-root a)))
            (create-symlink (join r "link") "missing.txt")
            (create-symlink (join r "src/abs") "/nonexistent-cl-stack-pathlib/zz")
            (ok (equal '((:added "link") (:added "src/abs"))
                       (change-summary (area-changes a))))
            (ok (equal '(nil :discarded) (multiple-value-list (close-area a))))
            (ok (not (exists-p r)) "the copy is gone, links and all"))))))

(deftest-parametrize dot-dot-link-in-renamed-directory-discards
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (and (eq kind :local) (uiop:os-windows-p))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (let ((base (subdir work "base")))
          (make-tree base '(("a/f.txt" "f") ("top.txt" "t")))
          (create-symlink (join base "a/up") "..")
          (let* ((a (open-area base :directory (subdir work "area")))
                 (r (area-root a)))
            (rename-path (subdir r "a") (join r "b"))
            (ok (symlink-p (join r "b/up")))
            (ok (equal '(nil :discarded) (multiple-value-list (close-area a))))
            (ok (not (exists-p r)) "the area directory is fully removed")
            (ok (string= "t" (text-at base "top.txt")) "the base is untouched")
            (ok (symlink-p (join base "a/up"))))))))
