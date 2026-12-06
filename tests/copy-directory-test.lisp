(in-package #:cl-stack-pathlib/tests)

;;; #54: COPY-PATH (FS-COPY) of a directory copies the tree on every backend.
;;; The target becomes a directory; entries already there and not in the
;;; source stay; files are overwritten; symlinks are copied as links. A file
;;; that would land on an existing directory is refused before any change.
;;; Uses TREE-STATE from copy-rename-guard-test.

(defparameter *copy-tree*
  '(("src/a.txt" "alpha") ("src/sub/deep.txt" "deep") "src/empty/"))

(defun %symlinks-p (kind)
  (not (and (eq kind :local) (uiop:os-windows-p))))

(deftest-parametrize copy-directory-copies-the-tree
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (make-tree work *copy-tree*)
    (let ((before (tree-state (subdir work "src"))))
      (copy-path (subdir work "src") (join work "dst"))
      (ok (directory-p (join work "dst")))
      (ok (equal (tree-state (subdir work "dst")) (tree-state (subdir work "src")))
          "same files, bytes and directories")
      (ok (directory-p (join work "dst/empty")) "empty directory copied")
      (write-text (join work "dst/a.txt") "changed")
      (ok (string= "alpha" (read-text (join work "src/a.txt"))) "an independent copy")
      (ok (equal before (tree-state (subdir work "src"))) "source unchanged"))))

(deftest-parametrize copy-directory-merges-into-an-existing-directory
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (make-tree work (append *copy-tree*
                            '(("dst/a.txt" "old") ("dst/keep.txt" "keep") ("dst/sub/x" "x"))))
    (copy-path (subdir work "src") (join work "dst"))
    (ok (equal '("a.txt" "keep.txt" "sub/deep.txt" "sub/x") (walk-files (subdir work "dst"))))
    (ok (string= "alpha" (read-text (join work "dst/a.txt"))) "file overwritten")
    (ok (string= "keep" (read-text (join work "dst/keep.txt"))) "extra entry kept")))

(deftest-parametrize copy-directory-without-replace
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (make-tree work (append *copy-tree* '(("dst/a.txt" "old"))))
    (let ((before (tree-state work)))
      (ok (signals (copy-path (subdir work "src") (join work "dst") :replace nil)
                   'path-exists-error))
      (ok (equal before (tree-state work)) "nothing changed"))))

(deftest-parametrize copy-directory-over-a-file
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (make-tree work (append *copy-tree* '(("dst" "a file"))))
    (copy-path (subdir work "src") (join work "dst"))
    (ok (directory-p (join work "dst")) "the file is replaced by the directory")
    (ok (equal (tree-state (subdir work "dst")) (tree-state (subdir work "src"))))))

(deftest-parametrize copy-directory-keeps-symlinks
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (not (%symlinks-p kind))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (make-tree work *copy-tree*)
        (create-symlink (join work "src/link") "a.txt")
        (copy-path (subdir work "src") (join work "dst"))
        (ok (symlink-p (join work "dst/link")) "copied as a link")
        (ok (path-equal (read-symlink (join work "src/link"))
                        (read-symlink (join work "dst/link")))
            "same target")
        (ok (string= "alpha" (read-text (join work "dst/link"))))
        (write-text (join work "dst/a.txt") "dst copy")
        (ok (string= "dst copy" (read-text (join work "dst/link")))
            "the relative link names the copy beside it"))))

(deftest-parametrize copy-file-onto-a-directory-changes-nothing
    ((kind nested) :ids ("local" "local-nested" "memory" "memory-nested")
     (:local nil) (:local t) (:memory nil) (:memory t))
  (with-backend (work kind)
    (make-tree work (append *copy-tree*
                            (if nested
                                '(("dst/keep.txt" "keep") ("dst/a.txt/inner" "inner"))
                                '(("dst/inner" "inner")))))
    (let ((before (tree-state work)))
      (ok (signals (if nested
                       (copy-path (subdir work "src") (join work "dst"))
                       (copy-path (join work "src/a.txt") (join work "dst")))
                   'path-error))
      (ok (equal before (tree-state work)) "tree and file contents unchanged"))))
