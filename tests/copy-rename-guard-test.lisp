(in-package #:cl-stack-pathlib/tests)

;;; #53: copy / rename of a directory onto itself or a descendant is rejected
;;; before anything changes: no entry replaced, no missing parent created
;;; (also when a handler answers MISSING-PARENT with CREATE-PARENTS).

(defun tree-state (root)
  "Sorted files with their bytes, then sorted directories, under ROOT."
  (list (mapcar (lambda (f) (list f (coerce (read-bytes (join root f)) 'list)))
                (walk-files root))
        (walk-dirs root)))

(defparameter *guard-tree*
  '(("src/notes" "hi") ("src/sub/deep.txt" "deep") "src/empty/"))

(defun guard-op (op source target)
  (ecase op
    (:copy (copy-path source target))
    (:rename (rename-path source target))))

(deftest-parametrize copy-rename-into-descendant-changes-nothing
    ((kind op target)
     :ids ("local-copy-onto-file" "local-copy-missing-parents"
           "local-rename-onto-file" "local-rename-missing-parents"
           "local-copy-onto-self"
           "memory-copy-onto-file" "memory-copy-missing-parents"
           "memory-rename-onto-file" "memory-rename-missing-parents"
           "memory-copy-onto-self")
     (:local :copy "src/notes")
     (:local :copy "src/missing/deeper/dst")
     (:local :rename "src/notes")
     (:local :rename "src/missing/deeper/dst")
     (:local :copy "src")
     (:memory :copy "src/notes")
     (:memory :copy "src/missing/deeper/dst")
     (:memory :rename "src/notes")
     (:memory :rename "src/missing/deeper/dst")
     (:memory :copy "src"))
  (dolist (auto-parents '(nil t))
    (with-backend (work kind)
      (make-tree work *guard-tree*)
      (let ((before (tree-state work))
            (src (subdir work "src"))
            (dst (join work target)))
        (ok (signals (if auto-parents
                         (with-auto-create-parents (guard-op op src dst))
                         (guard-op op src dst))
                     'path-error))
        (ok (equal before (tree-state work)) "tree and file contents unchanged")
        (ok (string= "hi" (read-text (join work "src/notes"))))
        (ng (exists-p (join work "src/missing")) "no parent created")))))

(deftest-parametrize rename-directory-onto-itself-is-a-no-op
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (make-tree work *guard-tree*)
    (let ((before (tree-state work)))
      (rename-path (subdir work "src") (subdir work "src"))
      (ok (equal before (tree-state work))))))

;;; The same check sees through a link: WORK/link -> WORK/src, so
;;; WORK/link/x is inside the source. FS-CLONE-TREE had only a lexical check.

(defun guard-op* (op source target)
  (if (eq op :clone)
      (clone-tree source (ensure-directory target))
      (guard-op op source target)))

(deftest-parametrize into-descendant-through-a-link-changes-nothing
    ((kind op)
     :ids ("local-copy" "local-rename" "local-clone"
           "memory-copy" "memory-rename" "memory-clone")
     (:local :copy) (:local :rename) (:local :clone)
     (:memory :copy) (:memory :rename) (:memory :clone))
  (if (and (eq kind :local) (uiop:os-windows-p))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (make-tree work *guard-tree*)
        (create-symlink (join work "link") (subdir work "src"))
        (let ((before (tree-state work)))
          (ok (signals (guard-op* op (subdir work "src") (join work "link/x")) 'path-error))
          (ok (equal before (tree-state work)) "tree and file contents unchanged")
          (ng (exists-p (join work "src/x")))))))
