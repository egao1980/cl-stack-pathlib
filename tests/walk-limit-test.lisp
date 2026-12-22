(in-package #:cl-stack-pathlib/tests)

;;; #59: bounded walk. :LIMIT stops after at most that many listed files and
;;; directories, breadth-first; a directory cut by the budget is not descended.

(defun limit-tree (root)
  (make-tree root '(("top1.txt" "1") ("top2.txt" "2")
                    ("d1/x1.txt" "x1") ("d1/x2.txt" "x2")
                    ("d1/deep/z.txt" "z")
                    ("d2/y1.txt" "y1"))))

(defun walk-entry-count (triples)
  (loop for (nil files dirs) in triples
        sum (+ (length files) (length dirs))))

(deftest-parametrize walk-with-limit
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (root kind)
    (limit-tree root)
    (ok (null (walk root :limit 0)))
    (ok (signals (walk root :limit -1) 'type-error))
    (let ((triples (walk root :limit 4)))
      (ok (= 4 (walk-entry-count triples)))
      (ok (= 1 (length triples)) "root fills the budget; no child is visited")
      (ok (null (walked-dir-names root :limit 4)) "no child directory is visited")
      (ok (equal '("d1" "d2") (walk-dirs root :limit 4))
          "the level-1 directories are listed once"))
    (dolist (n '(5 7 8))
      (let ((triples (walk root :limit n)))
        (ok (= n (walk-entry-count triples)) (format nil "budget ~d" n))
        (ok (not (find "d1/deep/z.txt" (walk-files root :limit n) :test #'equal))
            (format nil "deep subtree is not reached at budget ~d" n))))
    (let ((triples (walk root :limit 9)))
      (ok (= 9 (walk-entry-count triples)))
      (ok (find "d1/deep/z.txt" (walk-files root :limit 9) :test #'equal)
          "the whole tree fits at budget 9"))
    (ok (equal (walk-files root :limit 100) (walk-files root)))
    (ok (equal (walk-dirs root :limit 100) (walk-dirs root)))
    (ok (= 4 (walk-entry-count (walk root :limit 4 :top-down nil))))
    (let ((triples (walk root :limit 100 :top-down nil)))
      (ok (path-equal root (first (car (last triples))))
          "bottom-up puts the root triple last"))
    (let ((triples (fs-walk (path-filesystem root) (path-pathname root) :limit 5)))
      (ok (= 5 (walk-entry-count triples)))
      (ok (not (find "d1/deep/z.txt"
                     (loop for (nil files nil) in triples
                           append (mapcar (lambda (f) (rel f root)) files))
                     :test #'equal))))))

(deftest walk-with-limit-and-ignore
  (with-backend (root :memory)
    (ignore-tree root)
    (let ((triples (walk root :ignore :auto :limit 2)))
      (ok (= 2 (walk-entry-count triples)))
      (let ((files (walk-files root :ignore :auto :limit 2)))
        (ok (not (find "a.log" files :test #'equal)))
        (ok (not (find "build/out.o" files :test #'equal)))))))

(deftest walk-with-limit-zip
  (let ((fs (make-zip-fs '(("a.txt" "x") ("b.txt" "y")
                           ("d/c.txt" "z") ("d/e.txt" "w")))))
    (with-filesystem (fs)
      (let ((root (ensure-path "/" :directory t)))
        (ok (null (walk root :limit 0)))
        (let ((triples (walk root :limit 3)))
          (ok (= 3 (walk-entry-count triples)))
          (ok (= 1 (length triples))))
        (let ((triples (walk root :limit 4)))
          (ok (= 4 (walk-entry-count triples)))
          (ok (= 2 (length triples))))
        (ok (equal '("a.txt" "b.txt" "d/c.txt" "d/e.txt")
                   (walk-files root :limit 100)))))))

(deftest-parametrize walk-with-limit-and-symlinks
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-link-tree (root outside kind)
    (create-symlink (join root "loop") root)
    (ok (equal '("out" "real")
               (walked-dir-names root :follow-symlinks t :limit 100)))
    (ok (<= (walk-entry-count (walk root :follow-symlinks t :limit 100)) 100))))
