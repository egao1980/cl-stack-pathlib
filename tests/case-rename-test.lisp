(in-package #:cl-stack-pathlib/tests)

;;; #48: a case-only rename (README.md -> readme.md, Docs -> docs). On a
;;; case-insensitive volume (macOS, Windows) the target "exists": it is the
;;; source. That is no replace: :REPLACE NIL renames too, and ECL (whose
;;; RENAME-FILE refuses an existing target) renames as SBCL does.

(deftest-parametrize case-only-rename
    ((kind from to replace)
     :ids ("local-file" "local-file-no-replace" "local-dir" "local-dir-no-replace"
           "memory-file" "memory-dir-no-replace")
     (:local "README.md" "readme.md" t)
     (:local "README.md" "readme.md" nil)
     (:local "Docs/" "docs/" t)
     (:local "Docs/" "docs/" nil)
     (:memory "README.md" "readme.md" t)
     (:memory "Docs/" "docs/" nil))
  (with-backend (work kind)
    (make-tree work (if (find #\/ from)
                        `((,(concatenate 'string from "inner.txt") "in"))
                        `((,from "hi"))))
    (rename-path (join work from) (join work to) :replace replace)
    (if (find #\/ from)
        (progn
          (ok (equal (list (concatenate 'string to "inner.txt")) (walk-files work)))
          (ok (equal (list (string-right-trim "/" to)) (walk-dirs work)) "listed under the new name")
          (ok (string= "in" (read-text (join work (concatenate 'string to "inner.txt"))))))
        (progn
          (ok (equal (list to) (walk-files work)) "listed under the new name")
          (ok (string= "hi" (read-text (join work to))))))))

(deftest case-only-rename-keeps-a-real-replace
  ;; Another file whose name differs only in case is still replaced (a
  ;; case-sensitive volume) or is the same file (case-insensitive).
  (with-backend (work :local)
    (write-text (join work "a.txt") "one")
    (rename-path (join work "a.txt") (join work "b.txt") :replace t)
    (ok (equal '("b.txt") (walk-files work)))
    (write-text (join work "c.txt") "two")
    (ok (signals (rename-path (join work "c.txt") (join work "b.txt") :replace nil)
                 'path-exists-error))))
