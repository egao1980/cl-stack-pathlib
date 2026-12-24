(in-package #:cl-stack-pathlib/tests)

;;; #116: a backend implements primitives; the protocol owns the rest.

(defclass primitive-only-filesystem (memory-filesystem) ()
  (:documentation "Defines no pure-path method, no FS-WALK and no FS-LIST-DIRECTORY:
they all come from the protocol's defaults on FILESYSTEM and the memory backend."))

(deftest-parametrize mkdir-where-a-file-exists
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (root kind)
    (make-tree root '(("f.txt" "f")))
    (ok (signals (mkdir (join root "f.txt")) 'path-exists-error))
    (ok (signals (mkdir (join root "f.txt") :exist-ok t) 'path-exists-error))
    (ok (file-p (join root "f.txt")))
    (progn
      (ok (handler-bind ((path-exists-error #'continue))
            (mkdir (join root "f.txt"))))
      (ok (file-p (join root "f.txt"))))))

(deftest pure-path-defaults-on-filesystem
  (let ((fs (make-instance 'primitive-only-filesystem)))
    (ok (equal (fs-parse fs "/a/b.txt") (fs-parse (make-memory-filesystem) "/a/b.txt")))
    (ok (string= "b.txt" (fs-name fs "/a/b.txt")))
    (ok (equal (fs-parse fs "/a/") (fs-parent fs "/a/b.txt")))
    (ok (equal (fs-parse fs "/a/c") (fs-join fs "/a/" "c")))
    (ok (equal (fs-parse fs "/a/c") (fs-normpath fs "/a/b/../c")))
    (with-filesystem (fs)
      (make-tree (ensure-path "/t/") '(("x.txt" "x") ("d/y.txt" "y")))
      (multiple-value-bind (files dirs) (fs-list-directory fs (fs-parse fs "/t/" :directory t))
        (ok (equal '("x.txt") (mapcar (lambda (p) (fs-name fs p)) files)))
        (ok (equal '("d") (mapcar (lambda (p) (fs-name fs (string-right-trim "/" (namestring p))))
                                  dirs))))
      (ok (= 2 (length (walk "/t")))))))

(deftest read-only-filesystem-mixin
  (clear-zip-filesystem-cache)
  (let ((fs (make-zip-filesystem "<mem>" :bytes (write-zip-bytes '(("a.txt" "a"))) :cache nil)))
    (ok (typep fs 'read-only-filesystem))
    (dolist (op (list (lambda () (fs-mkdir fs "/d"))
                      (lambda () (fs-unlink fs "/a.txt"))
                      (lambda () (fs-write-bytes fs "/b" (utf8-encode "b")))
                      (lambda () (fs-make-temp fs))))
      (ok (signals (funcall op) 'unsupported-operation)))
    (ok (eq 'fs-rename
            (handler-case (progn (fs-rename fs "/a.txt" "/b.txt") nil)
              (unsupported-operation (c) (unsupported-operation-operation c)))))))

(deftest extension-points-are-exported
  (dolist (name '("FS-LIST-DIRECTORY" "FS-CREATE-EXCLUSIVE" "FS-SET-EXECUTABLE"
                  "FS-COPY-FILE-CONTENT" "FS-BENEATH-REFUSES-LINKS-P"))
    (ok (eq :external (nth-value 1 (find-symbol name :cl-stack-pathlib))) name))
  (ng (fs-beneath-refuses-links-p (make-memory-filesystem))))
