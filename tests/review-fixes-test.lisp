(in-package #:cl-stack-pathlib/tests)

;;; Findings of the 2026-12-17 review (egao1980/cl-stack#892): #85-#90, and
;;; the exports of #91.

(defun %local-links-p (kind)
  (or (eq kind :memory) (not (uiop:os-windows-p))))

(defun %raw-manifest (lines)
  "Manifest octets from LINES, each (mode-code content-hash path), no checks."
  (utf8-encode
   (format nil "cl-stack-pathlib tree v1~%~{~A~%~}"
           (loop for (code hash path) in lines
                 collect (format nil "~A ~A ~D ~A" code hash (length (utf8-encode path)) path)))))

;;; #85: a rename to a name with no extension keeps the name asked for.

(deftest-parametrize rename-to-name-without-extension
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (root kind)
    (make-tree root '(("a.txt" "a") ("c.tar.gz" "c") ("e.txt" "e") "d.x/"))
    (ok (string= "b" (name (rename-path (join root "a.txt") (join root "b")))))
    (ok (string= "Makefile" (name (move-path (join root "c.tar.gz") (join root "Makefile")))))
    (ok (string= ".hidden" (name (rename-path (join root "e.txt") (join root ".hidden")))))
    (rename-path (subdir root "d.x") (join root "dir"))
    (ok (equal '(".hidden" "Makefile" "b" "dir") (list-names root)))
    (ok (string= "a" (read-text (join root "b"))))))

;;; #86: a manifest cannot reach outside the restore root.

(deftest snapshot-manifest-rejects-escaping-paths
  (let ((h (octets-hash (utf8-encode "x"))))
    (dolist (bad (list "../x" "a/../b" "./a" "a/." "a/./b" "a//b" ".." "."
                       (format nil "a~Cb" (code-char 92)) (format nil "a~Cb" (code-char 0))))
      (ok (signals (parse-snapshot-manifest (%raw-manifest (list (list "100644" h bad))))
                   'snapshot-error)
          bad))
    (ok (signals (parse-snapshot-manifest
                  (%raw-manifest (list (list "120000" h "a") (list "100644" h "a/b"))))
                 'snapshot-error)
        "a path under a symlink entry")
    (ok (= 2 (length (parse-snapshot-manifest
                      (%raw-manifest (list (list "120000" h "a") (list "100644" h "a-b/c")))))))
    (ok (= 1 (length (parse-snapshot-manifest
                      (%raw-manifest (list (list "100644" h "..a/.b./c..")))))))))

(deftest-parametrize restore-snapshot-stays-under-root
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (not (%local-links-p kind))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (let* ((store (make-memory-snapshot-store))
               (outside (subdir work "outside"))
               (root (subdir work "root"))
               (h (snapshot-store-put store (utf8-encode "escaped")))
               (link (snapshot-store-put store (utf8-encode (as-posix outside))))
               (m1 (snapshot-store-put store (%raw-manifest (list (list "100644" h "../escaped.txt")))))
               (m2 (snapshot-store-put store (%raw-manifest (list (list "120000" link "a")
                                                                  (list "100644" h "a/b"))))))
          (mkdir outside :parents t)
          (mkdir root :parents t)
          (ok (signals (restore-snapshot root m1 :store store) 'snapshot-error))
          (ok (signals (restore-snapshot root m2 :store store) 'snapshot-error))
          (ng (exists-p (join work "escaped.txt")))
          (ok (null (iterdir outside)) "nothing written outside")))))

;;; #87: rmtree removes dangling links, link cycles and links to outside directories.

(deftest-parametrize rmtree-with-dangling-links
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (not (%local-links-p kind))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (let ((tree (subdir work "t1"))
              (outside (subdir work "outside")))
          (make-tree work '("t1/sub/" ("outside/keep.txt" "k")))
          (create-symlink (join tree "dangling") "no-such-target")
          (create-symlink (join tree "sub/c1") "c2")
          (create-symlink (join tree "sub/c2") "c1")
          (create-symlink (join tree "out") (as-posix outside))
          (rmtree tree)
          (ng (exists-p tree))
          (ng (symlink-p tree))
          (ok (string= "k" (read-text (join outside "keep.txt"))) "outside untouched")
          (create-symlink (join work "dl") "no-such-target")
          (rmtree (join work "dl") :missing-ok t)
          (ng (symlink-p (join work "dl")))
          (create-symlink (join work "dl2") "no-such-target")
          (rmtree (join work "dl2"))
          (ng (symlink-p (join work "dl2")))
          (ok (signals (rmtree (join work "none")) 'path-not-found))))))

(deftest-parametrize copytree-copies-links-as-links
    ((kind) :ids ("local" "memory") (:local) (:memory))
  ;; #122: a link to a directory is copied as a link and a link cycle ends.
  (if (not (%local-links-p kind))
      (skip "local symlinks need unix")
      (with-backend (work kind)
        (let ((src (subdir work "src"))
              (dst (join work "dst")))
          (make-tree work '(("src/d/f.txt" "f") ("outside/o.txt" "o")))
          (create-symlink (join src "to-d") "d")
          (create-symlink (join src "to-out") (as-posix (subdir work "outside")))
          (create-symlink (join src "d/c1") "c2")
          (create-symlink (join src "d/c2") "c1")
          (copytree src dst)
          (ok (string= "f" (read-text (join dst "d/f.txt"))))
          (ok (symlink-p (join dst "to-d")) "link to a directory stays a link")
          (ok (symlink-p (join dst "to-out")))
          (ok (equal "c2" (as-posix (read-symlink (join dst "d/c1")))))
          (ok (symlink-p (join dst "d/c2")))
          (ok (= 1 (length (iterdir (join work "outside")))) "nothing written through the link")
          ;; EXIST-OK with REPLACE NIL merges and refuses an existing file.
          (ok (signals (copytree src dst :exist-ok t :replace nil) 'path-exists-error))
          (rmtree dst)
          (ng (exists-p dst))
          (ok (string= "o" (read-text (join work "outside/o.txt"))) "outside untouched")))))

(deftest copytree-memory-to-local
  ;; #122: across filesystems the tree is copied through bytes.
  (with-backend (work :local)
    (let* ((mem (make-memory-filesystem))
           (src (ensure-path "/tree/" :filesystem mem))
           (dst (join work "copy")))
      (with-filesystem (mem)
        (make-tree src '(("a.txt" "a") ("sub/b.txt" "b") "empty/")))
      (copytree src dst)
      (ok (string= "a" (read-text (join dst "a.txt"))))
      (ok (string= "b" (read-text (join dst "sub/b.txt"))))
      (ok (directory-p (join dst "empty")))
      (ok (signals (copytree src dst) 'path-exists-error))
      (copytree src dst :exist-ok t)
      (ok (string= "b" (read-text (join dst "sub/b.txt")))))))

;;; #88: names and link targets with *, ? and [ reach the OS as written.

(deftest-parametrize wildcard-characters-in-names
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (if (not (%local-links-p kind))
      (skip "local symlinks need unix")
      (with-backend (root kind)
        (mkdir (join root "a[1]") :parents nil)
        (write-bytes (join root "x[1].sh") (utf8-encode "#!/bin/sh") :mode #o755)
        (create-symlink (join root "l[2]") "plain.sh")
        (create-symlink (join root "lnk1") "t*rget[1].txt")
        (ok (equal '("a[1]" "l[2]" "lnk1" "x[1].sh") (list-names root)))
        (ok (directory-p (join root "a[1]")))
        (ok (string= "t*rget[1].txt" (as-posix (read-symlink (join root "lnk1")))))
        (ok (string= "plain.sh" (as-posix (read-symlink (join root "l[2]")))))
        (when (eq kind :local)
          (ok (executable-p (join root "x[1].sh"))))
        (mkdir (join root "q?*") :parents nil)
        (ok (directory-p (join root "q?*")))
        (make-tree root '(("p[3]/s*b/f?.txt" "z")))
        (ok (equal '("s*b") (list-names (join root "p[3]"))))
        (ok (string= "z" (read-text (join root "p[3]/s*b/f?.txt"))))
        (ok (equal '("s*b/f?.txt") (walk-files (subdir root "p[3]"))))
        (let ((file (join root "p[3]/s*b/f?.txt")))
          (write-bytes file (utf8-encode "!") :append t)
          (ok (string= "z!" (read-text file))))
        (make-tree root '("tree/"))
        (create-symlink (join root "tree/lnk") "w*ld[ab]?.txt")
        (copy-path (subdir root "tree") (subdir root "tree-copy"))
        (ok (string= "w*ld[ab]?.txt" (as-posix (read-symlink (join root "tree-copy/lnk"))))))))

;;; #89: a file that is there but cannot be read, written or deleted is not "missing".

(defun %permissions-enforced-p (dir)
  "True when a file cannot be made in the 0555 directory DIR (not root, unix)."
  (handler-case (progn (with-open-file (s (path-pathname (join dir "probe"))
                                          :direction :output :if-does-not-exist :create))
                  (delete-file (path-pathname (join dir "probe")))
                  nil)
    (error () t)))

(defun %signals-cause (thunk)
  "True when THUNK signals a PATH-ERROR that is no PATH-NOT-FOUND and has a cause."
  (handler-case (progn (funcall thunk) nil)
    (path-not-found () nil)
    (path-error (e) (and (path-error-cause e) t))))

(deftest permission-errors-are-not-missing
  (if (not (unix-modes-p))
      (skip "needs unix permission bits")
      (with-backend (root :local)
        (let ((ro (subdir root "ro"))
              (noread (join root "noread.txt")))
          (make-tree root '(("ro/f.txt" "f") ("noread.txt" "n")))
          (chmod ro #o555)
          (chmod noread #o000)
          (unwind-protect
               (if (not (%permissions-enforced-p ro))
                   (skip "permissions are not enforced (root?)")
                   (progn
                     (ok (%signals-cause (lambda () (unlink (join ro "f.txt") :missing-ok t))))
                     (ok (exists-p (join ro "f.txt")))
                     (ok (%signals-cause (lambda () (unlink (join ro "f.txt")))))
                     (ok (%signals-cause (lambda () (read-bytes noread))))
                     (ok (%signals-cause (lambda () (write-bytes (join ro "new.txt") (utf8-encode "x")))))
                     ;; With auto-create-parents: one attempt, then the real error.
                     (let ((seen 0))
                       (ok (%signals-cause
                            (lambda ()
                              (with-auto-create-parents
                                (handler-bind ((missing-parent
                                                 (lambda (c)
                                                   (declare (ignore c))
                                                   (when (> (incf seen) 2)
                                                     (error "create-parents loop")))))
                                  (write-bytes (join ro "new.txt") (utf8-encode "x")))))))
                       (ok (<= seen 1)))))
            (chmod ro #o755)
            (chmod noread #o644))))))

;;; #90: temp files and directories are private and made by this call.

(defclass replaying-local-filesystem (local-filesystem)
  ((names :initarg :names :accessor replaying-names))
  (:documentation "FS-MAKE-TEMP answers NAMES first: paths that already exist."))

(defmethod fs-make-temp :around ((fs replaying-local-filesystem) &key &allow-other-keys)
  (if (replaying-names fs) (pop (replaying-names fs)) (call-next-method)))

(deftest temp-paths-are-private
  (with-backend (root :local)
    (let ((d (make-temp-directory :directory root))
          (f (make-temp-file :directory root)))
      (ok (directory-p d))
      (ok (file-p f))
      (when (unix-modes-p)
        (ok (= #o700 (logand #o777 (file-stat-mode (stat d)))))
        (ok (= #o600 (logand #o777 (file-stat-mode (stat f)))))))))

(deftest temp-paths-never-adopt-an-existing-path
  (with-backend (root :local)
    (make-tree root '(("taken.tmp" "theirs") "taken-dir/"))
    (unless (uiop:os-windows-p)
      (create-symlink (join root "taken-link.tmp") "elsewhere"))
    (let ((fs (make-instance 'replaying-local-filesystem
                             :names (append (list (path-pathname (join root "taken.tmp")))
                                            ;; No link on Windows: the name is free there.
                                            (unless (uiop:os-windows-p)
                                              (list (path-pathname (join root "taken-link.tmp"))))))))
      (let ((f (make-temp-file :directory root :filesystem fs)))
        (ng (member (name f) '("taken.tmp" "taken-link.tmp") :test #'string=))
        (ok (string= "" (read-text f))))
      (setf (replaying-names fs) (list (path-pathname (subdir root "taken-dir"))
                                       (path-pathname (join root "taken.tmp"))))
      (let ((d (make-temp-directory :directory root :filesystem fs)))
        (ng (member (name d) '("taken-dir" "taken.tmp") :test #'string=))
        (ok (null (iterdir d)))))
    (ok (string= "theirs" (read-text (join root "taken.tmp"))))))

(deftest memory-temp-paths-are-made
  (with-memory-fs ()
    (mkdir "/t" :parents t)
    (let ((a (make-temp-file :directory "/t"))
          (b (make-temp-directory :directory "/t")))
      (ok (file-p a))
      (ok (directory-p b)))))

;;; #91: the shared local filesystem, and memory-filesystem subclasses.

(defclass plain-memory-subclass (memory-filesystem) ())

(deftest shared-local-filesystem-is-exported
  (ok (typep (local-filesystem) 'local-filesystem))
  (ok (eq (local-filesystem) (local-filesystem)))
  (ok (eq (local-filesystem) (path-filesystem (ensure-path "file:///tmp/x"))))
  (ok (path-equal (make-path "/tmp/x" :filesystem (local-filesystem))
                  (ensure-path "file:///tmp/x"))))

(deftest memory-filesystem-subclass-has-a-root
  (let ((fs (make-instance 'plain-memory-subclass)))
    (with-filesystem (fs)
      (ok (directory-p "/"))
      (write-text "/a.txt" "x")
      (ok (string= "x" (read-text "/a.txt")))
      (ok (equal '("a.txt") (mapcar #'name (iterdir "/")))))))
