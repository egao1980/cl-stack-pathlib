(in-package #:cl-stack-pathlib/tests)

;;; #157: what a path beneath a root may be called. The rule is in the README
;;; ("Beneath a root"). Every operation goes through the same tables: a refused
;;; name is PATH-ESCAPE with PATH-ESCAPE-REASON, and nothing on disk changes.
;;;
;;; Trees: WORK/root is the root; WORK/outside, WORK/root-evil and
;;; WORK/secret.txt are not under it, and every file there holds "outside".
;;; The Windows tests skip elsewhere; the POSIX ones have not run on Windows.

;;; --- helpers -------------------------------------------------------------

(defun read-ops ()
  "(name . function of ROOT and a relative path) for every reading operation."
  (list (cons "open" (lambda (root rel) (close (open-beneath root rel)) :opened))
        (cons "read-bytes" (lambda (root rel) (utf8-decode (read-bytes-beneath root rel))))
        (cons "stat" (lambda (root rel) (file-stat-kind (stat-beneath root rel))))
        (cons "iterdir" (lambda (root rel) (iterdir-beneath root rel)))))

(defun write-ops ()
  "(name . function) for every writing operation."
  (list (cons "write-text" (lambda (root rel) (write-text-beneath root rel "pwned") :written))
        (cons "write-bytes" (lambda (root rel) (write-bytes-beneath root rel (octets "pwned")) :written))
        (cons "write :check" (lambda (root rel)
                               (write-text-beneath root rel "pwned"
                                                   :check (lambda (resolved)
                                                            (error "CHECK saw ~S" resolved)))
                               :written))
        (cons "write :expected-hash" (lambda (root rel)
                                       (handler-bind ((content-hash-mismatch #'invoke-overwrite))
                                         (write-text-beneath root rel "pwned" :expected-hash :absent))
                                       :written))))

(defun refusal (thunk)
  "PATH-ESCAPE-REASON of the PATH-ESCAPE that THUNK signals; else (:returned value)
or (:signalled type)."
  (handler-case (list :returned (funcall thunk))
    (path-escape (c) (path-escape-reason c))
    (error (c) (list :signalled (type-of c)))))

(defun tree-state (work)
  "Every file under WORK with its content, to see that nothing changed."
  (mapcar (lambda (name)
            (cons name (handler-case (read-text (join work name))
                         (path-error () :unreadable)))) ; a dangling link
          (walk-files work)))

;;; The guard. Code that fails these tests reads and writes where it should
;;; not, so every local path they use is worked out first, as widely as an OS
;;; might read it, and must lie in the test's own temporary folder.

(defvar *confinement-base* (truename (uiop:temporary-directory))
  "The folder that holds every test folder, worked out once.")

(defun native-segments (native)
  "Segments of the full path NATIVE (either slash), `..` applied. A segment of dots
and spaces counts as `..`, a drive starts again, a leading slash is refused."
  (when (find (char native 0) "\\/")
    (error "confinement guard: ~S starts at a drive root or a server" native))
  (let ((result '()))
    (dolist (seg (uiop:split-string (substitute #\/ #\\ native) :separator "/") (reverse result))
      (cond ((member seg '("" ".") :test #'string=))
            ((and (= 2 (length seg)) (char= #\: (char seg 1))) (setf result (list seg)))
            ((and (> (length seg) 1) (string= "" (string-trim ". " seg))) (pop result))
            (t (push seg result))))))

(defun guard-under (native folder)
  "NATIVE, or an error unless it is FOLDER or inside it."
  (let ((base (native-segments folder))
        (segs (native-segments native)))
    (unless (and (>= (length segs) (length base))
                 (every #'string-equal base segs))
      (error "confinement guard: ~S is not under ~S" native folder))
    native))

(defun guard-test-folder (native)
  "NATIVE, or an error unless it lies in a test folder of *CONFINEMENT-BASE*."
  (let* ((base (uiop:native-namestring *confinement-base*))
         (folder (nth (length (native-segments base)) (native-segments (guard-under native base)))))
    (unless (and folder (uiop:string-prefix-p "cl-stack-pathlib-h2a-" folder))
      (error "confinement guard: ~S is not in a test folder" native))
    native))

(defun guard-relative (work root rel)
  "An error unless REL beneath ROOT, read as widely as possible, stays in WORK."
  (let ((rel (if (stringp rel) rel (native rel))))
    (guard-under (cond ((and (> (length rel) 1) (char= #\: (char rel 1))) rel)
                       ((and (plusp (length rel)) (find (char rel 0) "\\/"))
                        (error "confinement guard: ~S starts at a drive root" rel))
                       (t (concatenate 'string (native root) "\\" rel)))
                 (native work))))

(defun check-refused (work root rel reason ops)
  "Each of OPS on REL beneath ROOT is refused for REASON and WORK stays as it was."
  (when (typep (path-filesystem root) 'local-filesystem)
    (guard-relative work root rel))
  (let ((before (tree-state work)))
    (loop for (name . op) in ops
          do (let ((got (refusal (lambda () (funcall op root rel)))))
               (ok (eql reason got) (format nil "~A ~S: ~S" name rel got))))
    (ok (equal before (tree-state work)) (format nil "~S: the tree is unchanged" rel))))

(defun make-confinement-tree (work)
  (make-tree work '(("root/index.html" "index") ("root/longfilename.html" "long")
                    ("root/.secretenv" "env") ("root/assets/app.js" "app")
                    ("root/.git/config" "config") ("root/empty/")
                    ("outside/app.js" "outside") ("outside/secret.txt" "outside")
                    ("root-evil/secret.txt" "outside") ("secret.txt" "outside")))
  (ensure-directory (join work "root")))

(defun remove-links-under (dir)
  "Remove every junction in the tree DIR as a link; none is entered."
  (dolist (sub (uiop:subdirectories dir))
    (let ((native (string-right-trim "\\/" (guard-test-folder (uiop:native-namestring sub)))))
      (if (symlink-p sub)
          (uiop:run-program (list "cmd" "/c" "rmdir" native))
          (remove-links-under sub)))))

(defun call-with-windows-tree (fn)
  "FN of WORK, a fresh folder in *CONFINEMENT-BASE*, and its root. Clean-up removes
the junctions first, then deletes that folder only."
  (let* ((*filesystem* (local-filesystem))
         (dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "cl-stack-pathlib-h2a-~36R"
                                        (random (expt 36 8) (make-random-state t)))
                                *confinement-base*)))
         (native-dir (guard-test-folder (uiop:native-namestring dir))))
    (when (uiop:directory-exists-p dir)
      (error "confinement guard: ~S is already there" native-dir))
    (ensure-directories-exist dir)
    (unwind-protect
         (let ((real (truename dir)))
           (guard-under (uiop:native-namestring real) native-dir)
           (let* ((work (ensure-path real :directory t))
                  (root (make-confinement-tree work)))
             (guard-under (native root) native-dir)
             (funcall fn work root)))
      (remove-links-under dir)
      (uiop:delete-directory-tree
       dir :validate (lambda (d) (guard-under (uiop:native-namestring d) native-dir))))))

(defmacro with-windows-tree ((work root) &body body)
  "BODY on the confinement tree of the local filesystem, on Windows only."
  `(if (not (uiop:os-windows-p))
       (skip "Windows names")
       (call-with-windows-tree (lambda (,work ,root)
                                 (declare (ignorable ,work))
                                 ,@body))))

(defun mklink (kind link target)
  "cmd's mklink: KIND is /J (a junction) or /H (a hard link); neither needs a
privilege."
  (uiop:run-program (list "cmd" "/c" "mklink" kind
                          (guard-test-folder (native link)) (guard-test-folder (native target)))
                    :output :string :error-output :string))

(defun call-with-junctions (specs fn)
  "Make the junctions SPECS ((link target) ...), call FN, remove them."
  (unwind-protect
       (progn (loop for (link target) in specs do (mklink "/J" link target))
         (funcall fn))
    (loop for (link) in specs
          do (uiop:run-program (list "cmd" "/c" "rmdir" (guard-test-folder (native link)))
                               :ignore-error-status t))))

(defmacro with-junctions (specs &body body)
  `(call-with-junctions (list ,@(loop for (link target) in specs collect `(list ,link ,target)))
                        (lambda () ,@body)))

;;; --- every backend, every OS ---------------------------------------------

(deftest-parametrize beneath-separator-and-drive-names
    ((rel reason)
     ("..\\secret.txt" :separator)
     ("assets\\..\\..\\secret.txt" :separator)
     ("assets/..\\..\\secret.txt" :separator)
     ("assets\\app.js" :separator)
     ("\\secret.txt" :separator)
     ("C:/secret.txt" :colon)
     ("c:/secret.txt" :colon)
     ("C:" :colon)
     ("assets/../C:/secret.txt" :colon)
     ("/secret.txt" :absolute)
     ("//server.invalid/share/x" :absolute)
     ("../secret.txt" :parent)
     ("assets/../../secret.txt" :parent))
  (testing "memory"
    (with-backend (work :memory)
      (check-refused work (make-confinement-tree work) rel reason
                     (append (read-ops) (write-ops)))))
  (testing "zip"
    (let* ((fs (make-zip-fs '(("secret.txt" "outside") ("root/index.html" "index")
                              ("root/assets/app.js" "app"))))
           (root (ensure-path "/root/" :filesystem fs :directory t)))
      (loop for (name . op) in (read-ops)
            do (let ((got (refusal (lambda () (funcall op root rel)))))
                 (ok (eql reason got) (format nil "~A ~S: ~S" name rel got)))))))

(deftest-parametrize beneath-generics-refuse-a-separator
    ((kind) :ids ("local" "memory") (:local) (:memory))
  ;; A backend method takes a list of segments: one that holds a separator is
  ;; several names, checked as one.
  (with-backend (work kind)
    (let* ((root (make-confinement-tree work))
           (fs (path-filesystem root))
           (pn (fs-absolute fs (path-pathname root)))
           (segments '("../secret.txt")))
      (ok (eql :separator (refusal (lambda () (fs-stat-beneath fs pn segments)))))
      (ok (eql :separator (refusal (lambda () (close (fs-open-beneath fs pn segments))))))
      (ok (eql :separator (refusal (lambda () (fs-iterdir-beneath fs pn '("assets/../.."))))))
      (ok (eql :separator (refusal (lambda ()
                                     (fs-write-atomic-beneath fs pn segments (octets "pwned"))))))
      (ok (equal "outside" (read-text (join work "secret.txt")))))))

(deftest beneath-zip-lists-only-entry-names
  (let* ((fs (make-zip-fs '(("root/a.txt" "a") ("root/../evil.txt" "e")
                            ("root/sub/b.txt" "b") ("root/sub/c.txt" "c"))))
         (entries (iterdir-beneath (ensure-path "/root/" :filesystem fs :directory t) ".")))
    (ok (equal '(("a.txt" . :file) ("sub" . :directory))
               (sort (copy-list entries) #'string< :key #'car))
        "no `..`, and each name once")))

(deftest-parametrize beneath-ordinary-names
    ((name)
     ("read me.txt") ("a..b") ("..a") (".hidden") ("~x") ("foo~1.txt") ("con1")
     ("console.log") ("auxiliary.txt") ("nul-x") ("com10") ("x;y=1") ("100%.txt")
     ("[a].txt") ("archive.tar.gz") (" leading") ("#1 'q' & (b).txt")
     ("é.txt") ("文件.txt"))
  ;; The refusals are not so wide that plain names fall into them.
  (dolist (kind '(:local :memory))
    (with-backend (work kind)
      (let ((root (make-confinement-tree work)))
        (dolist (rel (list name (concatenate 'string "new dir/" name)))
          (ok (equal rel (nth-value 2 (write-text-beneath root rel "v1"))))
          (ok (equal rel (nth-value 2 (write-text-beneath root rel "v2"))) "and again over it")
          (ok (equal (list "v2" rel) (multiple-value-list (read-beneath-string root rel))))
          (multiple-value-bind (st resolved) (stat-beneath root rel)
            (ok (eq :file (file-stat-kind st)))
            (ok (= 2 (file-stat-size st)))
            (ok (equal rel resolved))
            (ok (equal (h "v2") (file-stat-hash st)))))
        (ok (equal (list (cons name :file)) (iterdir-beneath root "new dir")))))))

;;; --- the hash of a stat stays beneath the root ----------------------------

(deftest beneath-stat-hash-does-not-leave-the-root
  (testing "memory: the file becomes a link out of the root"
    (with-backend (work :memory)
      (let* ((root (make-confinement-tree work))
             (st (stat-beneath root "assets/app.js")))
        (unlink (join root "assets" "app.js"))
        (create-symlink (join root "assets" "app.js") (join work "secret.txt"))
        (ok (eql :link (refusal (lambda () (file-stat-hash st))))))))
  (testing "Windows: the directory becomes a junction out of the root"
    (with-windows-tree (work root)
      (let ((st (stat-beneath root "assets/app.js")))
        (rename-path (join root "assets") (join root "assets-old"))
        (with-junctions (((join root "assets") (join work "outside")))
          (ok (eql :link (refusal (lambda () (file-stat-hash st)))))))))
  (testing "POSIX: the file becomes a link out of the root"
    (if (uiop:os-windows-p)
        (skip "local symlinks need unix")
        (with-backend (work :local)
          (let* ((root (make-confinement-tree work))
                 (st (stat-beneath root "assets/app.js")))
            (unlink (join root "assets" "app.js"))
            (create-symlink (join root "assets" "app.js") (join work "secret.txt"))
            (ok (eql :link (refusal (lambda () (file-stat-hash st))))))))))

;;; --- Windows: names -------------------------------------------------------

(deftest-parametrize beneath-windows-refused-names
    ((rel reason)
     ;; Every row stays in the test folder even for code that fails it: no drive,
     ;; server or leading slash here (the memory table has those), and the devices
     ;; have a test of their own.
     ;; `\` is a separator to the OS, never part of a name
     ("..\\secret.txt" :separator)
     ("assets\\..\\..\\secret.txt" :separator)
     ("assets/..\\..\\secret.txt" :separator)
     ("assets\\app.js" :separator)
     ("new\\file.txt" :separator)
     ;; `:` starts a drive, a stream or a device
     ("index.html:stream" :colon)
     ("index.html::$DATA" :colon)
     ("assets::$INDEX_ALLOCATION/app.js" :colon)
     ("new.txt:ads" :colon)
     ;; the OS drops a trailing dot or space
     ("index.html." :trailing)
     ("index.html " :trailing)
     ("index.html. ." :trailing)
     ("assets./app.js" :trailing)
     (".. /secret.txt" :trailing)
     (".../secret.txt" :trailing)
     (".. ./secret.txt" :trailing)
     ("new " :trailing)
     ;; no Windows name holds these
     ("index.htm?" :character) ("*" :character) ("index.html<" :character)
     (">x" :character) ("a|b" :character) ("a\"b" :character)
     ;; above the root
     ("../secret.txt" :parent) ("../root-evil/secret.txt" :parent) ("assets/../../secret.txt" :parent) (".." :parent))
  (with-windows-tree (work root)
    (check-refused work root rel reason (append (read-ops) (write-ops)))))

(deftest beneath-windows-control-characters
  (with-windows-tree (work root)
    (dolist (code '(1 9 10 31))
      (check-refused work root (format nil "a~Cb" (code-char code)) :character
                     (append (read-ops) (write-ops))))))

(deftest-parametrize beneath-windows-device-names
    ;; In any directory, with any extension. Code without the refusal opens and
    ;; writes the device: do not run this test on such code.
    ((rel)
     ("CON") ("con") ("PRN") ("AUX") ("NUL") ("nul.txt") ("NUL .txt") ("nul.tar.gz")
     ("assets/NUL") ("COM1") ("com9.log") ("LPT1") ("COM¹") ("CONIN$") ("conout$"))
  (with-windows-tree (work root)
    (check-refused work root rel :device (append (read-ops) (write-ops)))))

(deftest beneath-windows-absolute-path-to-a-file
  (with-windows-tree (work root)
    (let* ((secret (join work "secret.txt"))
           (inside (join root "index.html"))
           (ops (append (read-ops) (write-ops))))
      ;; the native spelling with either slash, of a file outside and of one inside
      (dolist (p (list secret inside (join work "new.txt")))
        (check-refused work root (native p) :separator ops)
        (check-refused work root (substitute #\/ #\\ (native p)) :colon ops)
        (check-refused work root p :absolute ops)
        ;; `/C:/...` starts with a slash, which the guard does not take
        (guard-test-folder (native p))
        (loop for (name . op) in ops
              do (ok (eql :absolute (refusal (lambda () (funcall op root (as-posix p)))))
                     (format nil "~A ~A" name (as-posix p)))))
      (testing "a pathname relative to a drive"
        (loop for (name . op) in ops
              do (ok (eql :colon (refusal (lambda () (funcall op root (pathname "C:index.html"))))) name))))))

(deftest beneath-windows-short-names
  ;; NTFS gives longfilename.html the second name LONGFI~1.HTM: no entry of the
  ;; directory is called that, and a write would replace the long name.
  (with-windows-tree (work root)
    (if (not (exists-p (join root "LONGFI~1.HTM")))
        (skip "8.3 names are off on this volume")
        (let ((ops (append (read-ops) (write-ops))))
          (check-refused work root "LONGFI~1.HTM" :alias ops)
          (check-refused work root "longfi~1.htm" :alias ops)
          (check-refused work root "SECRET~1" :alias ops)
          (check-refused work root "GIT~1/config" :alias ops)
          (check-refused work root "GIT~1/new.txt" :alias (write-ops))
          (check-refused work root "GIT~1/new/new.txt" :alias (write-ops))
          (ok (equal '((".git" . :directory) (".secretenv" . :file) ("assets" . :directory)
                       ("empty" . :directory) ("index.html" . :file) ("longfilename.html" . :file))
                     (sort (copy-list (iterdir-beneath root ".")) #'string< :key #'car))
              "the names on disk are the long ones")))))

(deftest beneath-windows-case
  ;; Another case is the same name. RESOLVED is the entry's own spelling, so a
  ;; rule on names is applied to it.
  (with-windows-tree (work root)
    (ok (equal '("index" "index.html") (multiple-value-list (read-beneath-string root "INDEX.HTML"))))
    (ok (equal '("config" ".git/config") (multiple-value-list (read-beneath-string root ".GIT/Config"))))
    (multiple-value-bind (st resolved) (stat-beneath root "ASSETS/App.js")
      (ok (equal "assets/app.js" resolved))
      (ok (equal "assets/app.js" (rel (file-stat-path st) root))))
    (ok (equal '((("app.js" . :file)) "assets") (multiple-value-list (iterdir-beneath root "Assets"))))
    (multiple-value-bind (stream resolved) (open-beneath root "Index.html")
      (close stream)
      (ok (equal "index.html" resolved)))
    (let ((seen nil))
      (ok (equal "assets/app.js"
                 (nth-value 2 (write-text-beneath root "ASSETS/APP.JS" "v2"
                                                  :check (lambda (r) (push r seen))))))
      (ok (equal "assets/New.js"
                 (nth-value 2 (write-text-beneath root "ASSETS/New.js" "new"
                                                  :check (lambda (r) (push r seen))))))
      (ok (equal '("assets/New.js" "assets/app.js") seen) "the check sees the names on disk"))
    (ok (equal '(("New.js" . :file) ("app.js" . :file))
               (sort (copy-list (iterdir-beneath root "assets")) #'string< :key #'car))
        "a write keeps the entry's name")
    (testing "the root in another case"
      (let ((upper (ensure-directory (join work "ROOT"))))
        (ok (equal '("index" "index.html")
                   (multiple-value-list (read-beneath-string upper "index.html"))))
        (ok (eql :parent (refusal (lambda () (stat-beneath upper "../secret.txt")))))))))

;;; --- Windows: links -------------------------------------------------------

(deftest beneath-windows-junctions
  (with-windows-tree (work root)
    (make-tree work '("gone/"))
    (with-junctions (((join root "out") (join work "outside"))
                     ((join root "sibling") (join work "root-evil")) ; its path starts with the root's
                     ((join root "in") (join root "assets"))
                     ((join root "dangling") (join work "gone")))
      (rmdir (join work "gone"))
      (let ((ops (append (read-ops) (write-ops))))
        (check-refused work root "out/secret.txt" :link ops)
        (check-refused work root "out/new.txt" :link ops)
        (check-refused work root "out" :link ops)
        (check-refused work root "OUT/secret.txt" :link ops)
        (check-refused work root "sibling/secret.txt" :link ops)
        (check-refused work root "in/app.js" :link ops)
        (check-refused work root "in" :link ops)
        (check-refused work root "out/../secret.txt" :link ops)
        (check-refused work root "dangling" :link ops)
        (check-refused work root "dangling/x" :link ops))
      (ok (equal :symlink (cdr (assoc "out" (iterdir-beneath root ".") :test #'string=)))
          "listed as a link, not followed"))
    (testing "a root that is itself a junction is followed once"
      (with-junctions (((join work "alias") root))
        (let ((alias (ensure-directory (join work "alias"))))
          (ok (equal '("app" "assets/app.js")
                     (multiple-value-list (read-beneath-string alias "assets/app.js"))))
          (ok (equal "new.txt" (nth-value 2 (write-text-beneath alias "new.txt" "n"))))
          (ok (equal "n" (read-text (join root "new.txt"))))
          (ok (eql :parent (refusal (lambda () (stat-beneath alias "../secret.txt"))))))))))

(deftest beneath-windows-hard-links
  ;; Two names of one file: each is an entry of its own, not an alias.
  (with-windows-tree (work root)
    (mklink "/H" (join root "second-name.html") (join root "index.html"))
    (ok (equal '("index" "second-name.html")
               (multiple-value-list (read-beneath-string root "second-name.html"))))
    (ok (equal '("index" "index.html")
               (multiple-value-list (read-beneath-string root "index.html"))))
    (write-text-beneath root "second-name.html" "changed")
    (ok (equal "index" (read-text (join root "index.html"))) "a write leaves the other name alone")))

;;; --- Windows: plain use ---------------------------------------------------

(deftest beneath-windows-read-and-write
  (with-windows-tree (work root)
    (testing "reading"
      (let ((big (make-array 200000 :element-type '(unsigned-byte 8))))
        (dotimes (i (length big)) (setf (aref big i) (mod (* i 7) 251)))
        (write-bytes (join root "big.bin") big)
        (ok (equalp big (read-bytes-beneath root "big.bin")))
        (with-open-stream (s (open-beneath root "big.bin"))
          (ok (= (aref big 0) (read-byte s)))
          (ok (= (aref big 1) (read-byte s))))
        (let ((st (stat-beneath root "big.bin")))
          (ok (= 200000 (file-stat-size st)))
          (ok (< (abs (- (get-universal-time) (file-stat-mtime st))) 60))
          (ok (equal (octets-hash big) (file-stat-hash st)))))
      (ok (equal "" (progn (write-text-beneath root "empty.txt" "")
                           (read-beneath-string root "empty.txt"))))
      (ok (eq :directory (file-stat-kind (stat-beneath root "assets"))))
      (ok (= 0 (file-stat-size (stat-beneath root "assets"))))
      (ok (equal "." (nth-value 1 (stat-beneath root "."))))
      (ok (equal "index.html" (nth-value 1 (stat-beneath root "assets/.././index.html"))))
      (ok (null (iterdir-beneath root "empty")))
      (ok (equal "assets/app.js" (as-posix (ensure-path "assets\\app.js")))
          "a PATH made from a backslash string has / segments")
      (ok (equal "assets/app.js"
                 (nth-value 1 (stat-beneath root (ensure-path "assets\\app.js"))))))
    (testing "what is missing or of the wrong kind"
      (ok (signals (stat-beneath root "nope") 'path-not-found))
      (ok (signals (stat-beneath root "nope/x") 'path-not-found))
      (let ((long (make-string 256 :initial-element #\x))) ; one more than a name may have
        (ok (signals (stat-beneath root long) 'path-not-found))
        (ok (signals (write-text-beneath root long "x") 'path-error))
        (ok (signals (write-text-beneath root (format nil "new-~A/~A/x" "dir" long) "x") 'path-error))
        (ok (not (exists-p (join root "new-dir"))) "no directory is made for it"))
      (ok (signals (read-bytes-beneath root "nope") 'path-not-found))
      (ok (signals (iterdir-beneath root "nope") 'path-not-found))
      (ok (signals (stat-beneath root "index.html/x") 'path-error))
      (ok (signals (read-bytes-beneath root "assets") 'path-error))
      (ok (signals (iterdir-beneath root "index.html") 'path-error))
      (ok (signals (write-text-beneath root "assets" "x") 'path-error))
      (ok (signals (write-text-beneath root "." "x") 'path-error))
      (ok (signals (write-text-beneath root "index.html/x" "x") 'path-error))
      (ok (signals (stat-beneath (join work "no-root") "x") 'path-not-found)))
    (testing "writing"
      (ok (equal (list (h "new") t "a/b/c.txt")
                 (multiple-value-list (write-text-beneath root "a/b/c.txt" "new"))))
      (ok (equal "new" (read-text (join root "a/b/c.txt"))))
      (ok (equal '(("c.txt" . :file)) (iterdir-beneath root "a/b")) "no temp file is left")
      (ok (signals (write-text-beneath root "a/b/c.txt" "x" :expected-hash :absent)
              'content-hash-mismatch))
      (ok (signals (write-text-beneath root "a/b/c.txt" "x" :expected-hash (h "old"))
              'content-hash-mismatch))
      (ok (equal "new" (read-text (join root "a/b/c.txt"))))
      (ok (equal (list (h "new") nil "a/b/c.txt")
                 (multiple-value-list
                  (handler-bind ((content-hash-mismatch #'invoke-use-current))
                    (write-text-beneath root "a/b/c.txt" "x" :expected-hash :absent)))))
      (write-text-beneath root "a/b/c.txt" "newer" :expected-hash (h "new"))
      (ok (equal "newer" (read-text (join root "a/b/c.txt"))))
      (ok (equal '(("c.txt" . :file)) (iterdir-beneath root "a/b"))))))

;;; --- Windows: a directory swapped for a junction while in use --------------

(defun call-while (background fn)
  "Call FN while the function BACKGROUND runs again and again in a thread. BACKGROUND
takes no argument and handles its own errors."
  (let* ((stop (stack-atomic:make-atomic-integer))
         (thread (stack-concurrency:make-thread
                  (lambda ()
                    (loop while (zerop (stack-atomic:atomic-integer-value stop))
                          do (funcall background)))
                  :name "beneath-swap")))
    (unwind-protect (funcall fn)
      (stack-atomic:atomic-integer-incf stop)
      (stack-concurrency:join-thread thread))))

(defun native-rename (from to)
  "Rename the native path FROM to TO as it is, a junction too. True when it worked."
  (guard-test-folder from)
  (guard-test-folder to)
  #+sbcl (values (sb-unix:unix-rename from to))
  #-sbcl nil)

(deftest beneath-windows-swapped-directory
  ;; root/assets is a directory, then a junction to WORK/outside, and back, as
  ;; fast as renames go. A read answers the inside file or signals; a write
  ;; never lands outside.
  (with-windows-tree (work root)
    (with-junctions (((join work "junction") (join work "outside")))
      (flet ((name-of (path) (string-right-trim "\\/" (native path))))
        (let ((assets (name-of (join root "assets")))
              (parked (name-of (join work "parked")))
              (junction (name-of (join work "junction")))
              (extra 0)
              (outcomes '())
              (swaps 0))
          (flet ((move-away (to)
                   ;; refused while the other thread has the directory open
                   (loop repeat 100000 until (native-rename assets to)))
                 (move-in (from)
                   ;; a write may have made a new assets: put that aside
                   (loop repeat 100000
                         until (native-rename from assets)
                         do (native-rename assets (format nil "~A~D" parked (incf extra))))))
            (call-while
             (lambda ()
               (move-away parked)
               (move-in junction)
               (move-away junction)
               (move-in parked)
               (incf swaps))
             (lambda ()
               (let ((end (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
                 (loop while (< (get-internal-real-time) end)
                       do (pushnew (handler-case (read-beneath-string root "assets/app.js")
                                     (error () :signalled))
                                   outcomes :test #'equal)
                          (handler-case (write-text-beneath root "assets/written.txt" "w")
                            (error () nil)))))))
          (ok (plusp swaps) (format nil "~D swaps" swaps))
          (ok (member "app" outcomes :test #'equal))
          (ok (not (member "outside" outcomes :test #'equal)) (format nil "read: ~S" outcomes))
          (ok (equal '("app.js" "secret.txt") (walk-files (join work "outside")))
              "nothing was written outside"))))))

(deftest beneath-windows-read-while-replaced
  ;; A file replaced by atomic writes is never reported as an escape.
  (with-windows-tree (work root)
    (let ((outcomes '()))
      (call-while
       (lambda ()
         (handler-case (write-text-beneath root "index.html" "index")
           (path-error () nil)))
       (lambda ()
         (dotimes (i 2000)
           (pushnew (handler-case (read-beneath-string root "index.html")
                      (path-error (c) (type-of c)))
                    outcomes :test #'equal))))
      (ok (member "index" outcomes :test #'equal))
      (ok (not (member 'path-escape outcomes)) (format nil "~S" outcomes)))))

(deftest beneath-windows-changes-during-the-check
  ;; What the check allowed is what the write reaches, though the tree changes
  ;; while it runs.
  (testing "the missing name becomes the short name of a new file"
    (dolist (args '(() (:expected-hash :absent)))
      (with-windows-tree (work root)
        (let ((outcome (apply #'checked-write root "HIDDEN~1.TXT"
                              (lambda () (write-text (join root "hiddenlongname.txt") "long"))
                              args)))
          (if (not (exists-p (join root "HIDDEN~1.TXT")))
              (skip "8.3 names are off on this volume")
              (progn
                (ok (equal '(:alias "HIDDEN~1.TXT") outcome) (format nil "~S" outcome))
                (ok (equal "long" (read-text (join root "hiddenlongname.txt"))))
                (ok (member "hiddenlongname.txt" (iterdir-beneath root ".")
                            :key #'car :test #'string=))))))))
  (testing "the missing directory becomes the short name of a new one"
    (with-windows-tree (work root)
      (let ((outcome (checked-write root "LONGNE~1/x.txt"
                                    (lambda () (mkdir (join root "LongNewDirectory"))))))
        (if (not (exists-p (join root "LONGNE~1")))
            (skip "8.3 names are off on this volume")
            (progn
              (ok (equal '(:alias "LONGNE~1/x.txt") outcome) (format nil "~S" outcome))
              (ok (null (iterdir-beneath root "LongNewDirectory"))))))))
  (testing "the names appear in another case"
    (with-windows-tree (work root)
      (ok (equal '("NewCase/x.txt" "newcase/x.txt" "NewCase/x.txt")
                 (checked-write root "newcase/x.txt" (lambda () (mkdir (join root "NewCase")))))))
    (with-windows-tree (work root)
      (ok (equal '("NewFile" "newfile" "NewFile")
                 (checked-write root "newfile"
                                (lambda () (write-text (join root "NewFile") "x")))))))
  (testing "the directory is renamed"
    (dolist (to '("root/.git/moved" "outside/moved"))
      (with-windows-tree (work root)
        (let ((to (join work to)))
          (ok (equal '("empty/x.txt" "empty/x.txt")
                     (checked-write root "empty/x.txt"
                                    (lambda () (rename-path (join root "empty") to)))))
          (ok (equal "new" (read-text (join root "empty/x.txt"))))
          (ok (null (walk-files to)) "nothing is written where it went")))))
  (testing "the directory is replaced by a junction"
    (with-windows-tree (work root)
      (ok (equal '(:link "empty/x.txt")
                 (checked-write root "empty/x.txt"
                                (lambda ()
                                  (rename-path (join root "empty") (join root "old"))
                                  (mklink "/J" (join root "empty") (join work "outside"))))))
      (ok (null (walk-files (join root "old"))))
      (ok (equal '("app.js" "secret.txt") (walk-files (join work "outside"))))))
  (testing "a junction appears at the target"
    (with-windows-tree (work root)
      (ok (equal '(:link "x")
                 (checked-write root "x"
                                (lambda () (mklink "/J" (join root "x") (join work "outside"))))))
      (ok (equal '("app.js" "secret.txt") (walk-files (join work "outside")))))))

(deftest beneath-memory-changes-during-the-check
  (with-backend (work :memory)
    (let ((root (make-confinement-tree work)))
      (ok (equal '(:link "x")
                 (checked-write root "x"
                                (lambda ()
                                  (create-symlink (join root "x") (join work "secret.txt"))))))
      (ok (equal "outside" (read-text (join work "secret.txt"))))
      (ok (equal '(:link "dir/x")
                 (checked-write root "dir/x"
                                (lambda ()
                                  (create-symlink (join root "dir") (join work "outside"))))))
      (ok (not (exists-p (join work "outside/x"))))
      (testing "a link inside the root: the check sees where it leads"
        (ok (equal '("assets/new.js" "in/new.js" "assets/new.js")
                   (checked-write root "in/new.js"
                                  (lambda ()
                                    (create-symlink (join root "in") (join root "assets"))))))))))

(deftest beneath-windows-surrogate-pairs
  ;; Two surrogates are one character to the OS, so also in what comes back.
  (with-windows-tree (work root)
    (let ((pair (coerce (list (code-char #xD83D) (code-char #xDE00)) 'string))
          (one (string (code-char #x1F600))))
      (ok (equal (list one one) (checked-write root pair (lambda ()))) "a new file")
      (ok (equal one (nth-value 1 (stat-beneath root pair)))))))

(defun checked-write (root rel change &rest args)
  "WRITE-TEXT-BENEATH of `new` to REL with a :CHECK that calls CHANGE the first time:
(outcome . paths the check saw), OUTCOME the resolved path or the REFUSAL."
  (let* ((seen '())
         (check (lambda (r)
                  (push r seen)
                  (unless (rest seen) (funcall change))))
         (resolved nil)
         (refusal (refusal (lambda ()
                             (setf resolved
                                   (nth-value 2 (apply #'write-text-beneath root rel "new"
                                                       :check check args)))))))
    (cons (or resolved refusal) (reverse seen))))

;;; --- POSIX: the same names are ordinary ----------------------------------

(deftest-parametrize beneath-posix-names
    ((name)
     ("back\\slash.txt") ("..\\secret.txt") ("C:") ("a:b") ("trail.") ("space ") ("NUL") ("a*b?"))
  ;; Written on Windows and not run there. Race-free walk only: elsewhere the
  ;; path parser would read `\` as a separator, so the walk refuses it.
  (if (not (links-followed-p :local))
      (skip "needs the local beneath walk (SBCL on macOS/Linux)")
      (with-backend (work :local)
        (let ((root (make-confinement-tree work)))
          (ok (equal name (nth-value 2 (write-text-beneath root name "v"))))
          (ok (equal (list "v" name) (multiple-value-list (read-beneath-string root name))))
          (ok (equal (h "v") (file-stat-hash (stat-beneath root name))))
          (ok (equal "outside" (read-text (join work "secret.txt"))))))))

;;; --- the openat walk (SBCL on macOS and Linux, #161) ------------------------

(defun openat-walk-p ()
  #+(and sbcl unix) t
  #-(and sbcl unix) nil)

(deftest beneath-posix-names-on-disk
  (with-backend (work :local)
    (let* ((root (join work "root"))
           (cafe (format nil "caf~C.txt" (code-char #xE9)))
           (seen '()))
      (make-tree root (list '("Dir/File.txt" "one") (list (format nil "Dir/~A" cafe) "two")))
      (flet ((write-checked (relative)
               (nth-value 2 (write-text-beneath root relative "new"
                                                :check (lambda (r) (push r seen))))))
        (if (not (and (openat-walk-p) (file-p (join root "DIR" "FILE.TXT"))))
            (skip "needs the openat walk and a volume that folds case")
            (progn
              (multiple-value-bind (stat resolved) (stat-beneath root "dIR/fILE.TXT")
                (ok (equal "Dir/File.txt" resolved))
                (ok (equal "Dir/File.txt" (rel (file-stat-path stat) root))))
              (ok (equal "Dir" (nth-value 1 (iterdir-beneath root "DIR"))))
              (ok (equal (format nil "Dir/~A" cafe)
                         (nth-value 1 (read-bytes-beneath
                                       root (format nil "DIR/cafe~C.txt" (code-char #x301)))))
                  "another normalisation")
              (ok (equal "Dir/File.txt" (write-checked "DIR/FILE.txt")))
              (ok (equal "Dir/New.txt" (write-checked "DIR/New.txt")))
              (ok (equal "Dir/Sub/x" (write-checked "DIR/Sub/x")))
              (ok (equal '("Dir/Sub/x" "Dir/New.txt" "Dir/File.txt") seen)
                  "the check sees the names on disk")
              (ok (equal "new" (read-text (join root "Dir" "File.txt"))))
              (ok (equal '(("NC/x" "nc/x" "NC/x") ("NF" "nf" "NF"))
                         (list (checked-write root "nc/x" (lambda () (mkdir (join root "NC"))))
                               (checked-write root "nf" (lambda ()
                                                          (write-text (join root "NF") "x")))))
                  "a name that appears in another case is checked again")))))))

(deftest beneath-posix-directory-renamed-during-the-check
  (with-backend (work :local)
    (let ((root (join work "root")))
      (make-tree root '(("dir/a.txt" "a")))
      (if (not (openat-walk-p))
          (skip "needs the openat walk")
          (progn
            (ok (equal '("dir/x.txt" "dir/x.txt")
                       (checked-write root "dir/x.txt"
                                      (lambda () (rename-path (join root "dir")
                                                              (join root "moved"))))))
            (ok (equal '("dir/x.txt" "moved/a.txt") (walk-files root))
                "nothing is written where the directory went")
            (testing "and replaced by a link to where it went: the check sees that"
              (ok (equal '("moved/y.txt" "dir/y.txt" "moved/y.txt")
                         (checked-write root "dir/y.txt"
                                        (lambda ()
                                          (rmtree (join root "dir"))
                                          (create-symlink (join root "dir") "moved")))))))))))
