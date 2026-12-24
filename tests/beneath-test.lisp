(in-package #:cl-stack-pathlib/tests)

;;; #92: operations beneath a root. RELATIVE is resolved under ROOT one
;;; segment at a time; `..` may not climb above ROOT; a symlink is followed
;;; only while its target stays under ROOT, else PATH-ESCAPE. Same rule on the
;;; memory and the local backend. Where the local backend has no race-free
;;; walk (Lisps other than SBCL, Windows) it refuses every symlink instead.

(defun links-followed-p (kind)
  "The backend follows in-root links (else it refuses every link)."
  (or (eq kind :memory)
      (and (member :sbcl *features*) (member :unix *features*) t)))

(defmacro with-beneath-tree ((root outside kind) &body body)
  "ROOT: a.txt, sub/b.txt, sub/deep/c.txt, links in-file -> a.txt, in-dir ->
sub, out-file -> OUTSIDE/secret.txt, out-dir -> OUTSIDE, out-rel ->
../outside (relative), loop-a <-> loop-b. OUTSIDE: secret.txt."
  (let ((w (gensym "W")))
    `(if (and (eq ,kind :local) (uiop:os-windows-p))
         (skip "local symlinks need unix")
         (with-backend (,w ,kind)
           (make-tree ,w '(("root/a.txt" "alpha") ("root/sub/b.txt" "beta")
                           ("root/sub/deep/c.txt" "gamma")
                           ("outside/secret.txt" "outside-secret")))
           (let ((,root (ensure-directory (join ,w "root")))
                 (,outside (ensure-directory (join ,w "outside"))))
             (create-symlink (join ,root "in-file") (join ,root "a.txt"))
             (create-symlink (join ,root "in-dir") (join ,root "sub"))
             (create-symlink (join ,root "out-file") (join ,outside "secret.txt"))
             (create-symlink (join ,root "out-dir") ,outside)
             (create-symlink (join ,root "out-rel") "../outside")
             (create-symlink (join ,root "loop-a") (join ,root "loop-b"))
             (create-symlink (join ,root "loop-b") (join ,root "loop-a"))
             ,@body)))))

(defun read-beneath-string (root rel)
  (multiple-value-bind (octets resolved) (read-bytes-beneath root rel)
    (values (utf8-decode octets) resolved)))

(defun escape-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (path-escape () t)))

(deftest-parametrize beneath-plain-paths
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (ok (equal '("alpha" "a.txt") (multiple-value-list (read-beneath-string root "a.txt"))))
    (ok (equal '("gamma" "sub/deep/c.txt")
               (multiple-value-list (read-beneath-string root "sub/deep/c.txt"))))
    (ok (equal "beta" (read-beneath-string root "sub/deep/../b.txt")) "`..` inside the root")
    (ok (equal "beta" (read-beneath-string root (path "sub/b.txt"))) "a relative PATH")
    (ok (escape-p (lambda () (read-bytes-beneath root "../outside/secret.txt"))) "`..` above the root")
    (ok (escape-p (lambda () (read-bytes-beneath root "sub/../../outside/secret.txt"))))
    (ok (signals (read-bytes-beneath root "nope.txt") 'path-not-found))
    (ok (signals (read-bytes-beneath root "sub") 'path-error) "a directory is not read")
    (ok (signals (read-bytes-beneath root "a.txt/x") 'path-error) "a file is not a directory")
    (let ((s (open-beneath root "a.txt")))
      (unwind-protect
           (let ((buf (make-array 5 :element-type '(unsigned-byte 8))))
             (read-sequence buf s)
             (ok (equal "alpha" (utf8-decode buf)) "OPEN-BENEATH: an octet stream"))
        (close s)))))

;;; #102: a C string ends at a NUL, so "..<NUL>" checked in Lisp reached the
;;; OS as ".." and stat-beneath returned the parent of ROOT. A NUL anywhere
;;; signals PATH-ESCAPE before any syscall, on every backend.
(deftest-parametrize beneath-nul-escapes
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (w kind)
    (make-tree w '(("root/a.txt" "alpha") ("root/sub/b.txt" "beta")))
    (let ((root (ensure-directory (join w "root")))
          (nul (string (code-char 0))))
      (flet ((rel (&rest parts) (apply #'concatenate 'string parts)))
        (ok (escape-p (lambda () (stat-beneath root (rel ".." nul))))
            "stat-beneath ..<NUL> does not reach the parent")
        (ok (escape-p (lambda () (stat-beneath root (rel "sub/.." nul "/..")))))
        (ok (escape-p (lambda () (read-bytes-beneath root (rel "a.txt" nul "junk")))))
        (ok (escape-p (lambda () (open-beneath root (rel ".." nul)))))
        (ok (escape-p (lambda () (iterdir-beneath root (rel ".." nul)))))
        (ok (escape-p (lambda () (write-text-beneath root (rel ".." nul) "x"))))
        (ok (escape-p (lambda () (write-text-beneath root (rel "new" nul ".txt") "x"))))
        (ok (escape-p (lambda () (let ((fs (path-filesystem root)))
                                   (fs-stat-beneath fs (fs-absolute fs (path-pathname root)) (list (rel ".." nul))))))
            "the backend generic refuses a NUL segment too")
        (ok (not (exists-p (join w "root" "new"))) "nothing was written")
        (ok (equal "alpha" (utf8-decode (read-bytes-beneath root "a.txt"))))))))

(deftest-parametrize beneath-links
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (testing "links that leave the root"
      (ok (escape-p (lambda () (read-bytes-beneath root "out-file"))) "absolute file link")
      (ok (escape-p (lambda () (read-bytes-beneath root "out-dir/secret.txt"))) "directory link")
      (ok (escape-p (lambda () (read-bytes-beneath root "out-rel/secret.txt"))) "relative link")
      (ok (escape-p (lambda () (open-beneath root "out-file"))))
      (ok (escape-p (lambda () (stat-beneath root "out-dir"))))
      (ok (escape-p (lambda () (iterdir-beneath root "out-dir"))))
      (ok (escape-p (lambda () (write-text-beneath root "out-file" "pwned"))))
      (ok (escape-p (lambda () (write-text-beneath root "out-dir/new.txt" "pwned"))))
      (ok (equal "outside-secret" (read-text (join outside "secret.txt"))) "the outside file is unchanged")
      (ok (not (exists-p (join outside "new.txt"))) "nothing created outside"))
    (if (links-followed-p kind)
        (testing "links that stay inside are followed"
          (ok (equal '("alpha" "a.txt") (multiple-value-list (read-beneath-string root "in-file"))))
          (ok (equal '("beta" "sub/b.txt") (multiple-value-list (read-beneath-string root "in-dir/b.txt"))))
          (ok (equal "gamma" (read-beneath-string root "in-dir/deep/../deep/c.txt")))
          (ok (eq :directory (file-stat-kind (stat-beneath root "in-dir"))))
          (ok (signals (read-bytes-beneath root "loop-a") 'symlink-loop)))
        (testing "this Lisp refuses every link"
          (ok (escape-p (lambda () (read-bytes-beneath root "in-file"))))
          (ok (escape-p (lambda () (read-bytes-beneath root "in-dir/b.txt"))))))))

(deftest-parametrize beneath-root-is-a-link
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (when (links-followed-p kind)
      (let ((alias (join (parent root) "alias")))
        (create-symlink alias root)
        (ok (equal "alpha" (read-beneath-string (ensure-directory alias) "a.txt"))
            "ROOT itself may be a link: it is trusted")
        (ok (escape-p (lambda () (read-bytes-beneath (ensure-directory alias) "out-file"))))))))

(deftest-parametrize beneath-stat-and-iterdir
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (let ((st (stat-beneath root "sub/b.txt")))
      (ok (eq :file (file-stat-kind st)))
      (ok (= 4 (file-stat-size st))))
    (ok (equal "sub" (nth-value 1 (stat-beneath root "sub"))))
    (ok (equal "." (nth-value 1 (stat-beneath root "."))) "the root itself")
    (ok (signals (stat-beneath root "nope") 'path-not-found))
    (multiple-value-bind (entries resolved) (iterdir-beneath root ".")
      (ok (equal "." resolved))
      (ok (equal '(("a.txt" . :file) ("in-dir" . :symlink) ("in-file" . :symlink)
                   ("loop-a" . :symlink) ("loop-b" . :symlink) ("out-dir" . :symlink)
                   ("out-file" . :symlink) ("out-rel" . :symlink) ("sub" . :directory))
                 (sort (copy-list entries) #'string< :key #'car))
          "entries with their own kind, links not followed"))
    (ok (equal '(("b.txt" . :file) ("deep" . :directory))
               (sort (copy-list (iterdir-beneath root "sub")) #'string< :key #'car)))
    (ok (signals (iterdir-beneath root "a.txt") 'path-error) "a file is not listed")))

(deftest-parametrize beneath-write
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (multiple-value-bind (hash written resolved) (write-text-beneath root "new/dir/n.txt" "fresh")
      (ok (equal (octets-hash (utf8-encode "fresh")) hash))
      (ok written)
      (ok (equal "new/dir/n.txt" resolved))
      (ok (equal "fresh" (read-text (join root "new/dir/n.txt"))) "missing parents are made"))
    (let ((h (octets-hash (utf8-encode "alpha"))))
      (ok (nth-value 1 (write-text-beneath root "a.txt" "ALPHA" :expected-hash h)))
      (ok (equal "ALPHA" (read-text (join root "a.txt"))))
      (ok (signals (write-text-beneath root "a.txt" "x" :expected-hash h) 'content-hash-mismatch)
          "CAS against the content now there")
      (ok (signals (write-bytes-beneath root "a.txt" (utf8-encode "x") :expected-hash :absent)
                   'content-hash-mismatch))
      (ok (equal "ALPHA" (read-text (join root "a.txt")))))
    (ok (signals (write-text-beneath root "sub" "x") 'path-error) "a directory is not replaced")
    (ok (escape-p (lambda () (write-text-beneath root "../outside/x.txt" "x"))))
    (when (links-followed-p kind)
      (multiple-value-bind (hash written resolved) (write-text-beneath root "in-file" "via link")
        (declare (ignore hash written))
        (ok (equal "a.txt" resolved))
        (ok (equal "via link" (read-text (join root "a.txt"))) "writes the link's target")
        (ok (symlink-p (join root "in-file")) "the link stays")))
    (ok (equal '("a.txt" "in-dir" "in-file" "loop-a" "loop-b" "new" "out-dir" "out-file"
                 "out-rel" "sub")
               (sort (mapcar #'car (iterdir-beneath root ".")) #'string<))
        "no temp file is left behind")))

(deftest beneath-write-hashes-target-once-for-cas
  (if (not (links-followed-p :local))
      (skip "needs the local beneath walk (SBCL on macOS/Linux)")
      (with-backend (root :local)
        (let ((p (join root "f.txt"))
              (hashed '()))
          (flet ((record-hash (thunk)
                   (let ((cl-stack-pathlib::*beneath-hash-hook*
                           (lambda () (push t hashed))))
                     (funcall thunk)))
                 (hash-count () (length hashed)))
            (write-text p "old")
            (when (unix-modes-p)
              (fs-chmod (path-filesystem p) (path-pathname p) #o640))
            (testing "a mode-only write reads no target content and keeps the mode"
              (record-hash (lambda () (write-text-beneath root "f.txt" "new")))
              (ok (zerop (hash-count)))
              (ok (string= "new" (read-text p)))
              (when (unix-modes-p)
                (ok (= #o640 (file-stat-mode (stat p))))))
            (testing "an explicit mode needs no hash either"
              (setf hashed '())
              (record-hash (lambda () (write-text-beneath root "f.txt" "moded" :mode #o600)))
              (ok (zerop (hash-count)))
              (ok (string= "moded" (read-text p)))
              (when (unix-modes-p)
                (ok (= #o600 (file-stat-mode (stat p))))))
            (when (unix-modes-p)
              (fs-chmod (path-filesystem p) (path-pathname p) #o640))
            (let ((moded-hash (octets-hash (utf8-encode "moded")))
                  (cas-hash (octets-hash (utf8-encode "cas"))))
              (testing "a matching CAS hashes once and keeps the mode"
                (setf hashed '())
                (record-hash (lambda ()
                               (write-text-beneath root "f.txt" "cas"
                                                   :expected-hash moded-hash)))
                (ok (= 1 (hash-count)) "one read for the check, none again for the mode")
                (ok (string= "cas" (read-text p)))
                (when (unix-modes-p)
                  (ok (= #o640 (file-stat-mode (stat p))))))
              (testing "a mismatch hashes once per check, writes nothing, restarts stay"
                (setf hashed '())
                (let ((c (record-hash
                          (lambda ()
                            (handler-case
                                (progn (write-text-beneath root "f.txt" "mine"
                                                           :expected-hash moded-hash)
                                  nil)
                              (content-hash-mismatch (c) c))))))
                  (ok (typep c 'content-hash-mismatch))
                  (when c
                    (ok (string= moded-hash (content-hash-mismatch-expected c)))
                    (ok (string= cas-hash (content-hash-mismatch-actual c)))))
                (ok (= 1 (hash-count)))
                (ok (string= "cas" (read-text p))))
              (testing "USE-CURRENT writes nothing and returns the current hash"
                (setf hashed '())
                (multiple-value-bind (hash written-p)
                    (record-hash
                     (lambda ()
                       (handler-bind ((content-hash-mismatch #'invoke-use-current))
                         (write-text-beneath root "f.txt" "mine"
                                             :expected-hash moded-hash))))
                  (ok (string= cas-hash hash))
                  (ok (null written-p)))
                (ok (= 1 (hash-count)))
                (ok (string= "cas" (read-text p))))
              (testing "OVERWRITE writes, taking the mode without reading the target"
                (when (unix-modes-p)
                  (fs-chmod (path-filesystem p) (path-pathname p) #o604))
                (setf hashed '())
                (multiple-value-bind (hash written-p resolved)
                    (record-hash
                     (lambda ()
                       (handler-bind ((content-hash-mismatch #'invoke-overwrite))
                         (write-text-beneath root "f.txt" "mine"
                                             :expected-hash moded-hash))))
                  (ok (string= (octets-hash (utf8-encode "mine")) hash))
                  (ok written-p)
                  (ok (string= "f.txt" resolved)))
                (ok (= 1 (hash-count)) "checked once; the overwrite mode reuses no read")
                (ok (string= "mine" (read-text p)))
                (when (unix-modes-p)
                  (ok (= #o604 (file-stat-mode (stat p))))))))))))

(deftest beneath-write-mode-paths
  "#107: a matching CAS takes the mode from its own inspection; an unreadable
target keeps its mode through the dirfd-checked lstat fallback."
  (if (or (not (links-followed-p :local)) (not (unix-modes-p)))
      (skip "needs the local beneath walk (SBCL on macOS/Linux) and unix modes")
      (with-backend (root :local)
        (let ((p (join root "f.txt"))
              (mode-reads 0))
          (write-text p "old")
          (fs-chmod (path-filesystem p) (path-pathname p) #o640)
          #+sbcl
          (sb-int:encapsulate 'cl-stack-pathlib::%beneath-target-mode 'count-reads
                              (lambda (f &rest args) (incf mode-reads) (apply f args)))
          (unwind-protect
               (progn
                 (write-text-beneath root "f.txt" "cas"
                                     :expected-hash (octets-hash (utf8-encode "old")))
                 (ok (zerop mode-reads) "the CAS inspection's mode is reused")
                 (ok (= #o640 (file-stat-mode (stat p))))
                 (write-text-beneath root "f.txt" "plain")
                 (ok (= 1 mode-reads) "a plain write reads the mode once"))
            #+sbcl
            (sb-int:unencapsulate 'cl-stack-pathlib::%beneath-target-mode 'count-reads))
          (fs-chmod (path-filesystem p) (path-pathname p) #o200)
          (unwind-protect
               (progn
                 (write-text-beneath root "f.txt" "unreadable")
                 (ok (= #o200 (file-stat-mode (stat p))) "mode kept without opening"))
            (fs-chmod (path-filesystem p) (path-pathname p) #o644))
          (ok (string= "unreadable" (read-text p)))))))

(deftest beneath-refuses-special-files
  (if (uiop:os-windows-p)
      (skip "no FIFOs on Windows")
      (with-backend (w :local)
        (let ((root (ensure-directory (join w "root"))))
          (mkdir root)
          (uiop:run-program (list "mkfifo" (uiop:native-namestring
                                            (merge-pathnames "pipe" (uiop:ensure-directory-pathname
                                                                     (as-posix root))))))
          (ok (signals (read-bytes-beneath root "pipe") 'path-error)
              "a FIFO is refused, not opened for a blocking read")
          (ok (signals (open-beneath root "pipe") 'path-error))
          (ok (signals (write-text-beneath root "pipe" "x") 'path-error) "nor replaced")
          (ok (eq :other (file-stat-kind (stat-beneath root "pipe"))))
          (ok (equal '(("pipe" . :other)) (iterdir-beneath root ".")))))))
