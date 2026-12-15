(in-package #:cl-stack-pathlib/tests)

;;; Concrete Path FS ops on memory-filesystem (pathlib Path tests shape).

(deftest exists-file-dir
  (with-memory-fs ()
    (mkdir "/d" :parents t)
    (write-text "/d/f.txt" "x")
    (ok (exists-p "/d"))
    (ok (exists-p "/d/f.txt"))
    (ok (directory-p "/d"))
    (ok (file-p "/d/f.txt"))
    (ng (file-p "/d"))
    (ng (directory-p "/d/f.txt"))
    (ng (exists-p "/missing"))))

(deftest mkdir-parents-and-exist-ok
  (with-memory-fs ()
    (mkdir "/a/b/c" :parents t)
    (ok (directory-p "/a/b/c"))
    (mkdir "/a/b/c" :exist-ok t)
    (ok (signals (mkdir "/a/b/c" :exist-ok nil) 'path-exists-error))))

(deftest touch-unlink-rmdir
  (with-memory-fs ()
    (mkdir "/t" :parents t)
    (touch "/t/new")
    (ok (file-p "/t/new"))
    (ok (zerop (file-size "/t/new")))
    (unlink "/t/new")
    (ng (exists-p "/t/new"))
    (ok (signals (unlink "/t/missing") 'path-not-found))
    (unlink "/t/missing" :missing-ok t)
    (rmdir "/t")
    (ng (exists-p "/t"))))

(deftest delete-path-alias
  (with-memory-fs ()
    (touch "/x")
    (delete-path "/x")
    (ng (exists-p "/x"))))

(deftest rename-replace-copy-move
  (with-memory-fs ()
    (write-text "/a.txt" "one")
    (rename-path "/a.txt" "/b.txt")
    (ng (exists-p "/a.txt"))
    (ok (string= (read-text "/b.txt") "one"))
    (write-text "/c.txt" "two")
    (ok (signals (rename-path "/b.txt" "/c.txt" :replace nil) 'path-exists-error))
    (replace-path "/b.txt" "/c.txt")
    (ok (string= (read-text "/c.txt") "one"))
    (write-text "/src.txt" "copy-me")
    (copy-path "/src.txt" "/dst.txt")
    (ok (string= (read-text "/dst.txt") "copy-me"))
    (ok (exists-p "/src.txt"))
    (move-path "/src.txt" "/moved.txt")
    (ng (exists-p "/src.txt"))
    (ok (string= (read-text "/moved.txt") "copy-me"))))

(deftest read-write-bytes-and-text
  (with-memory-fs ()
    (write-bytes "/bin.dat" #(1 2 3 4))
    (ok (equalp (read-bytes "/bin.dat") #(1 2 3 4)))
    (ok (= 4 (file-size "/bin.dat")))
    (write-text "/t.txt" "hello")
    (ok (string= (read-text "/t.txt") "hello"))
    (write-text "/t.txt" "!" :append t)
    (ok (string= (read-text "/t.txt") "hello!"))))

(deftest symlink-ops
  (with-memory-fs ()
    (write-text "/real.txt" "data")
    (create-symlink "/link" "/real.txt")
    (ok (symlink-p "/link"))
    (ok (posix= (read-symlink "/link") "/real.txt"))
    (ng (symlink-p "/real.txt"))))

(deftest iterdir-walk-glob
  (with-memory-fs ()
    (mkdir "/root/sub" :parents t)
    (write-text "/root/a.txt" "a")
    (write-text "/root/b.lisp" "b")
    (write-text "/root/sub/c.txt" "c")
    (let ((names (sort (mapcar #'name (iterdir "/root")) #'string<)))
      (ok (equal names '("a.txt" "b.lisp" "sub"))))
    (let ((walked (walk "/root")))
      (ok (plusp (length walked)))
      (ok (every (lambda (triple) (= 3 (length triple))) walked)))
    (let ((txts (mapcar #'name (glob "/root" "*.txt"))))
      (ok (find "a.txt" txts :test #'string=))
      (ng (find "c.txt" txts :test #'string=)))
    (let ((all-txt (mapcar #'name (rglob "/root" "*.txt"))))
      (ok (find "a.txt" all-txt :test #'string=))
      (ok (find "c.txt" all-txt :test #'string=)))))

(deftest uri-and-cwd-home-memory
  (with-memory-fs ()
    (write-text "/u.txt" "u")
    (ok (string= (as-uri "/u.txt") "memory:///u.txt"))
    (ok (directory-p (cwd)))
    (ok (directory-p (home)))
    (ok (posix= (home) "/home"))
    (ok (posix= (cwd) "/"))))

(deftest last-modified-present
  (with-memory-fs ()
    (write-text "/m.txt" "m")
    (ok (integerp (last-modified "/m.txt")))))

(deftest nested-write-via-join
  (with-memory-fs ()
    (mkdir "/pkg/native" :parents t)
    (let ((p (join "/pkg/native" "lib.so")))
      (write-bytes p #(7 8 9))
      (ok (file-p p))
      (ok (equalp (read-bytes p) #(7 8 9)))
      (ok (posix= (parent p) "/pkg/native")))))

(deftest permissions-smoke-memory
  (with-memory-fs ()
    (write-text "/rw.txt" "x")
    (ok (readable-p "/rw.txt"))
    (ok (writable-p "/rw.txt"))))

(deftest rmtree-and-copytree
  (with-memory-fs ()
    (mkdir "/src/sub" :parents t)
    (write-text "/src/a.txt" "a")
    (write-text "/src/sub/b.txt" "b")
    (copytree "/src" "/dst")
    (ok (string= "a" (read-text "/dst/a.txt")))
    (ok (string= "b" (read-text "/dst/sub/b.txt")))
    (ok (signals (copytree "/src" "/dst") 'path-exists-error))
    (copytree "/src" "/dst" :exist-ok t)
    (rmtree "/src")
    (ng (exists-p "/src"))
    (ok (exists-p "/dst/sub/b.txt"))
    (rmtree "/missing" :missing-ok t)
    (ok (signals (rmtree "/missing") 'path-not-found))))

(deftest with-temp-file-and-directory
  (with-memory-fs ()
    (let ((kept nil))
      (with-temp-file (f :directory "/tmp" :prefix "t-" :suffix ".txt")
        (write-text f "tmp")
        (ok (string= "tmp" (read-text f)))
        (setf kept f))
      (ng (exists-p kept)))
    (let ((kept nil))
      (with-temp-directory (d :directory "/tmp" :prefix "d-")
        (write-text (join d "x") "y")
        (ok (string= "y" (read-text (join d "x"))))
        (setf kept d))
      (ng (exists-p kept)))))

(deftest which-on-memory
  (with-memory-fs ()
    (mkdir "/bin" :parents t)
    (write-text "/bin/tool" "x")
    (ok (posix= (which "tool" :path "/bin") "/bin/tool"))
    (ok (posix= (which "tool" :path '("/opt" "/bin")) "/bin/tool"))
    (ok (null (which "missing" :path "/bin")))))

(deftest which-pathext
  (with-memory-fs ()
    (mkdir "/bin" :parents t)
    (mkdir "/opt" :parents t)
    (write-text "/bin/node.EXE" "x")
    (write-text "/opt/npx.CMD" "x")
    (write-text "/opt/tool" "x")
    (let ((exts '(".COM" ".EXE" ".BAT" ".CMD")))
      (ok (posix= (which "node" :path "/bin" :pathext exts) "/bin/node.EXE"))
      (ok (posix= (which "npx" :path '("/bin" "/opt") :pathext exts) "/opt/npx.CMD"))
      (ok (posix= (which "node.EXE" :path "/bin" :pathext exts) "/bin/node.EXE"))
      ;; A bare name without an extension is not tried when PATHEXT is set.
      (ok (null (which "tool" :path "/opt" :pathext exts)))
      (ok (posix= (which "tool" :path "/opt" :pathext nil) "/opt/tool"))))
  ;; Default PATHEXT: the real PATH on Windows has cmd.exe.
  (when (uiop:os-windows-p)
    (ok (which "cmd"))))

(deftest local-native-ops
  ;; Local backend paths that need OS calls (sb-posix on SBCL, EXT/SI + c-inline
  ;; on ECL, EXTERNAL-CALL on CCL, java.nio on ABCL).
  #+(and (or sbcl ecl ccl abcl) unix)
  (let ((root (join (uiop:temporary-directory) (format nil "cl-stack-pathlib-~A" (random 1000000000)))))
    (unwind-protect
         (progn
           (mkdir root :parents nil)
           (ok (directory-p root))
           (write-text (join root "real.txt") "x")
           (create-symlink (join root "link") (join root "real.txt"))
           (ok (symlink-p (join root "link")))
           (ng (symlink-p (join root "real.txt")))
           (ok (posix= (read-symlink (join root "link")) (as-posix (join root "real.txt"))))
           (ng (executable-p (join root "real.txt")))
           (ok (executable-p "/bin/sh")))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname (path-pathname (ensure-path root)))
                                  :validate t :if-does-not-exist :ignore))))
