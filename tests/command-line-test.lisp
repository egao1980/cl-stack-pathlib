(in-package #:cl-stack-pathlib/tests)

;;; resolve-command-line: the CreateProcess program search over process-protocol's
;;; command-line grammar (cl-stack-pathlib#103). Brief: cl-stack
;;; docs/capabilities/pathlib.md, "Command lines (0.17.0)".

(defun rcl (string &rest keys)
  "STRING resolved with the :posix grammar and no PATHEXT unless KEYS say otherwise."
  (apply #'resolve-command-line string (append keys '(:syntax :posix :pathext nil))))

(defun program-tree ()
  "A memory tree of programs whose paths hold spaces."
  (mkdir "/Program Files/Git/bin" :parents t)
  (write-text "/Program Files/Git/bin/sh.exe" "x")
  (mkdir "/two  spaces" :parents t)
  (write-text "/two  spaces/run" "x")
  (write-text "/short" "x")
  (mkdir "/short cut" :parents t)
  (write-text "/short cut/tool" "x")
  (mkdir "/dir with space" :parents t)
  (write-text "/p q" "x")
  (mkdir "/Tools Dir" :parents t)
  (write-text "/Tools Dir/node.EXE" "x")
  (write-text "/Tools Dir/tool" "x"))

(defclass moded-memory-filesystem (memory-filesystem)
  ((modes :initform (make-hash-table :test #'equal) :reader moded-modes)
   (extensions :initarg :extensions :initform nil :reader moded-extensions))
  (:documentation "#126: a memory backend whose FS-STAT reports modes and whose
programs carry FS-PROGRAM-EXTENSIONS; the facade has no case for it."))

(defmethod fs-stat :around ((fs moded-memory-filesystem) pathname &key (follow-symlinks t))
  (let ((st (call-next-method)))
    (make-instance 'file-stat :path (file-stat-path st) :kind (file-stat-kind st)
                              :size (file-stat-size st) :mtime (file-stat-mtime st)
                              :mode (gethash (namestring (fs-parse fs pathname)) (moded-modes fs))
                              :filesystem fs)))

(defmethod fs-program-extensions ((fs moded-memory-filesystem))
  (moded-extensions fs))

(deftest which-asks-the-backend
  ;; #126: execute bits and program extensions come from backend methods.
  (let ((fs (make-instance 'moded-memory-filesystem :extensions '(".exe"))))
    (with-filesystem (fs)
      (mkdir "/bin" :parents t)
      (dolist (f '("/bin/run.exe" "/bin/doc.exe" "/bin/plain.exe"))
        (write-text f "x"))
      (setf (gethash "/bin/run.exe" (moded-modes fs)) #o755
            (gethash "/bin/doc.exe" (moded-modes fs)) #o644)
      (ok (executable-p "/bin/run.exe"))
      (ng (executable-p "/bin/doc.exe"))
      (ok (executable-p "/bin/plain.exe") "no mode: a file counts")
      (ok (posix= (which "run" :path "/bin") "/bin/run.exe"))
      (ng (which "doc" :path "/bin"))))
  (with-memory-fs ()
    (write-text "/tool" "x")
    (ok (executable-p "/tool") "memory keeps no modes: a file is a program")
    (ok (null (fs-program-extensions *filesystem*)))))

(deftest resolve-command-line-program-with-spaces
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("/Program Files/Git/bin/sh.exe" "-c" "echo x")
               (rcl "/Program Files/Git/bin/sh.exe -c 'echo x'")))
    (ok (equal '("/Program Files/Git/bin/sh.exe") (rcl "/Program Files/Git/bin/sh.exe")))
    (ok (equal '("/two  spaces/run" "a") (rcl "/two  spaces/run a"))
        "argv[0] keeps the whitespace as written")
    (ok (equal '("/Program Files/Git/bin/sh.exe" "a b")
               (rcl "/Program Files/Git/bin/sh.exe \"a b\"" :syntax :windows))
        "the :windows grammar")
    (ok (null (rcl "   ")))))

(deftest resolve-command-line-shortest-first
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("/short" "cut/tool") (rcl "/short cut/tool"))
        "an existing shorter file wins, as in CreateProcess")))

(deftest resolve-command-line-files-only
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("/dir" "with" "space") (rcl "/dir with space"))
        "a directory is not a program")))

(deftest resolve-command-line-relative
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("Program Files/Git/bin/sh.exe" "x")
               (rcl "Program Files/Git/bin/sh.exe x" :directory "/"))
        "a relative candidate under :directory, argv[0] as written")
    (ok (equal '("Git/bin/sh.exe" "x")
               (rcl "Git/bin/sh.exe x" :directory "/Program Files")))
    (ok (equal '("Git/bin/sh.exe" "x") (rcl "Git/bin/sh.exe x" :directory "/"))
        "not found there: words as split")))

(deftest resolve-command-line-quoting
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("/p" "q") (rcl "'/p' q")) "a quoted first word: no search")
    (ok (equal '("/p" "q") (rcl "/p 'q'")) "a quoted word ends the candidates")
    (ok (equal '("/p q") (rcl "/p q")) "unquoted, the same words are one program")))

(deftest resolve-command-line-no-match
  (with-memory-fs ()
    (program-tree)
    (ok (equal '("nosuch" "here" "x") (rcl "nosuch here x" :directory "/")))
    (ok (equal '("echo" "*" "?" "[a]" "**/x") (rcl "echo * ? [a] **/x" :directory "/"))
        "wildcard characters are names, never an error")))

(deftest resolve-command-line-pathext
  (with-memory-fs ()
    (program-tree)
    (let ((exts '(".COM" ".EXE" ".BAT" ".CMD")))
      (ok (equal '("/Tools Dir/node" "x") (rcl "/Tools Dir/node x" :pathext exts))
          "found as node.EXE; argv[0] stays as written")
      (ok (equal '("/Tools Dir/node.EXE" "x") (rcl "/Tools Dir/node.EXE x" :pathext exts)))
      (ok (equal '("/Tools" "Dir/tool") (rcl "/Tools Dir/tool" :pathext exts))
          "a bare name is not tried when PATHEXT is set (as in which)")
      (ok (equal '("/Tools Dir/tool") (rcl "/Tools Dir/tool" :pathext nil))))))

(deftest resolve-command-line-conditions
  (with-memory-fs ()
    (ok (signals (rcl "a 'b") 'process-protocol:command-line-syntax-error))
    (ok (signals (resolve-command-line "a" :syntax :cmd) 'type-error))
    (ok (signals (resolve-command-line 42) 'type-error))))

(deftest resolve-command-line-local
  (with-temp-directory (d :prefix "rcl-")
    (let* ((dir (join d "my tools"))
           (program (join dir "run.exe")))
      (mkdir dir :parents t)
      (write-text program "x")
      (unless (uiop:os-windows-p)
        (fs-chmod (path-filesystem program) (path-pathname program) #o755))
      (let ((text (as-posix program)))
        (ok (equal (list text "x" "y z")
                   (rcl (format nil "~A x 'y z'" text)))
            "a local program in a directory whose name holds a space")))))
