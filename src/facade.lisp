(in-package #:cl-stack-pathlib)

;;; Keyword-heavy facade — pathlib / NIO Path+Files DX over the filesystem protocol.

(defmacro %alias-function (new old)
  "Make NEW name OLD's function. Both keep OLD's docstring: ABCL drops a
compiled function's docstring when (SETF FDEFINITION) gives it a second name."
  `(let ((doc (documentation ',old 'function)))
     (setf (fdefinition ',new) (fdefinition ',old))
     (setf (documentation ',old 'function) doc
           (documentation ',new 'function) doc)))

(defun %fs (designator)
  (if (path-p designator) (path-filesystem designator) (%current-fs)))

(defun %pn (designator)
  (path-pathname (ensure-path designator)))

(defun %wrap (fs pathname)
  (make-path pathname :filesystem fs))

(defmacro with-path-parts (((fs pathname) designator) &body body)
  "Bind FS and PATHNAME to the filesystem and pathname of the path DESIGNATOR."
  (let ((p (gensym "PATH")))
    `(let* ((,p (ensure-path ,designator))
            (,fs (path-filesystem ,p))
            (,pathname (path-pathname ,p)))
       (declare (ignorable ,fs ,pathname))
       ,@body)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %operation-call-args (lambda-tail same-filesystem fs)
    "Arguments that pass LAMBDA-TAIL's parameters on: required and optional
ones in order (those in SAME-FILESYSTEM as pathnames on FS), keys as :KEY VAR."
    (let ((state :positional))
      (loop for item in lambda-tail
            for var = (if (consp item) (car item) item)
            if (member item '(&optional &key)) do (setf state item)
            else if (eq state '&key)
                   append (list (intern (symbol-name var) :keyword) var)
            else collect (if (member var same-filesystem)
                             `(path-pathname (ensure-path ,var :filesystem ,fs))
                             var)))))

(defmacro define-path-operation (name fs-function lambda-tail
                                 &key restarts (returns :value) same-filesystem
                                   documentation)
  "Define the facade function NAME (DESIGNATOR . LAMBDA-TAIL): FS-FUNCTION
on DESIGNATOR's filesystem and pathname, with LAMBDA-TAIL's parameters passed
on (SAME-FILESYSTEM names those read as paths on that filesystem). RESTARTS
wraps the call in WITH-PATH-RESTARTS. RETURNS: :VALUE as is, :PATH a path
on the same filesystem, :PATHS a list of them."
  (let* ((fs (gensym "FS"))
         (pn (gensym "PN"))
         (call `(,fs-function ,fs ,pn ,@(%operation-call-args lambda-tail same-filesystem fs)))
         (result (ecase returns
                   (:value call)
                   (:path `(%wrap ,fs ,call))
                   (:paths `(mapcar (lambda (x) (%wrap ,fs x)) ,call))))
         (body `(with-path-parts ((,fs ,pn) designator) ,result)))
    `(defun ,name (designator ,@lambda-tail)
       ,(or documentation
            (format nil "Call ~A on the filesystem and pathname of DESIGNATOR." fs-function))
       ,(if restarts `(with-path-restarts ,body) body))))

(defun path (designator &key directory (filesystem nil filesystem-p))
  (if filesystem-p
      (ensure-path designator :filesystem filesystem :directory directory)
      (ensure-path designator :directory directory)))

(defun %designator-posix (designator)
  (etypecase designator
    (path (as-posix designator))
    (pathname (%plain-name (or (uiop:unix-namestring designator) (namestring designator))))
    (string designator)
    (symbol (string designator))))

(defun join (base &rest parts)
  "Join like pathlib `/` — does not normalize `.` / `..` (use NORMPATH)."
  (let* ((p0 (ensure-path base))
         (fs (path-filesystem p0))
         (posix0 (%designator-posix p0))
         (absolute-root-p (and (plusp (length posix0)) (char= (char posix0 0) #\/)
                               (zerop (length (string-right-trim "/" posix0)))))
         (acc (string-right-trim "/" posix0)))
    (dolist (part parts)
      (when part
        (let ((seg (%designator-posix part)))
          (setf acc
                (if (and (plusp (length seg)) (char= (char seg 0) #\/))
                    (progn
                      (setf absolute-root-p (zerop (length (string-right-trim "/" seg))))
                      (string-right-trim "/" seg))
                    (let ((seg (string-left-trim "/" seg)))
                      (cond ((zerop (length acc)) (format nil "/~A" seg))
                            ((zerop (length seg)) acc)
                            (t (format nil "~A/~A" acc seg)))))))))
    (%wrap fs (fs-parse fs (cond ((zerop (length acc))
                                  (if absolute-root-p "/" "."))
                                 (t acc))))))

(%alias-function joinpath join)

(defun from-list (components &key (filesystem *filesystem*) absolute)
  (let* ((comps (mapcar #'string components))
         (s (if absolute
                (format nil "/~{~A~^/~}" comps)
                (format nil "~{~A~^/~}" comps))))
    (ensure-path s :filesystem filesystem)))

(defun components (designator)
  (let* ((pn (%pn designator))
         (dir (pathname-directory pn))
         (out '()))
    (when (and (consp dir) (eq (first dir) :absolute))
      (push "/" out))
    (when (consp dir)
      (dolist (c (rest dir))
        ;; ECL's MAKE-PATHNAME turns a ".." component into :UP.
        (cond ((stringp c) (push (%plain-name c) out))
              ((member c '(:up :back)) (push ".." out)))))
    (let ((fn (%file-namestring* pn)))
      (when fn (push fn out)))
    (nreverse out)))

(defun parts (designator)
  (remove "/" (components designator) :test #'string=))

(defun parent (designator)
  (let ((p (ensure-path designator)))
    (%wrap (path-filesystem p)
           (%ensure-directory-pathname
            (%logical-parent (path-pathname p))))))

(defun parents (designator)
  "Logical ancestors, including the filesystem root (pathlib .parents).
Stops when PARENT is a fixed point (root), so broken backends cannot loop."
  (loop named walk
        with p = (parent designator)
        with acc = '()
        do (when (equal (%pn p) (%pn (parent p)))
             (unless (equal (%pn p) (%pn designator))
               (push p acc))
             (return-from walk (nreverse acc)))
           (push p acc)
           (setf p (parent p))))

(defun with-parent (designator new-parent)
  (join new-parent (name designator)))

(defun name (designator)
  (let ((p (ensure-path designator)))
    (fs-name (path-filesystem p) (path-pathname p))))

(defun with-name (designator new-name)
  (let* ((p (ensure-path designator))
         (fs (path-filesystem p))
         (dir (uiop:pathname-directory-pathname (path-pathname p))))
    (%wrap fs (fs-join fs dir new-name))))

(defun base (designator)
  (%plain-name (pathname-name (%pn designator))))

(%alias-function stem base)

(defun with-base (designator new-base)
  (let ((pn (%pn designator)))
    (with-name designator
               (make-pathname :name new-base :type (pathname-type pn) :defaults ""))))

(%alias-function with-stem with-base)

(defun extension (designator)
  (let ((type (%plain-name (pathname-type (%pn designator)))))
    (if (and type (not (eq type :unspecific))) (string type) "")))

(defun suffix (designator)
  (let ((ext (extension designator)))
    (if (plusp (length ext)) (concatenate 'string "." ext) "")))

(defun suffixes (designator)
  "Return the suffixes of the final name, ignoring leading dots."
  (let ((n (string-left-trim "." (or (name designator) ""))))
    (mapcar (lambda (s) (concatenate 'string "." s))
            (rest (uiop:split-string n :separator ".")))))

(defun with-extension (designator new-ext)
  (let* ((ext (string new-ext))
         (type (if (and (plusp (length ext)) (char= (char ext 0) #\.))
                   (subseq ext 1)
                   ext)))
    (with-name designator
               (make-pathname :name (base designator) :type (if (plusp (length type)) type nil)
                              :defaults ""))))

(%alias-function with-suffix with-extension)

(defun add-extension (designator new-ext)
  (let* ((ext (string-left-trim "." (string new-ext)))
         (n (name designator)))
    (with-name designator (format nil "~A.~A" n ext))))

(defun drop-extension (designator)
  (with-name designator (base designator)))

(defun root-p (designator)
  (%pathname-root-p (%pn designator)))

(defun empty-p (designator)
  (%pathname-empty-p (%pn designator)))

(defun absolute-p (designator)
  "True when DESIGNATOR names one place whatever the working directory is (see
FS-ABSOLUTE-P): `/srv` is not absolute on the local filesystem of Windows, as in
pathlib, since it follows the current drive."
  (let ((p (ensure-path designator)))
    (and (fs-absolute-p (path-filesystem p) (path-pathname p)) t)))

(defun relative-p (designator)
  (uiop:relative-pathname-p (%pn designator)))

(defun directory-pathname-p (designator)
  (uiop:directory-pathname-p (%pn designator)))

(defun starts-with-p (designator prefix)
  (let ((a (components designator))
        (b (components prefix)))
    (and (<= (length b) (length a))
         (equal (subseq a 0 (length b)) b))))

(defun %tail (list n)
  (nthcdr (max 0 (- (length list) n)) list))

(defun ends-with-p (designator suffix)
  (let* ((a (components designator))
         (b (components suffix)))
    (and (<= (length b) (length a))
         (equal (%tail a (length b)) b))))

(defun match-p (designator pattern)
  "Pathlib PurePath.match: the glob PATTERN (see GLOB) against the trailing
segments of the path, or the whole path when PATTERN is absolute."
  (%path-match-p (%pathname-as-posix (%pn designator)) pattern))

(defun absolute (designator &key (defaults nil defaults-p))
  (let ((p (ensure-path designator)))
    (%wrap (path-filesystem p)
           (if defaults-p
               (fs-absolute (path-filesystem p) (path-pathname p)
                            :defaults (%pn defaults))
               (fs-absolute (path-filesystem p) (path-pathname p))))))

(define-path-operation resolve fs-resolve (&key (strict t))
  :restarts t :returns :path)

(define-path-operation expanduser fs-expanduser () :returns :path)

(define-path-operation normpath fs-normpath () :returns :path)

(defun cwd (&key (filesystem *filesystem*))
  (%wrap filesystem
         (if (typep filesystem 'memory-filesystem)
             (fs-parse filesystem (memory-fs-cwd filesystem) :directory t)
             (uiop:getcwd))))

(defun home (&key (filesystem *filesystem*))
  (%wrap filesystem
         (if (typep filesystem 'memory-filesystem)
             (fs-parse filesystem (memory-fs-home filesystem) :directory t)
             (user-homedir-pathname))))

(defun as-namestring (designator &key (style :native))
  (let ((pn (%pn designator)))
    (ecase style
      ((:native) (namestring pn))
      ((:posix :codegen) (%pathname-as-posix pn)))))

(defun as-posix (designator)
  (as-namestring designator :style :posix))

(defun as-uri (designator)
  (let ((p (ensure-path designator)))
    (fs-as-uri (path-filesystem p) (path-pathname p))))

(defun to-string (designator)
  (as-posix designator))

(defun from-string (string &key (filesystem *filesystem*))
  (ensure-path string :filesystem filesystem))

(defun ensure-directory (designator)
  (ensure-path designator :directory t))

(defun ensure-string (designator)
  (as-posix designator))

(defun relative-to (designator base)
  ;; Names compared with EQUAL and the rest rebuilt by hand: CCL's
  ;; ENOUGH-NAMESTRING folds case (#77), ABCL's drops `..'.
  (let* ((p (ensure-path designator))
         (b (ensure-path base :filesystem (path-filesystem p)))
         (abs (fs-absolute (path-filesystem p) (path-pathname p)))
         (dir (%ensure-directory-pathname
               (fs-absolute (path-filesystem b) (path-pathname b)))))
    (unless (%directory-under-p abs dir)
      (error 'not-relative-error
             :path p :filesystem (path-filesystem p)
             :message (format nil "~A is not relative to ~A" p b)))
    (%wrap (path-filesystem p)
           (%make-posix-pathname
            nil nil
            (mapcar (lambda (c) (if (member c '(:up :back)) ".." c))
                    (nthcdr (length (pathname-directory dir))
                            (pathname-directory abs)))
            (pathname-name abs) (pathname-type abs)))))

(defun relative-to-p (designator base)
  (handler-case (progn (relative-to designator base) t)
    (not-relative-error () nil)))

(defun under (root relative)
  (join (ensure-directory root) relative))

(defun same-p (a b)
  (let ((pa (ensure-path a)))
    (fs-same-p (path-filesystem pa) (path-pathname pa)
               (path-pathname (ensure-path b :filesystem (path-filesystem pa))))))

(defun path-equal (a b)
  (and (eq (path-filesystem (ensure-path a))
           (path-filesystem (ensure-path b)))
       (equal (%pathname-as-posix (%pn a)) (%pathname-as-posix (%pn b)))))

(define-path-operation exists-p fs-exists-p ())

(define-path-operation file-p fs-file-p ())
(define-path-operation directory-p fs-directory-p ())
(define-path-operation symlink-p fs-symlink-p ())
(define-path-operation readable-p fs-readable-p ())
(define-path-operation writable-p fs-writable-p ())
(define-path-operation executable-p fs-executable-p ())
(define-path-operation file-size fs-file-size ())
(define-path-operation last-modified fs-last-modified ())

(define-path-operation iterdir fs-iterdir () :returns :paths)

(defun glob (designator pattern &key recursive ignore)
  "Entries under DESIGNATOR matching the glob PATTERN: fnmatch syntax per
\"/\"-separated segment (\"*\", \"?\", \"[a-z]\", \"[!x]\", \"\\\" escapes; none
matches \"/\") and \"**\" for any number of directories. RECURSIVE (RGLOB)
matches PATTERN at any depth. Directory symlinks are listed, not descended.
IGNORE: NIL, an IGNORE-MATCHER or :AUTO (see FS-GLOB)."
  (let ((p (ensure-path designator)))
    (mapcar (lambda (pn) (%wrap (path-filesystem p) pn))
            (fs-glob (path-filesystem p) (path-pathname p) pattern
                     :recursive recursive :ignore ignore))))

(defun rglob (designator pattern &key ignore)
  (glob designator pattern :recursive t :ignore ignore))

(defun walk (designator &key (top-down t) (follow-symlinks nil) ignore limit)
  "IGNORE: NIL, an IGNORE-MATCHER or :AUTO (see FS-WALK). LIMIT: stop after at
most LIMIT listed files and directories, breadth-first; a cut directory is not
descended."
  (let* ((p (ensure-path designator))
         (fs (path-filesystem p)))
    (mapcar (lambda (triple)
              (destructuring-bind (dir files dirs) triple
                (list (%wrap fs dir)
                      (mapcar (lambda (f) (%wrap fs f)) files)
                      (mapcar (lambda (d) (%wrap fs d)) dirs))))
            (fs-walk fs (path-pathname p) :top-down top-down
                                          :follow-symlinks follow-symlinks
                                          :ignore ignore :limit limit))))

(define-path-operation mkdir fs-mkdir (&key (parents t) (exist-ok t))
  :restarts t :returns :path)

(define-path-operation rmdir fs-rmdir () :restarts t)

(define-path-operation unlink fs-unlink (&key (missing-ok nil)) :restarts t)

(%alias-function delete-path unlink)

(define-path-operation touch fs-touch (&key (exist-ok t)) :restarts t :returns :path)

(define-path-operation rename-path fs-rename (target &key (replace t))
  :restarts t :returns :path :same-filesystem (target))

(defun replace-path (source target)
  (rename-path source target :replace t))

(define-path-operation copy-path fs-copy (target &key (replace t))
  :restarts t :returns :path :same-filesystem (target))

(defun move-path (source target &key (replace t))
  (rename-path source target :replace replace))

(defun rmtree (designator &key (missing-ok nil))
  "Remove a file or a directory tree (shutil.rmtree / rm -rf). A link,
dangling or not, is removed itself, never followed (#87)."
  (with-path-restarts
    (let* ((p (ensure-path designator))
           (fs (path-filesystem p))
           (pn (path-pathname p)))
      (case (%entry-kind fs pn)
        ((nil)
         (unless missing-ok
           (error 'path-not-found :path p :filesystem fs
                                  :message "rmtree target does not exist")))
        (:directory (%delete-tree fs (%ensure-directory-pathname pn)))
        (t (fs-unlink fs pn :missing-ok t)))))
  (ensure-path designator))

(defun %copy-tree-across (sfs from dfs to replace)
  "Copy the tree under the directory FROM on SFS into the directory TO on DFS
(made when missing) through FS-READ-BYTES / FS-WRITE-BYTES. Links are copied
as links; other kinds (fifos, sockets) are skipped. REPLACE NIL: an existing
file or link at a destination signals PATH-EXISTS-ERROR."
  (fs-mkdir dfs to :parents t :exist-ok t)
  (%map-tree sfs from
             (lambda (pn kind rel tag)
               (declare (ignore tag))
               (let* ((dst (fs-join dfs to rel))
                      (present (%entry-kind dfs dst)))
                 (flet ((clear ()
                          (when (and present (not (eq present :directory)))
                            (unless replace
                              (error 'path-exists-error :filesystem dfs :path dst))
                            (fs-unlink dfs dst))))
                   (case kind
                     (:directory
                      (unless (eq present :directory)
                        (clear)
                        (fs-mkdir dfs (%ensure-directory-pathname dst) :exist-ok t))
                      t)
                     (:symlink
                      (clear)
                      (fs-create-symlink dfs dst (%pathname-as-posix (fs-read-symlink sfs pn)))
                      nil)
                     (:file
                      (clear)
                      (fs-write-bytes dfs dst (fs-read-bytes sfs pn))
                      nil)))))))

(defun copytree (source target &key (exist-ok nil) (replace t))
  "Copy a directory tree (shutil.copytree). EXIST-OK keeps a pre-existing
TARGET directory and merges into it; REPLACE NIL then refuses to overwrite a
file there (PATH-EXISTS-ERROR). Symlinks inside the tree are copied as links,
never followed, as FS-COPY does. On one filesystem this is FS-COPY of the
directory; across filesystems (a zip unpacked to disk, memory to local) the
entries are copied through FS-READ-BYTES / FS-WRITE-BYTES."
  (with-path-restarts
    (let* ((src (ensure-path source))
           (dst (ensure-path target))
           (sfs (path-filesystem src))
           (dfs (path-filesystem dst)))
      (unless (directory-p src)
        (error 'path-error :path src :filesystem sfs
                           :message "copytree source is not a directory"))
      (let ((existing (exists-p dst)))
        (when existing
          (unless (and exist-ok (directory-p dst))
            (error 'path-exists-error :path dst :filesystem dfs
                                      :message "copytree target exists")))
        (if (and (eq sfs dfs) (or replace (not existing)))
            (fs-copy sfs (path-pathname src) (path-pathname dst) :replace t)
            (%copy-tree-across sfs (%ensure-directory-pathname (path-pathname src))
                               dfs (%ensure-directory-pathname (path-pathname dst))
                               replace)))
      dst)))

(defun %which-names (name pathext)
  "File names to try for NAME: NAME itself without PATHEXT; else NAME plus
   each extension, with NAME first when it already ends in one."
  (if (null pathext)
      (list name)
      (let ((with-ext (mapcar (lambda (ext) (concatenate 'string name ext)) pathext)))
        (if (some (lambda (ext)
                    (let ((n (length name)) (k (length ext)))
                      (and (> n k) (string-equal ext name :start2 (- n k)))))
                  pathext)
            (cons name with-ext)
            with-ext))))

(defun %pathext (filesystem pathext)
  "PATHEXT as given, or FILESYSTEM's FS-PROGRAM-EXTENSIONS for :DEFAULT."
  (if (eq pathext :default)
      (fs-program-extensions filesystem)
      pathext))

(defun %program-file (name &key base (filesystem *filesystem*) (pathext :default))
  "The program file NAME names on FILESYSTEM, or NIL: the one candidate test
   WHICH and RESOLVE-COMMAND-LINE share. NAME is joined onto BASE (a directory
   path) when BASE is given, else parsed as is. PATHEXT: :DEFAULT
   (FS-PROGRAM-EXTENSIONS) or a list of extensions, expanded by %WHICH-NAMES.
   A candidate passes FILE-P and EXECUTABLE-P. A name the filesystem has no
   entry for (wildcard characters included) is NIL."
  (dolist (n (%which-names name (%pathext filesystem pathext)))
    (let ((candidate (if base
                         (join base n)
                         (ensure-path n :filesystem filesystem))))
      (when (and (file-p candidate) (executable-p candidate))
        (return candidate)))))

(defun which (name &key path (filesystem *filesystem*) (pathext :default))
  "First PATH entry that contains NAME (shutil.which). PATH is a string
   (`:` / `;` on Windows) or a list of directory designators. A candidate
   passes FILE-P and EXECUTABLE-P. PATHEXT: extensions to try. :DEFAULT is
   FS-PROGRAM-EXTENSIONS (on the local filesystem the PATHEXT variable on
   Windows, so \"node\" finds node.exe; NIL elsewhere). A NAME that already
   ends in one is tried as is first."
  (let* ((sep (if (uiop:os-windows-p) #\; #\:))
         (dirs (cond
                 ((null path)
                  (uiop:split-string (or (process-protocol:environment-variable "PATH") "") :separator (list sep)))
                 ((stringp path)
                  (uiop:split-string path :separator (list sep)))
                 ((listp path) path)
                 (t (error 'path-error :message (format nil "bad PATH ~s" path))))))
    (setf pathext (%pathext filesystem pathext))
    (dolist (dir dirs)
      (unless (or (null dir) (and (stringp dir) (zerop (length dir))))
        (let ((found (%program-file name :base (ensure-path dir :filesystem filesystem)
                                         :filesystem filesystem :pathext pathext)))
          (when found (return-from which found)))))))

(defun resolve-command-line (string &key syntax directory
                                      (filesystem *filesystem*) (pathext :default))
  "The argv list of the command line STRING. Words come from
   PROCESS-PROTOCOL:COMMAND-LINE-WORDS (SYNTAX omitted: its default); its
   TYPE-ERROR and COMMAND-LINE-SYNTAX-ERROR pass through. The program is found
   the way Windows CreateProcess finds an unquoted path holding spaces: the
   shortest run of leading unquoted words, as written in STRING, that names a
   program file by WHICH's test (PATHEXT as in WHICH) becomes argv[0], as
   written; the texts of the remaining words follow. A relative candidate is
   looked up under DIRECTORY (default: FILESYSTEM's CWD). A quoted first word,
   or no candidate found: the word texts. The search never signals."
  (let* ((words (if syntax
                    (process-protocol:command-line-words string :syntax syntax)
                    (process-protocol:command-line-words string)))
         (texts (mapcar #'process-protocol:command-line-word-text words)))
    (when (and words
               (not (process-protocol:command-line-word-quoted-p (first words))))
      (setf pathext (%pathext filesystem pathext))
      (let ((base (ensure-path (or directory (cwd :filesystem filesystem))
                               :filesystem filesystem :directory t))
            (start (process-protocol:command-line-word-start (first words))))
        (loop for k from 0
              for word in words
              while (not (process-protocol:command-line-word-quoted-p word))
              do (let ((text (subseq string start
                                     (process-protocol:command-line-word-end word))))
                   (when (%program-file text
                                        :base (unless (absolute-p
                                                       (ensure-path text :filesystem filesystem))
                                                base)
                                        :filesystem filesystem :pathext pathext)
                     (return-from resolve-command-line
                       (cons text (nthcdr (1+ k) texts))))))))
    texts))

(define-path-operation create-symlink fs-create-symlink (target)
  :returns :path :same-filesystem (target)
  :documentation "Make the path DESIGNATOR a symbolic link to TARGET (see FS-CREATE-SYMLINK).")

(define-path-operation read-symlink fs-read-symlink () :returns :path)

(defun %make-temp (filesystem directory prefix suffix kind)
  "A new temp KIND (:FILE / :DIRECTORY) made by this call: names from
FS-MAKE-TEMP until %FS-CREATE-TEMP makes one (#90)."
  (loop repeat 100
        for pn = (fs-make-temp filesystem :directory directory :prefix prefix :suffix suffix)
        when (fs-create-exclusive filesystem pn kind)
          return (if (eq kind :directory) (fs-parse filesystem pn :directory t) pn)
        finally (error 'path-error :filesystem filesystem :path directory
                                   :message "no free temp name")))

(defun make-temp-file (&key directory (prefix "cl-stack-") (suffix ".tmp")
                         (filesystem *filesystem*))
  "A new empty file, made by this call and never an existing one: mode 0600
on the local filesystem (mkstemp)."
  (%wrap filesystem (%make-temp filesystem (when directory (%pn directory))
                                prefix suffix :file)))

(defun make-temp-directory (&key directory (prefix "cl-stack-") (filesystem *filesystem*))
  "A new empty directory, made by this call and never an existing one: mode
0700 on the local filesystem (mkdtemp)."
  (%wrap filesystem (%make-temp filesystem (when directory (%pn directory))
                                prefix "" :directory)))

(defmacro with-temp-file ((var &rest keys) &body body)
  "Bind VAR to a new temp file; unlink it on unwind."
  `(let ((,var (make-temp-file ,@keys)))
     (unwind-protect (progn ,@body)
       ;; Cleanup only: a failed unlink must not replace BODY's own error.
       (ignore-errors (unlink ,var :missing-ok t)))))

(defmacro with-temp-directory ((var &rest keys) &body body)
  "Bind VAR to a new temp directory; rmtree it on unwind."
  `(let ((,var (make-temp-directory ,@keys)))
     (unwind-protect (progn ,@body)
       ;; Cleanup only: a failed rmtree must not replace BODY's own error.
       (ignore-errors (rmtree ,var :missing-ok t)))))

(define-path-operation read-bytes fs-read-bytes () :restarts t)

(defun write-bytes (designator bytes &key append atomic expected-hash mode)
  "Write BYTES to DESIGNATOR. ATOMIC, EXPECTED-HASH or MODE go through
FS-WRITE-ATOMIC (MODE: its permission bits) and return (values path hash
written-p); APPEND cannot be combined with them."
  (when (and append (or atomic expected-hash mode))
    (error "WRITE-BYTES: :APPEND cannot be combined with :ATOMIC, :EXPECTED-HASH or :MODE"))
  (with-path-restarts
    (let* ((p (ensure-path designator))
           (fs (path-filesystem p)))
      (if (or atomic expected-hash mode)
          (multiple-value-bind (pn hash written-p)
              (fs-write-atomic fs (path-pathname p) bytes :expected-hash expected-hash
                                                         :mode mode)
            (values (%wrap fs pn) hash written-p))
          (%wrap fs (fs-write-bytes fs (path-pathname p) bytes :append append))))))

(defun read-text (designator &key (encoding :utf-8) (errors :strict))
  "Text of DESIGNATOR in ENCODING (any encoding-protocol charset; an unknown
one signals ENCODING-PROTOCOL:ENCODING-UNKNOWN-ENCODING). UTF-8 with ERRORS
:STRICT (the default) signals UTF8-DECODING-ERROR on ill-formed input, with
the restarts USE-VALUE and CONTINUE (see UTF8-DECODE-STRICT); :REPLACE decodes
each ill-formed sequence as U+FFFD."
  (check-type errors (member :strict :replace))
  (let ((octets (read-bytes designator)))
    (cond ((not (eq (encoding-protocol:normalize-encoding encoding) :utf-8))
           (encoding-protocol:decode octets :encoding encoding))
          ((eq errors :strict) (utf8-decode-strict octets))
          (t (utf8-decode octets)))))

(defun write-text (designator text &key (encoding :utf-8) append atomic expected-hash)
  "Write TEXT to DESIGNATOR in ENCODING (any encoding-protocol charset; an
unknown one signals ENCODING-PROTOCOL:ENCODING-UNKNOWN-ENCODING)."
  (write-bytes designator
               (if (eq (encoding-protocol:normalize-encoding encoding) :utf-8)
                   (utf8-encode text)
                   (encoding-protocol:encode text :encoding encoding))
               :append append :atomic atomic :expected-hash expected-hash))
