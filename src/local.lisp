(in-package #:cl-stack-pathlib)

(defclass local-filesystem (filesystem)
  ()
  (:default-initargs :name "file"))

(defun make-local-filesystem ()
  (make-instance 'local-filesystem))

;;; ECL has no lstat/readlink/symlink bindings in EXT/SI. A :CSTRING argument
;;; only passes base characters, so names go through %ECL-C (UTF-8 octets as a
;;; base-string, the bytes OPEN uses for the same name) and readlink's result
;;; comes back through %ECL-LISP.
#+(and ecl unix)
(progn
  (ffi:clines "#include <unistd.h>" "#include <limits.h>"
              "#include <stdio.h>" "#include <sys/types.h>" "#include <sys/stat.h>"
              "#include <errno.h>" "#include <fcntl.h>")
  (defun %ecl-c (string)
    "STRING as a base-string holding its UTF-8 octets, one per character."
    (map 'base-string #'code-char (ext:string-to-octets string :external-format :utf-8)))
  (defun %ecl-lisp (base-string)
    "Inverse of %ECL-C."
    (ext:octets-to-string (map '(vector (unsigned-byte 8)) #'char-code base-string)
                          :external-format :utf-8))
  (defun %ecl-rename (from to)
    (let ((from (%ecl-c from)) (to (%ecl-c to)))
      (ffi:c-inline (from to) (:cstring :cstring) :bool "rename(#0, #1) == 0" :one-liner t)))
  (defun %ecl-chmod (namestring mode)
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring mode) (:cstring :int) :bool
                    "chmod(#0, (mode_t)#1) == 0" :one-liner t)))
  (defun %ecl-stat-mode (namestring follow)
    "st_mode of NAMESTRING (stat, or lstat when FOLLOW is NIL), or -errno."
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring follow) (:cstring :bool) :int
        "{ struct stat st; int r = (#1) ? stat(#0, &st) : lstat(#0, &st);
           @(return) = (r == 0) ? (int)st.st_mode : -errno; }")))
  (defun %ecl-file-identity (namestring follow)
    "(st_dev st_ino) of NAMESTRING (stat, or lstat when FOLLOW is NIL), or -errno."
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring follow) (:cstring :bool) :object
        "{ struct stat st; int r = (#1) ? stat(#0, &st) : lstat(#0, &st);
           @(return) = (r == 0)
             ? ecl_cons(ecl_make_unsigned_integer((cl_index)st.st_dev),
                        ecl_cons(ecl_make_unsigned_integer((cl_index)st.st_ino), ECL_NIL))
             : ecl_make_fixnum(-errno); }")))
  (defun %ecl-open-exclusive (namestring mode)
    "open(2) NAMESTRING with O_CREAT|O_EXCL|O_WRONLY and MODE: the fd, or -errno."
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring mode) (:cstring :int) :int
        "{ int fd = open(#0, O_CREAT | O_EXCL | O_WRONLY, (mode_t)#1);
           @(return) = (fd >= 0) ? fd : -errno; }")))
  (defun %ecl-open-literal (pn direction if-exists)
    (let* ((name (%ecl-c (%native pn)))
           (mode (if (eq direction :input) 0 (ecase if-exists (:supersede 1) (:append 2))))
           (fd (ffi:c-inline (name mode) (:cstring :int) :int
                             "open(#0, #1 == 0 ? O_RDONLY : O_WRONLY | O_CREAT | (#1 == 1 ? O_TRUNC : O_APPEND), 0666)"
                             :one-liner t)))
      (when (minusp fd) (error 'file-error :pathname pn))
      (ext:make-stream-from-fd fd direction :element-type '(unsigned-byte 8) :buffering :full)))
  (defun %ecl-umask (mask)
    (ffi:c-inline (mask) (:int) :int "(int)umask((mode_t)#0)" :one-liner t))
  (defun %ecl-eloop ()
    (ffi:c-inline () () :int "ELOOP" :one-liner t))
  (defun %ecl-access-p (namestring mode)
    "access(2) of NAMESTRING for MODE (R_OK 4, W_OK 2, X_OK 1, or'ed)."
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring mode) (:cstring :int) :bool "access(#0, #1) == 0" :one-liner t)))
  (defun %ecl-mkdir (namestring mode)
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring mode) (:cstring :int) :bool
                    "mkdir(#0, (mode_t)#1) == 0" :one-liner t)))
  (defun %ecl-unlink (namestring)
    (let ((namestring (%ecl-c namestring)))
      (ffi:c-inline (namestring) (:cstring) :bool "unlink(#0) == 0" :one-liner t)))
  (defun %ecl-symlink (target link)
    (let ((target (%ecl-c target)) (link (%ecl-c link)))
      (ffi:c-inline (target link) (:cstring :cstring) :bool "symlink(#0, #1) == 0" :one-liner t)))
  (defun %ecl-readlink (namestring)
    (let* ((namestring (%ecl-c namestring))
           (raw (ffi:c-inline (namestring) (:cstring) :object
                  "{ char buf[PATH_MAX]; ssize_t n = readlink(#0, buf, sizeof(buf) - 1);
                     if (n < 0) @(return) = ECL_NIL;
                     else { buf[n] = 0; @(return) = ecl_make_simple_base_string(buf, n); } }")))
      (and raw (%ecl-lisp raw)))))

(defun %native (pathname)
  "OS namestring of PATHNAME. CCL rejects literal * and ? as wildcards."
  #+(and ccl unix)
  (when (wild-pathname-p pathname)
    (return-from %native (%pathname-as-posix pathname)))
  (uiop:native-namestring pathname))

(defun %entry-pathname (dir name directory-p)
  "DIR/NAME as a pathname built from components (a directory form when
DIRECTORY-P): NAME is split at its last dot, a leading dot kept in the name.
No namestring parser is involved, so .gitignore stays one name (CCL's parser
reads it as type \"gitignore\")."
  (if directory-p
      (make-pathname :directory (append (pathname-directory dir) (list name))
                     :name nil :type nil :version nil :defaults dir)
      (let ((dot (position #\. name :from-end t)))
        (if (and dot (plusp dot))
            (make-pathname :name (subseq name 0 dot) :type (subseq name (1+ dot))
                           :version nil :defaults dir)
            (make-pathname :name name :type nil :version nil :defaults dir)))))

;;; CCL has no exported lstat/readlink/symlink. Names go to libc through
;;; WITH-FILENAME-CSTRS (UTF-8, the bytes OPEN uses); stat(2) through
;;; CCL::%STAT, the call CCL's own PROBE-FILE makes.
#+(and ccl unix)
(progn
  (defmacro %ccl-os-constant (expression)
    "The value of EXPRESSION, a string with #$ constants in it. A string, so
other Lisps never see that reader macro; read when this file is compiled, so
loading the fasl needs no interface database."
    (eval (read-from-string expression)))
  (defconstant +ccl-eloop+ (%ccl-os-constant "#$ELOOP"))
  (defun %ccl-stat-errno (namestring follow)
    "errno of stat(2) (lstat(2) when FOLLOW is NIL) on NAMESTRING; 0 when it succeeds."
    (ccl:with-filename-cstrs ((p namestring))
      (ccl:%stack-block ((buf 1024))
                        (if (zerop (if follow
                                       (ccl:external-call "stat" :address p :address buf :signed-fullword)
                                       (ccl:external-call "lstat" :address p :address buf :signed-fullword)))
                            0
                            (- (ccl::%get-errno))))))
  (defun %ccl-stat (namestring follow)
    "(values st_mode size mtime-universal ino dev) of NAMESTRING (lstat when
FOLLOW is NIL); on failure (values NIL :LOOP) or (values NIL :MISSING)."
    (multiple-value-bind (ok mode size mtime inode uid blksize rmtime gid dev)
        (ccl::%stat namestring (not follow))
      (declare (ignore uid blksize rmtime gid))
      (if ok
          (values mode size (+ mtime 2208988800) inode dev)
          (values nil (if (eql (%ccl-stat-errno namestring follow) +ccl-eloop+)
                          :loop
                          :missing)))))
  (defun %ccl-symlink (target link)
    (ccl:with-filename-cstrs ((tg target) (ln link))
      (zerop (ccl:external-call "symlink" :address tg :address ln :signed-fullword))))
  (defun %ccl-readlink (namestring)
    "Target of the link NAMESTRING as written, or NIL."
    (ccl:with-filename-cstrs ((p namestring))
      (ccl:%stack-block ((buf 4097))
                        (let ((n (ccl:external-call "readlink" :address p :address buf
                                                               :unsigned-doubleword 4096 :signed-doubleword)))
                          (when (>= n 0)
                            (setf (ccl:%get-unsigned-byte buf n) 0)
                            (ccl:get-foreign-namestring buf))))))
  (defun %ccl-chmod (namestring mode)
    (ccl:with-filename-cstrs ((p namestring))
      (zerop (ccl:external-call "chmod" :address p :unsigned-fullword mode :signed-fullword))))
  (defun %ccl-umask (mask)
    (logand #o7777 (ccl:external-call "umask" :unsigned-fullword mask :unsigned-fullword)))
  (defun %ccl-mkdir (namestring mode)
    (ccl:with-filename-cstrs ((p namestring))
      (zerop (ccl:external-call "mkdir" :address p :unsigned-fullword mode :signed-fullword))))
  (defun %ccl-access-p (namestring mode)
    "access(2) of NAMESTRING for MODE: 1 = X_OK, 4 = R_OK on every unix."
    (ccl:with-filename-cstrs ((p namestring))
      (zerop (ccl:external-call "access" :address p :signed-fullword mode :signed-fullword))))
  (defun %ccl-rename (from to)
    (ccl:with-filename-cstrs ((f from) (tt to))
      (zerop (ccl:external-call "rename" :address f :address tt :signed-fullword))))
  (defun %ccl-truncate (namestring length)
    (ccl:with-filename-cstrs ((p namestring))
      (zerop (ccl:external-call "truncate" :address p :signed-doubleword length
                                           :signed-fullword))))
  (defun %ccl-entries (dir)
    "Entries of the directory DIR from readdir(3), as %POSIX-ENTRIES."
    (let* ((ns (%native dir))
           (handle (ccl::%open-dir ns))
           (files '())
           (dirs '()))
      (when handle
        (unwind-protect
             (loop for name = (ccl::%read-dir handle)
                   while name
                   do (unless (member name '("." "..") :test #'string=)
                        (let* ((full (concatenate 'string (string-right-trim "/" ns) "/" name))
                               (mode (%ccl-stat full t)))
                          (if (eq (%mode-kind mode) :directory)
                              (push (%entry-pathname dir name t) dirs)
                              (push (%entry-pathname dir name nil) files)))))
          (ccl::close-dir handle)))
      (flet ((by-name (list) (sort list #'string< :key #'namestring)))
        (values (by-name files) (by-name dirs))))))

;;; ABCL: the local backend's OS calls through java.nio.file (Files, unix:*
;;; attributes). A Java exception becomes a reason: :MISSING, :LOOP, or NIL
;;; when the JVM has no such view (unix:mode on Windows).
#+abcl
(progn
  (defun %abcl-path (namestring)
    "java.nio.file.Path of NAMESTRING, kept relative when it is relative."
    (java:jcall "toPath" (java:jnew "java.io.File" namestring)))
  (defun %abcl-link-options (follow)
    (if follow
        (java:jnew-array "java.nio.file.LinkOption" 0)
        (java:jnew-array-from-list
         "java.nio.file.LinkOption"
         (list (java:jfield "java.nio.file.LinkOption" "NOFOLLOW_LINKS")))))
  (defun %abcl-failure-reason (e)
    (let ((cause (java:java-exception-cause e)))
      (cond ((or (java:jinstance-of-p cause "java.lang.UnsupportedOperationException")
                 (java:jinstance-of-p cause "java.lang.IllegalArgumentException"))
             nil)
            ((search "symbolic links" (or (ignore-errors (java:jcall "getMessage" cause)) ""))
             :loop)
            (t :missing))))
  (defun %abcl-stat (namestring follow)
    "(values st_mode size mtime-universal) of NAMESTRING (the link itself when
FOLLOW is NIL), or (values NIL reason)."
    (handler-case
        (let* ((path (%abcl-path namestring))
               (options (%abcl-link-options follow))
               (mode (java:jstatic "getAttribute" "java.nio.file.Files" path "unix:mode" options))
               (size (java:jstatic "getAttribute" "java.nio.file.Files" path "size" options))
               (millis (java:jcall "toMillis"
                                   (java:jstatic "getAttribute" "java.nio.file.Files"
                                                 path "lastModifiedTime" options))))
          ;; Unix epoch milliseconds → universal time.
          (values mode size (+ (floor millis 1000) 2208988800)))
      (java:java-exception (e) (values nil (%abcl-failure-reason e)))))
  (defun %abcl-symlink-p (namestring)
    (java:jstatic "isSymbolicLink" "java.nio.file.Files" (%abcl-path namestring)))
  (defun %abcl-symlink (target link)
    "Make LINK point at TARGET, as written. T, or NIL when it fails."
    (handler-case
        (progn (java:jstatic "createSymbolicLink" "java.nio.file.Files"
                             (%abcl-path link) (%abcl-path target)
                             (java:jnew-array "java.nio.file.attribute.FileAttribute" 0))
          t)
      (java:java-exception () nil)))
  (defun %abcl-readlink (namestring)
    "Target of the link NAMESTRING as written, or NIL."
    (handler-case
        (java:jcall (java:jmethod "java.lang.Object" "toString")
                    (java:jstatic "readSymbolicLink" "java.nio.file.Files"
                                  (%abcl-path namestring)))
      (java:java-exception () nil)))
  (defun %abcl-chmod (namestring mode)
    (handler-case
        (progn (java:jstatic "setAttribute" "java.nio.file.Files" (%abcl-path namestring)
                             "unix:mode" (java:jnew "java.lang.Integer" mode)
                             (%abcl-link-options t))
          t)
      (java:java-exception () nil)))
  (defun %abcl-executable-p (namestring)
    (java:jstatic "isExecutable" "java.nio.file.Files" (%abcl-path namestring)))
  (defun %abcl-rename (from to)
    "Files.move with ATOMIC_MOVE: rename(2), replacing TO. T, or NIL."
    (handler-case
        (progn (java:jstatic "move" "java.nio.file.Files" (%abcl-path from) (%abcl-path to)
                             (java:jnew-array-from-list
                              "java.nio.file.CopyOption"
                              (list (java:jfield "java.nio.file.StandardCopyOption"
                                                 "ATOMIC_MOVE"))))
          t)
      (java:java-exception () nil)))
  (defun %abcl-entries (dir)
    "Entries of the directory DIR from a DirectoryStream, as %POSIX-ENTRIES.
Methods are looked up on the public interfaces: the JDK's implementation
classes (sun.nio.fs.UnixPath, ...) are not open to reflection."
    (let ((files '())
          (dirs '())
          (stream (java:jstatic "newDirectoryStream" "java.nio.file.Files"
                                (%abcl-path (uiop:native-namestring dir))))
          (iterator (java:jmethod "java.lang.Iterable" "iterator"))
          (has-next (java:jmethod "java.util.Iterator" "hasNext"))
          (next (java:jmethod "java.util.Iterator" "next"))
          (file-name (java:jmethod "java.nio.file.Path" "getFileName"))
          (to-string (java:jmethod "java.lang.Object" "toString")))
      (unwind-protect
           (let ((it (java:jcall iterator stream)))
             (loop while (java:jcall has-next it)
                   do (let* ((entry (java:jcall next it))
                             (name (java:jcall to-string (java:jcall file-name entry))))
                        (if (java:jstatic "isDirectory" "java.nio.file.Files" entry
                                          (%abcl-link-options t))
                            (push (%entry-pathname dir name t) dirs)
                            (push (%entry-pathname dir name nil) files)))))
        (java:jcall (java:jmethod "java.io.Closeable" "close") stream))
      (flet ((by-name (list) (sort list #'string< :key #'namestring)))
        (values (by-name files) (by-name dirs))))))

(defmethod fs-absolute-p ((fs local-filesystem) pathname)
  (let ((pn (fs-parse fs pathname)))
    (and (uiop:absolute-pathname-p pn)
         (or (not (uiop:os-windows-p)) (%pathname-drive-p pn)))))

(defmethod fs-absolute ((fs local-filesystem) pathname &key (defaults (uiop:getcwd)))
  (let* ((pn (fs-parse fs pathname))
         (base (%ensure-directory-pathname (fs-parse fs defaults)))
         (abs (if (uiop:absolute-pathname-p pn) pn (uiop:merge-pathnames* pn base))))
    (if (or (fs-absolute-p fs abs) (not (uiop:os-windows-p)))
        abs
        ;; The drive of DEFAULTS, or the current one.
        (make-pathname :device (pathname-device (if (%pathname-drive-p base) base (uiop:getcwd)))
                       :defaults abs))))

(defmethod fs-resolve ((fs local-filesystem) pathname &key (strict t))
  "Resolve to a physical path. STRICT signals if the leaf does not exist.
UIOP TRUENAMIZE alone is not enough — it succeeds for missing leaves."
  (let* ((abs (fs-absolute fs pathname))
         (true (uiop:probe-file* abs :truename t)))
    (cond (true true)
          (strict
           (%restart-path-not-found fs abs
                                    :message "path does not exist"
                                    :allow-create-file t
                                    :allow-create-directory t
                                    :allow-ignore nil))
          (t (or (handler-case (uiop:truenamize abs)
                   (file-error () abs)) abs)))))

(defun %passwd-home (username)
  (with-open-file (in "/etc/passwd" :if-does-not-exist nil)
    (loop for line = (read-line in nil nil) while line
          do (let ((parts (uiop:split-string line :separator ":")))
               (when (and (>= (length parts) 7) (string= username (first parts)))
                 (return (uiop:parse-native-namestring (nth 5 parts))))))))

(defun %expand-tilde-string (s)
  (cond ((= (length s) 1) (user-homedir-pathname))
        ((char= (char s 1) #\/) (merge-pathnames (subseq s 2) (user-homedir-pathname)))
        (t (let* ((slash (position #\/ s :start 1))
                  (username (subseq s 1 slash))
                  (rest (if slash (subseq s slash) ""))
                  (home (%passwd-home username)))
             (if home
                 (merge-pathnames rest home)
                 (uiop:parse-native-namestring s))))))

(defmethod fs-expanduser ((fs local-filesystem) pathname)
  (let* ((pn (fs-parse fs pathname))
         (s (namestring pn)))
    (if (and (plusp (length s)) (char= (char s 0) #\~))
        (fs-parse fs (uiop:parse-native-namestring (uiop:native-namestring (%expand-tilde-string s))))
        pn)))

;;; stat(2) where there is a binding: a dangling link or a link cycle is
;;; absent. SBCL's PROBE-FILE (under UIOP:FILE-EXISTS-P) falls back to lstat(2)
;;; and finds both, so it only answers when there is no binding.

(defmethod fs-exists-p ((fs local-filesystem) pathname)
  (multiple-value-bind (type reason) (%local-follow-mode fs pathname)
    (cond (type t)
          (reason nil)
          (t (let ((pn (fs-parse fs pathname)))
               (and (or (uiop:file-exists-p pn) (uiop:directory-exists-p pn)) t))))))

(defmethod fs-file-p ((fs local-filesystem) pathname)
  (multiple-value-bind (type reason) (%local-follow-mode fs pathname)
    (cond (type (= type +s-ifreg+))
          (reason nil)
          (t (and (uiop:file-exists-p (fs-parse fs pathname)) t)))))

(defmethod fs-directory-p ((fs local-filesystem) pathname)
  (multiple-value-bind (type reason) (%local-follow-mode fs pathname)
    (cond (type (= type +s-ifdir+))
          (reason nil)
          (t (and (uiop:directory-exists-p (fs-parse fs pathname)) t)))))

(defun %link-namestring (fs pathname)
  "Native namestring of PATHNAME in file form: a directory pathname such as
dir/link/ loses its trailing slash, so lstat(2) sees the link itself rather
than the directory it points at."
  (let ((s (%native (fs-parse fs pathname))))
    (if (and (> (length s) 1) (member (char s (1- (length s))) '(#\/ #+win32 #\\)))
        (subseq s 0 (1- (length s)))
        s)))

#+(and sbcl win32)
(defun %win32-link-p (namestring)
  "T when NAMESTRING is a symlink, a junction or another reparse point that stands
for another name; a cloud or deduplicated file is none (#164). Win32 sb-posix has
no S-ISLNK, and SBCL's own file-kind probe never answers :SYMLINK there. Looked
up at run time, so no undefined-function warning."
  (let ((get (find-symbol "GET-FILE-ATTRIBUTES" "SB-WIN32")))
    (when (and get (fboundp get))
      (let ((attrs (ignore-errors (funcall get namestring))))
        (and (integerp attrs)
             (/= attrs -1)
             (/= attrs #xFFFFFFFF)
             (logtest attrs #x400)
             (values (%win-kind namestring)))))))

(defmethod fs-symlink-p ((fs local-filesystem) pathname)
  #+(and sbcl win32)
  (%win32-link-p (%link-namestring fs pathname))
  #+(and sbcl (not win32))
  (handler-case
      (let ((stat (sb-posix:lstat (%link-namestring fs pathname))))
        (sb-posix:s-islnk (sb-posix:stat-mode stat)))
    ;; Missing, or no native namestring (a wild pathname): no link there.
    ((or sb-posix:syscall-error file-error) () nil))
  #+(and ecl unix)
  (let ((mode (%ecl-stat-mode (%link-namestring fs pathname) nil)))
    (eq (%mode-kind mode) :symlink))
  #+(and ecl (not unix))
  (eq (ignore-errors (ext:file-kind (%link-namestring fs pathname) nil)) :link)
  #+(and ccl unix)
  (let ((mode (ignore-errors (%ccl-stat (%link-namestring fs pathname) nil))))
    (eq (%mode-kind mode) :symlink))
  #+cl-stack-pathlib-miser
  (let ((mode (handler-case (%miser-stat (%link-namestring fs pathname) nil)
                ;; No native namestring (a wild pathname): no link there.
                (file-error () nil))))
    (eq (%mode-kind mode) :symlink))
  #+abcl
  (and (ignore-errors (%abcl-symlink-p (%link-namestring fs pathname))) t)
  #-(or sbcl ecl (and ccl unix) cl-stack-pathlib-miser abcl) nil)

(defun %access-p (namestring mode)
  "May this process access NAMESTRING for MODE (R_OK 4, W_OK 2, X_OK 1,
or'ed)? access(2) on unix, java.nio Files on ABCL; :UNKNOWN elsewhere.
Never opens the file: a FIFO or device answers at once."
  #+(and sbcl unix)
  (handler-case (progn (sb-posix:access namestring mode) t)
    (sb-posix:syscall-error () nil))
  #+(and ecl unix)
  (%ecl-access-p namestring mode)
  #+(and ccl unix)
  (%ccl-access-p namestring mode)
  #+cl-stack-pathlib-miser
  (%miser-access-p namestring mode)
  #+abcl
  (handler-case
      (let ((p (%abcl-path namestring)))
        (and (or (not (logtest mode 4)) (java:jstatic "isReadable" "java.nio.file.Files" p))
             (or (not (logtest mode 2)) (java:jstatic "isWritable" "java.nio.file.Files" p))
             (or (not (logtest mode 1)) (java:jstatic "isExecutable" "java.nio.file.Files" p))
             t))
    (java:java-exception () nil))
  #-(or (and sbcl unix) (and ecl unix) (and ccl unix) cl-stack-pathlib-miser abcl)
  (progn namestring mode :unknown))

(defmethod fs-readable-p ((fs local-filesystem) pathname)
  (let ((answer (%access-p (%native (fs-parse fs pathname)) 4)))
    (if (eq answer :unknown)
        (handler-case (progn (close (%open-input fs (fs-parse fs pathname))) t)
          (path-error () nil))
        answer)))

(defun %writable-by-probe (fs pn)
  "FS-WRITABLE-P where access(2) is not available (Windows): open PN for
append, or, when missing, create and delete a temp file in its parent."
  (or (handler-case
          (with-open-file (s pn :direction :output :if-exists :append :if-does-not-exist nil)
            (and s t))
        (file-error () nil))
      (let ((parent (fs-parent fs pn)))
        (and (fs-directory-p fs parent)
             (handler-case
                 (let ((tmp (merge-pathnames (format nil ".cl-stack-pathlib-~36R"
                                                     (%temp-random (expt 36 8)))
                                             parent)))
                   (unwind-protect
                        (progn (with-open-file (s tmp :direction :output :if-exists :error
                                                      :if-does-not-exist :create))
                          t)
                     (when (probe-file tmp) (delete-file tmp))))
               (file-error () nil))))))

(defmethod fs-writable-p ((fs local-filesystem) pathname)
  "True when PATHNAME may be written, or, when it is missing, created in its
parent directory (write and search permission there). Writes nothing."
  (let* ((pn (fs-parse fs pathname))
         (answer (if (or (fs-exists-p fs pn) (fs-symlink-p fs pn))
                     (%access-p (%native pn) 2)
                     (let ((parent (fs-parent fs pn)))
                       (and (fs-directory-p fs parent)
                            (%access-p (%native parent) 3))))))
    (if (eq answer :unknown)
        (%writable-by-probe fs pn)
        answer)))

(defun %windows-program-name-p (namestring)
  "Does NAMESTRING end in an extension the Windows C runtime's stat marks
executable (.exe .com .cmd .bat, any case)?"
  (let ((dot (position #\. namestring :from-end t)))
    (and dot
         (member (subseq namestring (1+ dot)) '("exe" "com" "cmd" "bat") :test #'string-equal)
         t)))

(defmethod fs-executable-p ((fs local-filesystem) pathname)
  (let ((answer (%access-p (%native (fs-parse fs pathname)) 1)))
    (if (eq answer :unknown)
        #+sbcl                          ; Windows: the owner execute bit of stat
        (handler-case
            (let ((mode (sb-posix:stat-mode (sb-posix:stat (%native (fs-parse fs pathname))))))
              (plusp (logand mode sb-posix:s-ixusr)))
          (sb-posix:syscall-error () nil))
        ;; #139: a Lisp with no call of its own (Miser, CCL on Windows).
        ;; Windows has no execute bit; answer as its C runtime's stat does.
        #-sbcl (and (uiop:os-windows-p)
                    (%windows-program-name-p (%native (fs-parse fs pathname)))
                    (fs-file-p fs pathname))
        answer)))

(defun %default-pathext ()
  "PATHEXT entries on Windows (default .COM;.EXE;.BAT;.CMD), NIL elsewhere."
  (when (uiop:os-windows-p)
    (remove "" (uiop:split-string (or (process-protocol:environment-variable "PATHEXT") ".COM;.EXE;.BAT;.CMD")
                                  :separator '(#\;))
            :test #'string=)))

(defmethod fs-program-extensions ((fs local-filesystem))
  (%default-pathext))

(defmethod fs-file-size ((fs local-filesystem) pathname)
  "Bytes in the file PATHNAME (a final link is followed). A directory is 0
on every backend, as its STAT :size (#33)."
  (%local-target-or-error fs pathname)
  (when (fs-directory-p fs pathname)
    (return-from fs-file-size 0))
  (with-open-stream (s (%open-input fs (fs-parse fs pathname)))
    (file-length s)))

(defmethod fs-last-modified ((fs local-filesystem) pathname)
  (%local-target-or-error fs pathname)
  (file-write-date (fs-parse fs pathname)))

#+ecl
(defun %ecl-directory-link-p (pathname)
  "True when the file-form PATHNAME is a symlink to a directory."
  #+unix
  (let* ((ns (uiop:native-namestring pathname))
         (lmode (%ecl-stat-mode ns nil))
         (mode (%ecl-stat-mode ns t)))
    (and (eq (%mode-kind lmode) :symlink)
         (eq (%mode-kind mode) :directory)))
  #-unix (progn pathname nil))

#+ecl
(defun %ecl-file-entries (dir)
  "Non-directory entries of DIR as DIR/name, links unresolved."
  (loop for e in (directory (merge-pathnames uiop:*wild-file-for-directory* dir)
                            :resolve-symlinks nil)
        unless (uiop:directory-pathname-p e)
          collect (make-pathname :name (pathname-name e) :type (pathname-type e)
                                 :version nil :defaults dir)))

#+(and sbcl (not win32))
(defun %posix-entries (dir)
  "Entries of the directory DIR from readdir(3), names as given (no link is
resolved, so a dangling one is listed: #41). (values files subdirectories):
files as DIR/name, subdirectories as DIR/name/. A link to a directory is a
subdirectory; any other entry, a dangling link included, is a file."
  (let ((ns (uiop:native-namestring dir))
        (files '())
        (dirs '()))
    (let ((handle (sb-posix:opendir ns)))
      (unwind-protect
           (loop for ent = (sb-posix:readdir handle)
                 until (sb-alien:null-alien ent)
                 do (let ((name (sb-posix:dirent-name ent)))
                      (unless (member name '("." "..") :test #'string=)
                        (let* ((full (concatenate 'string (string-right-trim "/" ns) "/" name))
                               (mode (handler-case (sb-posix:stat-mode (sb-posix:stat full))
                                       (sb-posix:syscall-error () nil))))
                          (if (eq (%mode-kind mode) :directory)
                              (push (%ensure-directory-pathname
                                     (uiop:parse-native-namestring full))
                                    dirs)
                              (push (uiop:parse-native-namestring full) files))))))
        (sb-posix:closedir handle)))
    (flet ((by-name (list) (sort list #'string< :key #'namestring)))
      (values (by-name files) (by-name dirs)))))

#+(and sbcl win32)
(defun %win32-entries (dir)
  "Entries of the directory DIR, as %POSIX-ENTRIES: one FindFirstFileW /
FindNextFileW pass, whose data has each entry's attributes, so no entry is
probed again (UIOP:DIRECTORY-FILES costs ~0.13 ms per entry there: #44). A
reparse point to a directory is a subdirectory. Looked up at run time; without
SBCL's iterator, UIOP."
  (let ((iterate (find-symbol "NATIVE-CALL-WITH-DIRECTORY-ITERATOR" "SB-WIN32")))
    (if (not (and iterate (fboundp iterate)))
        (values (uiop:directory-files dir) (uiop:subdirectories dir))
        (let* ((ns (uiop:native-namestring dir))
               (ns (if (and (plusp (length ns))
                            (member (char ns (1- (length ns))) '(#\\ #\/)))
                       ns
                       (concatenate 'string ns "\\")))
               (files '())
               (dirs '()))
          (funcall iterate
                   (lambda (next)
                     (loop (multiple-value-bind (name kind) (funcall next)
                             (unless name (return))
                             (let ((full (uiop:parse-native-namestring
                                          (concatenate 'string ns name))))
                               (if (eq kind :directory)
                                   (push (%ensure-directory-pathname full) dirs)
                                   (push full files))))))
                   ns nil)
          (flet ((by-name (list) (sort list #'string< :key #'namestring)))
            (values (by-name files) (by-name dirs)))))))

(defun %local-files (dir)
  "Non-directory entries of the directory DIR, as DIR/name. A symlink is
listed under its own name, never as its target, dangling ones included
(#41): SBCL's DIRECTORY drops a link it cannot resolve, so unix SBCL (and
CCL, ABCL, Miser) read the directory itself (%POSIX-ENTRIES). ECL's
UIOP:DIRECTORY-FILES resolves links (a link to real.txt shows up as a second
real.txt), so ECL asks DIRECTORY not to, and rebuilds each entry on DIR
(ECL's DIRECTORY returns DIR's truename, /private/var/... for /var/... on
macOS). A link to a directory is a subdirectory (see %LOCAL-SUBDIRECTORIES)."
  #+ecl
  (remove-if #'%ecl-directory-link-p (%ecl-file-entries dir))
  #+(and sbcl (not win32))
  (values (%posix-entries dir))
  #+(and sbcl win32)
  (values (%win32-entries dir))
  #+(and ccl unix)
  (values (%ccl-entries dir))
  #+cl-stack-pathlib-miser
  (values (%miser-entries dir))
  #+abcl
  (values (%abcl-entries dir))
  #-(or ecl sbcl (and ccl unix) cl-stack-pathlib-miser abcl)
  (uiop:directory-files dir))

(defun %local-subdirectories (dir)
  "Subdirectories of the directory DIR, as DIR/name/ (see %LOCAL-FILES),
symlinks to directories included."
  #+ecl
  (flet ((sub (name)
           (merge-pathnames (make-pathname :directory (list :relative name)
                                           :name nil :type nil :version nil)
                            dir)))
    (remove-duplicates
     (append
      (loop for e in (directory (merge-pathnames (make-pathname :directory '(:relative :wild)) dir)
                                :resolve-symlinks nil)
            collect (sub (car (last (pathname-directory e)))))
      (loop for f in (%ecl-file-entries dir)
            when (%ecl-directory-link-p f)
              collect (sub (%file-namestring* f))))
     :test #'equal :from-end t))
  #+(and sbcl (not win32))
  (nth-value 1 (%posix-entries dir))
  #+(and sbcl win32)
  (nth-value 1 (%win32-entries dir))
  #+(and ccl unix)
  (nth-value 1 (%ccl-entries dir))
  #+cl-stack-pathlib-miser
  (nth-value 1 (%miser-entries dir))
  #+abcl
  (nth-value 1 (%abcl-entries dir))
  #-(or ecl sbcl (and ccl unix) cl-stack-pathlib-miser abcl)
  (uiop:subdirectories dir))

(defun %local-children (fs dir)
  "(values files subdirectories) of the directory DIR. An entry list the OS
refuses (permission denied, I/O error) is a PATH-ERROR with the OS condition
as CAUSE."
  (handler-case (values (%local-files dir) (%local-subdirectories dir))
    ((or file-error #+sbcl sb-posix:syscall-error #+abcl java:java-exception) (e)
      (error 'path-error :filesystem fs :path dir
                         :message "cannot read directory" :cause e))))

(defmethod fs-iterdir ((fs local-filesystem) pathname)
  (let ((dir (fs-parse fs pathname :directory t)))
    (unless (fs-directory-p fs dir)
      (error 'path-not-found :filesystem fs :path dir))
    (multiple-value-bind (files dirs) (%local-children fs dir)
      (append files dirs))))

(defmethod fs-list-directory ((fs local-filesystem) directory)
  (%local-children fs (%ensure-directory-pathname directory)))

#+abcl
(defun %abcl-mkdir (namestring mode)
  "Files.createDirectory of NAMESTRING, with MODE as its POSIX permissions on
unix (the umask applies). T, or NIL when it fails."
  (handler-case
      (progn
        (java:jstatic "createDirectory" "java.nio.file.Files" (%abcl-path namestring)
                      #+unix
                      (java:jnew-array-from-list
                       "java.nio.file.attribute.FileAttribute"
                       (list (java:jstatic "asFileAttribute"
                                           "java.nio.file.attribute.PosixFilePermissions"
                                           (java:jstatic "fromString"
                                                         "java.nio.file.attribute.PosixFilePermissions"
                                                         (coerce (loop for bit from 8 downto 0
                                                                       for ch across "rwxrwxrwx"
                                                                       collect (if (logbitp bit mode) ch #\-))
                                                                 'string)))))
                      #-unix
                      (java:jnew-array "java.nio.file.attribute.FileAttribute" 0))
        t)
    (java:java-exception () nil)))

(defun %local-mkdir (fs dir mode)
  "mkdir(2) of the directory DIR with permission bits MODE (less the umask),
the name as written (no wildcard escapes). T when it made DIR; NIL when it
could not (DIR exists, no permission, ...)."
  (let ((ns (%link-namestring fs dir)))
    #+sbcl
    (handler-case (progn (sb-posix:mkdir ns mode) t)
      (sb-posix:syscall-error () nil))
    #+(and ecl unix) (%ecl-mkdir ns mode)
    #+(and ecl (not unix)) (handler-case (progn (si:mkdir ns mode) t) (error () nil))
    #+(and ccl unix) (%ccl-mkdir ns mode)
    #+cl-stack-pathlib-miser (%miser-mkdir ns mode)
    #+abcl (%abcl-mkdir ns mode)
    ;; no binding: says T for a directory that is there too
    #-(or sbcl ecl (and ccl unix) cl-stack-pathlib-miser abcl)
    (progn ns mode (handler-case (progn (ensure-directories-exist (%ensure-directory-pathname dir)) t)
                     (error () nil)))))

(defmethod fs-mkdir ((fs local-filesystem) pathname &key (parents t) (exist-ok t))
  (let ((dir (fs-parse fs pathname :directory t)))
    (flet ((existing ()
             (unless exist-ok
               (restart-case (error 'path-exists-error :filesystem fs :path dir)
                 (continue ()
                   :report (lambda (s) (format s "Use the existing directory ~A" dir)))))
             (return-from fs-mkdir dir)))
      (when (fs-directory-p fs dir)
        (existing))
      (let ((parent (fs-parent fs dir)))
        (unless (or (equal parent dir) (fs-directory-p fs parent))
          (if parents
              (fs-mkdir fs parent)
              (%restart-create-parents fs dir))))
      ;; mkdir(2) decides who made it. Only when it fails is there something to
      ;; look at: a directory that another thread or process made meanwhile (#174),
      ;; or a file or a dangling link in the way
      (unless (%local-mkdir fs dir (if parents #o777 #o755))
        (when (fs-directory-p fs dir)
          (existing))
        (let ((leaf (uiop:parse-native-namestring (%link-namestring fs dir))))
          (if (or (fs-exists-p fs leaf) (fs-symlink-p fs leaf))
              (restart-case (error 'path-exists-error :filesystem fs :path dir
                                                      :message "a file is in the way")
                (continue ()
                  :report (lambda (s) (format s "Keep the existing path ~A" dir))))
              (error 'path-error :filesystem fs :path dir :message "mkdir(2) failed"))))
      dir)))

(defmethod fs-rmdir ((fs local-filesystem) pathname)
  (uiop:delete-empty-directory (%ensure-directory-pathname (fs-parse fs pathname))))

(defun %local-delete-file (fs pn)
  "Delete the file or link PN (a link itself, never its target; a directory
form such as link/ names the link); FILE-ERROR when it cannot. ABCL's
DELETE-FILE leaves a dangling link in place, so ABCL calls Files.delete
(refusing a directory, as DELETE-FILE does). ECL calls unlink(2): its
DELETE-FILE of a link to a directory tries rmdir(2) (#87)."
  #+abcl
  (let ((path (%abcl-path (%link-namestring fs pn))))
    (when (java:jstatic "isDirectory" "java.nio.file.Files" path (%abcl-link-options nil))
      (error 'file-error :pathname pn))
    (handler-case (java:jstatic "delete" "java.nio.file.Files" path)
      (java:java-exception ()
        (error 'file-error :pathname pn))))
  #+(and ecl unix)
  (unless (%ecl-unlink (%link-namestring fs pn))
    (error 'file-error :pathname pn))
  #-(or abcl (and ecl unix))
  (let ((pn (if (uiop:directory-pathname-p pn) (%local-file-form fs pn) pn))
        #+(and sbcl win32) (native (%link-namestring fs pn)))
    #+(and sbcl win32)
    (when (and (%win32-link-p native) (nth-value 1 (%win-kind native)))
      (return-from %local-delete-file (%win-delete-directory-link fs pn)))
    (delete-file pn)))

(defmethod fs-unlink ((fs local-filesystem) pathname &key (missing-ok nil))
  (let ((pn (fs-parse fs pathname)))
    (handler-case (progn (%local-delete-file fs pn) t)
      (file-error (e)
        (return-from fs-unlink
          (cond ((%local-present-p fs pn)
                 ;; There but not deletable (permissions, a directory): not "missing" (#89).
                 (error 'path-error :filesystem fs :path pn :cause e
                                    :message "cannot delete"))
                (missing-ok nil)
                (t (%restart-path-not-found fs pn
                                            :message "file does not exist"
                                            :allow-create-file nil
                                            :allow-create-directory nil
                                            :allow-ignore t))))))))

(defmethod fs-touch ((fs local-filesystem) pathname &key (exist-ok t))
  (let ((pn (fs-parse fs pathname)))
    (cond ((uiop:file-exists-p pn)
           (unless exist-ok
             (restart-case
                 (error 'path-exists-error :filesystem fs :path pn)
               (overwrite ()
                 :report (lambda (s) (format s "Keep existing file ~A" pn))
                 pn)))
           pn)
          (t
           (let ((parent (uiop:pathname-parent-directory-pathname pn)))
             (unless (or (null parent) (uiop:directory-exists-p parent))
               (%restart-create-parents fs pn)))
           (handler-case
               (with-open-file (s pn :direction :output :if-exists :error
                                  :if-does-not-exist :create)
                 pn)
             (file-error (c)
               (let ((parent (uiop:pathname-parent-directory-pathname pn)))
                 (if (or (null parent) (uiop:directory-exists-p parent))
                     (error c)
                     (%restart-create-parents fs pn)))))))))

(defun %local-truename-lenient (pn)
  "Truename of the absolute PN as a directory; when missing, the truename of
its nearest existing ancestor with the missing names appended (links in the
existing part resolved, unlike UIOP:TRUENAMIZE)."
  (let ((pn (%ensure-directory-pathname pn)))
    (loop with down = '()
          for dir = pn then (uiop:pathname-parent-directory-pathname dir)
          for true = (uiop:probe-file* dir :truename t)
          when true
            do (return (uiop:merge-pathnames*
                        (make-pathname :directory (cons :relative down) :name nil
                                       :type nil :version nil :defaults pn)
                        (%ensure-directory-pathname true)))
          when (null (rest (pathname-directory dir)))
            do (return pn)
          do (push (car (last (pathname-directory dir))) down))))

(defun %directory-under-p (sub base)
  "The directory of pathname SUB is BASE's or inside it, compared name by
name with EQUAL. Not UIOP:SUBPATHP: CCL's ENOUGH-NAMESTRING ignores case,
so docs/ would be \"under\" Docs/ on a case-sensitive volume."
  (let ((s (pathname-directory sub))
        (b (pathname-directory base)))
    (and (equal (%canonical-device (pathname-device sub))
                (%canonical-device (pathname-device base)))
         (<= (length b) (length s))
         (equal b (subseq s 0 (length b))))))

;;; A directory moved or copied into itself or its descendant (#53). Both
;;; sides resolved (links, `..`); a missing TO is judged by its nearest
;;; existing ancestor. For rename (RENAME-P): a link SOURCE is not a
;;; directory (the link itself moves), and TO = FROM is a no-op, not an error.
(defun %local-dir-into-self-p (fs from to rename-p)
  (and (fs-directory-p fs from)
       (not (and rename-p (fs-symlink-p fs from)))
       (let ((src (%local-truename-lenient (fs-absolute fs from)))
             (dst (%local-truename-lenient (fs-absolute fs to))))
         (and (%directory-under-p dst src)
              (not (and rename-p (%directory-under-p src dst)))))))

(defun %local-case-only-rename-p (fs from to)
  "FROM and TO differ only in the case of the last component and name one
existing file or directory: a case-only rename on a case-insensitive volume
(macOS, Windows). Two hard links to one file have other names: never this."
  (flet ((dir (p) (pathname-directory (%ensure-directory-pathname (fs-absolute fs p)))))
    (let* ((a (dir from)) (b (dir to))
           (na (car (last a))) (nb (car (last b))))
      (and (stringp na) (stringp nb)
           (string-equal na nb)
           (string/= na nb)
           (equal (butlast a) (butlast b))
           (let ((ia (%local-file-identity (%native (fs-absolute fs from)) nil))
                 (ib (%local-file-identity (%native (fs-absolute fs to)) nil)))
             (and ia (equal ia ib)))))))

(defun %local-file-form (fs pathname)
  "Absolute PATHNAME with a directory form turned into its file form."
  (let ((p (fs-absolute fs pathname)))
    (if (or (pathname-name p) (pathname-type p))
        p
        (let ((dir (pathname-directory p)))
          (make-pathname :directory (butlast dir) :name (car (last dir))
                         :type nil :version nil :defaults p)))))

(defun %local-case-rename (fs from to)
  "Case-only rename of FROM (a file or directory) to TO (#48). rename(2) /
MoveFileEx where pathlib has it; CL:RENAME-FILE elsewhere, through a temp
name, since TO already \"exists\" (it is FROM)."
  (let ((from (%local-file-form fs from))
        (to (%local-file-form fs to)))
    #+(or (and (or sbcl ecl ccl) unix) (and sbcl (or win32 windows)) cl-stack-pathlib-miser abcl)
    (%local-rename fs from to)
    #-(or (and (or sbcl ecl ccl) unix) (and sbcl (or win32 windows)) cl-stack-pathlib-miser abcl)
    (let ((moved (rename-file from (make-pathname
                                    :name (format nil ".pathlib-case-~36R" (random (expt 36 8)))
                                    :type :unspecific :defaults from))))
      (rename-file moved (if (pathname-type to) to (make-pathname :type :unspecific :defaults to))))))

(defmethod fs-rename ((fs local-filesystem) source target &key (replace t))
  (let ((from (fs-parse fs source))
        (to (fs-parse fs target)))
    (unless (fs-exists-p fs from)
      (%restart-path-not-found fs from
                               :message "rename source does not exist"
                               :allow-create-file nil
                               :allow-create-directory nil
                               :allow-ignore nil))
    ;; Case only (README.md -> readme.md) on a case-insensitive volume: TO
    ;; "exists" but is FROM itself. Not a replace; ECL's RENAME-FILE refuses it (#48).
    (when (%local-case-only-rename-p fs from to)
      (%local-case-rename fs from to)
      (return-from fs-rename to))
    ;; Before any change: no parent made, no file replaced (#53).
    (when (%local-dir-into-self-p fs from to t)
      (%reject-into-self fs from "rename"))
    (when (and (not replace) (fs-exists-p fs to))
      (restart-case
          (error 'path-exists-error :filesystem fs :path to)
        (overwrite ()
          :report (lambda (s) (format s "Replace existing ~A" to))
          (return-from fs-rename (fs-rename fs from to :replace t)))))
    ;; A directory onto itself: a no-op, as rename(2) and memory (ECL's
    ;; RENAME-FILE says "already exists").
    (when (and (fs-directory-p fs from)
               (uiop:pathname-equal (%ensure-directory-pathname (fs-absolute fs from))
                                    (%ensure-directory-pathname (fs-absolute fs to))))
      (return-from fs-rename to))
    ;; A file over an existing file (or link): rename(2) / MoveFileEx, which
    ;; replace. CL:RENAME-FILE does not replace on ECL ("... already exists").
    (cond ((and (not (fs-directory-p fs from))
                (fs-directory-p fs to))
           ;; A file onto a directory: CL:RENAME-FILE moves it inside.
           (rename-file from to))
          (t
           ;; rename(2) / MoveFileEx on both names in file form, so a TO with
           ;; no type stays without one (CL:RENAME-FILE merged FROM's: #85).
           (%local-rename fs (%local-file-form fs from) (%local-file-form fs to))))
    to))

(defun %local-copy-file (from to)
  "Copy the file FROM over TO (content only, as UIOP:COPY-FILE). ABCL uses
Files.copy: its :IF-EXISTS :RENAME-AND-DELETE, which UIOP:COPY-FILE opens TO
with, leaves TO.bak behind."
  #+abcl
  (handler-case
      (java:jstatic "copy" "java.nio.file.Files"
                    (%abcl-path (%native from)) (%abcl-path (%native to))
                    (java:jnew-array-from-list
                     "java.nio.file.CopyOption"
                     (list (java:jfield "java.nio.file.StandardCopyOption" "REPLACE_EXISTING"))))
    (java:java-exception ()
      (error 'file-error :pathname to)))
  #-abcl
  (uiop:copy-file from to))

(defmethod fs-copy ((fs local-filesystem) source target &key (replace t))
  (let ((from (fs-parse fs source))
        (to (fs-parse fs target)))
    (unless (fs-exists-p fs from)
      (%restart-path-not-found fs from
                               :message "copy source does not exist"
                               :allow-create-file nil
                               :allow-create-directory nil
                               :allow-ignore nil))
    ;; Before any change: no parent made, no file replaced (#53).
    (when (%local-dir-into-self-p fs from to nil)
      (%reject-into-self fs from "copy"))
    (when (and (not replace) (fs-exists-p fs to))
      (restart-case
          (error 'path-exists-error :filesystem fs :path to)
        (overwrite ()
          :report (lambda (s) (format s "Replace existing ~A" to))
          (return-from fs-copy (fs-copy fs from to :replace t)))))
    ;; A file never lands on a directory, at the top or inside a tree (#54).
    (let ((conflict (if (fs-directory-p fs from)
                        (and (%local-real-dir-p fs to) (%local-tree-copy-conflict fs from to))
                        (and (%local-real-dir-p fs to) to))))
      (when conflict
        (%reject-file-onto-directory fs conflict)))
    (let ((parent (uiop:pathname-parent-directory-pathname to)))
      (unless (or (null parent) (uiop:directory-exists-p parent))
        (%restart-create-parents fs to)))
    (if (fs-directory-p fs from)
        (%local-copy-tree fs from to)
        (%local-copy-file from to))
    to))

;;; Directory FS-COPY, as the memory backend: TO becomes a directory, entries
;;; already there and not in FROM stay, files are overwritten, symlinks are
;;; copied as links (never followed), a file or link in the way of a
;;; directory is replaced (#54).

(defun %local-real-dir-p (fs pathname)
  "PATHNAME is a directory and not a link to one."
  (and (fs-directory-p fs pathname) (not (fs-symlink-p fs pathname))))

(defun %local-present-p (fs pathname)
  "Something (a dangling link too) is at PATHNAME."
  (or (fs-symlink-p fs pathname) (fs-exists-p fs pathname)))

(defun %local-tree-copy-conflict (fs from to)
  "First pathname under the real directory TO where a file or link of the
tree FROM would replace a real directory, or NIL."
  (%map-tree fs from
             (lambda (src kind rel tag)
               (declare (ignore src tag))
               (let ((dst (fs-join fs (%ensure-directory-pathname to) rel)))
                 (when (%local-real-dir-p fs dst)
                   (if (eq kind :directory)
                       t                ; both real directories: look below
                       (return-from %local-tree-copy-conflict dst)))))))

(defun %local-copy-tree (fs from to)
  (let ((dir (%ensure-directory-pathname to)))
    (unless (%local-real-dir-p fs to)
      (when (%local-present-p fs to)
        (fs-unlink fs (fs-join fs (fs-parent fs dir) (%entry-name dir))))
      (fs-mkdir fs dir :parents nil :exist-ok t))
    (%map-tree fs from
               (lambda (src kind rel tag)
                 (declare (ignore tag))
                 (let ((dst (fs-join fs dir rel)))
                   (case kind
                     (:symlink
                      (when (%local-present-p fs dst) (fs-unlink fs dst))
                      (fs-create-symlink fs dst (%pathname-as-posix (fs-read-symlink fs src)))
                      nil)
                     (:directory
                      (unless (%local-real-dir-p fs dst)
                        (when (%local-present-p fs dst) (fs-unlink fs dst))
                        (fs-mkdir fs (%ensure-directory-pathname dst) :parents nil :exist-ok t))
                      t)
                     (:file
                      (when (fs-symlink-p fs dst) (fs-unlink fs dst))
                      (%local-copy-file src dst)
                      nil)))))))
(defmethod fs-create-symlink ((fs local-filesystem) link target)
  ;; TARGET is stored as written: its POSIX string, never NAMESTRING, which
  ;; escapes * ? [ (#88).
  #+(and sbcl unix)
  (sb-posix:symlink (%pathname-as-posix (fs-parse fs target))
                    (%link-namestring fs link))
  #+(and sbcl win32)
  (%win-create-symlink fs link (fs-parse fs target))
  #+(and ecl unix)
  (unless (%ecl-symlink (%pathname-as-posix (fs-parse fs target))
                        (%link-namestring fs link))
    (error 'path-error :filesystem fs :path link :message "symlink failed"))
  #+(or (and ccl unix) (and abcl unix) cl-stack-pathlib-miser)
  (unless (#+ccl %ccl-symlink #+abcl %abcl-symlink #+miser %miser-symlink
           (%pathname-as-posix (fs-parse fs target))
           (%link-namestring fs link))
    (error 'path-error :filesystem fs :path link :message "symlink failed"))
  #-(or (and (or sbcl ecl ccl abcl) unix) (and sbcl win32) cl-stack-pathlib-miser)
  (%unsupported fs 'fs-create-symlink link)
  (fs-parse fs link))

(defmethod fs-read-symlink ((fs local-filesystem) pathname)
  ;; The target is parsed as a POSIX string, never with PATHNAME, which reads
  ;; * ? [ as wildcards (#88).
  #+(and sbcl unix)
  (%parse-posix (sb-posix:readlink (%link-namestring fs pathname)))
  #+(and sbcl win32)
  (%parse-posix (%win-read-link fs pathname))
  #+(or (and ecl unix) (and ccl unix) (and abcl unix) cl-stack-pathlib-miser)
  (let ((target (#+ecl %ecl-readlink #+ccl %ccl-readlink #+abcl %abcl-readlink #+miser %miser-readlink
                 (%link-namestring fs pathname))))
    (if target
        (%parse-posix target)
        (error 'path-error :filesystem fs :path pathname :message "readlink failed")))
  #-(or (and (or sbcl ecl ccl abcl) unix) (and sbcl win32) cl-stack-pathlib-miser)
  (%unsupported fs 'fs-read-symlink pathname))

(defun %open-octets (pn direction &key (if-exists :supersede)
                                    (if-does-not-exist :error))
  "Open a literal path. Some Lisps reject strings containing * even when
the pathname was built directly from its components."
  #+(and ccl unix)
  (when (wild-pathname-p pn)
    (setf pn (ccl:native-to-pathname (%native pn))))
  #+(or abcl (and ecl unix))
  (when (and (wild-pathname-p pn)
             (or (eq direction :input)
                 (and (eq if-does-not-exist :create)
                      (member if-exists '(:supersede :append)))))
    (return-from %open-octets
      #+ecl (%ecl-open-literal pn direction if-exists)
      #+abcl
      (handler-case
          (java:jobject-lisp-value
           (java:jnew "org.armedbear.lisp.FileStream"
                      pn '(unsigned-byte 8) direction if-exists :default))
        (java:java-exception () (error 'file-error :pathname pn)))))
  (open pn :direction direction :element-type '(unsigned-byte 8)
           :if-exists if-exists :if-does-not-exist if-does-not-exist))

(defun %open-input (fs pn &optional (element-type '(unsigned-byte 8)))
  "The file PN open for reading, as octets or (CHARACTER) UTF-8 text; else
PATH-NOT-FOUND, SYMLINK-LOOP or PATH-ERROR. On Windows the handle shares
deletion, which OPEN's does not: a file can be read while an atomic write
renames it into place, and be replaced while it is read (#173)."
  (multiple-value-bind (stream cause)
      #+(and sbcl (or win32 windows))
    (let ((handle (%os-create-file (%native pn) #x80000000 3))) ; GENERIC_READ, OPEN_EXISTING
      (if handle
          (sb-sys:make-fd-stream handle :input t :file (%native pn)
                                        :element-type element-type :external-format :utf-8
                                        :buffering :full :auto-close t)
          (values nil (sb-int:strerror (%os-last-error)))))
    #-(and sbcl (or win32 windows))
    (handler-case (or (if (eq element-type 'character)
                          (open pn :external-format :utf-8 :if-does-not-exist nil)
                          (%open-octets pn :input :if-does-not-exist nil))
                      ;; missing, or a file ABCL may not read
                      (error 'file-error :pathname pn))
      (file-error (e) (values nil e)))
    (or stream
        (progn
          (%local-target-or-error fs pn)
          (unless (fs-exists-p fs pn)
            (%local-not-found fs pn))
          (error 'path-error :filesystem fs :path pn
                             :cause (and (typep cause 'condition) cause)
                             :message (format nil "cannot read~@[: ~A~]"
                                              (and (stringp cause) cause)))))))

(defmethod fs-read-bytes ((fs local-filesystem) pathname)
  (let ((pn (fs-parse fs pathname)))
    (with-open-stream (s (handler-case (%open-input fs pn)
                           (path-not-found ()
                             (return-from fs-read-bytes
                               (%restart-path-not-found fs pn
                                                        :message "file does not exist"
                                                        :allow-create-file t
                                                        :allow-create-directory nil
                                                        :allow-ignore nil)))))
      (let ((buf (make-array (file-length s) :element-type '(unsigned-byte 8))))
        (read-sequence buf s)
        buf))))

(defmethod fs-write-bytes ((fs local-filesystem) pathname bytes
                           &key (append nil)
                             (if-exists (if append :append :supersede))
                             (if-does-not-exist :create))
  (let* ((pn (fs-parse fs pathname))
         (parent (fs-parent fs pn)))
    (unless (or (null parent) (fs-directory-p fs parent))
      (%restart-create-parents fs pn))
    ;; CCL's :SUPERSEDE makes a new file (the mode resets to the umask
    ;; default); write over the old one and truncate, as O_TRUNC does.
    #+(and ccl unix)
    (when (and (eq if-exists :supersede) (fs-file-p fs pn))
      (with-open-stream (s (%open-octets pn :output :if-exists :overwrite))
        (write-sequence bytes s))
      (unless (%ccl-truncate (%native pn) (length bytes))
        (error 'path-error :filesystem fs :path pn :message "truncate(2) failed"))
      (return-from fs-write-bytes pn))
    (handler-case
        (with-open-stream (s (%open-octets pn :output :if-exists if-exists
                                           :if-does-not-exist if-does-not-exist))
          (write-sequence bytes s))
      (file-error (e)
        ;; Decide from the state, not the condition (#89): only a missing parent
        ;; offers CREATE-PARENTS.
        (cond ((not (or (null parent) (fs-directory-p fs parent)))
               (%restart-create-parents fs pn))
              ((and (eq if-exists :error) (%local-present-p fs pn))
               (error 'path-exists-error :filesystem fs :path pn :cause e))
              ((and (eq if-does-not-exist :error) (not (fs-exists-p fs pn)))
               (error 'path-not-found :filesystem fs :path pn :cause e
                                      :message "file does not exist"))
              (t (error 'path-error :filesystem fs :path pn :cause e
                                    :message "cannot write")))))
    pn))
(defmethod fs-make-temp ((fs local-filesystem) &key (directory nil) (prefix "cl-stack-") (suffix ""))
  (let* ((dir (%ensure-directory-pathname
               (or directory (uiop:temporary-directory))))
         (name (loop for name = (format nil "~A~A" prefix (%temp-name-token))
                     unless (or (probe-file (merge-pathnames name dir))
                                (probe-file (merge-pathnames (concatenate 'string name suffix) dir)))
                       return name)))
    (if (and suffix (plusp (length suffix)))
        (merge-pathnames (make-pathname :name name :type (string-left-trim "." suffix)) dir)
        (merge-pathnames (make-pathname :name name) dir))))

(defmethod fs-create-exclusive ((fs local-filesystem) pathname kind)
  "As mkstemp / mkdtemp (#90): create PATHNAME exclusively, a file with mode
0600 (open O_CREAT|O_EXCL) or a directory with mode 0700 (mkdir(2)), the
umask applied. NIL when anything, a link included, is already there."
  (flet ((taken () (return-from fs-create-exclusive nil)))
    (when (%local-present-p fs pathname) (taken))
    (let ((parent (uiop:pathname-parent-directory-pathname
                   (%ensure-directory-pathname pathname))))
      (unless (uiop:directory-exists-p parent)
        (fs-mkdir fs parent :parents t :exist-ok t)))
    (ecase kind
      (:file
       (multiple-value-bind (stream mode-applied)
           (handler-case (%local-create-temp fs pathname #o600)
             (path-error (e)
               (if (%local-present-p fs pathname) (taken) (error e))))
         (close stream)
         (unless mode-applied (%local-chmod pathname #o600))
         t))
      (:directory
       (cond ((%local-mkdir fs pathname #o700) t)
             ((%local-present-p fs pathname) (taken))
             (t (error 'path-error :filesystem fs :path pathname
                                   :message "mkdir(2) failed")))))))

(defmethod fs-same-p ((fs local-filesystem) a b)
  "Same file: equal (device inode), so two hard links or a link and its
target are the same. When either does not exist (or this Lisp has no file
identity), equal absolute paths."
  (flet ((identity-of (p)
           (handler-case (fs-file-identity fs p)
             ((or path-not-found unsupported-operation) () nil))))
    (let ((ia (identity-of a))
          (ib (identity-of b)))
      (if (and ia ib)
          (equal ia ib)
          (equal (namestring (fs-absolute fs a))
                 (namestring (fs-absolute fs b)))))))

(defmethod fs-as-uri ((fs local-filesystem) pathname)
  "file:// URI of PATHNAME, the path percent-encoded as UTF-8 (`/` stays), as
Python's Path.as_uri; a drive is /C:."
  (let ((abs (fs-absolute fs pathname)))
    (format nil "file://~@[/~A:~]~A"
            (%pathname-drive-letter abs)
            (encoding-protocol:percent-encode (%plain-name (uiop:unix-namestring abs))
                                              :safe "/"))))

;;; --- H2a: ranged / streaming reads, hashes, atomic writes, stat -------------

(defun %local-not-found (fs pathname)
  (error 'path-not-found :filesystem fs :path pathname :message "file does not exist"))

#+(and sbcl win32)
(defun %win32-attribute-data (namestring)
  "(values attributes size mtime) of NAMESTRING from one GetFileAttributesExW
call (the link itself for a reparse point; MTIME as universal time, the
rounding of FILE-WRITE-DATE), or NIL when it fails. SBCL's PROBE-FILE adds
GetLongPathNameW, which opens every directory on the way: ~10x slower (#44)."
  (sb-alien:with-alien ((data (array (sb-alien:unsigned 32) 9)))
    ;; WIN32_FILE_ATTRIBUTE_DATA as 9 DWORDs: [0] attributes, [5] [6] last
    ;; write FILETIME (low, high), [7] size high, [8] size low.
    (unless (zerop (sb-alien:alien-funcall
                    (sb-alien:extern-alien "GetFileAttributesExW"
                                           (function sb-alien:int
                                                     sb-win32::system-string
                                                     sb-alien:int
                                                     sb-alien:system-area-pointer))
                    namestring 0 (sb-alien:alien-sap data)))
      (values (sb-alien:deref data 0)
              (logior (ash (sb-alien:deref data 7) 32) (sb-alien:deref data 8))
              ;; FILETIME (100 ns since 1601) → universal time (since 1900).
              (- (floor (logior (ash (sb-alien:deref data 6) 32) (sb-alien:deref data 5))
                        10000000)
                 9435484800)))))

(defun %local-raw-stat (pathname follow)
  "(values st_mode size mtime) of PATHNAME via stat(2) (lstat(2) when FOLLOW
is NIL); GetFileAttributesExW on Windows SBCL (type bits only; NIL NIL for a
reparse point when FOLLOW); unix:mode on ABCL. SIZE and MTIME may be NIL
(then the caller asks the portable way). On failure (values NIL reason):
REASON is :LOOP for ELOOP, :MISSING for any other error, or NIL when the
implementation has no binding (the caller asks the portable way)."
  #+(and sbcl unix)
  (let ((st (handler-case (if follow
                              (sb-posix:stat (%native pathname))
                              (sb-posix:lstat (%native pathname)))
              (sb-posix:syscall-error (e)
                (return-from %local-raw-stat
                  (values nil (if (eql (sb-posix:syscall-errno e) sb-posix:eloop)
                                  :loop
                                  :missing))))
              ;; No native namestring (a wild pathname): nothing there.
              (file-error () (return-from %local-raw-stat (values nil :missing))))))
    (values (sb-posix:stat-mode st)
            (sb-posix:stat-size st)
            ;; Unix epoch → universal time.
            (+ (sb-posix:stat-mtime st) 2208988800)))
  #+(and ecl unix)
  (let ((mode (handler-case (%ecl-stat-mode (%native pathname) follow)
                (error () -1))))
    (cond ((>= mode 0) (values mode nil nil))
          ((= mode (- (%ecl-eloop))) (values nil :loop))
          (t (values nil :missing))))
  #+(or (and ccl unix) abcl)
  (multiple-value-bind (mode size mtime)
      (handler-case (#+ccl %ccl-stat #+abcl %abcl-stat (%native pathname) follow)
        ;; No native namestring (a wild pathname): nothing there.
        (error () (values nil :missing)))
    (if mode (values mode size mtime) (values nil size)))
  #+cl-stack-pathlib-miser
  (multiple-value-bind (mode size mtime)
      (handler-case (%miser-stat (%native pathname) follow)
        ;; No native namestring (a wild pathname): nothing there.
        (file-error () (values nil :missing)))
    (values mode size mtime))
  #+(and sbcl win32)
  (multiple-value-bind (attributes size mtime)
      (handler-case (%win32-attribute-data (%native pathname))
        ;; No native namestring (a wild pathname): nothing there.
        (file-error () nil))
    (cond ((null attributes) (values nil :missing))
          ;; A symlink or junction: its own entry, or what it leads to.
          ((and (logtest attributes #x400) (%win32-link-p (string-right-trim "\\/" (%native pathname))))
           (if follow (%win-stat (%native pathname)) (values +s-iflnk+ nil nil)))
          ;; FILE_ATTRIBUTE_DIRECTORY. No permission bits (FS-STAT's mode stays NIL).
          ((logtest attributes #x10) (values +s-ifdir+ 0 mtime))
          (t (values +s-ifreg+ size mtime))))
  #-(or (and (or sbcl ecl ccl) unix) (and sbcl win32) abcl cl-stack-pathlib-miser)
  (progn pathname follow nil))

;;; File identity: (device inode) on POSIX, (volume-serial file-index) on
;;; Windows. Each Lisp asks the OS through its own binding.

#+(and sbcl win32)
(defun %win32-file-identity (namestring follow)
  "(volume-serial file-index) of NAMESTRING via CreateFileW (no access, every
share mode, FILE_FLAG_BACKUP_SEMANTICS so directories open; and
FILE_FLAG_OPEN_REPARSE_POINT when FOLLOW is NIL) and
GetFileInformationByHandle. On failure (values NIL :MISSING)."
  (let* ((null (sb-sys:int-sap 0))
         (flags (logior #x02000000 (if follow 0 #x00200000)))
         (handle (sb-alien:alien-funcall
                  (sb-alien:extern-alien "CreateFileW"
                                         (function sb-alien:system-area-pointer
                                                   sb-win32::system-string
                                                   (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                                   sb-alien:system-area-pointer
                                                   (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                                   sb-alien:system-area-pointer))
                  namestring 0 7 null 3 flags null)))
    ;; INVALID_HANDLE_VALUE is (HANDLE)-1.
    (if (= (sb-sys:sap-int handle) (ldb (byte sb-vm:n-word-bits 0) -1))
        (values nil :missing)
        (unwind-protect
             (sb-alien:with-alien ((info (array (sb-alien:unsigned 32) 13)))
               ;; BY_HANDLE_FILE_INFORMATION as 13 DWORDs: [7] volume serial,
               ;; [11] file index high, [12] file index low.
               (if (zerop (sb-alien:alien-funcall
                           (sb-alien:extern-alien "GetFileInformationByHandle"
                                                  (function sb-alien:int
                                                            sb-alien:system-area-pointer
                                                            sb-alien:system-area-pointer))
                           handle (sb-alien:alien-sap info)))
                   (values nil :missing)
                   (list (sb-alien:deref info 7)
                         (logior (ash (sb-alien:deref info 11) 32) (sb-alien:deref info 12)))))
          (sb-alien:alien-funcall
           (sb-alien:extern-alien "CloseHandle"
                                  (function sb-alien:int sb-alien:system-area-pointer))
           handle)))))

#+abcl
(defun %abcl-file-identity (namestring follow)
  "(unix:dev unix:ino) through java.nio.file.Files.getAttribute. NIL NIL where
the JVM has no unix attribute view (Windows)."
  (let* ((path (java:jcall "toPath" (java:jnew "java.io.File" namestring)))
         (options (if follow
                      (java:jnew-array "java.nio.file.LinkOption" 0)
                      (java:jnew-array-from-list
                       "java.nio.file.LinkOption"
                       (list (java:jfield "java.nio.file.LinkOption" "NOFOLLOW_LINKS"))))))
    (handler-case
        (list (java:jstatic "getAttribute" "java.nio.file.Files" path "unix:dev" options)
              (java:jstatic "getAttribute" "java.nio.file.Files" path "unix:ino" options))
      (java:java-exception (e)
        (let ((cause (java:java-exception-cause e)))
          (cond ((or (java:jinstance-of-p cause "java.lang.UnsupportedOperationException")
                     (java:jinstance-of-p cause "java.lang.IllegalArgumentException"))
                 (values nil nil))
                ((search "symbolic links" (or (ignore-errors (java:jcall "getMessage" cause)) ""))
                 (values nil :loop))
                (t (values nil :missing))))))))

(defun %local-file-identity (namestring follow)
  "(values identity reason): IDENTITY a list of integers, else NIL and REASON
:MISSING, :LOOP, or NIL when this Lisp has no binding."
  #+(and sbcl unix)
  (handler-case
      (let ((st (if follow (sb-posix:stat namestring) (sb-posix:lstat namestring))))
        (list (sb-posix:stat-dev st) (sb-posix:stat-ino st)))
    (sb-posix:syscall-error (e)
      (values nil (if (eql (sb-posix:syscall-errno e) sb-posix:eloop) :loop :missing))))
  #+(and sbcl win32)
  (%win32-file-identity namestring follow)
  #+(and ecl unix)
  (let ((r (%ecl-file-identity namestring follow)))
    (cond ((consp r) r)
          ((= r (- (%ecl-eloop))) (values nil :loop))
          (t (values nil :missing))))
  #+(or (and ccl unix) cl-stack-pathlib-miser)
  (multiple-value-bind (mode reason mtime inode dev)
      (#+ccl %ccl-stat #+miser %miser-stat namestring follow)
    (declare (ignore mtime))
    (if mode (list dev inode) (values nil reason)))
  #+abcl
  (%abcl-file-identity namestring follow)
  #-(or (and sbcl (or unix win32)) (and ecl unix) (and ccl unix) cl-stack-pathlib-miser abcl)
  (progn namestring follow (values nil nil)))

(defmethod fs-file-identity ((fs local-filesystem) pathname &key (follow-symlinks t))
  (let* ((pn (fs-absolute fs pathname))
         (namestring (handler-case (%native pn)
                       (file-error () (%local-not-found fs pn)))))
    (multiple-value-bind (identity reason) (%local-file-identity namestring follow-symlinks)
      (cond (identity identity)
            ((eq reason :loop)
             (error 'symlink-loop :filesystem fs :path pn
                                  :message "too many levels of symbolic links"))
            ((eq reason :missing) (%local-not-found fs pn))
            (t (%unsupported fs 'fs-file-identity pn))))))

(defun %local-follow-mode (fs pathname)
  "(values file-type-bits reason) of what PATHNAME refers to, every symlink
followed (stat(2)): bits #o040000 directory, #o100000 file, …; NIL and
:MISSING / :LOOP when stat fails; NIL NIL without a stat binding."
  (multiple-value-bind (raw reason)
      (%local-raw-stat (uiop:merge-pathnames* (fs-parse fs pathname)) t)
    (if raw
        (values (logand raw +s-ifmt+) nil)
        (values nil reason))))

(defun %local-target-or-error (fs pathname)
  "Signal PATH-NOT-FOUND (missing, dangling link) or SYMLINK-LOOP when stat(2)
of PATHNAME fails; T when it succeeds, NIL without a stat binding."
  (multiple-value-bind (type reason) (%local-follow-mode fs pathname)
    (case reason
      (:loop (error 'symlink-loop :filesystem fs :path pathname
                                  :message "too many levels of symbolic links"))
      (:missing (error 'path-not-found :filesystem fs :path pathname
                                       :message "file does not exist"))
      (t (and type t)))))

(defun %local-chmod (pathname mode)
  #+(and sbcl unix) (sb-posix:chmod (%native pathname) mode)
  #+(and ecl unix) (%ecl-chmod (%native pathname) mode)
  #+(and ccl unix) (%ccl-chmod (%native pathname) mode)
  #+cl-stack-pathlib-miser (%miser-chmod (%native pathname) mode)
  #+(and abcl unix) (%abcl-chmod (%native pathname) mode)
  #-(or (and (or sbcl ecl ccl abcl) unix) cl-stack-pathlib-miser) (progn pathname mode nil))

(defun %local-umask (mask)
  "Set the process umask to MASK; the old one, or NIL without a binding."
  #+(and sbcl unix) (sb-posix:umask mask)
  #+(and ecl unix) (%ecl-umask mask)
  #+(and ccl unix) (%ccl-umask mask)
  #+cl-stack-pathlib-miser (%miser-umask mask)
  #-(or (and (or sbcl ecl ccl) unix) cl-stack-pathlib-miser) (progn mask nil))

#+(and ccl (not windows))
(defconstant +ccl-create-exclusive+
  (%ccl-os-constant "(logior #$O_CREAT #$O_EXCL #$O_WRONLY)"))

(defvar *atomic-write-temp-hook* nil
  "Internal test hook: called with the temp pathname right after it is
created, before any byte is written.")

(defun %local-create-temp (fs tmp mode)
  "A fresh octet output stream on TMP, created with
open(O_CREAT|O_EXCL|O_WRONLY, MODE) so its permission bits are MODE minus the
umask from the start (as os.open / mkstemp); on ABCL Files.createFile with
those POSIX permissions, which the umask masks the same way. Second value T
when MODE was applied at create; NIL means this Lisp has no such binding
(Windows, or another Lisp): CL:OPEN with the process default, and the caller
chmods afterwards."
  (declare (ignorable mode))
  (flet ((fail (what)
           (error 'path-error :filesystem fs :path tmp
                              :message (format nil "open(2) failed: ~A" what))))
    (declare (ignorable #'fail))
    #+(and sbcl unix)
    (let ((fd (handler-case
                  (sb-posix:open (%native tmp)
                                 (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly)
                                 mode)
                (sb-posix:syscall-error (e) (fail e)))))
      (return-from %local-create-temp
        (values (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                                          :buffering :full :auto-close t)
                t)))
    #+(and ecl unix)
    (let ((fd (%ecl-open-exclusive (%native tmp) mode)))
      (when (minusp fd) (fail (format nil "errno ~D" (- fd))))
      (return-from %local-create-temp
        (values (ext:make-stream-from-fd fd :output :element-type '(unsigned-byte 8)
                                         :buffering :full)
                t)))
    #+(and ccl (not windows))
    (let ((fd (ccl::fd-open (%native tmp) +ccl-create-exclusive+ mode)))
      (when (minusp fd) (fail (format nil "errno ~D" (- fd))))
      (return-from %local-create-temp
        (values (ccl::make-fd-stream fd :direction :output
                                        :element-type '(unsigned-byte 8) :auto-close t)
                t)))
    #+(and abcl unix)
    (let* ((rwx (coerce (loop for bit from 8 downto 0
                              for ch across "rwxrwxrwx"
                              collect (if (logbitp bit mode) ch #\-))
                        'string))
           (attribute (java:jstatic "asFileAttribute"
                                    "java.nio.file.attribute.PosixFilePermissions"
                                    (java:jstatic "fromString"
                                                  "java.nio.file.attribute.PosixFilePermissions"
                                                  rwx))))
      (handler-case
          (java:jstatic "createFile" "java.nio.file.Files" (%abcl-path (%native tmp))
                        (java:jnew-array-from-list "java.nio.file.attribute.FileAttribute"
                                                   (list attribute)))
        (java:java-exception (e) (fail e)))
      (return-from %local-create-temp
        (values (open tmp :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :overwrite)
                t)))
    #+cl-stack-pathlib-miser
    (let ((created (%miser-create-exclusive (%native tmp) mode)))
      (unless (eq created t) (fail (format nil "errno ~D" created)))
      (return-from %local-create-temp
        (values (open tmp :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :overwrite :if-does-not-exist :error)
                t)))
    #-(or (and (or sbcl ecl abcl) unix) (and ccl (not windows)))
    (values (open tmp :direction :output :element-type '(unsigned-byte 8)
                      :if-exists :error :if-does-not-exist :create)
            nil)))

(defun %local-rename (fs from to)
  "Rename FROM over TO, replacing TO: rename(2) on POSIX, MoveFileExW with
MOVEFILE_REPLACE_EXISTING on Windows SBCL, Files.move ATOMIC_MOVE on ABCL.
Never CL:RENAME-FILE there, which merges pathname defaults into TO."
  #+(and sbcl unix)
  (handler-case (sb-posix:rename (%native from) (%native to))
    (sb-posix:syscall-error (e)
      (error 'path-error :filesystem fs :path to
                         :message (format nil "rename(2) failed: ~A" e))))
  #+(and ecl unix)
  (unless (%ecl-rename (%native from) (%native to))
    (error 'path-error :filesystem fs :path to :message "rename(2) failed"))
  #+(and ccl unix)
  (unless (%ccl-rename (%native from) (%native to))
    (error 'path-error :filesystem fs :path to :message "rename(2) failed"))
  #+abcl
  (unless (%abcl-rename (%native from) (%native to))
    (error 'path-error :filesystem fs :path to :message "Files.move failed"))
  ;; Windows SBCL: SB-UNIX:UNIX-RENAME is MoveFileExW with
  ;; MOVEFILE_REPLACE_EXISTING (a same-volume replace, which is what an
  ;; atomic write needs) on the native names.
  #+(and sbcl (or win32 windows))
  (multiple-value-bind (ok err)
      (sb-unix:unix-rename (coerce (%native from) 'simple-string)
                           (coerce (%native to) 'simple-string))
    (unless ok
      ;; MoveFileExW is denied while TO is open anywhere; the rename by handle that a
      ;; write beneath a root does replaces it. The code is 5 (access denied), or at
      ;; times 0, the real one lost (seen with other threads reading TO, #173).
      (when (and (member (abs err) '(0 5))
                 (uiop:pathname-equal (uiop:pathname-directory-pathname from)
                                      (uiop:pathname-directory-pathname to)))
        (setf err (%win-rename-over (%native from) (%file-namestring* to))))
      (when err
        (error 'path-error :filesystem fs :path to
                           :message (format nil "MoveFileEx failed: ~A" (sb-int:strerror err))))))
  #+cl-stack-pathlib-miser
  (return-from %local-rename
    (unless (%miser-rename (%native from) (%native to))
      (error 'path-error :filesystem fs :path to
                         :message (format nil "rename(2) failed: errno ~D" (miser-ffi:foreign-last-error)))))
  #-(or (and (or sbcl ecl ccl) unix) (and sbcl (or win32 windows)) abcl)
  ;; CL:RENAME-FILE merges FROM into a typeless TO (".gitignore" would become
  ;; ".gitignore.tmp"); an :UNSPECIFIC type stops that.
  (progn fs (uiop:rename-file-overwriting-target
             from (if (pathname-type to) to (make-pathname :type :unspecific :defaults to)))))

(defmethod fs-read-range ((fs local-filesystem) pathname start end)
  (%check-range start end)
  (let ((pn (fs-parse fs pathname)))
    (with-open-stream (s (%open-input fs pn))
      (let* ((n (file-length s))
             (b (min start n))
             (e (max b (min (or end n) n)))
             (buf (make-array (- e b) :element-type '(unsigned-byte 8))))
        (file-position s b)
        (let ((got (read-sequence buf s)))
          (if (= got (length buf)) buf (subseq buf 0 got)))))))

(defmethod fs-read-lines ((fs local-filesystem) pathname &key (start 1) end)
  ;; Octet stream split at LF, each line decoded like READ-TEXT: same result
  ;; as the portable default, but reading stops at line END + 1.
  (check-type start (integer 1))
  (check-type end (or null (integer 0)))
  (let ((pn (fs-parse fs pathname)))
    (with-open-stream (s (%open-input fs pn))
      (let ((buf (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
            (out '())
            (no 0))
        (flet ((next-line ()
                 ;; Octets of the next line without its LF, or NIL at EOF.
                 (setf (fill-pointer buf) 0)
                 (loop for b = (read-byte s nil nil)
                       do (cond ((null b) (return (and (plusp (fill-pointer buf)) buf)))
                                ((= b 10) (return buf))
                                (t (vector-push-extend b buf))))))
          (loop for line = (next-line)
                while line
                do (incf no)
                   (cond ((and end (> no end))
                          (return-from fs-read-lines (values (nreverse out) t)))
                         ((>= no start)
                          (let ((len (fill-pointer line)))
                            (when (and (plusp len) (= 13 (aref line (1- len))))
                              (decf (fill-pointer line))))
                          (push (coerce (utf8-decode line) 'simple-string) out))))
          (values (nreverse out) nil))))))

(defmethod fs-content-hash ((fs local-filesystem) pathname)
  (let ((pn (fs-parse fs pathname)))
    (when (fs-directory-p fs pn)
      (error 'path-error :filesystem fs :path pn :message "is a directory"))
    (with-open-stream (s (%open-input fs pn))
      (let ((state (%sha256-init))
            (buf (make-array 65536 :element-type '(unsigned-byte 8))))
        (loop for n = (read-sequence buf s)
              while (plusp n)
              do (%sha256-update state buf :end n))
        (%sha256-final state)))))

(defmethod fs-open ((fs local-filesystem) pathname
                    &key (direction :input) (element-type '(unsigned-byte 8))
                      (if-exists :error) (if-does-not-exist :create))
  (let* ((kind (%check-open-args fs pathname direction element-type
                                 if-exists if-does-not-exist))
         (pn (fs-parse fs pathname)))
    (when (fs-directory-p fs pn)
      (error 'path-error :filesystem fs :path pn :message "is a directory"))
    (ecase direction
      (:input
       (%open-input fs pn (if (eq kind :characters) 'character '(unsigned-byte 8))))
      (:output
       ;; SBCL on Windows refuses :if-exists :supersede with
       ;; :if-does-not-exist :error on an existing file; decide from the
       ;; state first and open with :create, mapping failures below.
       (let ((present (%local-present-p fs pn)))
         (cond ((and present (eq if-exists :error))
                (error 'path-exists-error :filesystem fs :path pn))
               ((and (eq if-does-not-exist :error) (not (fs-exists-p fs pn)))
                (error 'path-not-found :filesystem fs :path pn
                                       :message "file does not exist")))
         ;; Some OPEN implementations try to create the link itself.
         ;; For an explicitly allowed creation, open its missing target.
         (when (and present (eq if-does-not-exist :create)
                    (not (fs-exists-p fs pn)) (fs-symlink-p fs pn))
           (setf pn (%local-write-target fs pn)))
         (handler-case
             (ecase kind
               (:octets
                (%open-octets pn :output :if-exists if-exists
                              :if-does-not-exist :create))
               (:characters
                (open pn :direction :output :element-type 'character
                         :external-format :utf-8
                         :if-exists if-exists
                         :if-does-not-exist :create)))
           (file-error (e)
             (let ((parent (fs-parent fs pn)))
               (cond ((not (or (null parent) (fs-directory-p fs parent)))
                      (%restart-create-parents fs pn))
                     ((and (eq if-exists :error) (%local-present-p fs pn))
                      (error 'path-exists-error :filesystem fs :path pn :cause e))
                     ((and (eq if-does-not-exist :error) (not (fs-exists-p fs pn)))
                      (error 'path-not-found :filesystem fs :path pn :cause e
                                             :message "file does not exist"))
                     (t (error 'path-error :filesystem fs :path pn :cause e
                                           :message "cannot open for writing")))))))))))

(defun %atomic-temp-name (target)
  (format nil ".~A.~(~8,'0x~).tmp" (%entry-name target) (%temp-random #x100000000)))

(defun %local-write-target (fs pathname)
  "PATHNAME, or the file its symlink chain ends in (a dangling link's target
included), so atomic writes go through links."
  (let ((pn pathname))
    (loop repeat 40
          while (fs-symlink-p fs pn)
          do (let ((to (fs-read-symlink fs pn)))
               (setf pn (if (uiop:absolute-pathname-p to)
                            to
                            (uiop:merge-pathnames* to (uiop:pathname-directory-pathname pn))))))
    pn))

(defmethod fs-atomic-write-target ((fs local-filesystem) pathname)
  (%local-write-target fs pathname))

;; The real path of what exists of it, plus the missing names, without case:
;; the same before and after a write makes the missing directories. On a
;; case-sensitive volume two files may share a name, which costs a wait.
(defmethod %path-lock-name ((fs local-filesystem) pathname)
  (labels ((real (pn)
             #+(and sbcl win32) (%win-real-name fs pn)
             #-(and sbcl win32)
             (let ((true (handler-case (uiop:probe-file* pn :truename t)
                           (file-error () nil))))
               (and true (%native true))))
           (leaf (pn)
             (let ((s (string-right-trim "/\\" (%native pn))))
               (subseq s (1+ (or (position-if (lambda (c) (find c "/\\")) s :from-end t) -1)))))
           (name (pn)
             (let ((real (real pn))
                   (parent (fs-parent fs pn)))
               (cond (real (string-right-trim "/" real))
                     ((null parent) (%native pn))
                     (t (concatenate 'string (name parent) "/" (leaf pn)))))))
    (string-downcase (string-upcase (name (fs-absolute fs pathname))))))

(defmethod fs-atomic-replace ((fs local-filesystem) target octets mode)
  ;; A temp file in TARGET's directory, then rename(2).
  (ensure-directories-exist target)
  ;; Create mode (umask applies, as os.open): MODE when given; #o600 when
  ;; an existing file's mode is kept (mkstemp), then chmod to that mode
  ;; exactly (copymode); #o666 for a new file. A Lisp without open(2)
  ;; creates with the default and chmods afterwards.
  (let* ((keep (and (null mode)
                    (let ((m (%local-raw-stat target t)))
                      (and m (logand m #o7777)))))
         (create-mode (cond (mode (logand mode #o7777)) (keep #o600) (t #o666)))
         (tmp (uiop:merge-pathnames* (uiop:parse-unix-namestring (%atomic-temp-name target))
                                     (uiop:pathname-directory-pathname target)))
         (created nil)
         (done nil))
    (unwind-protect
         (multiple-value-bind (s native) (%local-create-temp fs tmp create-mode)
           (setf created t)
           (unwind-protect
                (progn
                  (when *atomic-write-temp-hook* (funcall *atomic-write-temp-hook* tmp))
                  (write-sequence octets s)
                  (finish-output s))
             (close s))
           (cond (keep (%local-chmod tmp keep))
                 ((and mode (not native)) (%local-chmod tmp create-mode)))
           (%local-rename fs tmp target)
           (setf done t))
      (when (and created (not done))
        (handler-case (delete-file tmp)
          (file-error () nil))))))

(defmethod fs-chmod ((fs local-filesystem) pathname mode)
  (check-type mode (integer 0))
  (let ((pn (fs-parse fs pathname)))
    (unless (fs-exists-p fs pn)
      (error 'path-not-found :filesystem fs :path pn :message "path does not exist"))
    #+(or (and (or sbcl ecl ccl abcl) unix) cl-stack-pathlib-miser)
    (progn (%local-chmod pn (logand mode #o7777)) t)
    #-(or (and (or sbcl ecl ccl abcl) unix) cl-stack-pathlib-miser)
    nil))

(defmethod fs-stat ((fs local-filesystem) pathname &key (follow-symlinks t))
  (let ((pn (fs-parse fs pathname)))
    (multiple-value-bind (raw size mtime) (%local-raw-stat pn follow-symlinks)
      (cond ((and (null raw) (eq size :loop))
             (error 'symlink-loop :filesystem fs :path pn
                                  :message "too many levels of symbolic links"))
            ((null raw)
             (if (and (null size) (or (fs-exists-p fs pn) (fs-symlink-p fs pn)))
                 (call-next-method)     ; no stat binding: portable, mode NIL
                 (error 'path-not-found :filesystem fs :path pn
                                        :message "path does not exist")))
            (t
             (let ((kind (%mode-kind raw)))
               (make-instance 'file-stat
                              :path pn :kind kind
                              :size (if (eq kind :file) (or size (fs-file-size fs pn)) 0)
                              :mtime (or mtime
                                         (and (not (eq kind :symlink))
                                              (file-write-date pn)))
                              :mode (progn #+(and sbcl win32) nil #-(and sbcl win32) (logand raw #o7777))
                              :filesystem fs)))))))

(defvar *local-filesystem* (make-local-filesystem)
  "Process-wide local FS used by file:// URIs and the default *FILESYSTEM*.")

(defun local-filesystem ()
  "The process-wide local filesystem: the one file:// URIs and the default
*FILESYSTEM* use. PATH-EQUAL compares filesystems by identity, so code that
makes local PATHs to compare with others takes this instance, not a new
MAKE-LOCAL-FILESYSTEM."
  *local-filesystem*)

(defun %parse-file-uri (uri)
  "Path of a file: URI (RFC 8089): an empty or `localhost` authority (any
other host is a PATH-ERROR), the path percent-decoded as UTF-8 (a malformed
escape stays literal)."
  (let* ((authority-p (and (>= (length uri) 7)
                           (string-equal (subseq uri 0 7) "file://")))
         (rest (if authority-p (subseq uri 7) uri))
         (slash (unless (%drive-letter-prefix rest) ; file://C:/x: a drive, no host
                  (position #\/ rest)))
         (host (cond ((or (not authority-p) (%drive-letter-prefix rest)) "")
                     (slash (subseq rest 0 slash))
                     (t rest)))
         (path (cond ((or (not authority-p) (%drive-letter-prefix rest)) rest)
                     (slash (subseq rest slash))
                     (t ""))))
    (unless (member host '("" "localhost") :test #'string-equal)
      (error 'path-error :path uri :message "file:// URI names a host other than localhost"))
    (when (zerop (length path))
      (error 'path-error :path uri :message "file:// URI missing path"))
    (make-path (fs-parse *local-filesystem*
                         (encoding-protocol:percent-decode path :lenient t))
               :filesystem *local-filesystem*)))

(register-uri-scheme "file" #'%parse-file-uri)

(setf *filesystem* *local-filesystem*)
