(in-package #:cl-stack-pathlib)

;;; Filesystem protocol — CLOS SPI (java.nio.file.FileSystem-shaped).
;;; Backends specialize these generics. Facade functions bind *filesystem*
;;; / path-filesystem and call through here.

(defclass filesystem ()
  ((name :initarg :name :reader filesystem-name :initform "filesystem")
   (separator :initarg :separator :reader filesystem-separator :initform "/")))

(defun filesystem-p (x) (typep x 'filesystem))

(defvar *filesystem* nil
  "Default filesystem for string/pathname designators.
   Bound to a LOCAL-FILESYSTEM at load of the local backend.")

(defmacro with-filesystem ((fs) &body body)
  `(let ((*filesystem* ,fs)) ,@body))

;;; URI scheme dispatch — "file://…", "memory://…", "zip://archive!/entry".
;;; Backends register a handler that returns a PATH for the full URI string.

(defvar *uri-schemes* (make-hash-table :test #'equalp)
  "SCHEME-STRING → (lambda (uri) path).")

(defun register-uri-scheme (scheme handler)
  "Register HANDLER for URI SCHEME (e.g. \"zip\").
   HANDLER is a function of the full URI string that returns a PATH."
  (check-type scheme string)
  (check-type handler function)
  (setf (gethash scheme *uri-schemes*) handler)
  scheme)

(defun uri-scheme-handler (scheme)
  (gethash scheme *uri-schemes*))

(defun list-uri-schemes ()
  (loop for k being the hash-keys of *uri-schemes* collect k))

(defun uri-scheme (string)
  "Return the RFC 3986 scheme of STRING, or NIL.
   Rejects single-letter schemes so Windows `C:\\…` is not a URI."
  (when (stringp string)
    (let ((colon (position #\: string)))
      (when (and colon (>= colon 2) (<= colon 16)
                 (< (1+ colon) (length string))
                 (alpha-char-p (char string 0))
                 (loop for i from 1 below colon
                       always (let ((c (char string i)))
                                (or (alphanumericp c)
                                    (find c "+-." :test #'char=)))))
        (subseq string 0 colon)))))

(defgeneric fs-parse (fs designator &key directory)
  (:documentation "Parse DESIGNATOR into a pathname identity for FS."))

(defgeneric fs-join (fs base relative)
  (:documentation "Join BASE with a single RELATIVE component/path."))

(defgeneric fs-parent (fs pathname)
  (:documentation "Logical parent of PATHNAME (no filesystem access). The default is
POSIX path shape; a backend with other syntax specializes it."))
(defgeneric fs-name (fs pathname)
  (:documentation "Final component of PATHNAME as a string (no filesystem access)."))
(defgeneric fs-absolute (fs pathname &key defaults)
  (:documentation "PATHNAME, or when FS-ABSOLUTE-P is false of it, what it names from
DEFAULTS, a directory (default: the working directory)."))

(defgeneric fs-absolute-p (fs pathname)
  (:documentation "True when PATHNAME names one place whatever the working directory
is. On the local filesystem of Windows that takes a drive or a host (#158).")
  (:method (fs pathname) (uiop:absolute-pathname-p (fs-parse fs pathname))))
(defgeneric fs-resolve (fs pathname &key strict))
(defgeneric fs-normpath (fs pathname)
  (:documentation "PATHNAME with `.` and `..` collapsed lexically (no filesystem
access, links not resolved), as Python's os.path.normpath."))
(defgeneric fs-expanduser (fs pathname))

(defgeneric fs-exists-p (fs pathname))
(defgeneric fs-file-p (fs pathname))
(defgeneric fs-directory-p (fs pathname))
(defgeneric fs-symlink-p (fs pathname))
(defgeneric fs-readable-p (fs pathname))
(defgeneric fs-writable-p (fs pathname))
(defgeneric fs-executable-p (fs pathname)
  (:documentation "True when PATHNAME names a program file the caller may run.
The default: a regular file (FS-FILE-P) whose FS-STAT mode has an execute
bit; on a backend with no modes (mode NIL) every regular file counts. WHICH
and RESOLVE-COMMAND-LINE use it on every backend."))

(defgeneric fs-program-extensions (fs)
  (:documentation "File name extensions (strings such as \".EXE\") WHICH and
RESOLVE-COMMAND-LINE try after a bare program name when :PATHEXT is :DEFAULT.
The default is NIL; the local filesystem answers the PATHEXT variable on
Windows."))
(defgeneric fs-file-size (fs pathname))
(defgeneric fs-last-modified (fs pathname))

(defgeneric fs-iterdir (fs pathname))

(defgeneric fs-list-directory (fs directory)
  (:documentation "(values files subdirectories) of DIRECTORY, the children FS-WALK
visits: a link to a directory is a subdirectory, any other entry (a dangling
link included) a file. The default splits FS-ITERDIR with FS-DIRECTORY-P; a
backend that reads both at once specializes it. A directory that cannot be
read signals PATH-ERROR."))
(defgeneric fs-glob (fs pathname pattern &key recursive ignore)
  (:documentation "Paths under PATHNAME matching the glob PATTERN: fnmatch
syntax on each \"/\"-separated segment (\"*\", \"?\", \"[a-z]\", \"[!x]\",
backslash escapes), \"**\" for any number of directories; RECURSIVE matches
PATTERN at any depth. Results are files and directories under PATHNAME as
spelled; directory symlinks are listed, never descended. IGNORE is NIL, an
IGNORE-MATCHER (patterns relative to PATHNAME) or :AUTO (read .gitignore and
.ignore files found under PATHNAME); ignored entries are dropped and ignored
directories are not descended."))
(defgeneric fs-walk (fs pathname &key top-down follow-symlinks ignore limit)
  (:documentation "List of (dir files dirs) triples under PATHNAME. A symlink
is listed in DIRS when it leads to a directory, otherwise in FILES; a directory
symlink is walked only when FOLLOW-SYMLINKS is true (default NIL), and never
when it leads back to a directory being walked. IGNORE as
for FS-GLOB: ignored files are left out of FILES, ignored directories are left
out of DIRS and not walked. LIMIT, when non-NIL, is a non-negative integer: stop
after at most LIMIT listed files and directories, walking breadth-first and
cutting the last directory to fit (its omitted entries and directories are not
listed or descended)."))

(defgeneric fs-mkdir (fs pathname &key parents exist-ok))
(defgeneric fs-rmdir (fs pathname))
(defgeneric fs-unlink (fs pathname &key missing-ok))
(defgeneric fs-touch (fs pathname &key exist-ok))
(defgeneric fs-rename (fs source target &key replace))
(defgeneric fs-copy (fs source target &key replace)
  (:documentation "Copy SOURCE to TARGET on FS; → TARGET. A file is copied.
A directory is copied as a tree: TARGET becomes a directory, entries already
there and not in SOURCE stay, files are overwritten, symlinks are copied as
links (never followed), a file or link in the way of a directory is
replaced. REPLACE NIL and an existing TARGET signal PATH-EXISTS-ERROR
(restart OVERWRITE). Refused before any change with PATH-ERROR: a directory
into itself or a descendant; a file or link that would replace a directory,
at TARGET or inside the copied tree. A missing SOURCE signals
PATH-NOT-FOUND."))
(defgeneric fs-create-symlink (fs link target))
(defgeneric fs-read-symlink (fs pathname))
(defgeneric fs-read-bytes (fs pathname))
(defgeneric fs-write-bytes (fs pathname bytes &key append if-exists if-does-not-exist))
(defgeneric fs-make-temp (fs &key directory prefix suffix))
(defgeneric fs-same-p (fs a b))
(defgeneric fs-as-uri (fs pathname))

;;; --- H2a: ranged reads, hashes, atomic + CAS writes, stat, grep ------------
;;; Portable defaults live on FILESYSTEM (src/extensions.lisp) over
;;; FS-READ-BYTES / FS-ITERDIR / FS-FILE-SIZE / FS-LAST-MODIFIED; backends
;;; specialize for speed (local: file-position, streaming hash, rename(2)).

(defgeneric fs-read-range (fs pathname start end)
  (:documentation "Octets [START, END) of the file at PATHNAME as a fresh
(unsigned-byte 8) vector. END NIL means end of file; END past the size is
clamped; START at or past the size gives an empty vector. START > END
signals an ERROR. A missing file signals PATH-NOT-FOUND."))

(defgeneric fs-read-lines (fs pathname &key start end)
  (:documentation "Lines START..END (1-based, both inclusive; END NIL = to the
last line) of the UTF-8 file at PATHNAME, without terminators. Lines split at
LF; one trailing CR per line is removed; a final LF does not start an extra
empty line. Returns (values lines more-p), MORE-P true when lines exist after
END."))

(defgeneric fs-open (fs pathname
                     &key direction element-type if-exists if-does-not-exist)
  (:documentation "Open PATHNAME as a stream. DIRECTION is :INPUT (default) or
:OUTPUT. ELEMENT-TYPE is '(UNSIGNED-BYTE 8) (default) or 'CHARACTER (UTF-8).
For :OUTPUT, IF-EXISTS is :APPEND, :SUPERSEDE (default :ERROR) and
IF-DOES-NOT-EXIST is :CREATE or :ERROR (default :CREATE), as for CL:OPEN.
The caller closes the stream; prefer WITH-OPEN-PATH."))

(defgeneric fs-content-hash (fs pathname)
  (:documentation "Digest string of the file content, same format as
OCTETS-HASH (\"sha256:\" + 64 lowercase hex digits). A missing file signals
PATH-NOT-FOUND; a directory signals PATH-ERROR."))

(defgeneric fs-write-atomic (fs pathname bytes &key expected-hash mode)
  (:documentation "Replace the file at PATHNAME with BYTES so that readers see
the old or the new content, never a mix. Local: a temp file in the same
directory, then rename(2); no temp file survives success or failure. Missing
parent directories are created. Writes through a symlink (the link stays).

EXPECTED-HASH: NIL (no check), a digest string (the current content must have
that hash) or :ABSENT (the file must not exist). On mismatch signals
CONTENT-HASH-MISMATCH with restarts OVERWRITE (write anyway) and USE-CURRENT
(write nothing). Within one image the check and the write are atomic with
respect to other FS-WRITE-ATOMIC calls on the same target name (local and
memory backends hold a per-path lock; the condition is signalled after it is
released): of two CAS writes with the same EXPECTED-HASH one wins and the
other signals. Across processes, other spellings of one file (hard links,
case-folding volumes) and plain non-atomic writes, it stays best-effort.

MODE: NIL (default: an existing file keeps its mode, a new one gets the
process default, e.g. 0644) or permission bits (an integer, LOGAND #o7777).
Local POSIX: the temp file is created with open(2) O_CREAT|O_EXCL and MODE,
so it is never more readable than MODE; the umask applies, as in Python's
os.open (#o666 under umask 022 gives #o644). A kept mode is set after a
private #o600 create (mkstemp), exactly. A Lisp with no open(2) binding
creates with the default and chmods before the rename. Ignored on backends
without modes (see FS-CHMOD).

Returns (values pathname hash written-p): HASH is the digest of the content
now at PATHNAME (BYTES, or the current content after USE-CURRENT)."))

(defgeneric fs-atomic-replace (fs target octets mode)
  (:documentation "FS-WRITE-ATOMIC's second primitive: replace the file TARGET
(from FS-ATOMIC-WRITE-TARGET, not a directory) with OCTETS so that readers
see the old or the new content, creating missing parent directories. MODE
as for FS-WRITE-ATOMIC. FS-WRITE-ATOMIC calls it under the path lock, after
its argument and compare-and-swap checks. The default signals
UNSUPPORTED-OPERATION."))

(defgeneric fs-atomic-write-target (fs pathname)
  (:documentation "FS-WRITE-ATOMIC's first primitive: the file a write to
PATHNAME (absolute) replaces, its symlinks followed (a dangling link's
target included), as a pathname designator FS accepts. The default is
PATHNAME."))

(defgeneric fs-chmod (fs pathname mode)
  (:documentation "Set the permission bits of PATHNAME (symlinks followed) to
MODE, an integer (LOGAND #o7777 is used: #o755, #o644 …). Returns T when the
mode was set, NIL on a backend or platform without POSIX modes (memory, zip,
Windows), where it is a no-op. A missing PATHNAME signals PATH-NOT-FOUND."))

(defgeneric fs-stat (fs pathname &key follow-symlinks)
  (:documentation "A FILE-STAT for PATHNAME (FOLLOW-SYMLINKS default T; NIL
describes a symlink itself). A missing path signals PATH-NOT-FOUND."))

(defgeneric fs-file-identity (fs pathname &key follow-symlinks)
  (:documentation "The file PATHNAME names, whatever path names it: an opaque list
of integers, compared with EQUAL. Local backend: (device inode) on POSIX,
\(volume-serial file-index) on Windows. Two paths give EQUAL values when
they name the same file (hard links, symlinks followed, other spellings). An
in-place write or a rename keeps it; a file renamed over PATHNAME is another
file. FOLLOW-SYMLINKS (default T) NIL gives a symlink's own identity.
Signals PATH-NOT-FOUND (missing path), SYMLINK-LOOP, or UNSUPPORTED-OPERATION
where the backend or Lisp has no file identity (the memory backend; a local
Lisp without a binding) -- never a made-up value."))

(defgeneric fs-grep (fs root pattern &key ignore include regex case-insensitive max-results)
  (:documentation "Search the files under ROOT (or the file ROOT) line by line.
PATTERN: a string (literal substring, or a regex when REGEX is true, compiled
through FS-GREP-MATCHER) or a function of a line string returning the match
start index or NIL. IGNORE: as FS-WALK, default :AUTO. INCLUDE: NIL, a string
or a list of strings in .gitignore glob syntax relative to ROOT; a file is
searched when the INCLUDE matcher ignores it (i.e. a pattern matches it).
Symlinks under ROOT are not searched (as ripgrep), nor are files with a NUL
octet in their first 8000 octets or not valid UTF-8. Returns (values matches truncated-p): GREP-MATCH objects sorted by
path namestring (STRING<) then line; at most MAX-RESULTS of them, TRUNCATED-P
true when at least one more match existed."))

(defgeneric fs-grep-matcher (fs pattern &key case-insensitive)
  (:documentation "Hook: compile the regex string PATTERN into a function of a
line returning the match start or NIL. The default signals
UNSUPPORTED-OPERATION (cl-stack-pathlib carries no regex engine); a system
that loads one specializes this."))

(defmethod fs-symlink-p ((fs filesystem) pathname)
  (declare (ignore pathname))
  nil)

(defmethod fs-create-symlink ((fs filesystem) link target)
  (declare (ignore target))
  (%unsupported fs 'fs-create-symlink link))

(defmethod fs-read-symlink ((fs filesystem) pathname)
  (%unsupported fs 'fs-read-symlink pathname))

(defmethod fs-make-temp ((fs filesystem) &key directory prefix suffix)
  (declare (ignore directory prefix suffix))
  (%unsupported fs 'fs-make-temp nil))

(defclass read-only-filesystem (filesystem) ()
  (:documentation "Mixin for a backend that cannot change its tree: FS-MKDIR,
FS-RMDIR, FS-UNLINK, FS-TOUCH, FS-RENAME, FS-COPY, FS-WRITE-BYTES,
FS-WRITE-ATOMIC and FS-MAKE-TEMP signal UNSUPPORTED-OPERATION."))

(defmethod fs-mkdir ((fs read-only-filesystem) pathname &key parents exist-ok)
  (declare (ignore parents exist-ok))
  (%unsupported fs 'fs-mkdir pathname))

(defmethod fs-rmdir ((fs read-only-filesystem) pathname)
  (%unsupported fs 'fs-rmdir pathname))

(defmethod fs-unlink ((fs read-only-filesystem) pathname &key missing-ok)
  (declare (ignore missing-ok))
  (%unsupported fs 'fs-unlink pathname))

(defmethod fs-touch ((fs read-only-filesystem) pathname &key exist-ok)
  (declare (ignore exist-ok))
  (%unsupported fs 'fs-touch pathname))

(defmethod fs-rename ((fs read-only-filesystem) source target &key replace)
  (declare (ignore target replace))
  (%unsupported fs 'fs-rename source))

(defmethod fs-copy ((fs read-only-filesystem) source target &key replace)
  (declare (ignore target replace))
  (%unsupported fs 'fs-copy source))

(defmethod fs-write-bytes ((fs read-only-filesystem) pathname bytes &key append if-exists if-does-not-exist)
  (declare (ignore bytes append if-exists if-does-not-exist))
  (%unsupported fs 'fs-write-bytes pathname))

(defmethod fs-write-atomic ((fs read-only-filesystem) pathname bytes &key expected-hash mode)
  (declare (ignore bytes expected-hash mode))
  (%unsupported fs 'fs-write-atomic pathname))

(defmethod fs-make-temp ((fs read-only-filesystem) &key directory prefix suffix)
  (declare (ignore directory prefix suffix))
  (%unsupported fs 'fs-make-temp nil))

(defgeneric fs-create-exclusive (fs pathname kind)
  (:documentation "Make PATHNAME (a name FS-MAKE-TEMP picked) as a fresh KIND,
:FILE or :DIRECTORY, private to this user where the backend has modes (the
mkstemp / mkdtemp step of MAKE-TEMP-FILE and MAKE-TEMP-DIRECTORY). NIL when
something is already there: the caller picks another name. Never adopts an
existing file, directory or link. The default checks, then creates; a backend
with an atomic exclusive create specializes it."))

(defmethod fs-create-exclusive ((fs filesystem) pathname kind)
  (when (or (fs-symlink-p fs pathname) (fs-exists-p fs pathname))
    (return-from fs-create-exclusive nil))
  (handler-case
      (ecase kind
        (:file (fs-touch fs pathname :exist-ok nil) t)
        (:directory (fs-mkdir fs pathname :parents t :exist-ok nil) t))
    (path-exists-error () nil)))

;;; --- H2a value classes (defined here so backends can make them) ----------

(defclass file-stat ()
  ((path :initarg :path :reader file-stat-path
         :documentation "Pathname within the filesystem, as passed to FS-STAT.")
   (kind :initarg :kind :reader file-stat-kind
         :documentation ":FILE, :DIRECTORY, :SYMLINK (only with :FOLLOW-SYMLINKS NIL) or :OTHER.")
   (size :initarg :size :reader file-stat-size
         :documentation "Octets; 0 for directories.")
   (mtime :initarg :mtime :reader file-stat-mtime :initform nil
          :documentation "Universal time, or NIL when the backend does not track it.")
   (mode :initarg :mode :reader file-stat-mode :initform nil
         :documentation "Permission bits (LOGAND st_mode #o7777), or NIL when unknown.")
   (filesystem :initarg :filesystem :reader %file-stat-filesystem)
   (hash :initform nil :accessor %file-stat-hash-cache)
   (hasher :initform nil :accessor %file-stat-hasher))
  (:documentation "Result of FS-STAT. FILE-STAT-HASH is computed on first call."))

(defclass grep-match ()
  ((path :initarg :path :reader grep-match-path
         :documentation "Pathname from FS-GREP; PATH from the facade GREP.")
   (line :initarg :line :reader grep-match-line :documentation "1-based line number.")
   (column :initarg :column :reader grep-match-column
           :documentation "0-based character index of the first match on the line.")
   (text :initarg :text :reader grep-match-text :documentation "The line, without terminator."))
  (:documentation "One matching line. Several matches on one line give one GREP-MATCH."))
