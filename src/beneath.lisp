(in-package #:cl-stack-pathlib)

;;; Operations beneath a root (#92): open, read, write, list and stat a path
;;; RELATIVE under ROOT such that no symlink and no `..` takes the operation
;;; out of ROOT, with no gap between the check and the use.
;;;
;;; Rule, on every backend: RELATIVE (a string with / separators, or a
;;; relative PATH) is resolved one segment at a time from ROOT. `.` is
;;; skipped; `..` goes back one resolved segment and signals PATH-ESCAPE above
;;; ROOT. A symlink is followed only when its target (absolute, or relative
;;; to the link's directory) stays under ROOT, else PATH-ESCAPE. More than 40
;;; links signal SYMLINK-LOOP. ROOT itself is trusted: a link there is
;;; followed once. Every operation returns, as its last value, RESOLVED: the
;;; root-relative POSIX string of what it reached ("." for ROOT).
;;;
;;; Local backend, SBCL on macOS and Linux: race-free. The walk holds a
;;; directory fd per segment (openat with O_NOFOLLOW|O_DIRECTORY), reads a
;;; link with readlinkat and walks its target from the fds it holds, and
;;; checks the last directory's own path (F_GETPATH, /proc/self/fd) is under
;;; ROOT. Files are opened with O_NOFOLLOW|O_NONBLOCK and fstat'ed: anything
;;; but a regular file is refused before a byte is read. Writes create a temp
;;; file with openat(O_CREAT|O_EXCL) in the parent's fd and renameat it.
;;; Not covered: a directory already opened by the walk and moved out of ROOT
;;; by another process before the last openat.
;;;
;;; Local backend elsewhere (other Lisps, Windows): every symlink on the path
;;; is refused (PATH-ESCAPE), then the plain path operation runs. That is
;;; still check-then-use: a link created in between is not seen.
;;;
;;; Memory and zip backends: the same rule as a logical walk; in-image only.

(define-condition path-escape (path-error)
  ((root :initarg :root :reader path-escape-root :initform nil
         :documentation "The root the operation was confined to."))
  (:documentation "An operation beneath ROOT would leave it: `..` above ROOT,
a symlink whose target is outside ROOT, or (on a local backend with no
race-free walk) any symlink. PATH is the root-relative path given.")
  (:report (lambda (c s)
             (format s "~S leaves the root ~S~@[: ~A~]"
                     (path-error-path c) (path-escape-root c) (path-error-message c)))))

;;; --- protocol ---------------------------------------------------------------

(defgeneric fs-open-beneath (fs root relative)
  (:documentation "Open the regular file RELATIVE (a list of segment strings)
beneath the directory ROOT (a pathname of FS) for octet input. → (values
stream resolved). The caller closes STREAM. Missing: PATH-NOT-FOUND; a
directory, FIFO, socket or device: PATH-ERROR (never opened for a blocking
read); out of ROOT: PATH-ESCAPE."))

(defgeneric fs-stat-beneath (fs root relative)
  (:documentation "A FILE-STAT of what RELATIVE reaches beneath ROOT (in-root
links followed; kind :FILE, :DIRECTORY or :OTHER). → (values file-stat
resolved). Missing: PATH-NOT-FOUND."))

(defgeneric fs-iterdir-beneath (fs root relative)
  (:documentation "Entries of the directory RELATIVE reaches beneath ROOT, as
(name . kind) with KIND the entry's own kind (:FILE, :DIRECTORY, :SYMLINK or
:OTHER; links are not followed), in no particular order, without . and ...
→ (values entries resolved). Not a directory: PATH-ERROR."))

(defgeneric fs-write-atomic-beneath (fs root relative bytes &key expected-hash mode check)
  (:documentation "FS-WRITE-ATOMIC of BYTES to the file RELATIVE reaches
beneath ROOT (EXPECTED-HASH, MODE, CONTENT-HASH-MISMATCH and its restarts as
there). Missing parent directories are made beneath ROOT; a final in-root
link is written through (the link stays). An existing directory or non-regular
file is not replaced: PATH-ERROR. CHECK: NIL, or a function of RESOLVED called
once after the walk has fixed the target (links followed) and before any
directory or file is made, outside the compare-and-swap lock; its value is
ignored; a non-local exit from it leaves the tree unchanged and its condition
propagates as is. Every method takes and honours CHECK. → (values hash
written-p resolved)."))

;;; --- facade -----------------------------------------------------------------

;;; --- logical walk (memory, zip; local without a race-free walk) ------------

(defconstant +beneath-max-links+ 40)

(defun %beneath-join (segments)
  (format nil "~{~A~^/~}" segments))

(defun %beneath-split (posix)
  "Segments of the POSIX string, without empty ones and `.`."
  (remove-if (lambda (s) (or (zerop (length s)) (string= s ".")))
             (uiop:split-string posix :separator "/")))

(defun %beneath-escape (fs root segments message &rest args)
  (error 'path-escape :filesystem fs :root root :path (%beneath-join segments)
                      :message (apply #'format nil message args)))

(defgeneric fs-beneath-refuses-links-p (fs)
  (:documentation "True when FS has no race-free walk for the *-BENEATH operations, so
they refuse every symlink. Default NIL: links are followed while they stay
under the root. The local backend answers T on Lisps other than SBCL on macOS
/ Linux, and on Windows.")
  (:method ((fs filesystem)) nil)
  (:method ((fs local-filesystem))
    #+(and sbcl unix (or darwin linux)) nil
    #-(and sbcl unix (or darwin linux)) t))

(defun %logical-beneath (fs root segments &key create)
  "Walk SEGMENTS beneath ROOT by path (see the rule above). CREATE: T makes
missing parent directories during the walk; :DEFER makes none and returns them
in PENDING, the directory pathnames to make, parents first (nothing exists
under a missing directory, so the rest of that walk is lexical). → (values
pathname resolved exists-p pending), RESOLVED the root-relative string (\".\"
for ROOT)."
  (mapc #'%beneath-c-name segments)
  (let* ((real (fs-resolve fs root :strict t))
         (root-segs (%beneath-split (as-posix (%wrap fs real))))
         (refuse (fs-beneath-refuses-links-p fs))
         (stack '())
         (pending '())                  ; (depth . directory pathname), deepest first
         (todo (copy-list segments))
         (links 0))
    (flet ((at (segs)
             (if segs (fs-join fs real (%beneath-join segs)) real)))
      (loop
        (when (null todo)
          (let ((segs (reverse stack)))
            (when pending
              (error 'path-error :filesystem fs :path (at segs)
                                 :message "is a directory; write needs a file"))
            (return (values (at segs) (if segs (%beneath-join segs) ".") t nil))))
        (let ((seg (pop todo)))
          (cond
            ((string= seg "."))
            ((string= seg "..")
             (if stack
                 (progn
                   (pop stack)
                   (setf pending (remove-if (lambda (p) (> (car p) (length stack))) pending)))
                 (%beneath-escape fs root segments "`..` above the root")))
            (t
             (let ((cand (at (reverse (cons seg stack)))))
               (cond
                 ((fs-symlink-p fs cand)
                  (when refuse
                    (%beneath-escape fs root segments
                                     "~A is a symlink; symlinks are refused where no race-free walk exists"
                                     (%beneath-join (reverse (cons seg stack)))))
                  (when (> (incf links) +beneath-max-links+)
                    (error 'symlink-loop :filesystem fs :path cand
                                         :message "too many levels of symbolic links"))
                  (let* ((target (as-posix (%wrap fs (fs-read-symlink fs cand))))
                         (tsegs (%beneath-split target)))
                    (if (and (plusp (length target)) (char= (char target 0) #\/))
                        (let ((n (length root-segs)))
                          (unless (and (>= (length tsegs) n)
                                       (every #'string= root-segs tsegs))
                            (%beneath-escape fs root segments "the link ~A points outside the root"
                                             (%beneath-join (reverse (cons seg stack)))))
                          (setf stack '()
                                pending '()
                                todo (append (nthcdr n tsegs) todo)))
                        (setf todo (append tsegs todo)))))
                 ((null todo)
                  (push seg stack)
                  (let ((segs (reverse stack)))
                    (return (values cand (%beneath-join segs)
                                    (and (null pending) (fs-exists-p fs cand))
                                    (mapcar #'cdr (reverse pending))))))
                 ((fs-directory-p fs cand) (push seg stack))
                 ((fs-exists-p fs cand)
                  (error 'path-error :filesystem fs :path cand :message "not a directory"))
                 (create
                  (let ((dir (fs-parse fs (as-posix (%wrap fs cand)) :directory t)))
                    (push seg stack)
                    (if (eq create :defer)
                        (push (cons (length stack) dir) pending)
                        (fs-mkdir fs dir :parents nil :exist-ok t))))
                 (t
                  (error 'path-not-found :filesystem fs :path cand
                                         :message "path does not exist")))))))))))

(defun %beneath-kind (fs pathname)
  "Kind of PATHNAME itself (links not followed)."
  (cond ((fs-symlink-p fs pathname) :symlink)
        ((fs-directory-p fs pathname) :directory)
        ((fs-file-p fs pathname) :file)
        (t :other)))

(defun %beneath-regular (fs pathname what)
  "Signal unless PATHNAME is a regular file."
  (cond ((fs-directory-p fs pathname)
         (error 'path-error :filesystem fs :path pathname
                            :message (format nil "is a directory; ~A needs a file" what)))
        ((not (fs-file-p fs pathname))
         (error 'path-error :filesystem fs :path pathname
                            :message "not a regular file (a pipe, socket or device)"))))

(defmethod fs-open-beneath ((fs filesystem) root relative)
  (multiple-value-bind (pn resolved exists) (%logical-beneath fs root relative)
    (unless exists
      (error 'path-not-found :filesystem fs :path pn :message "file does not exist"))
    (%beneath-regular fs pn "open")
    (values (fs-open fs pn) resolved)))

(defmethod fs-stat-beneath ((fs filesystem) root relative)
  (multiple-value-bind (pn resolved exists) (%logical-beneath fs root relative)
    (unless exists
      (error 'path-not-found :filesystem fs :path pn :message "path does not exist"))
    (values (fs-stat fs pn) resolved)))

(defmethod fs-iterdir-beneath ((fs filesystem) root relative)
  (multiple-value-bind (pn resolved exists) (%logical-beneath fs root relative)
    (unless exists
      (error 'path-not-found :filesystem fs :path pn :message "directory does not exist"))
    (unless (fs-directory-p fs pn)
      (error 'path-error :filesystem fs :path pn :message "not a directory"))
    (values (mapcar (lambda (child)
                      (cons (car (last (%beneath-split (as-posix (%wrap fs child)))))
                            (%beneath-kind fs child)))
                    (fs-iterdir fs pn))
            resolved)))

(defmethod fs-write-atomic-beneath ((fs filesystem) root relative bytes
                                    &key expected-hash mode check)
  (multiple-value-bind (pn resolved exists pending)
      (%logical-beneath fs root relative :create (if check :defer t))
    (when (string= resolved ".")
      (error 'path-error :filesystem fs :path pn :message "is a directory; write needs a file"))
    (when exists
      (%beneath-regular fs pn "write"))
    ;; The target is fixed and nothing is made yet: the check, not wrapped.
    (when check
      (funcall check resolved))
    (dolist (dir pending)
      (fs-mkdir fs dir :parents nil :exist-ok t))
    (multiple-value-bind (p hash written-p)
        (fs-write-atomic fs pn bytes :expected-hash expected-hash :mode mode)
      (declare (ignore p))
      (values hash written-p resolved))))

(defun %beneath-c-name (name)
  "NAME, a segment or path string bound for the OS; signals PATH-ESCAPE if it
holds a NUL, which a C string would end at (#102): the name checked here must
be the name the OS sees."
  (when (find (code-char 0) name)
    (error 'path-escape :path name :message "a NUL in a path beneath a root"))
  name)

(defun %beneath-segments (relative)
  "RELATIVE (a string, or a relative PATH or pathname) → its segment strings.
An absolute RELATIVE, or one holding a NUL, signals PATH-ESCAPE."
  (let ((posix (%beneath-c-name (%designator-posix relative))))
    (when (and (plusp (length posix)) (char= (char posix 0) #\/))
      (error 'path-escape :path posix :message "an absolute path is not beneath a root"))
    (remove-if (lambda (s) (or (zerop (length s)) (string= s ".")))
               (uiop:split-string posix :separator "/"))))

(defun %beneath-call (root fn)
  (let* ((r (ensure-path root :directory t))
         (fs (path-filesystem r)))
    (%beneath-c-name (as-posix r))
    (funcall fn fs (fs-absolute fs (path-pathname r)))))

(defun open-beneath (root relative)
  "Octet input stream on the regular file RELATIVE beneath ROOT; see
FS-OPEN-BENEATH. → (values stream resolved)."
  (%beneath-call root (lambda (fs r) (fs-open-beneath fs r (%beneath-segments relative)))))

(defun read-bytes-beneath (root relative)
  "Octets of the regular file RELATIVE beneath ROOT. → (values octets resolved)."
  (multiple-value-bind (s resolved) (open-beneath root relative)
    (unwind-protect
         (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
               (buf (make-array 65536 :element-type '(unsigned-byte 8))))
           (loop for n = (read-sequence buf s)
                 while (plusp n)
                 do (loop for i below n do (vector-push-extend (aref buf i) out)))
           (values (coerce out '(simple-array (unsigned-byte 8) (*))) resolved))
      (close s))))

(defun stat-beneath (root relative)
  "FILE-STAT of what RELATIVE reaches beneath ROOT. → (values file-stat resolved)."
  (%beneath-call root (lambda (fs r) (fs-stat-beneath fs r (%beneath-segments relative)))))

(defun iterdir-beneath (root relative)
  "Entries (name . kind) of the directory RELATIVE beneath ROOT. → (values
entries resolved)."
  (%beneath-call root (lambda (fs r) (fs-iterdir-beneath fs r (%beneath-segments relative)))))

(defun write-bytes-beneath (root relative bytes &key expected-hash mode check)
  "Atomic write of BYTES to RELATIVE beneath ROOT, compare-and-swap on
EXPECTED-HASH; see FS-WRITE-ATOMIC-BENEATH. CHECK: NIL or a function of the
resolved root-relative string, called once after the walk fixed the target and
before anything is made or written; a non-local exit from it (a refusal)
leaves the tree unchanged. → (values hash written-p resolved)."
  (%beneath-call root (lambda (fs r)
                        (fs-write-atomic-beneath fs r (%beneath-segments relative) bytes
                                                 :expected-hash expected-hash :mode mode
                                                 :check check))))

(defun write-text-beneath (root relative text &key expected-hash mode check)
  "WRITE-BYTES-BENEATH of TEXT as UTF-8 (CHECK passed on)."
  (write-bytes-beneath root relative (utf8-encode text)
                       :expected-hash expected-hash :mode mode :check check))
