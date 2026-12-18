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

(defgeneric fs-write-atomic-beneath (fs root relative bytes &key expected-hash mode)
  (:documentation "FS-WRITE-ATOMIC of BYTES to the file RELATIVE reaches
beneath ROOT (EXPECTED-HASH, MODE, CONTENT-HASH-MISMATCH and its restarts as
there). Missing parent directories are made beneath ROOT; a final in-root
link is written through (the link stays). An existing directory or non-regular
file is not replaced: PATH-ERROR. → (values hash written-p resolved)."))

;;; --- facade -----------------------------------------------------------------

(defun %beneath-segments (relative)
  "RELATIVE (a string, or a relative PATH or pathname) → its segment strings.
An absolute RELATIVE signals PATH-ESCAPE."
  (let ((posix (%designator-posix relative)))
    (when (and (plusp (length posix)) (char= (char posix 0) #\/))
      (error 'path-escape :path posix :message "an absolute path is not beneath a root"))
    (remove-if (lambda (s) (or (zerop (length s)) (string= s ".")))
               (uiop:split-string posix :separator "/"))))

(defun %beneath-call (root fn)
  (let* ((r (ensure-path root :directory t))
         (fs (path-filesystem r)))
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

(defun write-bytes-beneath (root relative bytes &key expected-hash mode)
  "Atomic write of BYTES to RELATIVE beneath ROOT, compare-and-swap on
EXPECTED-HASH; see FS-WRITE-ATOMIC-BENEATH. → (values hash written-p resolved)."
  (%beneath-call root (lambda (fs r)
                        (fs-write-atomic-beneath fs r (%beneath-segments relative) bytes
                                                 :expected-hash expected-hash :mode mode))))

(defun write-text-beneath (root relative text &key expected-hash mode)
  "WRITE-BYTES-BENEATH of TEXT as UTF-8."
  (write-bytes-beneath root relative (utf8-encode text) :expected-hash expected-hash :mode mode))
