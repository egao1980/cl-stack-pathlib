(in-package #:cl-stack-pathlib)

;;; Operations beneath a root (#92, #157): open, read, write, list and stat a
;;; path RELATIVE under ROOT such that nothing in it takes the operation out of
;;; ROOT, with no gap between the check and the use.
;;;
;;; Rule, on every backend: RELATIVE (a string with / separators, or a
;;; relative PATH) is resolved one segment at a time from ROOT. A segment that
;;; could mean anything but one entry of its directory is refused, never
;;; repaired, before any system call (%BENEATH-NAME-REFUSAL; on Windows also a
;;; drive, a stream, a device, a last dot or space). `.` is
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
;;; ROOT. On macOS RESOLVED has the names on disk (getattrlistat). Files are
;;; opened with O_NOFOLLOW|O_NONBLOCK and fstat'ed: anything but a regular
;;; file is refused before a byte is read. Writes create a temp file with
;;; openat(O_CREAT|O_EXCL) in the parent's fd and renameat it. A write whose
;;; directory was renamed or deleted while :CHECK ran walks again (#161).
;;; Not covered: a directory already opened by the walk and moved out of ROOT
;;; by another process before the last openat.
;;;
;;; Local backend, SBCL on Windows: the same walk with NtCreateFile
;;; (win32-beneath.lisp); every link is refused, and RESOLVED has the names on
;;; disk.
;;;
;;; Local backend on other Lisps: every symlink on the path
;;; is refused (PATH-ESCAPE), then the plain path operation runs. That is
;;; still check-then-use: a link created in between is not seen.
;;;
;;; Memory and zip backends: the same rule as a logical walk; in-image only.

(define-condition path-escape (path-error)
  ((root :initarg :root :reader path-escape-root :initform nil
         :documentation "The root the operation was confined to.")
   (reason :initarg :reason :reader path-escape-reason :initform nil
           :documentation "What was refused, a keyword: :ABSOLUTE a leading `/`;
:PARENT `..` above ROOT; :NUL; :SEPARATOR a `\\` (or, in a segment, a `/`);
:COLON a drive or stream; :TRAILING a last dot or space; :DEVICE a device name;
:CHARACTER one no Windows name holds; :LINK a link out of ROOT, or any link
where links are refused; :ALIAS not the entry's own name (8.3); :OUTSIDE moved
out of ROOT meanwhile."))
  (:documentation "A path is refused beneath ROOT: it leaves it, or its name does not
mean one entry under it (see PATH-ESCAPE-REASON). PATH is the root-relative path
given.")
  (:report (lambda (c s)
             (format s "~S is refused beneath the root ~S~@[: ~A~]"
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
after the walk has fixed the target (links followed) and before any
directory or file is made, outside the compare-and-swap lock; once, and again
only when the path leads to another target by the time it returns. Its value is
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

(defun %beneath-escape (fs root segments reason message &rest args)
  (error 'path-escape :filesystem fs :root root :path (%beneath-join segments)
                      :reason reason :message (apply #'format nil message args)))

(defgeneric %beneath-name-rule (fs)
  (:documentation "Which names FS refuses beneath a root. :LOGICAL: the paths of
FS go through FS-PARSE, to which `\\` and a drive letter mean something. :WINDOWS:
what Win32 reads as something other than a name. :POSIX: any octets but `/`.")
  (:method ((fs filesystem)) :logical)
  (:method ((fs local-filesystem))
    (cond ((uiop:os-windows-p) :windows)
          (t #+(and sbcl unix (or darwin linux)) :posix
             #-(and sbcl unix (or darwin linux)) :logical))))

(defun %windows-device-name-p (name)
  "True when Win32 takes NAME for a device, in whatever directory: the part before
the first dot decides, trailing spaces apart."
  (let ((stem (string-right-trim " " (subseq name 0 (position #\. name)))))
    (or (member stem '("CON" "PRN" "AUX" "NUL" "CONIN$" "CONOUT$") :test #'string-equal)
        (and (= (length stem) 4)
             (member (subseq stem 0 3) '("COM" "LPT") :test #'string-equal)
             (or (char<= #\1 (char stem 3) #\9)
                 ;; superscript 1, 2 and 3 count as digits there
                 (member (char-code (char stem 3)) '(#xB9 #xB2 #xB3)))))))

(defun %beneath-name-refusal (rule name)
  "Why the segment NAME is refused under RULE: (values reason message), or NIL."
  (cond ((find (code-char 0) name) (values :nul "a NUL in a path beneath a root"))
        ((find #\/ name) (values :separator "a `/` inside a segment"))
        ((eq rule :posix) nil)
        ((find #\\ name) (values :separator "`\\` is a separator, not part of a name"))
        ((eq rule :logical)
         (when (%drive-letter-component-p name) (values :colon "a drive")))
        ((find #\: name) (values :colon "`:` names a drive or a stream"))
        ((find-if (lambda (c) (or (< (char-code c) 32) (find c "*?\"<>|"))) name)
         (values :character "a character no Windows name holds"))
        ((member name '("" "." "..") :test #'string=) nil)
        ((%windows-device-name-p name) (values :device "a Windows device name"))
        ((find (char name (1- (length name))) ". ")
         (values :trailing "Windows drops a last dot or space"))))

(defun %beneath-check-names (fs root segments &optional (given segments))
  "Signal PATH-ESCAPE for the first of SEGMENTS that is no plain name to FS. Every
walk starts here, before any system call. GIVEN: the path to report."
  (let ((rule (%beneath-name-rule fs)))
    (dolist (seg segments)
      (multiple-value-bind (reason message) (%beneath-name-refusal rule seg)
        (when reason
          (%beneath-escape fs root given reason "~S: ~A" seg message))))))

(defgeneric fs-beneath-refuses-links-p (fs)
  (:documentation "True when the *-BENEATH operations on FS refuse every link instead
of following it. Default NIL: links are followed while they stay under the root.
The local backend answers T on Windows, and on Lisps other than SBCL on macOS /
Linux.")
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
  (%beneath-check-names fs root segments)
  (let* ((real (fs-resolve fs root :strict t))
         (root-segs (%beneath-split (as-posix (%wrap fs real))))
         (refuse (fs-beneath-refuses-links-p fs))
         (short-names (eq :windows (%beneath-name-rule fs)))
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
                 (%beneath-escape fs root segments :parent "`..` above the root")))
            (t
             (let ((cand (at (reverse (cons seg stack)))))
               (cond
                 ((fs-symlink-p fs cand)
                  (when refuse
                    (%beneath-escape fs root segments :link "~A is a link; links are refused here"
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
                            (%beneath-escape fs root segments :link "the link ~A points outside the root"
                                             (%beneath-join (reverse (cons seg stack)))))
                          (progn
                            (%beneath-check-names fs root (nthcdr n tsegs) segments)
                            (setf stack '()
                                  pending '()
                                  todo (append (nthcdr n tsegs) todo))))
                        (progn
                          (%beneath-check-names fs root tsegs segments)
                          (setf todo (append tsegs todo))))))
                 ((and short-names (find #\~ seg) (fs-exists-p fs cand)
                       (notany (lambda (child)
                                 (string-equal seg (car (last (%beneath-split (as-posix (%wrap fs child)))))))
                               (fs-iterdir fs (at (reverse stack)))))
                  (%beneath-escape fs root segments :alias "~A is not the name of an entry" seg))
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
    ;; An archive may hold `..` or one name twice.
    (let ((seen (make-hash-table :test 'equal)))
      (values (loop for child in (fs-iterdir fs pn)
                    for name = (car (last (%beneath-split (as-posix (%wrap fs child)))))
                    unless (or (null name) (string= name "..") (gethash name seen))
                      collect (cons name (%beneath-kind fs child))
                      and do (setf (gethash name seen) t))
              resolved))))

(defmethod fs-write-atomic-beneath ((fs filesystem) root relative bytes
                                    &key expected-hash mode check)
  (let ((checked nil))                  ; the last RESOLVED the check returned on
    (loop repeat (1+ +beneath-max-links+)
          do (multiple-value-bind (pn resolved exists pending)
                 (%logical-beneath fs root relative :create (if check :defer t))
               (when (string= resolved ".")
                 (error 'path-error :filesystem fs :path pn
                                    :message "is a directory; write needs a file"))
               (when exists
                 (%beneath-regular fs pn "write"))
               (cond ((and check (not (equal resolved checked)))
                      ;; The target is fixed and nothing is made yet: the check,
                      ;; not wrapped. It may take its time, so walk again after it.
                      (funcall check resolved)
                      (setf checked resolved))
                     (t
                      (dolist (dir pending)
                        (fs-mkdir fs dir :parents nil :exist-ok t))
                      (return-from fs-write-atomic-beneath
                        (multiple-value-bind (p hash written-p)
                            (fs-write-atomic fs pn bytes :expected-hash expected-hash :mode mode)
                          (declare (ignore p))
                          (values hash written-p resolved)))))))
    (error 'path-error :filesystem fs :path (%beneath-join relative)
                       :message "the path kept changing under the walk")))

(defun %beneath-c-name (name)
  "NAME, a segment or path string bound for the OS; signals PATH-ESCAPE if it
holds a NUL, which a C string would end at (#102): the name checked here must
be the name the OS sees."
  (when (find (code-char 0) name)
    (error 'path-escape :path name :reason :nul :message "a NUL in a path beneath a root"))
  name)

(defun %beneath-segments (relative)
  "RELATIVE (a string, or a relative PATH or pathname) → its segment strings.
PATH-ESCAPE for an absolute one, one that holds a NUL, and a pathname with a drive."
  (let ((posix (%beneath-c-name (%designator-posix relative))))
    (flet ((refuse (reason message)
             (error 'path-escape :path posix :reason reason :message message)))
      (when (and (plusp (length posix)) (char= (char posix 0) #\/))
        (refuse :absolute "an absolute path is not beneath a root"))
      ;; #P"C:x" is relative to the current directory of a drive.
      (when (and (pathnamep relative) (stringp (pathname-device relative)))
        (refuse :colon "a drive is not beneath a root")))
    (remove-if (lambda (s) (or (zerop (length s)) (string= s ".")))
               (uiop:split-string posix :separator "/"))))

(defun %beneath-hash-stream (stream)
  "SHA-256 content hash of the octets left in STREAM."
  (let ((state (%sha256-init))
        (buf (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (%sha256-update state buf :end n))
    (%sha256-final state)))

(defgeneric %fs-hash-beneath (fs root relative)
  (:documentation "Content hash of the regular file RELATIVE reaches beneath ROOT now.")
  (:method ((fs filesystem) root relative)
    (multiple-value-bind (pn resolved exists) (%logical-beneath fs root relative)
      (declare (ignore resolved))
      (unless exists
        (error 'path-not-found :filesystem fs :path pn :message "file does not exist"))
      (%beneath-regular fs pn "hash")
      (fs-content-hash fs pn)))
  (:method ((fs local-filesystem) root relative)
    (with-open-stream (s (values (fs-open-beneath fs root relative)))
      (%beneath-hash-stream s))))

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
  "FILE-STAT of what RELATIVE reaches beneath ROOT. → (values file-stat resolved).
Its FILE-STAT-HASH reads the file beneath ROOT too: PATH-ESCAPE when RELATIVE
leads out of it by then."
  (%beneath-call
   root
   (lambda (fs r)
     (let ((segments (%beneath-segments relative)))
       (multiple-value-bind (stat resolved) (fs-stat-beneath fs r segments)
         (setf (%file-stat-hasher stat)
               (lambda () (%fs-hash-beneath fs r segments)))
         (values stat resolved))))))

(defun iterdir-beneath (root relative)
  "Entries (name . kind) of the directory RELATIVE beneath ROOT. → (values
entries resolved)."
  (%beneath-call root (lambda (fs r) (fs-iterdir-beneath fs r (%beneath-segments relative)))))

(defun write-bytes-beneath (root relative bytes &key expected-hash mode check)
  "Atomic write of BYTES to RELATIVE beneath ROOT, compare-and-swap on
EXPECTED-HASH; see FS-WRITE-ATOMIC-BENEATH. CHECK: NIL or a function of the
resolved root-relative string, called after the walk fixed the target and
before anything is made or written (again only if the target changed meanwhile);
a non-local exit from it (a refusal) leaves the tree unchanged.
→ (values hash written-p resolved)."
  (%beneath-call root (lambda (fs r)
                        (fs-write-atomic-beneath fs r (%beneath-segments relative) bytes
                                                 :expected-hash expected-hash :mode mode
                                                 :check check))))

(defun write-text-beneath (root relative text &key expected-hash mode check)
  "WRITE-BYTES-BENEATH of TEXT as UTF-8 (CHECK passed on)."
  (write-bytes-beneath root relative (utf8-encode text)
                       :expected-hash expected-hash :mode mode :check check))
