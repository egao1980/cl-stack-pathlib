(in-package #:cl-stack-pathlib)

;;; Race-free operations beneath a root on the local filesystem, SBCL on
;;; macOS and Linux (#92); the rule is in beneath.lisp. Every object is
;;; reached through directory fds this walk holds: openat with O_NOFOLLOW per
;;; segment, a link read with readlinkat and its target walked again from the
;;; held fds. SBCL on Windows: win32-beneath.lisp. Elsewhere the local backend
;;; uses the logical walk and refuses every symlink.

#+(and sbcl unix (or darwin linux))
(progn

(defconstant +beneath-o-cloexec+ #+darwin #x1000000 #+linux #x80000)
(defconstant +beneath-f-getpath+ 50)              ; darwin fcntl F_GETPATH
(defconstant +beneath-dirent-type+ #+darwin 20 #+linux 18)
(defconstant +beneath-dirent-name+ #+darwin 21 #+linux 19)

(defmacro %beneath-libc (name &rest type)
  "The foreign function NAME of TYPE, (function result arg-types...)."
  `(sb-alien:extern-alien ,name (function ,@type)))

(defun %beneath-errno () (sb-alien:get-errno))

(defun %beneath-openat (dirfd name flags &optional (mode 0))
  "openat(2): the fd, or minus errno."
  (let ((fd (sb-alien:alien-funcall
             (%beneath-libc "openat" sb-alien:int sb-alien:int sb-alien:c-string sb-alien:int
                            &optional sb-alien:unsigned-int)
             dirfd (%beneath-c-name name) (logior flags +beneath-o-cloexec+) mode)))
    (if (minusp fd) (- (%beneath-errno)) fd)))

(defun %beneath-readlinkat (dirfd name)
  "readlinkat(2): the target string, or minus errno (EINVAL: not a link)."
  (%beneath-c-name name)
  (let ((buf (make-array 4096 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (let ((n (sb-alien:alien-funcall
                (%beneath-libc "readlinkat" sb-alien:long sb-alien:int sb-alien:c-string
                               sb-sys:system-area-pointer sb-alien:unsigned-long)
                dirfd name (sb-sys:vector-sap buf) (length buf))))
        (if (minusp n)
            (- (%beneath-errno))
            (utf8-decode (subseq buf 0 n)))))))

(defun %beneath-call-int (result)
  (if (minusp result) (- (%beneath-errno)) result))

(defun %beneath-mkdirat (dirfd name mode)
  (%beneath-c-name name)
  (%beneath-call-int
   (sb-alien:alien-funcall
    (%beneath-libc "mkdirat" sb-alien:int sb-alien:int sb-alien:c-string sb-alien:unsigned-int)
    dirfd name mode)))

(defun %beneath-renameat (dirfd from to)
  (%beneath-c-name from)
  (%beneath-c-name to)
  (%beneath-call-int
   (sb-alien:alien-funcall
    (%beneath-libc "renameat" sb-alien:int sb-alien:int sb-alien:c-string
                   sb-alien:int sb-alien:c-string)
    dirfd from dirfd to)))

(defun %beneath-unlinkat (dirfd name)
  (%beneath-c-name name)
  (%beneath-call-int
   (sb-alien:alien-funcall
    (%beneath-libc "unlinkat" sb-alien:int sb-alien:int sb-alien:c-string sb-alien:int)
    dirfd name 0)))

(defun %beneath-close (fd)
  (sb-alien:alien-funcall (%beneath-libc "close" sb-alien:int sb-alien:int) fd))

(defun %beneath-fd-path (fd)
  "The path the kernel has for FD (F_GETPATH, /proc/self/fd), or NIL."
  #+darwin
  (let ((buf (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)))
    (sb-sys:with-pinned-objects (buf)
      (when (zerop (sb-alien:alien-funcall
                    (%beneath-libc "fcntl" sb-alien:int sb-alien:int sb-alien:int
                                   &optional sb-sys:system-area-pointer)
                    fd +beneath-f-getpath+ (sb-sys:vector-sap buf)))
        (utf8-decode (subseq buf 0 (or (position 0 buf) (length buf)))))))
  #+linux
  (handler-case (sb-posix:readlink (format nil "/proc/self/fd/~D" fd))
    (error () nil)))

(defun %beneath-fail (fs path what errno)
  (cond ((= errno sb-posix:enoent)
         (error 'path-not-found :filesystem fs :path path
                                :message (format nil "~A: path does not exist" what)))
        (t
         (error 'path-error :filesystem fs :path path
                            :message (format nil "~A failed: ~A" what (sb-int:strerror errno))))))

(defun %beneath-stat-of (fs pathname stat)
  (let ((kind (%mode-kind (sb-posix:stat-mode stat))))
    (make-instance 'file-stat
                   :path pathname :kind kind
                   :size (if (eq kind :file) (sb-posix:stat-size stat) 0)
                   :mtime (+ (sb-posix:stat-mtime stat) (encode-universal-time 0 0 0 1 1 1970 0))
                   :mode (logand (sb-posix:stat-mode stat) #o7777)
                   :filesystem fs)))

(defun %beneath-prefix-p (prefix list)
  (and (>= (length list) (length prefix))
       (every #'string= prefix list)))

(defun %beneath-same-name-p (a b)
  "A and B are one name but for case and Unicode normalisation."
  (flet ((fold (name)
           (sb-unicode:normalize-string
            (sb-unicode:casefold (sb-unicode:normalize-string name :nfd)) :nfd)))
    (or (string= a b) (string= (fold a) (fold b)))))
(defun %beneath-name-on-disk (dirfd name)
  "NAME, an entry of the directory DIRFD, as the disk spells it: on macOS by
getattrlistat(2), links not followed. NAME itself when nothing is there, or
when the OS answers with another name of the file (a hard link)."
  #-darwin (progn dirfd name)
  #+darwin
  (let ((request (make-array 6 :element-type '(unsigned-byte 32) :initial-element 0))
        (answer (make-array 1200 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; struct attrlist: ATTR_BIT_MAP_COUNT 5 (u16, u16 0), ATTR_CMN_NAME 1.
    (setf (aref request 0) 5
          (aref request 1) 1)
    (sb-sys:with-pinned-objects (request answer)
      (let ((sap (sb-sys:vector-sap answer)))
        (if (zerop (sb-alien:alien-funcall
                    (%beneath-libc "getattrlistat" sb-alien:int sb-alien:int
                                   sb-alien:c-string
                                   sb-sys:system-area-pointer sb-sys:system-area-pointer
                                   sb-alien:size-t sb-alien:unsigned-long)
                    dirfd (%beneath-c-name name) (sb-sys:vector-sap request)
                    sap (length answer) 1)) ; FSOPT_NOFOLLOW
            ;; u32 size, then attrreference: i32 offset from itself, u32 length.
            (let* ((start (+ 4 (sb-sys:signed-sap-ref-32 sap 4)))
                   (found (utf8-decode (subseq answer start (position 0 answer :start start)))))
              (if (%beneath-same-name-p found name) found name))
            name)))))
(defun %call-beneath (fs root segments fn &key final-directory create before)
  "Walk SEGMENTS beneath ROOT through held directory fds and call FN with
(dirfd name resolved): DIRFD the directory that holds the last segment, NAME
that segment (NIL when the walk ends on a directory: always with
FINAL-DIRECTORY, which opens the last segment as a directory too), RESOLVED
the root-relative string. A final segment that is a link is followed first;
FN opens NAME with O_NOFOLLOW and throws %BENEATH-RETRY when a link appeared
there since. CREATE T makes missing directories (mkdirat) during the walk;
CREATE :DEFER makes none while walking: a missing directory is an entry with
no fd, below which the walk is lexical. BEFORE: NIL or a function of (name
resolved) called once the target is fixed, before any deferred directory is
made (mkdirat, then openat O_NOFOLLOW from the held fds) and before FN. The
fds are closed when FN returns; FN's values are returned."
  (%beneath-check-names fs root segments)
  (let ((given (%beneath-join segments)))
    (flet ((escape (reason message &rest args)
             (apply #'%beneath-escape fs root segments reason message args)))
      (loop repeat (1+ +beneath-max-links+)
            do (let ((fds '()))
                 (unwind-protect
                      (let ((result
                              (multiple-value-list
                               (catch '%beneath-retry
                                 (let* ((root-fd (handler-case
                                                     (sb-posix:open (%native root)
                                                                    (logior sb-posix:o-rdonly sb-posix:o-directory +beneath-o-cloexec+))
                                                   (sb-posix:syscall-error (e)
                                                     (%beneath-fail fs root "open the root" (sb-posix:syscall-errno e)))))
                                        (root-segs (progn
                                                     (push root-fd fds)
                                                     (%beneath-split
                                                      (or (%beneath-fd-path root-fd)
                                                          (uiop:native-namestring (truename root))))))
                                        ;; (segment . fd), deepest first; fd NIL: a deferred
                                        ;; missing directory (only ever on top of the stack).
                                        (stack '())
                                        (todo (copy-list segments))
                                        (links 0))
                                   (labels ((cur () (or (cdr (find-if #'cdr stack)) root-fd))
                                            (pending-p () (and stack (null (cdar stack))))
                                            (resolved (&optional name)
                                              (let ((segs (append (reverse (mapcar #'car stack))
                                                                  (and name (list name)))))
                                                (if segs (%beneath-join segs) ".")))
                                            (verify ()
                                              ;; The names of (CUR) below the root by its own path,
                                              ;; or :UNKNOWN.
                                              (let* ((p (%beneath-fd-path (cur)))
                                                     (names (and p (%beneath-split p))))
                                                (cond ((null p) :unknown)
                                                      ((%beneath-prefix-p root-segs names)
                                                       (nthcdr (length root-segs) names))
                                                      (t (escape :outside "~A moved out of the root"
                                                                 (resolved))))))
                                            (adopt-names (names)
                                              ;; Spell the held directories as the disk does. NIL when
                                              ;; NAMES are not theirs: one was renamed since.
                                              (let ((held (reverse (remove nil stack :key #'cdr))))
                                                (cond ((eq names :unknown) t)
                                                      ((and (= (length names) (length held))
                                                            (every #'%beneath-same-name-p
                                                                   names (mapcar #'car held)))
                                                       (loop for entry in held
                                                             for name in names
                                                             do (setf (car entry) name))
                                                       t)
                                                      (t nil))))
                                            (materialise ()
                                              ;; Shallowest first: (CUR) is always the parent made or held.
                                              (dolist (entry (reverse stack))
                                                (unless (cdr entry)
                                                  (let ((r (%beneath-mkdirat (cur) (car entry) #o777)))
                                                    (when (and (minusp r) (/= (- r) sb-posix:eexist))
                                                      (%beneath-fail fs (resolved) "mkdirat" (- r))))
                                                  (let ((fd (%beneath-openat (cur) (car entry)
                                                                             (logior sb-posix:o-rdonly
                                                                                     sb-posix:o-directory
                                                                                     sb-posix:o-nofollow))))
                                                    (cond
                                                      ((>= fd 0)
                                                       (push fd fds)
                                                       (setf (cdr entry) fd))
                                                      ;; A link, a file or a removal raced in after
                                                      ;; BEFORE: walk again from scratch.
                                                      ((member (- fd) (list sb-posix:eloop sb-posix:enotdir
                                                                            sb-posix:enoent))
                                                       (throw '%beneath-retry :retry))
                                                      (t (%beneath-fail fs (resolved) "open" (- fd))))))))
                                            (finish (name)
                                              (let* ((below (verify))
                                                     (settled (adopt-names below)))
                                                (when (and create (not settled))
                                                  (throw '%beneath-retry :retry))
                                                (when (and name (not (pending-p)))
                                                  (setf name (%beneath-name-on-disk (cur) name)))
                                                (let ((resolved (resolved name)))
                                                  (when before
                                                    (funcall before name resolved)
                                                    (materialise))
                                                  ;; The names again, just before a write: one that
                                                  ;; changed since starts the walk over.
                                                  (when create
                                                    (let ((now (verify)))
                                                      (unless (and (if (eq below :unknown)
                                                                       (eq now :unknown)
                                                                       (equal now (reverse (mapcar #'car stack))))
                                                                   (or (null name)
                                                                       (string= name (%beneath-name-on-disk
                                                                                      (cur) name))))
                                                        (throw '%beneath-retry :retry))))
                                                  (funcall fn (cur) name resolved))))
                                            (splice (seg target)
                                              (when (> (incf links) +beneath-max-links+)
                                                (error 'symlink-loop :filesystem fs :path given
                                                                     :message "too many levels of symbolic links"))
                                              (let ((tsegs (%beneath-split target)))
                                                (cond ((and (plusp (length target))
                                                            (char= (char target 0) #\/))
                                                       (unless (%beneath-prefix-p root-segs tsegs)
                                                         (escape :link "the link ~A points outside the root" (resolved seg)))
                                                       (setf stack '()
                                                             todo (append (nthcdr (length root-segs) tsegs)
                                                                          todo)))
                                                      (t (setf todo (append tsegs todo)))))))
                                     (loop
                                       (when (null todo)
                                         (return (finish nil)))
                                       (let ((seg (pop todo)))
                                         (cond
                                           ((string= seg "."))
                                           ((string= seg "..")
                                            (if stack
                                                (pop stack)
                                                (escape :parent "`..` above the root")))
                                           ((pending-p)
                                            ;; Under a missing directory nothing exists: lexical.
                                            (if (and (null todo) (not final-directory))
                                                (return (finish seg))
                                                (push (cons seg nil) stack)))
                                           ((and (null todo) (not final-directory))
                                            (let ((target (%beneath-readlinkat (cur) seg)))
                                              (if (stringp target)
                                                  (splice seg target)
                                                  (return (finish seg)))))
                                           (t
                                            (let ((fd (%beneath-openat (cur) seg
                                                                       (logior sb-posix:o-rdonly
                                                                               sb-posix:o-directory
                                                                               sb-posix:o-nofollow))))
                                              (cond
                                                ((>= fd 0)
                                                 (push fd fds)
                                                 (push (cons seg fd) stack))
                                                ((and (= (- fd) sb-posix:enoent) (eq create :defer))
                                                 (push (cons seg nil) stack))
                                                ((and (= (- fd) sb-posix:enoent) create)
                                                 (let ((r (%beneath-mkdirat (cur) seg #o777)))
                                                   (when (and (minusp r) (/= (- r) sb-posix:eexist))
                                                     (%beneath-fail fs (resolved seg) "mkdirat" (- r))))
                                                 (push seg todo))
                                                ((= (- fd) sb-posix:enoent)
                                                 (%beneath-fail fs (resolved seg) "open" sb-posix:enoent))
                                                ((member (- fd) (list sb-posix:eloop sb-posix:enotdir))
                                                 (let ((target (%beneath-readlinkat (cur) seg)))
                                                   (if (stringp target)
                                                       (splice seg target)
                                                       (error 'path-error :filesystem fs
                                                                          :path (resolved seg)
                                                                          :message "not a directory"))))
                                                (t (%beneath-fail fs (resolved seg) "open" (- fd)))))))))))))))
                        (unless (eq (first result) :retry)
                          (return-from %call-beneath (values-list result))))
                   (dolist (fd fds) (%beneath-close fd)))))
      (error 'symlink-loop :filesystem fs :path given
                           :message "the path kept changing under the walk"))))

(defun %beneath-open-final (fs dirfd name resolved &key missing-ok)
  "fd of the regular file NAME in DIRFD (O_NOFOLLOW, O_NONBLOCK cleared after
the check) and its stat. A link there now: throw a retry. With MISSING-OK,
return NIL when NAME does not exist."
  (let ((fd (%beneath-openat dirfd name (logior sb-posix:o-rdonly sb-posix:o-nofollow
                                                sb-posix:o-nonblock))))
    (cond ((= (- fd) sb-posix:eloop) (throw '%beneath-retry :retry))
          ((= (- fd) sb-posix:enoent)
           (if missing-ok
               nil
               (%beneath-fail fs resolved "open" sb-posix:enoent)))
          ((minusp fd) (%beneath-fail fs resolved "open" (- fd)))
          (t
           (let ((stat (sb-posix:fstat fd)))
             (case (%mode-kind (sb-posix:stat-mode stat))
               (:file
                (sb-posix:fcntl fd sb-posix:f-setfl
                                (logandc2 (sb-posix:fcntl fd sb-posix:f-getfl)
                                          sb-posix:o-nonblock))
                (values fd stat))
               (:directory
                (%beneath-close fd)
                (error 'path-error :filesystem fs :path resolved :message "is a directory"))
               (t
                (%beneath-close fd)
                (error 'path-error :filesystem fs :path resolved
                                   :message "not a regular file (a pipe, socket or device)"))))))))

(defun %beneath-input-stream (fd)
  (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8)
                            :buffering :full :auto-close t))

(defmethod fs-open-beneath ((fs local-filesystem) root relative)
  (%call-beneath fs root relative
                 (lambda (dirfd name resolved)
                   (unless name
                     (error 'path-error :filesystem fs :path resolved :message "is a directory"))
                   (values (%beneath-input-stream (%beneath-open-final fs dirfd name resolved))
                           resolved))))

(defmethod fs-stat-beneath ((fs local-filesystem) root relative)
  (%call-beneath fs root relative
                 (lambda (dirfd name resolved)
                   (let ((pn (if (string= resolved ".") root (fs-join fs root resolved))))
                     (if (null name)
                         (values (%beneath-stat-of fs pn (sb-posix:fstat dirfd)) resolved)
                         (let ((fd (%beneath-openat dirfd name (logior sb-posix:o-rdonly
                                                                       sb-posix:o-nofollow
                                                                       sb-posix:o-nonblock))))
                           (cond ((>= fd 0)
                                  (unwind-protect
                                       (values (%beneath-stat-of fs pn (sb-posix:fstat fd)) resolved)
                                    (%beneath-close fd)))
                                 ((= (- fd) sb-posix:eloop) (throw '%beneath-retry :retry))
                                 ((= (- fd) sb-posix:enoent)
                                  (%beneath-fail fs resolved "stat" sb-posix:enoent))
                                 (t
                                  ;; Not openable (no read permission, a socket): lstat
                                  ;; by the directory's own path; metadata only.
                                  (let ((dir (%beneath-fd-path dirfd)))
                                    (unless dir (%beneath-fail fs resolved "stat" (- fd)))
                                    (values (%beneath-stat-of
                                             fs pn (sb-posix:lstat (format nil "~A/~A" dir name)))
                                            resolved))))))))))

(defun %beneath-dirent-name (sap)
  (let ((octets (loop for i from +beneath-dirent-name+
                      for b = (sb-sys:sap-ref-8 sap i)
                      until (zerop b)
                      collect b)))
    (utf8-decode (coerce octets '(vector (unsigned-byte 8))))))

(defun %beneath-entry-kind (dirfd name dtype)
  (case dtype
    (4 :directory)
    (8 :file)
    (10 :symlink)
    (0 (let ((dir (%beneath-fd-path dirfd)))     ; DT_UNKNOWN: lstat by name
         (if dir
             (handler-case
                 (%mode-kind (sb-posix:stat-mode
                                         (sb-posix:lstat (format nil "~A/~A" dir name))))
               (sb-posix:syscall-error () :other))
             :other)))
    (t :other)))

(defmethod fs-iterdir-beneath ((fs local-filesystem) root relative)
  (%call-beneath
   fs root relative
   (lambda (dirfd name resolved)
     (declare (ignore name))
     (let ((fd (%beneath-openat dirfd "." (logior sb-posix:o-rdonly sb-posix:o-directory))))
       (when (minusp fd) (%beneath-fail fs resolved "open" (- fd)))
       (let ((dir (sb-alien:alien-funcall
                   (%beneath-libc #+(and darwin x86-64) "fdopendir$INODE64"
                                  #-(and darwin x86-64) "fdopendir"
                                  sb-sys:system-area-pointer sb-alien:int)
                   fd)))
         (when (zerop (sb-sys:sap-int dir))
           (let ((e (%beneath-errno)))
             (%beneath-close fd)
             (%beneath-fail fs resolved "fdopendir" e)))
         (unwind-protect
              (values
               (loop for ent = (sb-alien:alien-funcall
                                (%beneath-libc #+(and darwin x86-64) "readdir$INODE64"
                                               #-(and darwin x86-64) "readdir"
                                               sb-sys:system-area-pointer sb-sys:system-area-pointer)
                                dir)
                     until (zerop (sb-sys:sap-int ent))
                     for entry-name = (%beneath-dirent-name ent)
                     unless (member entry-name '("." "..") :test #'string=)
                       collect (cons entry-name
                                     (%beneath-entry-kind dirfd entry-name
                                                          (sb-sys:sap-ref-8 ent +beneath-dirent-type+))))
               resolved)
           (sb-alien:alien-funcall
            (%beneath-libc "closedir" sb-alien:int sb-sys:system-area-pointer) dir)))))
   :final-directory t))

(defun %beneath-regular-mode (fs resolved stat)
  "Permission bits of STAT, a regular file; a link retries, anything else
signals a PATH-ERROR."
  (case (%mode-kind (sb-posix:stat-mode stat))
    (:file (logand (sb-posix:stat-mode stat) #o7777))
    (:symlink (throw '%beneath-retry :retry))
    (:directory
     (error 'path-error :filesystem fs :path resolved :message "is a directory"))
    (t
     (error 'path-error :filesystem fs :path resolved
                        :message "not a regular file (a pipe, socket or device)"))))
(defun %beneath-same-directory-p (dirfd dir)
  "True when the path DIR still names the directory DIRFD holds (same device
and inode), so a lookup by that path stays in it."
  (handler-case
      (let ((held (sb-posix:fstat dirfd))
            (named (sb-posix:lstat dir)))
        (and (= (sb-posix:stat-dev held) (sb-posix:stat-dev named))
             (= (sb-posix:stat-ino held) (sb-posix:stat-ino named))))
    (sb-posix:syscall-error () nil)))
(defun %beneath-target-mode (fs dirfd name resolved)
  "Permission bits of the regular file NAME in DIRFD, or NIL when missing.
Never reads its contents; a file that cannot be opened is lstat(2)ed by the
directory's own path (metadata only), checked before and after to still name
the directory DIRFD holds: a swapped ancestor retries the walk."
  (let ((fd (%beneath-openat dirfd name (logior sb-posix:o-rdonly
                                                sb-posix:o-nofollow
                                                sb-posix:o-nonblock))))
    (cond ((= (- fd) sb-posix:eloop) (throw '%beneath-retry :retry))
          ((= (- fd) sb-posix:enoent) nil)
          ((minusp fd)
           (let ((dir (%beneath-fd-path dirfd)))
             (unless dir (%beneath-fail fs resolved "open" (- fd)))
             (unless (%beneath-same-directory-p dirfd dir)
               (throw '%beneath-retry :retry))
             (let ((stat (handler-case
                             (sb-posix:lstat (format nil "~A/~A" dir name))
                           (sb-posix:syscall-error (e)
                             (if (= (sb-posix:syscall-errno e) sb-posix:enoent)
                                 (return-from %beneath-target-mode nil)
                                 (%beneath-fail fs resolved "stat"
                                                (sb-posix:syscall-errno e)))))))
               (unless (%beneath-same-directory-p dirfd dir)
                 (throw '%beneath-retry :retry))
               (%beneath-regular-mode fs resolved stat))))
          (t
           (unwind-protect
                (let ((stat (sb-posix:fstat fd)))
                  (%beneath-regular-mode fs resolved stat))
             (%beneath-close fd))))))
(defvar *beneath-hash-hook* nil
  "Internal test hook: called with no arguments each time the beneath atomic
write reads an existing target to hash it for compare-and-swap.")
(defun %beneath-hash-fd (fd)
  "SHA-256 content hash of all octets of FD (closed after)."
  (with-open-stream (s (%beneath-input-stream fd))
    (when *beneath-hash-hook* (funcall *beneath-hash-hook*))
    (%beneath-hash-stream s)))

(defmethod fs-write-atomic-beneath ((fs local-filesystem) root relative bytes
                                    &key expected-hash mode check)
  (check-type mode (or null (integer 0)))
  (let ((vec (%coerce-octets bytes))
        (checked nil))                  ; the last RESOLVED the check returned on
    (%call-beneath
     fs root relative
     (lambda (dirfd name resolved)
       (unless name
         (error 'path-error :filesystem fs :path resolved :message "is a directory; write needs a file"))
       (let ((pn (fs-join fs root resolved)))
         (flet ((inspect-target ()
                  ;; (values hash mode) of the file there now, NIL when missing.
                  (multiple-value-bind (fd stat)
                      (%beneath-open-final fs dirfd name resolved :missing-ok t)
                    (when fd
                      (let ((existing-mode (logand (sb-posix:stat-mode stat) #o7777)))
                        (values (%beneath-hash-fd fd) existing-mode)))))
                (write-it (&optional (inspected-mode nil inspected-p))
                  (let* ((current-mode (if inspected-p
                                           inspected-mode
                                           (%beneath-target-mode fs dirfd name resolved)))
                         (keep (and (null mode) current-mode))
                         (create-mode (cond (mode (logand mode #o7777)) (keep #o600) (t #o666)))
                         (tmp (format nil ".~A.~(~8,'0x~).tmp" name (%temp-random #x100000000)))
                         (fd (%beneath-openat dirfd tmp (logior sb-posix:o-creat sb-posix:o-excl
                                                                sb-posix:o-wronly sb-posix:o-nofollow)
                                              create-mode))
                         (done nil))
                    (when (minusp fd)
                      ;; The held directory was deleted: walk again.
                      (when (= (- fd) sb-posix:enoent) (throw '%beneath-retry :retry))
                      (%beneath-fail fs resolved "create a temp file" (- fd)))
                    (unwind-protect
                         (progn
                           (when keep (sb-posix:fchmod fd keep))
                           (with-open-stream (s (sb-sys:make-fd-stream fd :output t
                                                                          :element-type '(unsigned-byte 8)
                                                                          :buffering :full
                                                                          :auto-close t))
                             (write-sequence vec s)
                             (finish-output s))
                           (let ((r (%beneath-renameat dirfd tmp name)))
                             (when (minusp r) (%beneath-fail fs resolved "renameat" (- r))))
                           (setf done t))
                      (unless done (%beneath-unlinkat dirfd tmp))))))
           (multiple-value-bind (written current)
               (%cas-write fs pn (%path-lock-name fs pn) expected-hash
                           #'inspect-target
                           #'write-it)
             (values (if written (octets-hash vec) current) written resolved)))))
     :create (if check :defer t)
     ;; Called by the walk once the target is fixed, before any directory is
     ;; made and before FN, so outside %CAS-WRITE's lock. A retried walk (a
     ;; link raced in) calls CHECK again only for a different target.
     :before (and check
                  (lambda (name resolved)
                    (unless name
                      (error 'path-error :filesystem fs :path resolved
                                         :message "is a directory; write needs a file"))
                    (unless (equal resolved checked)
                      (funcall check resolved)
                      (setf checked resolved)))))))

) ; progn
