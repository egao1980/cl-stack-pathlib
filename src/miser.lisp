(in-package #:cl-stack-pathlib)

;;; Miser's calls for local.lisp (#99), through MISER-FFI: CL and MISER-SYS have
;;; no lstat, readlink, symlink or chmod. :CL-STACK-PATHLIB-MISER is there where
;;; the layout of struct stat is known; local.lisp takes its Miser branches on it.
(eval-when (:compile-toplevel :load-toplevel :execute)
  #+(and 64-bit unix (or darwin linux) (or arm64 aarch64 x86-64 x86_64 amd64))
  (pushnew :cl-stack-pathlib-miser *features*))

#+cl-stack-pathlib-miser
(progn
  (defun %miser-name (name)
    "NAME as a string C reads whole: a NUL would end it early, so that C and
Lisp mean different files."
    (when (find (code-char 0) name)
      (error 'file-error :pathname name))
    (coerce name 'simple-string))

  (defmacro %with-miser-names (bindings &body body)
    "BINDINGS: (variable string)*. BODY with each variable a pointer to its
string in UTF-8."
    (if bindings
        (destructuring-bind ((var name) &rest more) bindings
          `(miser-ffi:with-vector-data-pointer (,var (%miser-name ,name))
             (%with-miser-names ,more ,@body)))
        `(progn ,@body)))

  (defmacro %miser-call (name return &rest typed-args)
    "Call the C function NAME. TYPED-ARGS: type value ... The pointer is looked
up per call: a saved world has none."
    `(miser-ffi:foreign-call
      (%miser-function ,name)
      (load-time-value (miser-ffi:make-foreign-signature
                        ',return ',(loop for (type nil) on typed-args by #'cddr collect type)))
      ,@(loop for (nil value) on typed-args by #'cddr collect value)))

  (defun %miser-function (name)
    (or (miser-ffi:foreign-symbol-pointer name)
        (error "cl-stack-pathlib: no C function ~A" name)))

  (defmacro %with-miser-buffer ((var octets) &body body)
    `(let ((,var (miser-ffi:foreign-alloc ,octets)))
       (unwind-protect (progn ,@body)
         (miser-ffi:foreign-free ,var))))

  (defun %miser-octets (pointer count)
    (let ((octets (make-array count :element-type '(unsigned-byte 8))))
      (dotimes (i count octets)
        (setf (aref octets i) (miser-ffi:foreign-ref pointer :uint8 i)))))

  ;; Intel macOS keeps the 64-bit inode calls under names of their own.
  (defmacro %inode64 (name)
    #+(and darwin (not arm64)) (concatenate 'string name "$INODE64")
    #-(and darwin (not arm64)) name)

  (defconstant +miser-eloop+ #+darwin 62 #+linux 40)

  (defun %miser-stat (namestring follow)
    "(values st_mode size mtime-universal ino dev) of NAMESTRING (lstat when
FOLLOW is NIL); on failure (values NIL :LOOP) or (values NIL :MISSING)."
    (%with-miser-buffer (st 256)
      (let ((result (%with-miser-names ((name namestring))
                      (if follow
                          (%miser-call (%inode64 "stat") :int :pointer name :pointer st)
                          (%miser-call (%inode64 "lstat") :int :pointer name :pointer st)))))
        (flet ((field (type offset) (miser-ffi:foreign-ref st type offset)))
          (declare (inline field))
          (cond ((minusp result)
                 (values nil (if (= (miser-ffi:foreign-last-error) +miser-eloop+) :loop :missing)))
                (t
                 (multiple-value-bind (mode size mtime dev)
                     #+darwin (values (field :uint16 4) (field :int64 96)
                                      (field :int64 48) (field :int32 0))
                     #+(and linux (or arm64 aarch64)) (values (field :uint32 16) (field :int64 48)
                                                              (field :int64 88) (field :uint64 0))
                     #+(and linux (not (or arm64 aarch64))) (values (field :uint32 24) (field :int64 48)
                                                                    (field :int64 88) (field :uint64 0))
                   (values mode size (+ mtime 2208988800) (field :uint64 8) dev))))))))

  (defun %miser-symlink (target link)
    (%with-miser-names ((target target) (link link))
      (zerop (%miser-call "symlink" :int :pointer target :pointer link))))

  (defun %miser-readlink (namestring)
    "Target of the link NAMESTRING as written, or NIL."
    (%with-miser-buffer (buffer 4096)
      (let ((n (%with-miser-names ((name namestring))
                 (%miser-call "readlink" :ssize-t :pointer name :pointer buffer :size-t 4096))))
        ;; A full buffer may hold only the start of the target.
        (and (< -1 n 4096) (utf8-decode (%miser-octets buffer n))))))

  ;; mode_t is 16 bits on macOS, 32 on Linux; both pass it as an unsigned int.
  (defun %miser-chmod (namestring mode)
    (%with-miser-names ((name namestring))
      (zerop (%miser-call "chmod" :int :pointer name :uint32 mode))))

  (defun %miser-umask (mask)
    (logand #o7777 (%miser-call "umask" :uint32 :uint32 mask)))

  (defun %miser-mkdir (namestring mode)
    (%with-miser-names ((name namestring))
      (zerop (%miser-call "mkdir" :int :pointer name :uint32 mode))))

  (defun %miser-access-p (namestring mode)
    (%with-miser-names ((name namestring))
      (zerop (%miser-call "access" :int :pointer name :int mode))))

  (defun %miser-rename (from to)
    (%with-miser-names ((from from) (to to))
      (zerop (%miser-call "rename" :int :pointer from :pointer to))))

  (defun %miser-unlink (namestring)
    (%with-miser-names ((name namestring))
      (zerop (%miser-call "unlink" :int :pointer name))))

  (defun %miser-create-exclusive (namestring mode)
    "Create the file NAMESTRING, which must not be there, with MODE less the
umask. T, or the errno."
    (let ((fd (%with-miser-names ((name namestring))
                (miser-ffi:foreign-call-var
                 (%miser-function "open")
                 (load-time-value (miser-ffi:make-foreign-signature :int '(:pointer :int :uint32)))
                 2 name
                 ;; O_WRONLY O_CREAT O_EXCL O_CLOEXEC
                 #+darwin (logior 1 #x200 #x800 #x1000000)
                 #+linux (logior 1 #o100 #o200 #o2000000)
                 mode))))
      (cond ((minusp fd) (miser-ffi:foreign-last-error))
            (t (%miser-call "close" :int :int fd) t))))

  (defun %miser-set-mtime (namestring unix-seconds)
    "utimes(2): access and modification time of NAMESTRING. T, or NIL."
    (%with-miser-buffer (times 32)
      (dolist (offset '(0 16))
        (setf (miser-ffi:foreign-ref times :int64 offset) unix-seconds
              (miser-ffi:foreign-ref times :int64 (+ offset 8)) 0))
      (%with-miser-names ((name namestring))
        (zerop (%miser-call "utimes" :int :pointer name :pointer times)))))

  (defun %miser-directory-names (namestring)
    "Names in the directory NAMESTRING from readdir(3), without . and .."
    (let ((handle (%with-miser-names ((name namestring))
                    (%miser-call (%inode64 "opendir") :pointer :pointer name)))
          (names '()))
      (when (miser-ffi:null-pointer-p handle)
        (error 'file-error :pathname namestring))
      (unwind-protect
           (loop for entry = (%miser-call (%inode64 "readdir") :pointer :pointer handle)
                 until (miser-ffi:null-pointer-p entry)
                 do (let* ((start (miser-ffi:inc-pointer entry #+darwin 21 #+linux 19))
                           (length (loop for i from 0
                                         when (zerop (miser-ffi:foreign-ref start :uint8 i))
                                           return i))
                           (name (utf8-decode (%miser-octets start length))))
                      (unless (member name '("." "..") :test #'string=)
                        (push name names))))
        (%miser-call "closedir" :int :pointer handle))
      names))

  (defun %miser-entries (dir)
    "Entries of the directory DIR, as %POSIX-ENTRIES."
    (let* ((ns (%native dir))
           (files '())
           (dirs '()))
      (dolist (name (%miser-directory-names ns))
        (let ((mode (%miser-stat (concatenate 'string (string-right-trim "/" ns) "/" name) t)))
          (if (eq (%mode-kind mode) :directory)
              (push (%entry-pathname dir name t) dirs)
              (push (%entry-pathname dir name nil) files))))
      (flet ((by-name (list) (sort list #'string< :key #'namestring)))
        (values (by-name files) (by-name dirs))))))
