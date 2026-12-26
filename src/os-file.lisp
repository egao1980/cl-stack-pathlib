(in-package #:cl-stack-pathlib)

;;; OS seam for file locks and mapped files (#52): plain functions per Lisp.
;;; lock.lisp and mmap.lisp hold the logic.
;;;
;;; Locks, two families (#142). :FLOCK: flock(2) on an fd the lock owns.
;;; SBCL, CCL, ECL: a Lisp stream on the file, opened :OUTPUT :APPEND
;;; :CREATE (mode 0666 minus umask, never truncated, never written); ABCL: an
;;; fd from open(2) through CFFI. :RECORD: fcntl(F_SETLK) whole-file record
;;; locks (%OS-RECORD-LOCK) on SBCL, CCL, ECL; java.nio FileChannel on ABCL
;;; (lock.lisp). SBCL on Windows: a CreateFileW handle and LockFileEx, both
;;; families.
;;;
;;; Mapping: %OS-MMAP → (values address handle) of the page-aligned base,
;;; %OS-MUNMAP and %OS-MSYNC on it. Addresses are integers; %OS-POINTER
;;; turns one into the Lisp's own foreign pointer (the one CFFI uses).

#+(and ecl unix)
(ffi:clines "#include <sys/mman.h>" "#include <sys/file.h>" "#include <unistd.h>"
            "#include <errno.h>" "#include <fcntl.h>" "#include <string.h>")

;;; --- feature sets -----------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (flet ((lisp-p (&rest names) (intersection names *features*)))
    (when (or (and (lisp-p :sbcl :ccl :ecl) (lisp-p :unix))
              (lisp-p :abcl)
              (and (lisp-p :sbcl) (lisp-p :win32)))
      (pushnew :cl-stack-pathlib-file-locks *features*)
      ;; ABCL maps through mmap(2) with constants known for these two only.
      (when (or (not (lisp-p :abcl)) (lisp-p :darwin :linux))
        (pushnew :cl-stack-pathlib-mapped-files *features*)))))

;;; --- POSIX flock -------------------------------------------------------------

(defconstant +lock-sh+ 1)
(defconstant +lock-ex+ 2)
(defconstant +lock-nb+ 4)
(defconstant +lock-un+ 8)
(defconstant +eintr+ 4)
(defconstant +ewouldblock+ #+linux 11 #-linux 35)

#+(and ecl unix dffi)
(progn
  (defvar *ecl-c-functions* (make-hash-table :test 'equal)
    "C function name -> its address, for %ECL-C-CALL.")
  (defun %ecl-c-call (name return arg-types args)
    "Call the C function NAME through ECL's dynamic FFI (SI:CALL-CFUN)."
    (let ((address (or (gethash name *ecl-c-functions*)
                       (setf (gethash name *ecl-c-functions*)
                             (si:find-foreign-symbol (coerce name 'base-string)
                                                     :default :pointer-void 0)))))
      (si:call-cfun address return arg-types args))))

#+(and ccl unix)
(progn
  (defconstant +ccl-f-setlk+ (%ccl-os-constant "#$F_SETLK"))
  (defconstant +ccl-f-rdlck+ (%ccl-os-constant "#$F_RDLCK"))
  (defconstant +ccl-f-wrlck+ (%ccl-os-constant "#$F_WRLCK"))
  (defconstant +ccl-f-unlck+ (%ccl-os-constant "#$F_UNLCK"))
  (defconstant +ccl-eagain+ (%ccl-os-constant "#$EAGAIN"))
  (defconstant +ccl-eacces+ (%ccl-os-constant "#$EACCES")))

#+(and (or sbcl ccl ecl) unix)
(progn
  (defun %os-errno ()
    "errno of the last C call of this thread."
    #+sbcl (sb-alien:get-errno)
    #+ccl (abs (ccl::%get-errno))
    #+ecl (ffi:c-inline () () :int "errno" :one-liner t))

  (defun %os-flock-once (fd operation)
    "flock(2) of FD with OPERATION: 0, or -1 with errno set."
    #+sbcl (sb-alien:alien-funcall
            (sb-alien:extern-alien "flock" (function sb-alien:int sb-alien:int sb-alien:int))
            fd operation)
    #+ccl (ccl:external-call "flock" :signed-fullword fd :signed-fullword operation
                                     :signed-fullword)
    #+(and ecl dffi) (%ecl-c-call "flock" :int '(:int :int) (list fd operation))
    #+(and ecl (not dffi)) (ffi:c-inline (fd operation) (:int :int) :int
                                         "flock(#0, #1)" :one-liner t))

  (defun %os-record-lock (fd op)
    "fcntl(F_SETLK) of FD's whole file (SEEK_SET, start 0, length 0) with OP:
:SHARED (F_RDLCK), :EXCLUSIVE (F_WRLCK) or :UNLOCK (F_UNLCK); again when a
signal interrupts it. → T when done, NIL when another process holds a lock in
the way (EAGAIN or EACCES), else the errno (an integer)."
    #+sbcl
    (let ((fl (make-instance 'sb-posix:flock
                             :type (ecase op
                                     (:shared sb-posix:f-rdlck)
                                     (:exclusive sb-posix:f-wrlck)
                                     (:unlock sb-posix:f-unlck))
                             :whence sb-posix:seek-set :start 0 :len 0)))
      (loop
        (handler-case (progn (sb-posix:fcntl fd sb-posix:f-setlk fl)
                        (return t))
          (sb-posix:syscall-error (e)
            (let ((errno (sb-posix:syscall-errno e)))
              (unless (= errno sb-posix:eintr)
                (return (if (or (= errno sb-posix:eagain) (= errno sb-posix:eacces))
                            nil
                            errno))))))))
    #+ccl
    (let ((type (ecase op
                  (:shared +ccl-f-rdlck+)
                  (:exclusive +ccl-f-wrlck+)
                  (:unlock +ccl-f-unlck+))))
      (loop
        (when (zerop (ccl:rlet ((fl :flock :l_type type :l_whence 0 :l_start 0 :l_len 0))
                               ;; fcntl is variadic. Apple arm64 passes variadic arguments
                               ;; on the stack: six fillers use up x2..x7, so FL lands at [sp].
                               #+darwinarm64-target
                               (ccl:external-call "fcntl" :signed-fullword fd
                                                          :signed-fullword +ccl-f-setlk+
                                                          :signed-doubleword 0 :signed-doubleword 0
                                                          :signed-doubleword 0 :signed-doubleword 0
                                                          :signed-doubleword 0 :signed-doubleword 0
                                                          :address fl :signed-fullword)
                               #-darwinarm64-target
                               (ccl:external-call "fcntl" :signed-fullword fd
                                                          :signed-fullword +ccl-f-setlk+
                                                          :address fl :signed-fullword)))
          (return t))
        (let ((errno (%os-errno)))
          (unless (= errno +eintr+)
            (return (if (or (= errno +ccl-eagain+) (= errno +ccl-eacces+)) nil errno))))))
    #+ecl
    (let ((r (ffi:c-inline (fd (ecase op (:shared 0) (:exclusive 1) (:unlock 2)))
                           (:int :int) :int
                           "{ struct flock fl; int r;
                  memset(&fl, 0, sizeof fl);
                  fl.l_type = (#1 == 0) ? F_RDLCK : (#1 == 1) ? F_WRLCK : F_UNLCK;
                  fl.l_whence = SEEK_SET; fl.l_start = 0; fl.l_len = 0;
                  do { r = fcntl(#0, F_SETLK, &fl); } while (r == -1 && errno == EINTR);
                  @(return) = (r == 0) ? 0
                              : (errno == EAGAIN || errno == EACCES) ? -1 : errno; }")))
      (case r (0 t) (-1 nil) (t r))))
  (defun %os-stream-fd (stream)
    "The file descriptor of the open file STREAM."
    #+sbcl (sb-sys:fd-stream-fd stream)
    #+ccl (ccl::stream-device stream (if (input-stream-p stream) :input :output))
    #+ecl (ext:file-stream-fd stream))

  (defun %os-open-lock-stream (pn &optional (direction :output))
    "PN open for DIRECTION without truncation: :OUTPUT, or :IO for a record lock
(F_RDLCK needs a readable fd), created (0666 minus umask) when missing; :INPUT
for an existing file that cannot be written.
CCL: :SHARING :EXTERNAL, so another thread may close it."
    (let ((missing (if (eq direction :input) :error :create)))
      #+ccl
      (open (if (wild-pathname-p pn) (ccl:native-to-pathname (%native pn)) pn)
            :direction direction :element-type '(unsigned-byte 8)
            :if-exists :append :if-does-not-exist missing :sharing :external)
      #-ccl
      (%open-octets pn direction :if-exists :append :if-does-not-exist missing)))

  (defun %os-open-map-stream (pn write)
    "PN open for reading (and writing when WRITE), never created or truncated."
    (let ((pn #+ccl (if (wild-pathname-p pn) (ccl:native-to-pathname (%native pn)) pn)
              #-ccl pn))
      (if write
          (open pn :direction :io :element-type '(unsigned-byte 8)
                   :if-exists :overwrite :if-does-not-exist :error)
          (open pn :direction :input :element-type '(unsigned-byte 8)
                   :if-does-not-exist :error)))))

;;; ABCL: open(2) / flock(2) / close(2) through CFFI (JNA); errno from JNA's
;;; Native.getLastError, which JNA keeps per thread after each native call.
#+abcl
(progn
  ;; O_CLOEXEC, so no child keeps the lock's open file. An OS not listed here
  ;; opens without it.
  (defconstant +abcl-o-cloexec+
    #+darwin #x1000000 #+linux #x80000 #+freebsd #x100000
    #-(or darwin linux freebsd) 0)

  (defun %os-errno ()
    "errno of the last native call of this thread."
    (java:jstatic "getLastError" "com.sun.jna.Native"))

  (defun %os-flock-once (fd operation)
    "flock(2) of FD with OPERATION: 0, or -1 with errno set."
    (cffi:foreign-funcall "flock" :int fd :int operation :int))

  (defun %os-open-fd (name write)
    "open(2) of the existing file NAME for reading, and writing when WRITE (two
fixed arguments, no O_CREAT, so no variadic mode). → the fd, or -1 with errno
set."
    (cffi:foreign-funcall "open" :string name
                                 :int (logior (if write 2 0) +abcl-o-cloexec+) :int))

  (defun %os-close-fd (fd)
    (cffi:foreign-funcall "close" :int fd :int)))

#+(or (and (or sbcl ccl ecl) unix) abcl)
(defun %os-flock (fd operation)
  "flock(2) FD with OPERATION (LOCK_SH, LOCK_EX or LOCK_UN, or'ed with
LOCK_NB), again when a signal interrupts it. → T when done, NIL when another
lock holds the file (EWOULDBLOCK), else the errno (an integer)."
  (loop
    (when (zerop (%os-flock-once fd operation))
      (return t))
    (let ((errno (%os-errno)))
      (unless (= errno +eintr+)
        (return (if (= errno +ewouldblock+) nil errno))))))

;;; --- Windows (SBCL): CreateFileW + LockFileEx --------------------------------

#+(and sbcl win32)
(progn
  (defconstant +error-lock-violation+ 33)

  (defun %os-utf-16-units (string)
    "The UTF-16 code units of STRING."
    (loop for char across string
          for code = (char-code char)
          if (< code #x10000)
            collect code
          else
            append (let ((v (- code #x10000)))
                     (list (+ #xD800 (ash v -10)) (+ #xDC00 (ldb (byte 10 0) v))))))

  (defun %os-last-error ()
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "GetLastError" (function (sb-alien:unsigned 32)))))

  (defun %os-create-file (namestring access disposition)
    "CreateFileW of NAMESTRING (share read, write and delete): the handle, or
NIL. ACCESS: GENERIC_READ #x80000000, GENERIC_WRITE #x40000000. DISPOSITION:
OPEN_EXISTING 3, OPEN_ALWAYS 4."
    (let* ((units (%os-utf-16-units namestring))
           (n (length units))
           (path (sb-alien:make-alien (sb-alien:unsigned 16) (1+ n))))
      (unwind-protect
           (progn
             (loop for unit in units for i from 0
                   do (setf (sb-alien:deref path i) unit))
             (setf (sb-alien:deref path n) 0)
             (let ((handle (sb-alien:alien-funcall
                            (sb-alien:extern-alien
                             "CreateFileW"
                             (function (sb-alien:unsigned 64) (* (sb-alien:unsigned 16))
                                       (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                       (sb-alien:unsigned 64) (sb-alien:unsigned 32)
                                       (sb-alien:unsigned 32) (sb-alien:unsigned 64)))
                            path access 7 0 disposition #x80 0)))
               (and (/= handle 0) (/= handle (ldb (byte 64 0) -1)) handle)))
        (sb-alien:free-alien path))))

  (defun %os-close-handle (handle)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "CloseHandle" (function sb-alien:int (sb-alien:unsigned 64)))
     handle))

  (defun %os-lock-handle (handle exclusive)
    "LockFileEx of the whole file, LOCKFILE_FAIL_IMMEDIATELY, zeroed
OVERLAPPED. → T, NIL when another lock holds it, else the error code."
    (sb-alien:with-alien ((overlapped (array (sb-alien:unsigned 64) 4)))
      (dotimes (i 4) (setf (sb-alien:deref overlapped i) 0))
      (if (/= 0 (sb-alien:alien-funcall
                 (sb-alien:extern-alien
                  "LockFileEx"
                  (function sb-alien:int (sb-alien:unsigned 64) (sb-alien:unsigned 32)
                            (sb-alien:unsigned 32) (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                            (* (array (sb-alien:unsigned 64) 4))))
                 handle (logior 1 (if exclusive 2 0)) 0 #xFFFFFFFF #xFFFFFFFF
                 (sb-alien:addr overlapped)))
          t
          (let ((code (%os-last-error)))
            (if (= code +error-lock-violation+) nil code)))))

  (defun %os-unlock-handle (handle)
    (sb-alien:with-alien ((overlapped (array (sb-alien:unsigned 64) 4)))
      (dotimes (i 4) (setf (sb-alien:deref overlapped i) 0))
      (sb-alien:alien-funcall
       (sb-alien:extern-alien
        "UnlockFileEx"
        (function sb-alien:int (sb-alien:unsigned 64) (sb-alien:unsigned 32)
                  (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                  (* (array (sb-alien:unsigned 64) 4))))
       handle 0 #xFFFFFFFF #xFFFFFFFF (sb-alien:addr overlapped)))))

;;; --- pointers ----------------------------------------------------------------

#+cl-stack-pathlib-mapped-files
(progn
  (defun %os-pointer (address)
    "The Lisp's foreign pointer (CFFI's) at the integer ADDRESS."
    #+sbcl (sb-sys:int-sap address)
    #+ccl (ccl:%int-to-ptr address)
    #+ecl (ffi:make-pointer address :void)
    #+abcl (cffi:make-pointer address))

  (defun %os-address (pointer)
    "The integer address of the foreign POINTER."
    #+sbcl (sb-sys:sap-int pointer)
    #+ccl (ccl:%ptr-to-int pointer)
    #+ecl (ffi:pointer-address pointer)
    #+abcl (cffi:pointer-address pointer)))

;;; --- mmap / munmap / msync ---------------------------------------------------

#+(and ccl unix)
(progn
  (defconstant +ccl-ms-sync+ (%ccl-os-constant "#$MS_SYNC"))
  (defconstant +ccl-map-shared+ (%ccl-os-constant "#$MAP_SHARED")))

#+(and ecl unix)
(progn
  (defun %ecl-mmap (fd length prot offset)
    "mmap(2) MAP_SHARED: the address, or -errno."
    (ffi:c-inline (fd length prot offset) (:int :unsigned-long :int :long) :object
      "{ void *p = mmap(NULL, (size_t)#1, #2, MAP_SHARED, #0, (off_t)#3);
         @(return) = (p == MAP_FAILED) ? ecl_make_fixnum(-errno)
                                       : ecl_make_unsigned_integer((cl_index)p); }"))
  (defun %ecl-munmap (address length)
    (ffi:c-inline (address length) (:unsigned-long :unsigned-long) :int
                  "munmap((void *)#0, (size_t)#1)" :one-liner t))
  (defun %ecl-msync (address length)
    "msync(2) MS_SYNC: 0, or errno."
    (ffi:c-inline (address length) (:unsigned-long :unsigned-long) :int
                  "(msync((void *)#0, (size_t)#1, MS_SYNC) == 0) ? 0 : errno" :one-liner t))
  (defun %ecl-page-size ()
    (ffi:c-inline () () :long "sysconf(_SC_PAGESIZE)" :one-liner t)))

#+(and abcl cl-stack-pathlib-mapped-files)
(progn
  (defconstant +abcl-ms-sync+ #+darwin #x10 #-darwin 4)
  (defun %abcl-map-failed-p (pointer)
    (= (cffi:pointer-address pointer) (ldb (byte 64 0) -1))))

(defun %os-map-granularity ()
  "Alignment of a mapping's file offset: the page size, or Windows's
allocation granularity."
  #-cl-stack-pathlib-mapped-files 4096
  #+(and sbcl unix) (sb-posix:getpagesize)
  #+(and sbcl win32) 65536
  #+(and ccl unix) (ccl:external-call "getpagesize" :signed-fullword)
  #+(and ecl unix) (%ecl-page-size)
  #+(and abcl cl-stack-pathlib-mapped-files) (cffi:foreign-funcall "getpagesize" :int))

(defun %os-map-failed (fs pn what &optional errno cause)
  (error 'path-error :filesystem fs :path pn :cause cause
                     :message (format nil "~A failed~@[ (errno ~D)~]" what errno)))

#+cl-stack-pathlib-mapped-files
(defun %os-mmap (fs pn write offset length)
  "Map LENGTH octets of the file PN from OFFSET (aligned to
%OS-MAP-GRANULARITY), shared, read-only unless WRITE. → (values address
handle): HANDLE is what %OS-MUNMAP and %OS-MSYNC need besides the address
(the file handle on Windows), else NIL. The fd is closed before returning."
  #+(and (or sbcl ccl ecl) unix)
  (let ((prot (if write 3 1)))          ; PROT_READ 1 | PROT_WRITE 2
    (with-open-stream (stream (handler-case (%os-open-map-stream pn write)
                                (file-error (e)
                                  (error 'path-error :filesystem fs :path pn :cause e
                                                     :message "cannot open the file to map"))))
      (let ((fd (%os-stream-fd stream)))
        #+sbcl
        (handler-case
            (values (sb-sys:sap-int
                     (sb-posix:mmap (sb-sys:int-sap 0) length prot sb-posix:map-shared
                                    fd offset))
                    nil)
          (sb-posix:syscall-error (e)
            (%os-map-failed fs pn "mmap" (sb-posix:syscall-errno e) e)))
        #+ccl
        (let ((p (ccl:%ptr-to-int
                  (ccl:external-call "mmap" :address (ccl:%null-ptr)
                                            :unsigned-doubleword length
                                            :signed-fullword prot
                                            :signed-fullword +ccl-map-shared+
                                            :signed-fullword fd
                                            :signed-doubleword offset
                                            :address))))
          (if (= p (ldb (byte 64 0) -1))
              (%os-map-failed fs pn "mmap" (%os-errno))
              (values p nil)))
        #+ecl
        (let ((p (%ecl-mmap fd length prot offset)))
          (if (minusp p)
              (%os-map-failed fs pn "mmap" (- p))
              (values p nil))))))
  #+(and sbcl win32)
  (let ((file (or (%os-create-file (%native pn) (if write #xC0000000 #x80000000) 3)
                  (%os-map-failed fs pn "CreateFileW" (%os-last-error))))
        (done nil))
    (unwind-protect
         (let ((mapping (sb-alien:alien-funcall
                         (sb-alien:extern-alien
                          "CreateFileMappingW"
                          (function (sb-alien:unsigned 64) (sb-alien:unsigned 64)
                                    (sb-alien:unsigned 64) (sb-alien:unsigned 32)
                                    (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                    (sb-alien:unsigned 64)))
                         file 0 (if write 4 2) 0 0 0)))   ; PAGE_READWRITE / PAGE_READONLY
           (when (zerop mapping)
             (%os-map-failed fs pn "CreateFileMappingW" (%os-last-error)))
           (let ((view (unwind-protect
                            (sb-alien:alien-funcall
                             (sb-alien:extern-alien
                              "MapViewOfFile"
                              (function (sb-alien:unsigned 64) (sb-alien:unsigned 64)
                                        (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                        (sb-alien:unsigned 32) (sb-alien:unsigned 64)))
                             mapping (if write 2 4)   ; FILE_MAP_WRITE / FILE_MAP_READ
                             (ldb (byte 32 32) offset) (ldb (byte 32 0) offset) length)
                          (%os-close-handle mapping))))
             (when (zerop view)
               (%os-map-failed fs pn "MapViewOfFile" (%os-last-error)))
             (setf done t)
             (values view file)))
      (unless done (%os-close-handle file))))
  #+abcl
  (let ((fd (cffi:foreign-funcall "open" :string (%native pn) :int (if write 2 0) :int)))
    (when (minusp fd)
      (%os-map-failed fs pn "open"))
    (unwind-protect
         (let ((p (cffi:foreign-funcall "mmap" :pointer (cffi:null-pointer) :size length
                                               :int (if write 3 1) :int 1 :int fd
                                               :int64 offset :pointer)))
           (if (%abcl-map-failed-p p)
               (%os-map-failed fs pn "mmap")
               (values (cffi:pointer-address p) nil)))
      (cffi:foreign-funcall "close" :int fd :int))))

#+cl-stack-pathlib-mapped-files
(defun %os-munmap (address length handle)
  "Unmap what %OS-MMAP mapped at ADDRESS (LENGTH octets); close HANDLE."
  (declare (ignorable handle))
  #+(and sbcl unix) (sb-posix:munmap (sb-sys:int-sap address) length)
  #+(and sbcl win32)
  (progn (sb-alien:alien-funcall
          (sb-alien:extern-alien "UnmapViewOfFile"
                                 (function sb-alien:int (sb-alien:unsigned 64)))
          address)
         (%os-close-handle handle))
  #+(and ccl unix) (ccl:external-call "munmap" :address (ccl:%int-to-ptr address)
                                               :unsigned-doubleword length :signed-fullword)
  #+(and ecl unix) (%ecl-munmap address length)
  #+abcl (cffi:foreign-funcall "munmap" :pointer (cffi:make-pointer address) :size length :int)
  (values))

#+cl-stack-pathlib-mapped-files
(defun %os-msync (fs pn address length handle)
  "Write the mapping at ADDRESS (LENGTH octets) back to its file and wait:
msync(MS_SYNC), or FlushViewOfFile + FlushFileBuffers."
  (declare (ignorable handle))
  #+(and sbcl unix)
  (handler-case (sb-posix:msync (sb-sys:int-sap address) length sb-posix:ms-sync)
    (sb-posix:syscall-error (e)
      (%os-map-failed fs pn "msync" (sb-posix:syscall-errno e) e)))
  #+(and sbcl win32)
  (unless (and (/= 0 (sb-alien:alien-funcall
                      (sb-alien:extern-alien "FlushViewOfFile"
                                             (function sb-alien:int (sb-alien:unsigned 64)
                                                       (sb-alien:unsigned 64)))
                      address length))
               (/= 0 (sb-alien:alien-funcall
                      (sb-alien:extern-alien "FlushFileBuffers"
                                             (function sb-alien:int (sb-alien:unsigned 64)))
                      handle)))
    (%os-map-failed fs pn "FlushViewOfFile" (%os-last-error)))
  #+(and ccl unix)
  (unless (zerop (ccl:external-call "msync" :address (ccl:%int-to-ptr address)
                                            :unsigned-doubleword length
                                            :signed-fullword +ccl-ms-sync+
                                            :signed-fullword))
    (%os-map-failed fs pn "msync" (%os-errno)))
  #+(and ecl unix)
  (let ((errno (%ecl-msync address length)))
    (unless (zerop errno)
      (%os-map-failed fs pn "msync" errno)))
  #+abcl
  (unless (zerop (cffi:foreign-funcall "msync" :pointer (cffi:make-pointer address)
                                               :size length :int +abcl-ms-sync+ :int))
    (%os-map-failed fs pn "msync"))
  (values))
