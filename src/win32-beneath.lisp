(in-package #:cl-stack-pathlib)

;;; Operations beneath a root on the local filesystem, SBCL on Windows (#157);
;;; the rule is in beneath.lisp. As on Linux, every object is reached through
;;; handles this walk holds: NtCreateFile opens one name in the directory handle
;;; above it with FILE_OPEN_REPARSE_POINT, so a link is opened as itself, seen
;;; and refused, and never followed. No path string is given to Win32 below the
;;; root, so nothing there drops a trailing dot or finds a device. What is read,
;;; listed or described is the very object the walk reached, opened again by its
;;; handle, and a write makes its temp file in the held directory and renames it
;;; by handle.
;;;
;;; The names the walk opened may still be aliases (another case, an 8.3 name):
;;; the last handle's final path, compared with the root's, gives the names on
;;; disk.

#+(and sbcl win32 64-bit)
(progn

  (defconstant +win-attributes+ #x100080)  ; SYNCHRONIZE, FILE_READ_ATTRIBUTES
  (defconstant +win-read+ #x100081)        ; and FILE_READ_DATA = FILE_LIST_DIRECTORY
  (defconstant +win-write+ #x110082)       ; attributes, FILE_WRITE_DATA, DELETE
  ;; FILE_OPEN_REPARSE_POINT, FILE_OPEN_FOR_BACKUP_INTENT, FILE_SYNCHRONOUS_IO_NONALERT
  (defconstant +win-options+ #x204020)
  (defconstant +win-open-reparse-point+ #x200000)
  (defconstant +win-directory-file+ 1)
  (defconstant +win-non-directory-file+ #x40)
  (defconstant +win-open+ 1)
  (defconstant +win-create+ 2)
  (defconstant +win-open-if+ 3)
  (defconstant +win-attribute-directory+ #x10)
  (defconstant +win-attribute-reparse-point+ #x400) ; FILE_ATTRIBUTE_REPARSE_POINT
  (defconstant +win-max-name+ 255)         ; UTF-16 units in one name
  (defconstant +win-max-walks+ 5)
  (defconstant +win-epoch+ 9435484800)     ; seconds from 1601 (FILETIME) to 1900

  (deftype %win-u16 () '(unsigned-byte 16))

  (defmacro %win-call (name result &rest types-and-args)
    "Call the Windows function NAME; TYPES-AND-ARGS alternate type and value."
    (loop for (type arg) on types-and-args by #'cddr
          collect type into types
          collect arg into args
          finally (return `(sb-alien:alien-funcall
                            (sb-alien:extern-alien ,name (function ,result ,@types))
                            ,@args))))

  (defun %win-units (string)
    "The UTF-16 units of STRING as a vector whose data can be passed to the OS."
    (let ((units (%os-utf-16-units string)))
      (make-array (length units) :element-type '%win-u16 :initial-contents units)))

  (defun %win-string (sap offset count)
    "The string of the COUNT UTF-16 units at OFFSET octets from SAP; an unpaired
surrogate, which NTFS allows in a name, stays a character."
    (let ((out (make-string-output-stream)))
      (loop with i = 0
            while (< i count)
            do (let ((unit (sb-sys:sap-ref-16 sap (+ offset (* 2 i))))
                     (next (if (< (1+ i) count)
                               (sb-sys:sap-ref-16 sap (+ offset (* 2 (1+ i))))
                               0)))
                 (cond ((and (<= #xD800 unit #xDBFF) (<= #xDC00 next #xDFFF))
                        (write-char (code-char (+ #x10000 (ash (- unit #xD800) 10) (- next #xDC00)))
                                    out)
                        (incf i 2))
                       (t (write-char (code-char unit) out)
                          (incf i)))))
      (get-output-stream-string out)))

  (defun %win-canonical (name)
    "NAME with each surrogate pair as the one character it is on disk."
    (if (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) name)
        (let ((units (%win-units name)))
          (sb-sys:with-pinned-objects (units)
            (%win-string (sb-sys:vector-sap units) 0 (length units))))
        name))
  (defun %win-error (status)
    "The Win32 error of the NTSTATUS, or NIL for a success."
    (cond ((< status #x80000000) nil)
          ((= status #xC0000056) 2)        ; STATUS_DELETE_PENDING: as good as gone
          (t (%win-call "RtlNtStatusToDosError" (sb-alien:unsigned 32)
                        (sb-alien:unsigned 32) status))))

  (defun %win-missing-p (code)
    "ERROR_FILE_NOT_FOUND or ERROR_PATH_NOT_FOUND."
    (member code '(2 3)))

  (defun %win-fail (fs path what code)
    (if (%win-missing-p code)
        (error 'path-not-found :filesystem fs :path path
                               :message (format nil "~A: path does not exist" what))
        (error 'path-error :filesystem fs :path path
                           :message (format nil "~A failed: ~A" what (sb-int:strerror code)))))

  (defun %win-open-in (dir name access &key (disposition +win-open+) (options 0) through)
    "NtCreateFile of the one NAME in the directory handle DIR, sharing everything:
the handle, or NIL and the Win32 error. A link is opened as itself; THROUGH: a
reparse point is opened as what it stands for."
    (let* ((units (%win-units name))
           (octets (* 2 (length units))))
      (when (> (length units) +win-max-name+)
        ;; ERROR_FILENAME_EXCED_RANGE: UNICODE_STRING counts octets in 16 bits.
        (return-from %win-open-in (values nil 206)))
      (sb-alien:with-alien ((handle (sb-alien:unsigned 64) 0)
                            (name-struct (array (sb-alien:unsigned 64) 2))
                            (attributes (array (sb-alien:unsigned 64) 6))
                            (io (array (sb-alien:unsigned 64) 2)))
        (sb-sys:with-pinned-objects (units)
          ;; UNICODE_STRING: Length, MaximumLength (octets), Buffer.
          (setf (sb-alien:deref name-struct 0) (logior octets (ash octets 16))
                (sb-alien:deref name-struct 1) (sb-sys:sap-int (sb-sys:vector-sap units))
                ;; OBJECT_ATTRIBUTES: Length, RootDirectory, ObjectName,
                ;; OBJ_CASE_INSENSITIVE, no security.
                (sb-alien:deref attributes 0) 48
                (sb-alien:deref attributes 1) dir
                (sb-alien:deref attributes 2) (sb-sys:sap-int (sb-alien:alien-sap name-struct))
                (sb-alien:deref attributes 3) #x40
                (sb-alien:deref attributes 4) 0
                (sb-alien:deref attributes 5) 0)
          (let ((code (%win-error
                       (%win-call "NtCreateFile" (sb-alien:unsigned 32)
                                  sb-sys:system-area-pointer (sb-alien:alien-sap (sb-alien:addr handle))
                                  (sb-alien:unsigned 32) access
                                  sb-sys:system-area-pointer (sb-alien:alien-sap attributes)
                                  sb-sys:system-area-pointer (sb-alien:alien-sap io)
                                  (sb-alien:unsigned 64) 0
                                  (sb-alien:unsigned 32) #x80 ; FILE_ATTRIBUTE_NORMAL
                                  (sb-alien:unsigned 32) 7    ; share read, write, delete
                                  (sb-alien:unsigned 32) disposition
                                  (sb-alien:unsigned 32)
                                  (logior (if through
                                              (logandc2 +win-options+ +win-open-reparse-point+)
                                              +win-options+)
                                          options)
                                  (sb-alien:unsigned 64) 0
                                  (sb-alien:unsigned 32) 0))))
            (if code (values nil code) handle))))))

  (defun %win-valid-handle (handle)
    "HANDLE, or NIL and the last error for INVALID_HANDLE_VALUE."
    (if (= handle (ldb (byte 64 0) -1))
        (values nil (%os-last-error))
        handle))

  (defun %win-open-path (native &key (access +win-attributes+) itself)
    "CreateFileW of the file or directory NATIVE, links followed unless ITSELF: the
handle, or NIL and the Win32 error."
    (let ((units (%win-units (concatenate 'string native (string (code-char 0))))))
      (sb-sys:with-pinned-objects (units)
        (%win-valid-handle
         (%win-call "CreateFileW" (sb-alien:unsigned 64)
                    sb-sys:system-area-pointer (sb-sys:vector-sap units)
                    (sb-alien:unsigned 32) access
                    (sb-alien:unsigned 32) 7
                    (sb-alien:unsigned 64) 0
                    (sb-alien:unsigned 32) 3         ; OPEN_EXISTING
                    ;; FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT
                    (sb-alien:unsigned 32) (if itself #x2200000 #x2000000)
                    (sb-alien:unsigned 64) 0)))))

  (defun %win-link-tag-p (tag)
    "True for the tag of a symbolic link, a junction or another reparse point that
stands for another name (a name surrogate). Other tags mark files whose content
a driver supplies: cloud files, deduplicated files."
    (logbitp 29 tag))
  (defun %win-link-p (attributes handle)
    "True when the object HANDLE is, of ATTRIBUTES, is a link; a tag that cannot be
read counts as one."
    (and (logtest attributes +win-attribute-reparse-point+)
         (sb-alien:with-alien ((info (array (sb-alien:unsigned 32) 2)))
           ;; FileAttributeTagInfo: attributes, tag.
           (or (zerop (%win-call "GetFileInformationByHandleEx" sb-alien:int
                                 (sb-alien:unsigned 64) handle
                                 sb-alien:int 9
                                 sb-sys:system-area-pointer (sb-alien:alien-sap info)
                                 (sb-alien:unsigned 32) 8))
               (%win-link-tag-p (sb-alien:deref info 1))))))
  (defun %win-reopen (fs path handle)
    "A second handle on the object HANDLE is, to read or list it: the empty name
in it. (ReOpenFile does not take a directory.) A reparse point that is no link
(a cloud file, a deduplicated one) is opened as the file it stands for, which
must be the same object."
    (multiple-value-bind (attributes size mtime identity) (%win-info fs path handle)
      (declare (ignore size mtime))
      (let ((through (logtest attributes +win-attribute-reparse-point+)))
        (multiple-value-bind (new code) (%win-open-in handle "" +win-read+ :through through)
          (unless new (%win-fail fs path "open" code))
          (when (and through
                     (not (equal identity (nth-value 3 (%win-info fs path new)))))
            (%os-close-handle new)
            (error 'path-error :filesystem fs :path path
                               :message "a reparse point that leads to another file"))
          new))))

  (defun %win-info (fs path handle)
    "(values attributes size mtime identity) of the object HANDLE is; MTIME universal
time."
    (sb-alien:with-alien ((info (array (sb-alien:unsigned 32) 13)))
      (when (zerop (%win-call "GetFileInformationByHandle" sb-alien:int
                              (sb-alien:unsigned 64) handle
                              sb-sys:system-area-pointer (sb-alien:alien-sap info)))
        (%win-fail fs path "stat" (%os-last-error)))
      ;; BY_HANDLE_FILE_INFORMATION: [0] attributes, [5] [6] last write
      ;; FILETIME (low, high), [7] volume serial, [8] [9] size (high, low),
      ;; [11] [12] file index.
      (values (sb-alien:deref info 0)
              (logior (ash (sb-alien:deref info 8) 32) (sb-alien:deref info 9))
              (- (floor (logior (ash (sb-alien:deref info 6) 32) (sb-alien:deref info 5))
                        10000000)
                 +win-epoch+)
              (list (sb-alien:deref info 7) (sb-alien:deref info 11) (sb-alien:deref info 12)))))

  (defun %win-final-names (fs path handle)
    "The names on disk from the volume down to the object HANDLE is."
    (loop with size = 1024
          do (let* ((buffer (make-array size :element-type '%win-u16))
                    (n (sb-sys:with-pinned-objects (buffer)
                         ;; FILE_NAME_NORMALIZED, VOLUME_NAME_NONE
                         (%win-call "GetFinalPathNameByHandleW" (sb-alien:unsigned 32)
                                    (sb-alien:unsigned 64) handle
                                    sb-sys:system-area-pointer (sb-sys:vector-sap buffer)
                                    (sb-alien:unsigned 32) size
                                    (sb-alien:unsigned 32) 4))))
               (cond ((zerop n) (%win-fail fs path "read the final path" (%os-last-error)))
                     ((< n size)
                      (return (remove "" (uiop:split-string
                                          (sb-sys:with-pinned-objects (buffer)
                                            (%win-string (sb-sys:vector-sap buffer) 0 n))
                                          :separator "\\")
                                      :test #'string=)))
                     (t (setf size (1+ n)))))))
  (defun %win-real-name (fs pathname)
    "The path on disk of the object PATHNAME reaches, links, junctions and short
names resolved, without its volume; NIL when there is none."
    (let ((handle (%win-open-path (%native pathname))))
      (when handle
        (unwind-protect
             (format nil "~{/~A~}" (%win-final-names fs pathname handle))
          (%os-close-handle handle)))))
  (defun %win-kind (native)
    "(values link-p directory-p) of the reparse point NATIVE names; one that does
not open counts as a link."
    (let ((handle (%win-open-path native :itself t)))
      (if handle
          (unwind-protect
               (let ((attributes (%win-info nil native handle)))
                 (values (%win-link-p attributes handle)
                         (logtest attributes +win-attribute-directory+)))
            (%os-close-handle handle))
          (values t nil))))
  (defun %win-stat (native)
    "As %LOCAL-RAW-STAT, of what the link NATIVE leads to."
    (multiple-value-bind (handle code) (%win-open-path native)
      (cond (handle
             (unwind-protect
                  (multiple-value-bind (attributes size mtime) (%win-info nil native handle)
                    (if (logtest attributes +win-attribute-directory+)
                        (values +s-ifdir+ 0 mtime)
                        (values +s-ifreg+ size mtime)))
               (%os-close-handle handle)))
            ;; ERROR_CANT_RESOLVE_FILENAME
            ((= code 1921) (values nil :loop))
            (t (values nil :missing)))))
  (defun %win-set-mtime (fs pathname universal-time)
    "Set the last write time of the file or directory PATHNAME reaches."
    (let ((filetime (* (+ universal-time +win-epoch+) 10000000)))
      ;; 0 and the top bit mean something else to SetFileTime.
      (unless (< 0 filetime (ash 1 63))
        (error 'path-error :filesystem fs :path pathname
                           :message "a time Windows cannot store"))
      ;; FILE_WRITE_ATTRIBUTES
      (multiple-value-bind (handle code) (%win-open-path (%native pathname) :access #x100)
        (unless handle (%win-fail fs pathname "set the time" code))
        (unwind-protect
             (sb-alien:with-alien ((time (sb-alien:unsigned 64) filetime))
               (when (zerop (%win-call "SetFileTime" sb-alien:int
                                       (sb-alien:unsigned 64) handle
                                       (sb-alien:unsigned 64) 0
                                       (sb-alien:unsigned 64) 0
                                       sb-sys:system-area-pointer
                                       (sb-alien:alien-sap (sb-alien:addr time))))
                 (%win-fail fs pathname "set the time" (%os-last-error))))
          (%os-close-handle handle))))
    t)
  (defun %win-create-symlink (fs link target)
    "Make the symbolic link LINK to TARGET, stored as written with backslashes. Windows
has links to files and links to directories: which one is read from TARGET, a
missing one counts as a file."
    (let* ((native (%link-namestring fs link))
           (posix (%pathname-as-posix target))
           (text (substitute #\\ #\/ (if (%pathname-drive-letter target) (subseq posix 1) posix)))
           (directory (uiop:pathname-directory-pathname (%local-file-form fs link)))
           (flags (if (fs-directory-p fs (fs-join fs directory target)) 3 2)) ; unprivileged, directory
           (links (%win-units (concatenate 'string native (string (code-char 0)))))
           (targets (%win-units (concatenate 'string text (string (code-char 0))))))
      (when (zerop (logand 255 ; a BOOLEAN
                           (sb-sys:with-pinned-objects (links targets)
                             (%win-call "CreateSymbolicLinkW" (sb-alien:unsigned 32)
                                        sb-sys:system-area-pointer (sb-sys:vector-sap links)
                                        sb-sys:system-area-pointer (sb-sys:vector-sap targets)
                                        (sb-alien:unsigned 32) flags))))
        (let ((code (%os-last-error)))
          (if (= code 1314)              ; ERROR_PRIVILEGE_NOT_HELD
              (error 'path-error :filesystem fs :path link
                                 :message "a symbolic link needs developer mode or the privilege to make one")
              (%win-fail fs link "make a symbolic link" code))))))
  (defun %win-read-link (fs pathname)
    "The target of the symbolic link or junction PATHNAME, as stored."
    (multiple-value-bind (handle code)
        (%win-open-path (%link-namestring fs pathname) :itself t)
      (unless handle (%win-fail fs pathname "read a link" code))
      (unwind-protect
           (let ((buffer (make-array 16384 :element-type '(unsigned-byte 8))))
             (sb-sys:with-pinned-objects (buffer)
               (sb-alien:with-alien ((count (sb-alien:unsigned 32) 0))
                 (let ((sap (sb-sys:vector-sap buffer)))
                   ;; FSCTL_GET_REPARSE_POINT
                   (when (zerop (%win-call "DeviceIoControl" sb-alien:int
                                           (sb-alien:unsigned 64) handle
                                           (sb-alien:unsigned 32) #x900A8
                                           (sb-alien:unsigned 64) 0
                                           (sb-alien:unsigned 32) 0
                                           sb-sys:system-area-pointer sap
                                           (sb-alien:unsigned 32) (length buffer)
                                           sb-sys:system-area-pointer
                                           (sb-alien:alien-sap (sb-alien:addr count))
                                           (sb-alien:unsigned 64) 0))
                     (%win-fail fs pathname "read a link" (%os-last-error)))
                   ;; REPARSE_DATA_BUFFER: tag, the substitute name's offset at 8 and
                   ;; length at 10, the names after 20 octets (a junction has no flags: 16).
                   (let* ((names (case (sb-sys:sap-ref-32 sap 0)
                                   (#xA000000C 20)
                                   (#xA0000003 16)
                                   (t (error 'path-error :filesystem fs :path pathname
                                                         :message "not a symbolic link or a junction"))))
                          (text (%win-string sap (+ names (sb-sys:sap-ref-16 sap 8))
                                             (floor (sb-sys:sap-ref-16 sap 10) 2)))
                          (nt "\\??\\"))
                     (if (uiop:string-prefix-p nt text)
                         (subseq text (length nt))
                         text))))))
        (%os-close-handle handle))))
  (defun %win-delete-directory-link (fs pathname)
    "Remove the link to a directory PATHNAME, not what it leads to; DeleteFileW takes
links to files only."
    (let ((units (%win-units (concatenate 'string (%link-namestring fs pathname)
                                          (string (code-char 0))))))
      (when (zerop (sb-sys:with-pinned-objects (units)
                     (%win-call "RemoveDirectoryW" sb-alien:int
                                sb-sys:system-area-pointer (sb-sys:vector-sap units))))
        (%win-fail fs pathname "remove a link" (%os-last-error)))))

  (defun %win-same-name-p (a b)
    "A and B are one name to the OS: equal by its own table of upper case."
    (or (string= a b)
        (let ((a (%win-units a)) (b (%win-units b)))
          (sb-sys:with-pinned-objects (a b)
            (= 2 (%win-call "CompareStringOrdinal" sb-alien:int
                            sb-sys:system-area-pointer (sb-sys:vector-sap a)
                            sb-alien:int (length a)
                            sb-sys:system-area-pointer (sb-sys:vector-sap b)
                            sb-alien:int (length b)
                            sb-alien:int 1))))))

  (defun %win-directory-p (attributes) (logtest attributes +win-attribute-directory+))

  (defstruct (%win-entry (:conc-name %win-entry-))
    "One resolved name of a walk. HANDLE NIL: nothing is there yet."
    name handle attributes size mtime)

  (defun %win-names-on-disk (fs path root entries)
    "The entry names of ENTRIES (existing ones, shallowest first) below the handle
ROOT as the disk has them; or NIL and :ALIAS or :OUTSIDE."
    (if (null entries)
        '()
        (let* ((base (%win-final-names fs path root))
               (names (%win-final-names fs path (%win-entry-handle (car (last entries)))))
               (rest (nthcdr (length base) names)))
          (cond ((not (and (> (length names) (length base))
                           (every #'string= base names)))
                 (values nil :outside))
                ((and (= (length rest) (length entries))
                      (every (lambda (name entry) (%win-same-name-p name (%win-entry-name entry)))
                             rest entries))
                 rest)
                (t (values nil :alias))))))

  (defun %call-win-beneath (fs root segments fn &key create)
    "Walk SEGMENTS beneath ROOT through held handles, then call FN with (entries
resolved): ENTRIES the resolved %WIN-ENTRYs, shallowest first and the root's
leading, RESOLVED the root-relative string of the names on disk. With CREATE
names that are not there are entries with no handle, else PATH-NOT-FOUND. The
walk starts again when FN throws %WIN-RETRY, or when what it holds was renamed
meanwhile. The handles are closed when FN returns."
    (%beneath-check-names fs root segments)
    (let ((walks 0)
          (names (mapcar #'%win-canonical segments)))
      (loop
        (incf walks)
        (let ((held '()))
          (unwind-protect
               (catch '%win-retry
                 (return (%win-walk fs root names fn create
                                    (lambda (handle) (push handle held) handle)
                                    (< walks +win-max-walks+))))
            (mapc #'%os-close-handle held)))
        (when (>= walks +win-max-walks+)
          (error 'path-error :filesystem fs :path (%beneath-join segments)
                             :message "the path kept changing under the walk")))))

  (defun %win-walk (fs root segments fn create hold again)
    "One walk of %CALL-WIN-BENEATH. HOLD keeps a handle to close later; AGAIN: a
mismatch of names may be a rename, so throw %WIN-RETRY instead of signalling."
    (let* ((given (%beneath-join segments))
           (root-handle (multiple-value-bind (handle code) (%win-open-path (%native root))
                          (if handle
                              (funcall hold handle)
                              (%win-fail fs root "open the root" code))))
           (top (make-%win-entry :name "." :handle root-handle
                                 :attributes (%win-info fs root root-handle)))
           (stack '())
           (todo segments))
      (unless (%win-directory-p (%win-entry-attributes top))
        (error 'path-error :filesystem fs :path root :message "the root is not a directory"))
      (loop while todo
            do (let ((seg (pop todo))
                     (parent (or (first stack) top)))
                 (cond
                   ((member seg '("" ".") :test #'string=))
                   ((string= seg "..")
                    (if stack
                        (pop stack)
                        (%beneath-escape fs root segments :parent "`..` above the root")))
                   ;; Under a missing directory nothing exists.
                   ((null (%win-entry-handle parent)) (push (make-%win-entry :name seg) stack))
                   (t
                    (multiple-value-bind (handle code)
                        (%win-open-in (%win-entry-handle parent) seg +win-attributes+)
                      (cond
                        (handle
                         (funcall hold handle)
                         (multiple-value-bind (attributes size mtime) (%win-info fs given handle)
                           (when (%win-link-p attributes handle)
                             (%beneath-escape fs root segments :link
                                              "~A is a link; links are refused on Windows" seg))
                           (when (and todo (not (%win-directory-p attributes)))
                             (error 'path-error :filesystem fs :path given
                                                :message (format nil "~A is not a directory" seg)))
                           (push (make-%win-entry :name seg :handle handle :attributes attributes
                                                  :size size :mtime mtime)
                                 stack)))
                        ((and create (%win-missing-p code))
                         (push (make-%win-entry :name seg) stack))
                        (t
                         ;; ERROR_INVALID_NAME, ERROR_FILENAME_EXCED_RANGE: no file has such a name.
                         (%win-fail fs given "open"
                                    (if (and (not create) (member code '(123 206))) 2 code)))))))))
      (let* ((entries (reverse stack))
             (missing (remove-if #'%win-entry-handle entries)))
        (multiple-value-bind (names refusal)
            (%win-names-on-disk fs given root-handle (remove-if-not #'%win-entry-handle entries))
          (when refusal
            (when again (throw '%win-retry nil))
            (if (eq refusal :alias)
                (%beneath-escape fs root segments :alias
                                 "not the name of an entry (an 8.3 short name)")
                (%beneath-escape fs root segments :outside "moved out of the root")))
          (let ((names (append names (mapcar #'%win-entry-name missing))))
            (funcall fn (cons top entries)
                     (if names (%beneath-join names) ".")))))))

  (defun %win-pathname (fs root resolved)
    (if (string= resolved ".") root (fs-join fs root resolved)))

  (defun %win-input-stream (handle)
    (sb-sys:make-fd-stream handle :input t :element-type '(unsigned-byte 8)
                                  :buffering :full :auto-close t))

  (defmethod fs-open-beneath ((fs local-filesystem) root relative)
    (%call-win-beneath
     fs root relative
     (lambda (entries resolved)
       (let ((entry (car (last entries))))
         (when (%win-directory-p (%win-entry-attributes entry))
           (error 'path-error :filesystem fs :path resolved :message "is a directory"))
         (values (%win-input-stream (%win-reopen fs resolved (%win-entry-handle entry)))
                 resolved)))))

  (defmethod fs-stat-beneath ((fs local-filesystem) root relative)
    (%call-win-beneath
     fs root relative
     (lambda (entries resolved)
       (let ((entry (car (last entries))))
         (multiple-value-bind (attributes size mtime) (%win-info fs resolved (%win-entry-handle entry))
           (let ((directory (%win-directory-p attributes)))
             (values (make-instance 'file-stat
                                    :path (%win-pathname fs root resolved)
                                    :kind (if directory :directory :file)
                                    :size (if directory 0 size)
                                    :mtime mtime :mode nil :filesystem fs)
                     resolved)))))))

  (defun %win-list (fs path handle)
    "(name . kind) of every entry of the directory HANDLE is, links not followed."
    (let ((entries '())
          (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (buffer)
        (let ((sap (sb-sys:vector-sap buffer)))
          (loop
            ;; FileFullDirectoryInfo: a page of FILE_FULL_DIR_INFO records.
            (when (zerop (%win-call "GetFileInformationByHandleEx" sb-alien:int
                                    (sb-alien:unsigned 64) handle
                                    sb-alien:int 14
                                    sb-sys:system-area-pointer sap
                                    (sb-alien:unsigned 32) (length buffer)))
              (let ((code (%os-last-error)))
                (if (= code 18)            ; ERROR_NO_MORE_FILES
                    (return (nreverse entries))
                    (%win-fail fs path "list" code))))
            (loop with at = 0
                  for next = (sb-sys:sap-ref-32 sap at)
                  for attributes = (sb-sys:sap-ref-32 sap (+ at 56))
                  for name = (%win-string sap (+ at 68) (floor (sb-sys:sap-ref-32 sap (+ at 60)) 2))
                  do (unless (member name '("." "..") :test #'string=)
                       (push (cons name (cond ((and (logtest attributes +win-attribute-reparse-point+)
                                                    ;; the tag is in EaSize then
                                                    (%win-link-tag-p (sb-sys:sap-ref-32 sap (+ at 64))))
                                               :symlink)
                                              ((%win-directory-p attributes) :directory)
                                              (t :file)))
                             entries))
                     (when (zerop next) (return))
                     (incf at next)))))))

  (defmethod fs-iterdir-beneath ((fs local-filesystem) root relative)
    (%call-win-beneath
     fs root relative
     (lambda (entries resolved)
       (let ((entry (car (last entries))))
         (unless (%win-directory-p (%win-entry-attributes entry))
           (error 'path-error :filesystem fs :path resolved :message "not a directory"))
         (let ((handle (%win-reopen fs resolved (%win-entry-handle entry))))
           (unwind-protect (values (%win-list fs resolved handle) resolved)
             (%os-close-handle handle)))))))

  ;;; --- writes ---

  (defun %win-set-information (handle class octets)
    "NtSetInformationFile: NIL, or the NTSTATUS of a failure."
    (sb-alien:with-alien ((io (array (sb-alien:unsigned 64) 2)))
      (sb-sys:with-pinned-objects (octets)
        (let ((status (%win-call "NtSetInformationFile" (sb-alien:unsigned 32)
                                 (sb-alien:unsigned 64) handle
                                 sb-sys:system-area-pointer (sb-alien:alien-sap io)
                                 sb-sys:system-area-pointer (sb-sys:vector-sap octets)
                                 (sb-alien:unsigned 32) (length octets)
                                 sb-alien:int class)))
          (and (>= status #x80000000) status)))))

  (defun %win-rename (handle name)
    "Rename the file HANDLE is to NAME in the directory it is in, replacing a file
there: NIL, or the Win32 error."
    (let* ((units (%win-units name))
           (octets (make-array (+ 24 (* 2 (length units))) :element-type '(unsigned-byte 8)
                                                           :initial-element 0)))
      ;; FILE_RENAME_INFORMATION: flags, RootDirectory 0 (a plain name stays in
      ;; its directory), the name's length in octets at 16, the name at 20.
      (sb-sys:with-pinned-objects (octets)
        (let ((sap (sb-sys:vector-sap octets)))
          (setf (sb-sys:sap-ref-32 sap 16) (* 2 (length units)))
          (loop for unit across units for at from 20 by 2
                do (setf (sb-sys:sap-ref-16 sap at) unit))))
      ;; FileRenameInformationEx, REPLACE_IF_EXISTS and POSIX_SEMANTICS (a file
      ;; that readers have open is replaced), as MoveFileExW does; where the
      ;; volume has no such class or flag, FileRenameInformation.
      (setf (aref octets 0) 3)
      (let ((status (%win-set-information handle 65 octets)))
        (when (member status '(#xC000000D #xC00000BB #xC0000003 #xC0000010))
          (setf (aref octets 0) 1
                status (%win-set-information handle 10 octets)))
        (and status (%win-error status)))))
  (defun %win-rename-over (native name)
    "Rename the file NATIVE to NAME in its directory, over a file that may be open:
NIL, or the Win32 error."
    ;; DELETE, SYNCHRONIZE, FILE_READ_ATTRIBUTES
    (multiple-value-bind (handle code) (%win-open-path native :access #x110080 :itself t)
      (if handle
          (unwind-protect (%win-rename handle name)
            (%os-close-handle handle))
          code)))

  (defun %win-make-directories (fs path entries hold)
    "Make the directories of ENTRIES that are not there, shallowest first. A link
that appeared in the place of one starts the walk again."
    (loop for (parent entry) on entries
          while entry
          unless (%win-entry-handle entry)
            do (multiple-value-bind (handle code)
                   (%win-open-in (%win-entry-handle parent) (%win-entry-name entry) +win-attributes+
                                 :disposition +win-open-if+ :options +win-directory-file+)
                 (unless handle (%win-fail fs path "make a directory" code))
                 (funcall hold handle)
                 (when (%win-link-p (%win-info fs path handle) handle) (throw '%win-retry nil))
                 (setf (%win-entry-handle entry) handle))))

  (defun %win-check-settled (fs resolved root dir)
    "Start the walk again unless the directory handle DIR is still where RESOLVED
says beneath the handle ROOT, and the last name of RESOLVED is there missing or a
file with exactly that name: a file made meanwhile may answer to it as an alias."
    (let* ((names (%beneath-split resolved))
           (name (car (last names)))
           (settled nil))
      (handler-case
          (setf settled
                (and (equal (%win-final-names fs resolved dir)
                            (append (%win-final-names fs resolved root) (butlast names)))
                     (multiple-value-bind (handle code) (%win-open-in dir name +win-attributes+)
                       (if (null handle)
                           (%win-missing-p code)
                           (unwind-protect
                                (and (let ((attributes (%win-info fs resolved handle)))
                                       (not (or (%win-directory-p attributes)
                                                (%win-link-p attributes handle))))
                                     (string= name (car (last (%win-final-names fs resolved handle)))))
                             (%os-close-handle handle))))))
        ;; gone between two calls
        (path-error () nil))
      (unless settled (throw '%win-retry nil))))
  (defun %win-file-hash (fs path dir name)
    "Content hash of the regular file NAME in the directory handle DIR, or NIL when
it is missing."
    (multiple-value-bind (handle code) (%win-open-in dir name +win-attributes+)
      (cond (handle
             (unwind-protect
                  (let ((attributes (%win-info fs path handle)))
                    (when (%win-link-p attributes handle) (throw '%win-retry nil))
                    (when (%win-directory-p attributes)
                      (error 'path-error :filesystem fs :path path
                                         :message "is a directory; write needs a file"))
                    (unless (equal name (car (last (%win-final-names fs path handle))))
                      (throw '%win-retry nil))
                    (with-open-stream (s (%win-input-stream (%win-reopen fs path handle)))
                      (%beneath-hash-stream s)))
               (%os-close-handle handle)))
            ((%win-missing-p code) nil)
            (t (%win-fail fs path "read" code)))))

  (defun %win-replace (fs path root dir name octets)
    "Write OCTETS to a new file in the directory handle DIR and rename it to NAME,
the last name of PATH beneath the handle ROOT, if that is still what it says."
    (let ((tmp (format nil ".~A.~(~8,'0x~).tmp" (subseq name 0 (min 100 (length name)))
                       (%temp-random #x100000000))))
      (multiple-value-bind (handle code)
          (%win-open-in dir tmp +win-write+ :disposition +win-create+
                                            :options +win-non-directory-file+)
        (unless handle (%win-fail fs path "create a temp file" code))
        (let ((s (sb-sys:make-fd-stream handle :output t :element-type '(unsigned-byte 8)
                                               :buffering :full :auto-close t))
              (done nil))
          (unwind-protect
               (progn
                 (write-sequence octets s)
                 (finish-output s)
                 ;; As late as can be: only the rename comes after.
                 (%win-check-settled fs path root dir)
                 (let ((code (%win-rename handle name)))
                   (when code (%win-fail fs path "rename" code)))
                 (setf done t))
            (unless done
              ;; FileDispositionInformation: gone when the handle closes.
              (%win-set-information handle 13 (make-array 1 :element-type '(unsigned-byte 8)
                                                            :initial-element 1)))
            (close s :abort (not done)))))))

  (defmethod fs-write-atomic-beneath ((fs local-filesystem) root relative bytes
                                      &key expected-hash mode check)
    (check-type mode (or null (integer 0))) ; Windows has no mode bits
    (let ((octets (%coerce-octets bytes))
          (checked nil))                   ; the last RESOLVED the check returned on
      (%call-win-beneath
       fs root relative
       (lambda (entries resolved)
         (let ((target (car (last entries)))
               (name (car (last (%beneath-split resolved))))
               (made '()))
           (when (or (string= resolved ".")
                     (and (%win-entry-handle target) (%win-directory-p (%win-entry-attributes target))))
             (error 'path-error :filesystem fs :path resolved
                                :message "is a directory; write needs a file"))
           (dolist (entry entries)
             (when (> (length (%win-units (%win-entry-name entry))) +win-max-name+)
               (%win-fail fs resolved "write" 206)))
           ;; The target is fixed and nothing is made yet. A repeated walk calls
           ;; CHECK again only for another target.
           (when (and check (not (equal resolved checked)))
             (funcall check resolved)
             (setf checked resolved))
           (unwind-protect
                (let ((directories (butlast entries))
                      (pn (fs-join fs root resolved)))
                  (%win-make-directories fs resolved directories (lambda (h) (push h made)))
                  (let ((root (%win-entry-handle (first entries)))
                        (dir (%win-entry-handle (car (last directories)))))
                    (%win-check-settled fs resolved root dir)
                    (multiple-value-bind (written current)
                        (%cas-write fs pn (%path-lock-name fs pn) expected-hash
                                    (lambda () (%win-file-hash fs resolved dir name))
                                    (lambda (&optional inspected)
                                      (declare (ignore inspected))
                                      (%win-replace fs resolved root dir name octets)))
                      (values (if written (octets-hash octets) current) written resolved))))
             (mapc #'%os-close-handle made))))
       :create t))))
