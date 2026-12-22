(in-package #:cl-stack-pathlib)

;;; H2a filesystem extensions: portable default methods on FILESYSTEM, their
;;; helpers, and the facade. The value classes FILE-STAT and GREP-MATCH live
;;; in protocol.lisp. The defaults work for every backend that implements the
;;; base protocol (memory and zip get them as-is); local specializes where
;;; streaming or the OS matters.

;;; --- values ----------------------------------------------------------------

(defun file-stat-hash (stat)
  "Content digest (OCTETS-HASH format) of a :FILE stat, computed through
FS-CONTENT-HASH on the first call (not by FS-STAT) and cached; NIL for other
kinds."
  (check-type stat file-stat)
  (when (eq (file-stat-kind stat) :file)
    (or (%file-stat-hash-cache stat)
        (setf (%file-stat-hash-cache stat)
              (fs-content-hash (%file-stat-filesystem stat) (file-stat-path stat))))))

(defmethod print-object ((m grep-match) stream)
  (print-unreadable-object (m stream :type t)
    (format stream "~A:~D:~D"
            (let ((p (grep-match-path m)))
              (if (path-p p) (as-posix p) (ignore-errors (uiop:unix-namestring p))))
            (grep-match-line m) (grep-match-column m))))

(defmethod print-object ((st file-stat) stream)
  (print-unreadable-object (st stream :type t)
    (format stream "~S ~A ~D" (file-stat-kind st)
            (ignore-errors (%pathname-as-posix (file-stat-path st)))
            (file-stat-size st))))

;;; --- helpers ---------------------------------------------------------------

(defun %check-range (start end)
  (check-type start (integer 0))
  (check-type end (or null (integer 0)))
  (when (and end (> start end))
    (error "FS-READ-RANGE: START ~D is after END ~D" start end)))

(defun %split-lines (text)
  "Lines of TEXT: split at LF, one trailing CR removed from each line; a
final LF does not start an extra empty line."
  (let ((out '()) (n (length text)) (i 0))
    (loop while (< i n)
          do (let* ((j (or (position #\Newline text :start i) n))
                    (e (if (and (> j i) (char= (char text (1- j)) #\Return)) (1- j) j)))
               (push (subseq text i e) out)
               (setf i (1+ j))))
    (nreverse out)))

(defun %select-lines (lines start end)
  "(values lines-START..END more-p) of the list LINES (1-based, inclusive)."
  (let* ((n (length lines))
         (s (1- start)))
    (if (>= s n)
        (values nil nil)
        (let ((e (if end (min end n) n)))
          (values (subseq lines s (max s e))
                  (and end (> n end) t))))))

(defun %check-open-args (fs pathname direction element-type
                         &optional (if-exists :error) (if-does-not-exist :create))
  "→ :OCTETS or :CHARACTERS for FS-OPEN, or signal UNSUPPORTED-OPERATION."
  (cond ((not (member direction '(:input :output)))
         (%unsupported fs (format nil "FS-OPEN :DIRECTION ~S" direction) pathname))
        ((and (eq direction :output)
              (not (member if-exists '(:append :supersede :error))))
         (%unsupported fs (format nil "FS-OPEN :IF-EXISTS ~S" if-exists) pathname))
        ((and (eq direction :output)
              (not (member if-does-not-exist '(:create :error))))
         (%unsupported fs (format nil "FS-OPEN :IF-DOES-NOT-EXIST ~S"
                                  if-does-not-exist)
                       pathname))
        ((subtypep element-type 'character) :characters)
        ((and (subtypep element-type '(unsigned-byte 8))
              (subtypep '(unsigned-byte 8) element-type))
         :octets)
        (t (%unsupported fs (format nil "FS-OPEN :ELEMENT-TYPE ~S" element-type) pathname))))

;;; Octet input stream over a vector, on the implementation's own Gray
;;; streams (FS-OPEN for memory, zip and any backend without a native stream).

#+(or sbcl ecl ccl abcl)
(progn
  (defclass %octet-input-stream (#+sbcl sb-gray:fundamental-binary-input-stream
                                 #+ecl gray:fundamental-binary-input-stream
                                 #+ccl ccl:fundamental-binary-input-stream
                                 #+abcl gray-streams:fundamental-binary-input-stream)
    ((octets :initarg :octets :reader %octet-input-stream-octets)
     (pos :initform 0 :accessor %octet-input-stream-pos))
    (:documentation "Binary input stream reading the octet vector OCTETS."))

  (defmethod #+sbcl sb-gray:stream-read-byte #+ecl gray:stream-read-byte #+ccl ccl:stream-read-byte #+abcl gray-streams:stream-read-byte
    ((s %octet-input-stream))
    (let ((octets (%octet-input-stream-octets s))
          (pos (%octet-input-stream-pos s)))
      (if (< pos (length octets))
          (prog1 (aref octets pos)
            (setf (%octet-input-stream-pos s) (1+ pos)))
          :eof)))

  (defun %octet-input-stream-fill (s sequence start end)
    "Copy the next octets of S into SEQUENCE from START below END; the index
after the last one written."
    (let* ((octets (%octet-input-stream-octets s))
           (pos (%octet-input-stream-pos s))
           (end (or end (length sequence)))
           (n (max 0 (min (- end start) (- (length octets) pos)))))
      (replace sequence octets :start1 start :end1 (+ start n) :start2 pos)
      (setf (%octet-input-stream-pos s) (+ pos n))
      (+ start n)))

  #-ccl
  (defmethod #+sbcl sb-gray:stream-read-sequence #+ecl gray:stream-read-sequence #+abcl gray-streams:stream-read-sequence
    ((s %octet-input-stream) sequence &optional (start 0) end)
    (%octet-input-stream-fill s sequence start end))

  ;; CCL's READ-SEQUENCE on a Gray stream calls STREAM-READ-VECTOR.
  #+ccl
  (defmethod ccl:stream-read-vector ((s %octet-input-stream) vector start end)
    (%octet-input-stream-fill s vector start end))

  (defmethod #+(or sbcl ccl abcl) stream-element-type #+ecl gray:stream-element-type
    ((s %octet-input-stream))
    '(unsigned-byte 8)))

#+(or sbcl ecl ccl abcl)
(progn
  ;; CCL's default Gray CLOSE only queries OPEN-STREAM-P, which defaults
  ;; to true. Supply the state for both kinds of output stream.
  #+ccl
  (defclass %output-state ()
    ((open-p :initform t :accessor %output-open-p)))

  #+ccl
  (defmethod open-stream-p ((s %output-state))
    (%output-open-p s))

  #+ccl
  (defmethod close ((s %output-state) &key abort)
    (declare (ignore abort))
    (shiftf (%output-open-p s) nil))

  (defclass %octet-output-stream (#+ccl %output-state
                                  #+sbcl sb-gray:fundamental-binary-output-stream
                                  #+ecl gray:fundamental-binary-output-stream
                                  #+ccl ccl:fundamental-binary-output-stream
                                  #+abcl gray-streams:fundamental-binary-output-stream)
    ((writer :initarg :writer :reader %output-stream-writer))
    (:documentation "Binary output stream passing each written octet vector to WRITER."))

  (defclass %character-output-stream (#+ccl %output-state
                                      #+sbcl sb-gray:fundamental-character-output-stream
                                      #+ecl gray:fundamental-character-output-stream
                                      #+ccl ccl:fundamental-character-output-stream
                                      #+abcl gray-streams:fundamental-character-output-stream)
    ((writer :initarg :writer :reader %output-stream-writer))
    (:documentation "Character output stream encoding UTF-8 octets and passing them to WRITER."))

  ;; All scalar and bulk output methods obtain the writer here.
  (defmethod %output-stream-writer :before (stream)
    (unless (open-stream-p stream)
      (error 'stream-error :stream stream)))

  (defmethod #+sbcl sb-gray:stream-write-byte #+ecl gray:stream-write-byte
    #+ccl ccl:stream-write-byte #+abcl gray-streams:stream-write-byte
    ((s %octet-output-stream) byte)
    (funcall (%output-stream-writer s)
             (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte))
    byte)

  (defun %octet-output-write (s sequence start end)
    (let* ((end (or end (length sequence)))
           (bytes (%coerce-octets (subseq sequence start end))))
      (funcall (%output-stream-writer s) bytes)
      sequence))

  #-ccl
  (defmethod #+sbcl sb-gray:stream-write-sequence #+ecl gray:stream-write-sequence
    #+abcl gray-streams:stream-write-sequence
    ((s %octet-output-stream) sequence &optional (start 0) end)
    (%octet-output-write s sequence start end))

  #+ccl
  (defmethod ccl:stream-write-vector ((s %octet-output-stream) sequence start end)
    (%octet-output-write s sequence start end))

  (defmethod #+sbcl sb-gray:stream-write-char #+ecl gray:stream-write-char
    #+ccl ccl:stream-write-char #+abcl gray-streams:stream-write-char
    ((s %character-output-stream) char)
    (funcall (%output-stream-writer s) (utf8-encode (string char)))
    char)

  (defmethod #+sbcl sb-gray:stream-write-string #+ecl gray:stream-write-string
    #+ccl ccl:stream-write-string #+abcl gray-streams:stream-write-string
    ((s %character-output-stream) string &optional (start 0) end)
    (let ((end (or end (length string))))
      (funcall (%output-stream-writer s) (utf8-encode string :start start :end end))
      string))

  (defmethod #+(or sbcl ccl abcl) stream-element-type #+ecl gray:stream-element-type
    ((s %octet-output-stream))
    '(unsigned-byte 8))

  (defmethod #+(or sbcl ccl abcl) stream-element-type #+ecl gray:stream-element-type
    ((s %character-output-stream))
    'character))

(defun %make-octet-input-stream (fs pathname octets)
  #+(or sbcl ecl ccl abcl)
  (progn fs pathname (make-instance '%octet-input-stream :octets octets))
  #-(or sbcl ecl ccl abcl)
  (progn octets (%unsupported fs "FS-OPEN of octets (needs Gray streams)" pathname)))

(defun %octets-input-stream (fs pathname octets kind)
  "Input stream of KIND (:OCTETS or :CHARACTERS, UTF-8) over OCTETS."
  (ecase kind
    (:characters (make-string-input-stream (utf8-decode octets)))
    (:octets (%make-octet-input-stream fs pathname octets))))

(defun %make-output-stream (fs pathname kind writer)
  "Output stream of KIND (:OCTETS or :CHARACTERS) passing UTF-8 octets to WRITER."
  #+(or sbcl ecl ccl abcl)
  (progn fs pathname
    (make-instance (ecase kind
                     (:octets '%octet-output-stream)
                     (:characters '%character-output-stream))
                   :writer writer))
  #-(or sbcl ecl ccl abcl)
  (progn writer (%unsupported fs "FS-OPEN :DIRECTION :OUTPUT (needs Gray streams)" pathname)))

;;; --- portable defaults -----------------------------------------------------

(defmethod fs-read-range ((fs filesystem) pathname start end)
  (%check-range start end)
  (let* ((bytes (fs-read-bytes fs pathname))
         (n (length bytes))
         (s (min start n))
         (e (min (or end n) n)))
    (coerce (subseq bytes s (max s e)) '(simple-array (unsigned-byte 8) (*)))))

(defmethod fs-read-lines ((fs filesystem) pathname &key (start 1) end)
  (check-type start (integer 1))
  (check-type end (or null (integer 0)))
  (%select-lines (%split-lines (utf8-decode (fs-read-bytes fs pathname)))
                 start end))

(defmethod fs-open ((fs filesystem) pathname
                    &key (direction :input) (element-type '(unsigned-byte 8))
                      (if-exists :error) (if-does-not-exist :create))
  (let ((kind (%check-open-args fs pathname direction element-type
                                if-exists if-does-not-exist)))
    (if (eq direction :output)
        (%unsupported fs "FS-OPEN :DIRECTION :OUTPUT" pathname)
        (%octets-input-stream fs pathname (fs-read-bytes fs pathname) kind))))

(defmethod fs-content-hash ((fs filesystem) pathname)
  (when (fs-directory-p fs pathname)
    (error 'path-error :filesystem fs :path pathname :message "is a directory"))
  (octets-hash (fs-read-bytes fs pathname)))

(defmethod fs-write-atomic ((fs filesystem) pathname bytes &key expected-hash mode)
  (declare (ignore bytes expected-hash mode))
  (%unsupported fs 'fs-write-atomic pathname))

(defmethod fs-chmod ((fs filesystem) pathname mode)
  (check-type mode (integer 0))
  (unless (or (fs-exists-p fs pathname) (fs-symlink-p fs pathname))
    (error 'path-not-found :filesystem fs :path pathname :message "path does not exist"))
  nil)

(defun fs-mode (fs pathname)
  "Permission bits of PATHNAME (symlinks followed; FILE-STAT-MODE), or NIL on
a backend without modes."
  (file-stat-mode (fs-stat fs pathname)))

(defun (setf fs-mode) (mode fs pathname)
  "FS-CHMOD PATHNAME to MODE → MODE."
  (fs-chmod fs pathname mode)
  mode)

(defmethod fs-stat ((fs filesystem) pathname &key (follow-symlinks t))
  (let ((pn (fs-parse fs pathname)))
    (flet ((make (kind size mtime)
             (make-instance 'file-stat :path pn :kind kind :size size :mtime mtime
                                       :mode nil :filesystem fs)))
      (cond ((and (not follow-symlinks) (fs-symlink-p fs pn))
             (make :symlink 0 nil))
            (t
             (let ((real (if (fs-symlink-p fs pn) (fs-resolve fs pn :strict t) pn)))
               (cond ((fs-directory-p fs real) (make :directory 0 nil))
                     ((fs-file-p fs real)
                      (make :file (fs-file-size fs real) (fs-last-modified fs real)))
                     ((fs-exists-p fs real) (make :other 0 nil))
                     (t (error 'path-not-found :filesystem fs :path pn
                                               :message "path does not exist")))))))))

(defmethod fs-grep-matcher ((fs filesystem) pattern &key case-insensitive)
  (declare (ignore pattern case-insensitive))
  (%unsupported fs 'fs-grep-matcher nil))

(defun %grep-line-matcher (fs pattern regex case-insensitive)
  "Function of a line → match start or NIL."
  (cond ((functionp pattern) pattern)
        (regex (fs-grep-matcher fs pattern :case-insensitive case-insensitive))
        (t (check-type pattern string)
           (let ((test (if case-insensitive #'char-equal #'char=)))
             (lambda (line) (search pattern line :test test))))))

(defun %grep-text (bytes)
  "Decoded text of BYTES, or NIL for binary (NUL in the first 8000 octets)
or invalid UTF-8 content."
  (unless (find 0 bytes :end (min 8000 (length bytes)))
    (%utf8-decode-or-nil bytes)))

(defmethod fs-grep ((fs filesystem) root pattern
                    &key (ignore :auto) include regex case-insensitive max-results)
  (check-type max-results (or null (integer 0)))
  (check-type include (or null string list))
  (let* ((match (%grep-line-matcher fs pattern regex case-insensitive))
         (root (fs-absolute fs root))
         (directory-p (fs-directory-p fs root))
         (include (when include
                    (parse-ignore (if (listp include) include (list include)))))
         (files (if directory-p
                    ;; Links are skipped, as ripgrep does by default: a link
                    ;; may lead outside ROOT.
                    (let ((all (loop for (nil files nil) in (fs-walk fs root :ignore ignore)
                                     append (remove-if (lambda (f) (fs-symlink-p fs f))
                                                       files))))
                      (if include
                          (let ((prefix (%posix-prefix fs root)))
                            (remove-if-not (lambda (f)
                                             (let ((rel (%relpath prefix f)))
                                               (and rel (ignore-path-p include rel))))
                                           all))
                          all))
                    (when (or (null include)
                              (ignore-path-p include (%entry-name root)))
                      (list root))))
         (files (sort (copy-list files) #'string< :key #'namestring))
         (out '())
         (count 0))
    (dolist (file files)
      (let ((text (%grep-text (fs-read-bytes fs file))))
        (when text
          (loop for line in (%split-lines text)
                for no from 1
                for hit = (funcall match line)
                when hit
                  do (when (and max-results (>= count max-results))
                       (return-from fs-grep (values (nreverse out) t)))
                     (incf count)
                     (push (make-instance 'grep-match :path file :line no
                                                      :column (if (integerp hit) hit 0)
                                                      :text line)
                           out)))))
    (values (nreverse out) nil)))

;;; --- facade ----------------------------------------------------------------

(defun read-range (designator start &optional end)
  "Octets [START, END) of DESIGNATOR (see FS-READ-RANGE)."
  (let ((p (ensure-path designator)))
    (fs-read-range (path-filesystem p) (path-pathname p) start end)))

(defun read-lines (designator &key (start 1) end)
  "Lines START..END of DESIGNATOR, 1-based inclusive (see FS-READ-LINES)."
  (let ((p (ensure-path designator)))
    (fs-read-lines (path-filesystem p) (path-pathname p) :start start :end end)))

(defun open-path (designator &key (direction :input)
                               (element-type '(unsigned-byte 8))
                               (if-exists :error)
                               (if-does-not-exist :create))
  (let ((p (ensure-path designator)))
    (fs-open (path-filesystem p) (path-pathname p)
             :direction direction :element-type element-type
             :if-exists if-exists :if-does-not-exist if-does-not-exist)))

(defmacro with-open-path ((var designator &rest keys) &body body)
  "Bind VAR to (OPEN-PATH DESIGNATOR . KEYS); close it on unwind."
  `(let ((,var (open-path ,designator ,@keys)))
     (unwind-protect (progn ,@body)
       (close ,var))))

(defun content-hash (designator)
  (let ((p (ensure-path designator)))
    (fs-content-hash (path-filesystem p) (path-pathname p))))

(defun stat (designator &key (follow-symlinks t))
  (let ((p (ensure-path designator)))
    (fs-stat (path-filesystem p) (path-pathname p) :follow-symlinks follow-symlinks)))

(defun grep (root pattern &rest keys &key ignore include regex case-insensitive max-results)
  "FS-GREP over ROOT; GREP-MATCH-PATH values are PATH objects."
  (declare (ignore ignore include regex case-insensitive max-results))
  (let* ((p (ensure-path root))
         (fs (path-filesystem p)))
    (multiple-value-bind (matches truncated-p)
        (apply #'fs-grep fs (path-pathname p) pattern keys)
      (values (mapcar (lambda (m)
                        (make-instance 'grep-match
                                       :path (%wrap fs (grep-match-path m))
                                       :line (grep-match-line m)
                                       :column (grep-match-column m)
                                       :text (grep-match-text m)))
                      matches)
              truncated-p))))

(defmethod fs-file-identity ((fs filesystem) pathname &key (follow-symlinks t))
  (declare (ignore follow-symlinks))
  (%unsupported fs 'fs-file-identity pathname))

(defun file-identity (designator &key (follow-symlinks t))
  "FS-FILE-IDENTITY of DESIGNATOR: compare two with EQUAL, or use SAME-FILE-P."
  (let ((p (ensure-path designator)))
    (fs-file-identity (path-filesystem p) (path-pathname p) :follow-symlinks follow-symlinks)))

(defun same-file-p (a b)
  "True when A and B name the same file (Python's os.path.samefile): EQUAL
FILE-IDENTITY, symlinks followed. Unlike SAME-P, which compares resolved
paths, two hard links are the same file and a file replaced by a rename is
not. Signals PATH-NOT-FOUND when either is missing."
  (let ((pa (ensure-path a)))
    (equal (file-identity pa)
           (file-identity (ensure-path b :filesystem (path-filesystem pa))))))
