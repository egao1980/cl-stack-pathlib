(in-package #:cl-stack-pathlib)

;;; PATH — value bound to a filesystem (java.nio.file.Path).
;;; Identity inside the FS is a CL pathname (portable structure, not always OS).

(defclass path ()
  ((filesystem :initarg :filesystem :reader path-filesystem :type filesystem)
   (pathname :initarg :pathname :reader path-pathname :type pathname)))

(defun path-p (x) (typep x 'path))

(defun %canonical-device (device)
  "DEVICE with \"no device\" spelled one way: a CL pathname has NIL, a
parsed string :UNSPECIFIC (NIL on ECL, whose NAMESTRING signals on
:UNSPECIFIC). Unequal spellings made EQUAL and RELATIVE-TO fail (#95)."
  (if (member device '(nil :unspecific))
      #-ecl :unspecific #+ecl nil
      device))

(defun %pathname-drive-p (pathname)
  "True when PATHNAME has a drive or, on Windows, a host."
  (not (member (pathname-device pathname) '(nil :unspecific))))

(defun %canonical-pathname (pathname)
  "PATHNAME with its device in canonical form (%CANONICAL-DEVICE) and version
:NEWEST as NIL (ECL's #p\"/a\" has :NEWEST, a parsed string NIL)."
  (let* ((device (pathname-device pathname))
         (version (pathname-version pathname))
         (canonical-version (if (eq version :newest) nil version)))
    (cond ((and (eq device (%canonical-device device))
                (eq version canonical-version))
           pathname)
          #+ccl
          ((consp (pathname-directory pathname))
           ;; CCL's MAKE-PATHNAME folds `b/..' (see %MAKE-POSIX-PATHNAME).
           (make-pathname :name (pathname-name pathname)
                          :type (pathname-type pathname)
                          :version canonical-version
                          :defaults (%ccl-directory-pathname
                                     (%canonical-device device)
                                     (pathname-directory pathname))))
          (t (make-pathname :device (%canonical-device device)
                            :version canonical-version
                            :defaults pathname)))))

(defun %plain-name (string)
  "STRING, a pathname component or a namestring, without CCL's quoting: CCL
keeps `;` and `:` in a component as `\\;` and `\\:` (#167). Other Lisps: STRING."
  #+ccl
  (if (and (stringp string) (find #\\ string))
      (with-output-to-string (out)
        (loop with quoted = nil
              for c across string
              do (if (and (char= c #\\) (not quoted))
                     (setf quoted t)
                     (progn (write-char c out)
                       (setf quoted nil)))))
      string)
  #-ccl
  string)

(defun %refuse-nul (designator fs)
  "Signal PATH-ERROR when a name in DESIGNATOR, a string or pathname, has a
NUL (#176). The system calls end a name there: \"a.txt<NUL>.png\" would open
a.txt, whatever a check of the name's end said. → DESIGNATOR."
  (flet ((nul-p (part) (and (stringp part) (find (code-char 0) part))))
    (when (if (stringp designator)
              (nul-p designator)
              (or (nul-p (pathname-name designator))
                  (nul-p (pathname-type designator))
                  (some #'nul-p (let ((dir (pathname-directory designator)))
                                  (and (consp dir) dir)))))
      (error 'path-error :filesystem fs :path designator :message "a name has a NUL"))
    designator))

(defun make-path (pathname &key (filesystem *filesystem*))
  (check-type filesystem filesystem)
  (make-instance 'path
                 :filesystem filesystem
                 :pathname (%canonical-pathname
                            (%refuse-nul (uiop:ensure-pathname pathname :want-pathname t)
                                         filesystem))))

(defmethod print-object ((p path) stream)
  (let ((s (ignore-errors (%plain-name (uiop:unix-namestring (path-pathname p))))))
    (if *print-readably*
        (format stream "#.~S"
                `(make-path ,(path-pathname p)
                            :filesystem ,(filesystem-name (path-filesystem p))))
        (print-unreadable-object (p stream :type t)
          (format stream "~A:~A"
                  (filesystem-name (path-filesystem p))
                  (or s (namestring (path-pathname p))))))))

(defun %current-fs ()
  (or *filesystem*
      (error 'path-error :message "*filesystem* is unbound; load local backend or bind with-filesystem")))

(defun ensure-path (designator &key (filesystem nil filesystem-p) directory)
  "Coerce string / pathname / path → PATH on FILESYSTEM (default *filesystem*).
   Strings with a registered URI scheme (`file:`, `zip:`, …) are dispatched
   unless :FILESYSTEM is supplied explicitly."
  (cond
    ((path-p designator)
     (when (and filesystem-p (not (eq filesystem (path-filesystem designator))))
       (error 'path-error :path designator :filesystem filesystem
              :message "path belongs to a different filesystem"))
     (if directory
         (make-path (%ensure-directory-pathname (path-pathname designator))
                    :filesystem (path-filesystem designator))
         designator))
    ((and (not filesystem-p)
          (stringp designator)
          (let ((scheme (uri-scheme designator)))
            (and scheme (uri-scheme-handler scheme))))
     (let ((p (funcall (uri-scheme-handler (uri-scheme designator)) designator)))
       (unless (path-p p)
         (error 'path-error :path designator
                :message (format nil "URI handler for ~A did not return a path"
                                 (uri-scheme designator))))
       (if directory
           (make-path (%ensure-directory-pathname (path-pathname p))
                      :filesystem (path-filesystem p))
           p)))
    ((and (not filesystem-p)
          (stringp designator)
          (uri-scheme designator))
     (error 'path-error :path designator
            :message (format nil "unknown URI scheme ~S (known: ~{~A~^, ~})"
                             (uri-scheme designator) (list-uri-schemes))))
    (t
     (let* ((fs (if filesystem-p filesystem (%current-fs)))
            (pn (fs-parse fs designator :directory directory)))
       (make-path pn :filesystem fs)))))

;;; Structural helpers on pathnames (FS-agnostic; used by all backends)

(defun %pathname-root-p (pn)
  (let ((dir (pathname-directory pn)))
    (and (consp dir) (eq (first dir) :absolute) (null (rest dir))
         (null (pathname-name pn)) (null (pathname-type pn)))))

(defun %pathname-empty-p (pn)
  (and (null (pathname-directory pn))
       (or (null (pathname-name pn)) (equal (pathname-name pn) ""))
       (or (null (pathname-type pn)) (eq (pathname-type pn) :unspecific))))

(defun %file-namestring* (pn)
  "Last name of PN: name.type built from the components (CCL's
FILE-NAMESTRING escapes a leading dot, \"\\\\.gitignore\"), else the last
directory component."
  (let* ((name (%plain-name (pathname-name pn)))
         (type (%plain-name (pathname-type pn)))
         (n (cond ((and (stringp name) (stringp type)) (format nil "~A.~A" name type))
                  ((stringp name) name)
                  ((or name (and type (not (eq type :unspecific)))) (file-namestring pn)))))
    (if (and n (plusp (length n)))
        n
        (let ((dir (pathname-directory pn)))
          (when (consp dir)
            (let ((last (car (last dir))))
              (when (stringp last) (%plain-name last))))))))

(defun %ensure-directory-pathname (designator)
  "Move a literal file name into the directory without reparsing it.
UIOP escapes some names and rejects directories it considers wild."
  (cond ((not (pathnamep designator))
         (uiop:ensure-directory-pathname designator))
        ((and (null (pathname-name designator))
              (member (pathname-type designator) '(nil :unspecific)))
         designator)
        ((and (stringp (pathname-name designator))
              (typep (pathname-type designator) '(or string null (eql :unspecific))))
         (make-pathname :directory (append (or (pathname-directory designator) '(:relative))
                                           (list (%file-namestring* designator)))
                        :name nil :type nil :version nil :defaults designator))
        (t (uiop:ensure-directory-pathname designator))))

(defun %logical-parent (pn)
  "Pathlib .parent: containing directory of a file, or parent of a directory."
  (let ((pn (uiop:ensure-pathname pn :want-pathname t)))
    (if (or (uiop:directory-pathname-p pn)
            (null (pathname-name pn)))
        (uiop:pathname-parent-directory-pathname pn)
        (uiop:pathname-directory-pathname pn))))

(defun %drive-letter-component-p (part)
  (and (stringp part)
       (= (length part) 2)
       (alpha-char-p (char part 0))
       (char= (char part 1) #\:)))

(defun %pathname-drive-letter (pn)
  (let ((d (pathname-device pn)))
    (cond ((or (null d) (eq d :unspecific)) nil)
          ((characterp d) (char-upcase d))
          ((and (stringp d) (plusp (length d))) (char-upcase (char d 0)))
          (t nil))))

#+ccl
(defun %ccl-directory-pathname (device directory)
  "Directory pathname of DIRECTORY with each \"..\" as :UP, made without
MAKE-PATHNAME's folding (the constructor CCL's own reader uses)."
  (ccl::%cons-pathname (mapcar (lambda (c) (if (equal c "..") :up c)) directory)
                       nil nil nil (or device :unspecific)))

(defun %make-posix-pathname (device abs dir-comps name type)
  "Pathname of the parsed parts. DIR-COMPS keeps \"..\" as given. CCL's
MAKE-PATHNAME folds `b/..` away and rejects (:ABSOLUTE :UP), so CCL takes
the directory from its namestring reader, which keeps :UP."
  (let ((directory (when (or abs dir-comps)
                     (cons (if abs :absolute :relative) dir-comps))))
    #+ccl
    (when (member ".." dir-comps :test #'string=)
      (return-from %make-posix-pathname
        (make-pathname :name name :type type :version nil
                       :defaults (%ccl-directory-pathname device directory))))
    (make-pathname :host #-miser nil #+miser :unspecific ; as Miser's reader has it
                   ;; ECL's NAMESTRING signals on a :UNSPECIFIC device.
                   :device (or device #-(or ecl miser) :unspecific)
                   :directory directory
                   :name name :type type :version nil)))

(defun %posix-string-to-pathname (string &key directory)
  "Parse unix STRING keeping `..` as the string component \"..\".
SBCL collapses `:BACK` in MAKE-PATHNAME; a string \"..\" is preserved.
RFC 8089 drive: `/C:/Users/foo` and `C:/Users/foo` → device C."
  (let* ((s (substitute #\/ #\\ (or string "")))
         (abs (and (plusp (length s)) (char= (char s 0) #\/)))
         (parts (remove "" (uiop:split-string s :separator "/") :test #'string=))
         (device nil)
         (dir-comps '())
         (name nil)
         (type nil)
         (trailing-dir (or directory
                           (and (plusp (length s))
                                (char= (char s (1- (length s))) #\/)))))
    (when (and parts (%drive-letter-component-p (first parts)))
      (setf device (string-upcase (subseq (first parts) 0 1))
            parts (rest parts)
            abs t))
    (let* ((file (unless trailing-dir (car (last parts))))
           (dirs (if trailing-dir parts (butlast parts)))
           (dot (and file (position #\. file :from-end t))))
      (dolist (p dirs)
        (cond ((string= p ".") nil)
              ((string= p "..") (push ".." dir-comps))
              (t (push p dir-comps))))
      (when file
        (cond ((string= file ".") nil)
              ((string= file "..") (push ".." dir-comps))
              ((and dot (find-if-not (lambda (c) (char= c #\.)) file :end dot))
               (setf name (subseq file 0 dot)
                     type (subseq file (1+ dot))))
              (t (setf name file))))
      (setf dir-comps (nreverse dir-comps))
      ;; ECL and CCL reject (:ABSOLUTE :UP …); `/..` is `/` on POSIX, so drop them.
      #+(or ecl ccl)
      (when abs
        (loop while (equal (first dir-comps) "..") do (pop dir-comps)))
      (%make-posix-pathname device abs dir-comps name type))))

(defun %pathname-as-posix (pn)
  "Unix namestring that renders `:BACK`/`:UP`/\"..\" as `..`.
Trailing slash only for the root directory (pathlib as_posix style).
Windows drive is RFC 8089 path-absolute: `/C:/Users/foo` (not unix-namestring)."
  (let* ((dir (pathname-directory pn))
         (abs (and (consp dir) (eq (first dir) :absolute)))
         (drive (%pathname-drive-letter pn))
         (comps (when (consp dir)
                  (loop for c in (rest dir)
                        collect (cond ((member c '(:back :up)) "..")
                                      ((and (stringp c) (string= c "..")) "..")
                                      ((stringp c) (%plain-name c))
                                      (t (princ-to-string c))))))
         (file (let ((n (%plain-name (pathname-name pn)))
                     (ty (%plain-name (pathname-type pn))))
                 (cond ((and n ty (not (eq ty :unspecific)))
                        (format nil "~A.~A" n ty))
                       ((and n (plusp (length (string n)))) (string n))
                       (t nil))))
         (body (format nil "~{~A~^/~}" comps))
         (s (cond ((and abs (null comps) (null file)) "/")
                  ((and abs (null comps) file) (format nil "/~A" file))
                  ((and abs file) (format nil "/~A/~A" body file))
                  ((and abs (null file)) (format nil "/~A" body))
                  ((and (null comps) file) file)
                  ((null file) (if (plusp (length body)) body "."))
                  (t (format nil "~A/~A" body file)))))
    (if drive
        (if (and (plusp (length s)) (char= (char s 0) #\/))
            (format nil "/~A:~A" drive s)
            (format nil "/~A:/~A" drive s))
        s)))

(defun %parse-posix (string &key directory)
  "Parse STRING as a unix path without collapsing `..`."
  (%posix-string-to-pathname string :directory directory))

(defun %collapse-dot-segments (pathname)
  "Pure collapse of `.` / `..`. Relative leading `..` is kept (pathlib / Boost)."
  (let* ((str (%pathname-as-posix (uiop:ensure-pathname pathname :want-pathname t)))
         (abs? (and (plusp (length str)) (char= (char str 0) #\/)))
         (raw (uiop:split-string str :separator "/"))
         (stack '()))
    (dolist (p raw)
      (cond ((or (string= p "") (string= p ".")) nil)
            ((string= p "..")
             (cond ((null stack)
                    (unless abs? (push p stack)))
                   ((string= (car stack) "..")
                    (push p stack))
                   (t (pop stack))))
            (t (push p stack))))
    (setf stack (nreverse stack))
    (values abs? stack (uiop:directory-pathname-p pathname))))

(defmethod fs-parse ((fs filesystem) designator &key directory)
  "POSIX path shape: a string is parsed as a POSIX path, a pathname is
canonicalized, a PATH gives its pathname. A name with a NUL is refused."
  (let ((pn (etypecase designator
              (pathname (%canonical-pathname (%refuse-nul designator fs)))
              (string (%parse-posix (%refuse-nul designator fs)))
              (path (path-pathname designator)))))
    (if directory (%ensure-directory-pathname pn) pn)))

(defmethod fs-join ((fs filesystem) base relative)
  (uiop:merge-pathnames*
   (fs-parse fs relative)
   (%ensure-directory-pathname (fs-parse fs base))))

(defmethod fs-parent ((fs filesystem) pathname)
  (%logical-parent (fs-parse fs pathname)))

(defmethod fs-name ((fs filesystem) pathname)
  (%file-namestring* (fs-parse fs pathname)))

(defmethod fs-normpath ((fs filesystem) pathname)
  (let ((pn (fs-parse fs pathname)))
    (multiple-value-bind (abs? stack dir?) (%collapse-dot-segments pn)
      (fs-parse fs
                (cond ((and abs? (null stack)) "/")
                      (abs? (format nil "/~{~A~^/~}" stack))
                      ((null stack) ".")
                      (t (format nil "~{~A~^/~}" stack)))
                :directory dir?))))

(defvar *temp-name-counter* 0)

(defvar *temp-random-state* nil
  "Random state for every temp name pathlib makes, seeded from the OS on first
use: images started from one core would otherwise draw the same names.")

(defun %temp-random (limit)
  "A random integer below LIMIT for temp names (not a secret)."
  (random limit (or *temp-random-state*
                    (setf *temp-random-state* (make-random-state t)))))

(defun %temp-name-token ()
  "A fresh name fragment for temp paths: time, a per-image counter and a
random part, so names made within one second (or by two images) differ."
  (format nil "~D-~D-~36R" (get-universal-time) (incf *temp-name-counter*)
          (%temp-random (expt 36 6))))
