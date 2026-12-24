(in-package #:cl-stack-pathlib)

;;; Tree walks and glob patterns shared by every backend.
;;;
;;; Glob syntax is fnmatch / Python pathlib on each "/"-separated segment:
;;; "*", "?", "[a-z]", "[!x]" / "[^x]" and "\" escapes, none of which matches
;;; "/"; a "**" segment matches any number of directories. Segments compile
;;; with the gitignore matcher's tokenizer (ignore.lisp), so names are matched
;;; as strings and never parsed as CL pathnames ("[" or "*" in a real file
;;; name is just a character).
;;;
;;; Symlinks (os.walk / pathlib semantics): a link is listed like any other
;;; entry, a link to a directory is never descended unless FOLLOW-SYMLINKS is
;;; true, and even then a link back to a directory being walked (a cycle) is
;;; listed but not entered.

;;; --- patterns ----------------------------------------------------------------

(defun %split-pattern (pattern)
  (remove "" (uiop:split-string pattern :separator "/") :test #'string=))

(defun %compile-glob (pattern &key recursive)
  "Segment list for %MATCH-SEGMENTS. RECURSIVE (rglob) matches PATTERN at any
depth. A trailing \"**\" matches one or more segments."
  (check-type pattern string)
  (let* ((parts (%split-pattern pattern))
         (segments (loop for (part . more) on parts
                         collect (cond ((and (string= part "**") more) :globstar)
                                       ((string= part "**") :globstar+)
                                       (t (%tokenize-segment part))))))
    (if recursive (cons :globstar segments) segments)))

(defun %glob-max-depth (segments)
  "Deepest relative path SEGMENTS can match, or NIL when unbounded."
  (unless (find-if #'keywordp segments)
    (length segments)))

(defun %glob-name-match-p (name pattern)
  "Does the slash-free NAME match the glob segment PATTERN?"
  (%match-segment (%tokenize-segment pattern) name))

(defun %path-match-p (posix pattern)
  "Pathlib PurePath.match: a relative PATTERN matches the trailing segments of
the POSIX path string, an absolute one the whole path."
  (let* ((absolute (and (plusp (length pattern)) (char= (char pattern 0) #\/)))
         (segments (%compile-glob pattern :recursive (not absolute)))
         (parts (%split-pattern posix)))
    (and segments (%match-segments segments parts))))

;;; Kept for backends written against 0.5 that specialize FS-GLOB themselves
;;; and call these internals (revision-backend-jj): 0.6.0 removed them with
;;; the per-backend globs, so such a glob failed with UNDEFINED-FUNCTION.
;;; New code: FS-GLOB's generic method, or %GLOB-NAME-MATCH-P / %PATH-MATCH-P.

(defun %wild-pattern (pattern)
  "Deprecated (0.5): PATTERN as a wild pathname for PATHNAME-MATCH-P."
  (cond ((string= pattern "*") (make-pathname :name :wild :type :wild))
        ((and (>= (length pattern) 2)
              (char= (char pattern 0) #\*)
              (char= (char pattern 1) #\.))
         (make-pathname :name :wild :type (subseq pattern 2)))
        ((find #\* pattern)
         (uiop:parse-unix-namestring pattern :wilden t))
        (t (uiop:parse-unix-namestring pattern))))

(defun %name-matches-p (name pattern)
  "Deprecated (0.5): does the file name NAME match the glob segment PATTERN?
Now fnmatch, as FS-GLOB."
  (and (stringp name) (stringp pattern)
       (or (string= name pattern)
           (and (not (find #\/ name))
                (%glob-name-match-p name pattern)))))

;;; --- walking -------------------------------------------------------------------

(defun %real-key (fs pathname)
  "A string naming the physical directory behind PATHNAME (for cycle checks)."
  (let ((real (handler-case (fs-resolve fs pathname :strict nil)
                ;; A link loop has no physical directory: its own path is the key.
                (symlink-loop () nil))))
    (string-right-trim "/" (%pathname-as-posix (or real pathname)))))

(defun %walk-tree-limited (fs root children &key (top-down t) follow-symlinks
                                              ignored-p limit)
  "Breadth-first bounded walk for %WALK-TREE with LIMIT entries. At most LIMIT
files and directories are listed across the returned triples; a directory
whose entries exceed the remaining budget is cut to fit and not descended
past the cut."
  (check-type limit (integer 0 *))
  (if (<= limit 0)
      nil
      (let ((out '())
            (remaining limit)
            (level (list (list root (when follow-symlinks
                                      (list (%real-key fs root)))))))
        (loop while (and level (plusp remaining))
              do (let ((next '()))
                   (dolist (item level)
                     (when (plusp remaining)
                       (destructuring-bind (dir ancestors) item
                         (multiple-value-bind (files dirs) (funcall children dir)
                           (when ignored-p
                             (setf files (remove-if (lambda (f) (funcall ignored-p f nil))
                                                    files)
                                   dirs (remove-if (lambda (d) (funcall ignored-p d t))
                                                   dirs)))
                           (let* ((files (subseq files 0 (min (length files) remaining)))
                                  (left (- remaining (length files)))
                                  (dirs (subseq dirs 0 (min (length dirs) left))))
                             (decf remaining (+ (length files) (length dirs)))
                             (when top-down (push (list dir files dirs) out))
                             (when (plusp remaining)
                               (dolist (d dirs)
                                 (cond ((not follow-symlinks)
                                        (unless (fs-symlink-p fs d)
                                          (push (list d nil) next)))
                                       (t (let ((real (%real-key fs d)))
                                            (unless (member real ancestors
                                                            :test #'string=)
                                              (push (list d (cons real ancestors))
                                                    next)))))))
                             (unless top-down (push (list dir files dirs) out)))))))
                   (setf level (nreverse next))))
        (if top-down (nreverse out) out))))

(defun %walk-tree (fs root children &key (top-down t) follow-symlinks ignored-p limit)
  "(dir files dirs) triples under ROOT. CHILDREN is a function of a directory
returning (values files dirs) of its entries; IGNORED-P is NIL or a function
(pathname directory-p). With LIMIT (a non-negative integer), stop after at
most LIMIT listed files and directories, walking breadth-first; a cut
directory is not descended and the result has at most LIMIT entries. Without
LIMIT the whole tree is walked depth-first in TOP-DOWN / bottom-up order."
  (if limit
      (%walk-tree-limited fs root children :top-down top-down
                                           :follow-symlinks follow-symlinks
                                           :ignored-p ignored-p :limit limit)
      (let ((out '()))
        (labels ((walk* (dir ancestors)
                   (multiple-value-bind (files dirs) (funcall children dir)
                     (when ignored-p
                       (setf files (remove-if (lambda (f) (funcall ignored-p f nil)) files)
                             dirs (remove-if (lambda (d) (funcall ignored-p d t)) dirs)))
                     (when top-down (push (list dir files dirs) out))
                     (dolist (d dirs)
                       (cond ((not follow-symlinks)
                              (unless (fs-symlink-p fs d) (walk* d nil)))
                             (t (let ((real (%real-key fs d)))
                                  (unless (member real ancestors :test #'string=)
                                    (walk* d (cons real ancestors)))))))
                     (unless top-down (push (list dir files dirs) out)))))
          (walk* root (when follow-symlinks (list (%real-key fs root))))
          (nreverse out)))))

(defconstant +s-ifmt+ #o170000 "st_mode file-type mask.")

(defconstant +s-ifdir+ #o040000 "st_mode type: directory.")

(defconstant +s-ifreg+ #o100000 "st_mode type: regular file.")

(defconstant +s-iflnk+ #o120000 "st_mode type: symbolic link.")

(defun %mode-kind (mode)
  "The kind of an st_mode value (file-type bits, permission bits ignored):
:FILE, :DIRECTORY, :SYMLINK or :OTHER; NIL for NIL or a negative (failed) mode."
  (when (and mode (>= mode 0))
    (let ((type (logand mode +s-ifmt+)))
      (cond ((= type +s-ifreg+) :file)
            ((= type +s-ifdir+) :directory)
            ((= type +s-iflnk+) :symlink)
            (t :other)))))

(defun %child-names (fs dir)
  (remove-duplicates (mapcar #'%entry-name (fs-iterdir fs dir)) :test #'string=))

(defun %entry-kind (fs pathname)
  "Kind of the entry at PATHNAME itself (a link is never followed), from one
FS-STAT: :FILE, :DIRECTORY, :SYMLINK or :OTHER; NIL when nothing is there."
  (handler-case (file-stat-kind (fs-stat fs pathname :follow-symlinks nil))
    (path-not-found () nil)))

(defun %map-tree (fs dir function &key (order :pre) (select nil) (tag t))
  "The one tree visitor (#122). Call FUNCTION with (pathname kind rel tag) for
each entry under the directory DIR; links are never followed. KIND comes from
%ENTRY-KIND (one stat per entry); an entry gone meanwhile is skipped.
PATHNAME is in file form, in directory form for a :DIRECTORY. REL is the
relative POSIX path. TAG: SELECT, when given, is called as (SELECT rel
parent-tag) before the entry is stat'ed; NIL skips the entry, any other value
is its tag (the top directory's tag is TAG). ORDER :PRE calls FUNCTION on a
directory before its entries and descends only when FUNCTION returns true;
:POST descends first, then calls FUNCTION."
  (check-type order (member :pre :post))
  (labels ((visit (d prefix parent-tag)
             (dolist (name (%child-names fs d))
               (let* ((rel (concatenate 'string prefix name))
                      (tag (if select (funcall select rel parent-tag) parent-tag)))
                 (when tag
                   (let* ((pn (fs-join fs d name)) ; file form: lstat sees a link itself
                          (kind (%entry-kind fs pn))
                          (pn (if (eq kind :directory) (%ensure-directory-pathname pn) pn)))
                     (case kind
                       ((nil))
                       (:directory
                        (ecase order
                          (:pre (when (funcall function pn kind rel tag)
                                  (visit pn (concatenate 'string rel "/") tag)))
                          (:post (visit pn (concatenate 'string rel "/") tag)
                                 (funcall function pn kind rel tag))))
                       (t (funcall function pn kind rel tag)))))))))
    (visit (%ensure-directory-pathname dir) "" tag))
  nil)

(defun %delete-tree (fs dir &key keep-root)
  "Delete the tree under the directory DIR (and DIR unless KEEP-ROOT).
Symlinks are removed, never followed."
  (when (fs-directory-p fs dir)
    (%map-tree fs dir
               (lambda (pn kind rel tag)
                 (declare (ignore rel tag))
                 (if (eq kind :directory)
                     (fs-rmdir fs pn)
                     (fs-unlink fs pn :missing-ok t)))
               :order :post)
    (unless keep-root
      (fs-rmdir fs (%ensure-directory-pathname dir)))))

;;; --- glob ------------------------------------------------------------------------

(defmethod fs-list-directory ((fs filesystem) directory)
  (let ((entries (fs-iterdir fs directory)))
    (values (remove-if (lambda (p) (fs-directory-p fs p)) entries)
            (remove-if-not (lambda (p) (fs-directory-p fs p)) entries))))

(defmethod fs-walk ((fs filesystem) pathname &key (top-down t) follow-symlinks ignore limit)
  "Every backend's walk, over FS-LIST-DIRECTORY. A directory that cannot be
read signals PATH-ERROR with the restart CONTINUE: walk on with it as empty."
  (let ((root (%ensure-directory-pathname (fs-absolute fs pathname))))
    (%walk-tree fs root
                (lambda (dir)
                  (let ((dir (%ensure-directory-pathname dir)))
                    (restart-case (fs-list-directory fs dir)
                      (continue ()
                        :report (lambda (s) (format s "Skip the unreadable directory ~A" dir))
                        (values nil nil)))))
                :top-down top-down :follow-symlinks follow-symlinks
                :ignored-p (%ignore-predicate fs root ignore)
                :limit limit)))

(defmethod fs-glob ((fs filesystem) pathname pattern &key recursive ignore)
  "Entries under PATHNAME whose path relative to it matches PATTERN, files and
directories alike, as paths under PATHNAME (links are not resolved, and
directory links are not descended)."
  (let* ((base (fs-absolute fs pathname))
         (segments (%compile-glob pattern :recursive recursive))
         (max-depth (%glob-max-depth segments))
         (out '()))
    (when (and segments (fs-directory-p fs base))
      (let ((ignored-p (%ignore-predicate fs base ignore)))
        (labels ((visit (dir rel depth)
                   (dolist (e (sort (copy-list (fs-iterdir fs dir)) #'string<
                                    :key #'%entry-name))
                     (let* ((parts (append rel (list (%entry-name e))))
                            (dir-p (fs-directory-p fs e)))
                       (unless (and ignored-p (funcall ignored-p e dir-p))
                         (when (%match-segments segments parts)
                           (push e out))
                         (when (and dir-p
                                    (or (null max-depth) (< depth max-depth))
                                    (not (fs-symlink-p fs e)))
                           (visit e parts (1+ depth))))))))
          (visit base '() 1))))
    (nreverse out)))
