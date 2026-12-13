(in-package #:cl-stack-pathlib/tests)

;;; #44: per-phase timings of a full area rescan on the local filesystem.
;;; Prints the numbers (CI logs compare OSes); asserts only results.

(defparameter +timing-dirs+ 20)
(defparameter +timing-files-per-dir+ 100)

(defun timing-tree (base)
  (let ((paths '()))
    (dotimes (d +timing-dirs+ (nreverse paths))
      (let ((dir (join base (format nil "d~2,'0D" d))))
        (mkdir dir :parents t :exist-ok t)
        (dotimes (f +timing-files-per-dir+)
          (let ((p (join dir (format nil "f~3,'0D.txt" f))))
            (write-text p (format nil "file ~D/~D~%" d f))
            (push p paths)))))))

(defmacro timed ((label n) &body body)
  "Run BODY, print LABEL with its wall time in ms (and per item for N)."
  (let ((t0 (gensym)) (ms (gensym)) (count (gensym)))
    `(let ((,t0 (get-internal-real-time))
           (,count ,n))
       (multiple-value-prog1 (progn ,@body)
         (let ((,ms (/ (* 1000.0 (- (get-internal-real-time) ,t0))
                       internal-time-units-per-second)))
           (format t "~&  #44 timing ~28A ~9,1F ms~@[ ~7,3F ms/item~]~%"
                   ,label ,ms (and (plusp ,count) (/ ,ms ,count))))))))

(deftest rescan-phase-timings
  (with-backend (work :local)
    (let* ((base (subdir work "base"))
           (paths (timing-tree base))
           (n (length paths))
           (dirs (mapcar #'parent (remove-duplicates paths :key (lambda (p) (as-posix (parent p))) :test #'string=))))
      (format t "~&  #44 timing ~A, ~D files~%" (software-type) n)
      (timed ("iterdir (all dirs)" n) (dolist (d dirs) (iterdir d)))
      (timed ("uiop:directory-files" n)
        (dolist (d dirs) (uiop:directory-files (path-pathname d))))
      (timed ("native-namestring" n)
        (dolist (p paths) (uiop:native-namestring (path-pathname p))))
      (timed ("walk (whole tree)" n) (walk base))
      (timed ("cl:probe-file" n) (dolist (p paths) (probe-file (path-pathname p))))
      (timed ("cl:file-write-date" n) (dolist (p paths) (file-write-date (path-pathname p))))
      (timed ("symlink-p" n) (dolist (p paths) (symlink-p p)))
      (timed ("directory-p" n) (dolist (p paths) (directory-p p)))
      (timed ("file-p" n) (dolist (p paths) (file-p p)))
      (timed ("stat :follow nil" n)
        (dolist (p paths) (stat p :follow-symlinks nil)))
      (timed ("content-hash" n) (dolist (p paths) (content-hash p)))
      (let ((a (timed ("open-area :copy" n)
                 (open-area base :journal nil :ignore nil
                                 :directory (subdir work "area")))))
        (unwind-protect
             (progn
               (ok (null (timed ("area-changes :rescan t" n)
                           (area-changes a :rescan t)))
                   "no changes")
               (write-text (join (area-root a) "d00" "f000.txt") "edited")
               (ok (equal '((:modified "d00/f000.txt"))
                          (change-summary (timed ("area-changes after edit" n)
                                            (area-changes a :rescan t))))))
          (close-area a))))))
