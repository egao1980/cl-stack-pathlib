(in-package #:cl-stack-pathlib/tests)

;;; #95: a CL pathname has device NIL, a parsed string :UNSPECIFIC. Every
;;; designator kind on either side gives the same answers.

(defparameter *device-root* "/no-such-cl-stack-pathlib-95/store/")

(defun %designators (string &key directory)
  "STRING as a string, a pathname, a path from each; DIRECTORY adds the
directory path of the pathname."
  (append (list (cons "string" string)
                (cons "pathname" (pathname string))
                (cons "path<-string" (path string))
                (cons "path<-pathname" (path (pathname string))))
          (when directory
            (list (cons "directory<-pathname" (ensure-directory (pathname string)))))))

(defun %sub-designators ()
  (append (%designators (concatenate 'string *device-root* "ok/f.txt"))
          (list (cons "under<-pathname" (under (pathname *device-root*) "ok/f.txt"))
                (cons "under<-path" (under (ensure-directory (pathname *device-root*))
                                           "ok/f.txt")))))

(deftest relative-to-any-designator-pair
  (loop for (sname . sub) in (%sub-designators)
        do (loop for (bname . base) in (%designators *device-root* :directory t)
                 for id = (format nil "~A under ~A" sname bname)
                 do (ok (relative-to-p sub base) id)
                    (ok (posix= (relative-to sub base) "ok/f.txt") id)
                    (ng (relative-to-p sub (pathname "/no-such-cl-stack-pathlib-95/other/")) id))))

(deftest path-equality-any-designator-pair
  (loop for (aname . a) in (%sub-designators)
        do (loop for (bname . b) in (%sub-designators)
                 for id = (format nil "~A = ~A" aname bname)
                 do (ok (path-equal a b) id)
                    (ok (same-p a b) id)
                    (ok (equal (path-pathname (path a)) (path-pathname (path b))) id)
                    (ok (equal (path-pathname (normpath a)) (path-pathname (normpath b))) id))))
