(in-package :cl-stack-pathlib/tests)

;;; #174: threads (and processes) that make one directory at the same time.

(defun call-in-fresh-directory (fn)
  "Call FN with the pathname of a new directory, deleted afterwards."
  (with-filesystem ((make-local-filesystem))
    (with-temp-directory (dir)
      (funcall fn (path-pathname (resolve dir))))))

(defun racing-mkdirs (dir &rest options)
  "Eight threads call MKDIR of DIR with OPTIONS at once. → T for each that got DIR,
else the condition."
  (let* ((ready (stack-atomic:make-atomic-integer :value 0))
         (threads (loop repeat 8
                        collect (stack-concurrency:make-thread
                                 (lambda ()
                                   (stack-atomic:atomic-integer-incf ready)
                                   (loop repeat 100000 until (= 8 (stack-atomic:atomic-integer-value ready)))
                                   (handler-case
                                       (let ((*filesystem* (make-local-filesystem)))
                                         (apply #'mkdir dir options)
                                         t)
                                     (error (e) e)))
                                 :name "mkdir-race"))))
    (mapcar #'stack-concurrency:join-thread threads)))

(deftest mkdir-by-threads-at-once
  (call-in-fresh-directory
   (lambda (root)
     (flet ((directory-of (kind round)
              (merge-pathnames (format nil "~A~D/a/b/" kind round) root)))
       (testing "with :exist-ok each gets the directory, whoever made it"
         (ok (null (loop for round below 200
                         append (remove t (racing-mkdirs (directory-of "any" round)))))))
       (testing "without it one makes the directory and the others hear that it exists"
         (ok (loop for round below 50
                   for results = (racing-mkdirs (directory-of "one" round) :exist-ok nil)
                   always (and (= 1 (count t results))
                               (every (lambda (r) (typep r '(or (eql t) path-exists-error))) results)))))))))

(deftest mkdir-names-a-file-among-the-parents
  (call-in-fresh-directory
   (lambda (root)
     (write-text (merge-pathnames "plain" root) "a file")
     (let ((e (handler-case (mkdir (merge-pathnames "plain/sub/" root))
                (path-exists-error (e) e))))
       (ok (typep e 'path-exists-error))
       (ok (search "a file is in the way" (princ-to-string e)))))))

;;; #173: readers of a file that atomic writes keep replacing.

(deftest read-while-atomic-writes-replace-the-file
  (call-in-fresh-directory
   (lambda (root)
     (let* ((file (merge-pathnames "f.txt" root))
            (texts '("aaaa" "bbbb"))
            (done (stack-atomic:make-atomic-integer :value 0)))
       (write-text file (first texts) :atomic t)
       (flet ((reader (read)
                (stack-concurrency:make-thread
                 (lambda ()
                   (handler-case
                       (let ((*filesystem* (make-local-filesystem)))
                         (loop until (plusp (stack-atomic:atomic-integer-value done))
                               unless (funcall read) return :wrong))
                     (error (e) e)))
                 :name "atomic-reader")))
         (let ((readers (list (reader (lambda () (member (read-text file) texts :test #'equal)))
                              (reader (lambda () (content-hash file)))
                              (reader (lambda () (eql 4 (file-size file))))
                              (reader (lambda () (with-open-stream (s (open-path file))
                                          (member (read-byte s) '(97 98))))))))
           (ok (handler-case
                   (loop for i below 1000
                         do (if (evenp i)
                                (write-text file (second texts) :atomic t)
                                (write-bytes-beneath root "f.txt" (utf8-encode (first texts))))
                         finally (return t))
                 (path-error (e) (princ e) nil))
               "every write goes through")
           (stack-atomic:atomic-integer-incf done)
           (ok (equal '(nil nil nil nil) (mapcar #'stack-concurrency:join-thread readers))
               "every reader sees the old file or the new one")))))))
