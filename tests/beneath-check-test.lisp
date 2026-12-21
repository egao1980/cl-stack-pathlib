(in-package #:cl-stack-pathlib/tests)

;;; #109: :CHECK on WRITE-BYTES-BENEATH / WRITE-TEXT-BENEATH and
;;; FS-WRITE-ATOMIC-BENEATH. CHECK is NIL or a function of the resolved
;;; root-relative string (the RESOLVED value). It is called once, after the
;;; walk fixed the target and before anything is created or written. A
;;; non-local exit from it leaves the tree unchanged; its value is ignored.

(define-condition beneath-check-refused (error)
  ((resolved :initarg :resolved :reader beneath-check-refused-resolved))
  (:report (lambda (c s)
             (format s "check refused ~S" (beneath-check-refused-resolved c)))))

(defun refuse-check (resolved)
  (error 'beneath-check-refused :resolved resolved))

(defmacro with-check-tree ((root kind) &body body)
  "ROOT: a.txt (alpha), sub/b.txt (beta); no links, so it runs on every OS."
  (let ((w (gensym "W")))
    `(with-backend (,w ,kind)
       (make-tree ,w '(("root/a.txt" "alpha") ("root/sub/b.txt" "beta")))
       (let ((,root (ensure-directory (join ,w "root"))))
         ,@body))))

(defun names-beneath (root rel)
  "Sorted entry names of the directory REL beneath ROOT."
  (sort (mapcar #'car (iterdir-beneath root rel)) #'string<))

(defun refused-p (thunk)
  "THUNK signals BENEATH-CHECK-REFUSED (the check's own error propagates)."
  (handler-case (progn (funcall thunk) nil)
    (beneath-check-refused () t)))

(deftest-parametrize beneath-check-receives-resolved
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (dolist (case '(("a.txt" "a.txt") ("sub/b.txt" "sub/b.txt") ("sub/../a.txt" "a.txt")
                    ("./sub/b.txt" "sub/b.txt") ("new.txt" "new.txt")
                    ("sub/n/c.txt" "sub/n/c.txt")))
      (destructuring-bind (rel expected) case
        (let ((seen '()))
          (multiple-value-bind (hash written resolved)
              (write-text-beneath root rel "x" :check (lambda (r) (push r seen)))
            (declare (ignore hash))
            (ok written (format nil "~A: written" rel))
            (ok (equal expected resolved) (format nil "~A: resolved ~S" rel expected))
            (ok (equal (list expected) seen)
                (format nil "~A: the check got ~S, once" rel expected))
            (ok (every #'stringp seen) "the argument is a string")))))))

(deftest-parametrize beneath-check-sees-link-target
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-beneath-tree (root outside kind)
    (if (not (links-followed-p kind))
        (skip "the backend refuses every link")
        (let ((seen '()))
          (flet ((check (r) (push r seen)))
            (testing "a refused write through an in-root link leaves the target"
              (ok (refused-p (lambda () (write-text-beneath root "in-file" "no"
                                                            :check #'refuse-check))))
              (ok (equal "alpha" (read-text (join root "a.txt"))))
              (ok (symlink-p (join root "in-file")) "the link stays"))
            (testing "in-file -> a.txt: the check gets the target"
              (setf seen '())
              (ok (equal "a.txt" (nth-value 2 (write-text-beneath root "in-file" "via"
                                                                    :check #'check))))
              (ok (equal '("a.txt") seen))
              (ok (equal "via" (read-text (join root "a.txt")))))
            (testing "in-dir/b.txt -> sub/b.txt"
              (setf seen '())
              (write-text-beneath root "in-dir/b.txt" "B" :check #'check)
              (ok (equal '("sub/b.txt") seen)))
            (testing "in-dir/new/n.txt -> sub/new/n.txt"
              (setf seen '())
              (write-text-beneath root "in-dir/new/n.txt" "N" :check #'check)
              (ok (equal '("sub/new/n.txt") seen)))
            (testing "an escaping link signals before the check is called"
              (setf seen '())
              (ok (escape-p (lambda () (write-text-beneath root "out-file" "x"
                                                           :check #'check))))
              (ok (escape-p (lambda () (write-text-beneath root "out-dir/x.txt" "x"
                                                           :check #'check))))
              (ok (null seen))
              (ok (equal "outside-secret" (read-text (join outside "secret.txt"))))))))))

(deftest-parametrize beneath-check-refusal-keeps-content
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((before (names-beneath root ".")))
      (testing "an error from the check propagates and nothing is written"
        (let ((c (handler-case
                     (progn (write-bytes-beneath root "a.txt" (utf8-encode "no")
                                                 :check #'refuse-check)
                            nil)
                   (beneath-check-refused (c) c))))
          (ok (typep c 'beneath-check-refused) "the check's own condition")
          (when c
            (ok (equal "a.txt" (beneath-check-refused-resolved c)))))
        (ok (equal "alpha" (read-text (join root "a.txt")))))
      (testing "RETURN-FROM out of the check"
        (ok (eq :refused
                (block refuse
                  (write-bytes-beneath root "a.txt" (utf8-encode "no")
                                       :check (lambda (r)
                                                (declare (ignore r))
                                                (return-from refuse :refused)))
                  :written)))
        (ok (equal "alpha" (read-text (join root "a.txt")))))
      (testing "THROW out of the check"
        (ok (eq :thrown
                (catch 'refuse
                  (write-text-beneath root "sub/b.txt" "no"
                                      :check (lambda (r)
                                               (declare (ignore r))
                                               (throw 'refuse :thrown)))
                  :written)))
        (ok (equal "beta" (read-text (join root "sub/b.txt")))))
      (testing "a refused new file is not created"
        (ok (refused-p (lambda () (write-text-beneath root "new.txt" "no"
                                                      :check #'refuse-check))))
        (ok (refused-p (lambda () (write-text-beneath root "sub/new.txt" "no"
                                                      :check #'refuse-check)))))
      (ok (equal before (names-beneath root ".")) "the root is unchanged")
      (ok (equal '("b.txt") (names-beneath root "sub")) "sub is unchanged"))))

(deftest-parametrize beneath-check-refusal-makes-no-directory
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((before (names-beneath root ".")))
      (ok (refused-p (lambda () (write-text-beneath root "new/dir/n.txt" "no"
                                                    :check #'refuse-check))))
      (ok (equal before (names-beneath root ".")) "no new/ in the root")
      (ok (refused-p (lambda () (write-text-beneath root "sub/fresh/n.txt" "no"
                                                    :check #'refuse-check))))
      (ok (equal '("b.txt") (names-beneath root "sub")) "no sub/fresh/")
      (testing "the check runs before missing parents are made"
        (let ((parent-seen :not-called))
          (multiple-value-bind (hash written resolved)
              (write-text-beneath root "made/n.txt" "yes"
                                  :check (lambda (r)
                                           (declare (ignore r))
                                           (setf parent-seen
                                                 (and (member "made" (names-beneath root ".")
                                                              :test #'string=)
                                                      t))))
            (declare (ignore hash))
            (ok (null parent-seen) "made/ did not exist when the check ran")
            (ok written)
            (ok (equal "made/n.txt" resolved))
            (ok (equal "yes" (read-text (join root "made/n.txt"))))))))))

(deftest-parametrize beneath-check-refusal-leaves-no-temp-file
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((top (names-beneath root "."))
          (sub (names-beneath root "sub")))
      (dolist (rel '("a.txt" "new.txt" "sub/b.txt" "sub/new.txt"))
        (ok (refused-p (lambda () (write-text-beneath root rel "no" :check #'refuse-check)))
            (format nil "~A refused" rel)))
      (let ((h (octets-hash (utf8-encode "alpha"))))
        (ok (refused-p (lambda () (write-text-beneath root "a.txt" "no" :expected-hash h
                                                      :check #'refuse-check)))
            "refused under a matching CAS"))
      (ok (equal top (names-beneath root ".")) "no stray entry in the root")
      (ok (equal sub (names-beneath root "sub")) "no stray entry in sub")
      (ok (equal "alpha" (read-text (join root "a.txt"))))
      (ok (equal "beta" (read-text (join root "sub/b.txt")))))))

(deftest-parametrize beneath-check-called-once
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((calls 0))
      (flet ((check (r) (declare (ignore r)) (incf calls))
             (once (what thunk)
               (setf calls 0)
               (funcall thunk)
               (ok (= 1 calls) (format nil "~A: one call" what))))
        (once "existing file"
              (lambda () (write-text-beneath root "a.txt" "A" :check #'check)))
        (once "new file"
              (lambda () (write-text-beneath root "n.txt" "N" :check #'check)))
        (once "new file in new directories"
              (lambda () (write-text-beneath root "x/y/z.txt" "Z" :check #'check)))
        (once "matching CAS"
              (lambda () (write-text-beneath root "a.txt" "A2"
                                             :expected-hash (octets-hash (utf8-encode "A"))
                                             :check #'check)))
        (once "CAS :absent on a new file"
              (lambda () (write-text-beneath root "m.txt" "M" :expected-hash :absent
                                                              :check #'check)))
        (once "explicit mode"
              (lambda () (write-bytes-beneath root "sub/b.txt" (utf8-encode "B") :mode #o600
                                                                                 :check #'check)))
        (setf calls 0)
        (ok (escape-p (lambda () (write-text-beneath root "../x.txt" "x" :check #'check))))
        (ok (zerop calls) "an escape signals before the check")))))

(deftest-parametrize beneath-check-nil-and-return-value
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (testing ":check nil is today's write"
      (multiple-value-bind (hash written resolved)
          (write-text-beneath root "a.txt" "one" :check nil)
        (ok (equal (octets-hash (utf8-encode "one")) hash))
        (ok written)
        (ok (equal "a.txt" resolved)))
      (ok (equal "one" (read-text (join root "a.txt"))))
      (ok (nth-value 1 (write-bytes-beneath root "new/n.txt" (utf8-encode "n") :check nil)))
      (ok (equal "n" (read-text (join root "new/n.txt")))))
    (testing "no :check is today's write"
      (ok (equal "sub/b.txt" (nth-value 2 (write-text-beneath root "sub/b.txt" "two"))))
      (ok (equal "two" (read-text (join root "sub/b.txt")))))
    (testing "the check's value is ignored"
      (dolist (value '(nil t :deny))
        (let ((text (format nil "v-~A" value)))
          (ok (nth-value 1 (write-text-beneath root "a.txt" text
                                               :check (lambda (r)
                                                        (declare (ignore r))
                                                        value)))
              (format nil "a check returning ~S still writes" value))
          (ok (equal text (read-text (join root "a.txt")))))))))

(deftest-parametrize beneath-check-text-and-bytes
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((seen '()))
      (write-text-beneath root "t.txt" "text" :check (lambda (r) (push (list :text r) seen)))
      (write-bytes-beneath root "b.bin" (octets 1 2 3)
                           :check (lambda (r) (push (list :bytes r) seen)))
      (ok (equal '((:bytes "b.bin") (:text "t.txt")) seen)))
    (ok (refused-p (lambda () (write-text-beneath root "t.txt" "no" :check #'refuse-check))))
    (ok (equal "text" (read-text (join root "t.txt"))) "WRITE-TEXT-BENEATH passes :check on")))

(deftest-parametrize beneath-check-runs-before-cas-write
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let ((h (octets-hash (utf8-encode "alpha")))
          (content-at-check nil))
      (testing "matching CAS: the check sees the old content, then the write lands"
        (multiple-value-bind (hash written resolved)
            (write-text-beneath root "a.txt" "ALPHA" :expected-hash h
                                :check (lambda (r)
                                         (declare (ignore r))
                                         (setf content-at-check
                                               (read-text (join root "a.txt")))))
          (ok (equal (octets-hash (utf8-encode "ALPHA")) hash))
          (ok written)
          (ok (equal "a.txt" resolved)))
        (ok (equal "alpha" content-at-check))
        (ok (equal "ALPHA" (read-text (join root "a.txt")))))
      (testing "matching CAS, refused: the check's error, content intact"
        (let ((h2 (octets-hash (utf8-encode "ALPHA"))))
          (ok (refused-p (lambda () (write-text-beneath root "a.txt" "no" :expected-hash h2
                                                        :check #'refuse-check))))
          (ok (equal "ALPHA" (read-text (join root "a.txt"))))))
      (testing "CAS :absent on a new file, refused: no file"
        (ok (refused-p (lambda () (write-text-beneath root "fresh.txt" "no"
                                                      :expected-hash :absent
                                                      :check #'refuse-check))))
        (ok (not (member "fresh.txt" (names-beneath root ".") :test #'string=)))))))

(deftest-parametrize beneath-check-generic
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-check-tree (root kind)
    (let* ((fs (path-filesystem root))
           (r (fs-absolute fs (path-pathname root)))
           (seen '()))
      (multiple-value-bind (hash written resolved)
          (fs-write-atomic-beneath fs r '("sub" "b.txt") (utf8-encode "B")
                                   :check (lambda (x) (push x seen)))
        (declare (ignore hash))
        (ok written)
        (ok (equal "sub/b.txt" resolved))
        (ok (equal '("sub/b.txt") seen) "FS-WRITE-ATOMIC-BENEATH calls the check"))
      (ok (refused-p (lambda () (fs-write-atomic-beneath fs r '("g" "x.txt") (utf8-encode "x")
                                                         :check #'refuse-check))))
      (ok (not (member "g" (names-beneath root ".") :test #'string=))
          "FS-WRITE-ATOMIC-BENEATH: a refusal makes no directory")
      (ok (equal "B" (read-text (join root "sub/b.txt")))))))
