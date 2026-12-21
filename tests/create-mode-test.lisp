(in-package #:cl-stack-pathlib/tests)

;;; 0.14.0 (#68): FS-WRITE-ATOMIC / WRITE-BYTES :MODE create the temp file
;;; with open(2) O_CREAT|O_EXCL and MODE; the umask applies as in os.open.
;;; Expected modes come from Python (tests/fixtures/umask-modes.sexp).

(defvar *umask-modes*
  (with-open-file (in (asdf:system-relative-pathname
                       "cl-stack-pathlib" "tests/fixtures/umask-modes.sexp"))
    (let ((*read-eval* nil))
      (loop for row = (read in nil) while row collect row))))

(defvar *fixture-umask* #o022
  "The process umask the PROCESS-UMASK fixture sets while the test runs.")

(deffixture process-umask ()
  "Set the process umask to *FIXTURE-UMASK*; restore the old one afterwards."
  (let ((old (cl-stack-pathlib::%local-umask *fixture-umask*)))
    (yield)
    (when old (cl-stack-pathlib::%local-umask old))))

(defun umask-settable-p ()
  "True when this Lisp can set the process umask (no JVM can: ABCL)."
  (let ((old (cl-stack-pathlib::%local-umask #o022)))
    (when old
      (cl-stack-pathlib::%local-umask old)
      t)))

(defun %temp-mode-seen (p &rest args)
  "Write P atomically with ARGS; the temp file's mode right after create."
  (let (seen)
    (let ((cl-stack-pathlib::*atomic-write-temp-hook*
            (lambda (tmp) (setf seen (logand #o7777 (fs-mode (path-filesystem p) tmp))))))
      (apply #'fs-write-atomic (path-filesystem p) (path-pathname p) (octets "secret") args))
    seen))

(deftest-parametrize write-atomic-mode-matches-os-open
    ((umask) :ids (mapcar (lambda (r) (format nil "umask-~3,'0o" (first r))) *umask-modes*)
     :rows (mapcar #'first *umask-modes*))
  (if (not (and (unix-modes-p) (umask-settable-p)))
      (skip "file modes and a settable umask needed (SBCL / ECL / CCL on unix)")
      (destructuring-bind (mkstemp pairs) (rest (assoc umask *umask-modes*))
        (with-backend (root :local)
          (let ((*fixture-umask* umask))
            (with-fixture (_old-umask process-umask)
              (declare (ignore _old-umask))
              (loop for (mode . expected) in pairs
                    for p = (join root (format nil "f~o" mode))
                    do (ok (= expected (%temp-mode-seen p :mode mode))
                           (format nil "temp: #o~o under #o~o = #o~o" mode umask expected))
                       (ok (= expected (%mode-of p))
                           (format nil "final: #o~o under #o~o = #o~o" mode umask expected)))
              (testing "a kept mode: private temp (mkstemp), then the old mode"
                (let ((p (join root "kept")))
                  (write-text p "x")
                  (chmod p #o644)
                  (ok (= mkstemp (%temp-mode-seen p)))
                  (ok (= #o644 (%mode-of p)))))))))))

(deftest write-atomic-secret-never-readable
  (when (unix-modes-p)
    (with-backend (root :local)
      (let ((*fixture-umask* #o022))
        (with-fixture (_old-umask process-umask)
          (declare (ignore _old-umask))
          (let ((p (join root "token.json")))
            (ok (= #o600 (%temp-mode-seen p :mode #o600)) "new file: temp is 0600")
            (ok (= #o600 (%mode-of p)))
            (ok (= #o600 (%temp-mode-seen p)) "existing 0600 file: temp is 0600")
            (ok (= #o600 (%mode-of p)))
            (let (seen)
              (let ((cl-stack-pathlib::*atomic-write-temp-hook*
                      (lambda (tmp) (setf seen (logand #o7777 (fs-mode (path-filesystem p) tmp))))))
                (write-bytes p (octets "v3") :mode #o600))
              (ok (= #o600 seen) "write-bytes :mode")
              (ok (= #o600 (file-stat-mode (stat p)))))
            (ok (equal '("token.json") (list-names root)) "no temp file")))))))

(deftest write-atomic-error-leaves-no-temp
  (with-backend (root :local)
    (let ((p (join root "f")))
      (write-text p "old")
      (let ((cl-stack-pathlib::*atomic-write-temp-hook*
              (lambda (tmp) (declare (ignore tmp)) (error "boom"))))
        (ok (signals (write-bytes p (octets "new") :mode #o600) 'error))
        (ok (signals (write-bytes p (octets "new") :atomic t) 'error)))
      (ok (string= "old" (read-text p)) "target untouched")
      (ok (equal '("f") (list-names root)) "no temp file"))))
