(in-package #:cl-stack-pathlib/tests)

(deftest-parametrize lock-and-map-in-an-area
    ((kind) :ids ("local" "memory") (:local) (:memory))
  ;; #145: an area is a directory of the filesystem of its base, no filesystem of
  ;; its own, so locks and mappings are that filesystem's.
  (with-backend (work kind)
    (make-tree work '(("base/a.txt" "aaa")))
    (with-area (a (ensure-directory (join work "base")) :mechanism :copy)
      (let ((file (join (area-root a) "a.txt")))
        (ok (eq (path-filesystem work) (path-filesystem file)))
        (with-file-lock (lock file)
          (ok (file-lock-held-p lock))
          (ok (lock-timeout-p (lambda () (lock-file file :timeout 0))))
          (with-file-lock (other (join work "base/a.txt") :timeout 0)
            (ok (file-lock-held-p other) "the file of the base has its own lock")))
        (if (eq kind :memory)
            (ok (signals (map-file file) 'unsupported-operation))
            (with-mapped-file (m file)
              (ok (= 3 (buffer-protocol:buffer-length m)))))))))

;;; Locks and the files under them: read-only files (#144), errors of :RECORD
;;; locks (#149, #150), names of one file (#143), parked descriptors (#152).

(defun read-only-enforced-p (f)
  "True when F, chmodded read-only, cannot be written (root can)."
  (and (unix-modes-p) (not (writable-p f))))

(defun open-descriptor-count ()
  "How many descriptors this process has open, or NIL."
  (and (unix-modes-p) (directory-p "/dev/fd") (length (iterdir "/dev/fd"))))

(deftest-parametrize lock-read-only-file
    ((family mode) :ids ("flock-shared" "flock-exclusive" "record-shared")
     (:flock :shared) (:flock :exclusive) (:record :shared))
  (with-backend (work :local)
    (let ((f (join work "ro.lock")))
      (write-text f "kept")
      (chmod f #o444)
      (if (not (read-only-enforced-p f))
          (skip "needs permission bits and a user they bind")
          (let ((l (lock-file f :family family :mode mode :timeout 0)))
            (ok (file-lock-held-p l))
            (if (eq mode :shared)
                (let ((l2 (lock-file f :family family :mode :shared :timeout 0)))
                  (ok (file-lock-held-p l2) "shared locks coexist")
                  (unlock-file l2))
                (ok (lock-timeout-p (lambda () (lock-file f :family family :timeout 0)))
                    "exclusive excludes"))
            (unlock-file l)
            (ok (equal "kept" (read-text f))))))))

(deftest record-lock-exclusive-needs-write-access
  (with-backend (work :local)
    (let ((f (join work "ro.lock")))
      (write-text f "kept")
      (chmod f #o444)
      (if (not (read-only-enforced-p f))
          (skip "needs permission bits and a user they bind")
          (ok (signals (lock-file f :family :record :timeout 0) 'path-error)
              "F_WRLCK needs a writable descriptor")))))

(deftest-parametrize lock-missing-parent
    ((family) :ids ("flock" "record") (:flock) (:record))
  (with-backend (work :local)
    (let ((f (join work "no" "such" "dir.lock")))
      (ok (signals (lock-file f :family family :timeout 0) 'missing-parent))
      (let ((l (with-auto-create-parents (lock-file f :family family :timeout 0))))
        (ok (file-lock-held-p l) "CREATE-PARENTS makes the directory, then the lock")
        (unlock-file l)))))

(deftest record-lock-error-leaves-other-locks-alone
  (with-backend (work :local)
    (let ((bad (join work "bad.lock"))
          (good (join work "good.lock"))
          (done (stack-atomic:make-atomic-flag))
          (seen nil))
      (write-text bad "")
      (chmod bad 0)
      (if (not (read-only-enforced-p bad))
          (skip "needs permission bits and a user they bind")
          (let ((fs *filesystem*))
            (handler-case
                (handler-bind
                    ((path-error
                       (lambda (c)
                         (declare (ignore c))
                         (stack-concurrency:make-thread
                          (lambda ()
                            (let ((*filesystem* fs))
                              (unlock-file (lock-file good :family :record))
                              (unlock-file (lock-file good))
                              (stack-atomic:atomic-flag-test-and-set done)))
                          :name "other-locks")
                         (loop repeat 3000
                               until (stack-atomic:atomic-flag-value done)
                               do (sleep 0.001))
                         (setf seen (stack-atomic:atomic-flag-value done)))))
                  (lock-file bad :family :record :timeout 0))
              (path-error () nil))
            (ok seen "another thread locks and unlocks while the error is out")
            (loop repeat 3000
                  until (stack-atomic:atomic-flag-value done)
                  do (sleep 0.001)))))))

(deftest-parametrize record-lock-by-another-name
    ((how) :ids ("symlink" "directory-symlink") (:file) (:directory))
  (with-backend (work :local)
    (let* ((dir (join work "real"))
           (f (join dir "one.lock"))
           (link (join work "link")))
      (mkdir dir)
      (write-text f "")
      (if (not (handler-case (progn (create-symlink link (if (eq how :file) f dir)) t)
                 (unsupported-operation () nil)))
          (skip "no symbolic links here")
          (let* ((other (if (eq how :file) link (join link "one.lock")))
                 (l (lock-file f :family :record)))
            (ok (lock-timeout-p (lambda () (lock-file other :family :record :timeout 0)))
                "the other name is the same file")
            (when (python3-available-p)
              (ok (eq :blocked (python-try-lock f "lockf")) "and the attempt left the OS lock"))
            (unlock-file l)
            (let ((s1 (lock-file f :family :record :mode :shared :timeout 0))
                  (s2 (lock-file other :family :record :mode :shared :timeout 0)))
              (ok (and (file-lock-held-p s1) (file-lock-held-p s2)) "shared locks coexist")
              (unlock-file s1)
              (when (python3-available-p)
                (ok (eq :blocked (python-try-lock f "lockf")) "one is left"))
              (unlock-file s2)))))))

(deftest flock-under-a-record-lock-reuses-descriptors
  (with-backend (work :local)
    (let ((f (join work "both.lock")))
      (if (null (open-descriptor-count))
          (skip "needs /dev/fd")
          ;; Shared: where the families see each other, both still get in.
          (let ((record (lock-file f :family :record :mode :shared)))
            (unlock-file (lock-file f :mode :shared))
            (let ((before (open-descriptor-count)))
              (loop repeat 40 do (unlock-file (lock-file f :mode :shared :timeout 0)))
              (ok (<= (open-descriptor-count) (+ before 5)) "no descriptor per lock"))
            (when (python3-available-p)
              (ok (eq :blocked (python-try-lock f "lockf")) "the record lock is still there"))
            (unlock-file record)
            (when (python3-available-p)
              (ok (eq :taken (python-try-lock f "lockf")) "and gone once released")))))))
