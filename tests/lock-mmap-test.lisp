(in-package #:cl-stack-pathlib/tests)

;;; #52 contract: file locks and mapped files. Brief: docs/brief-locks-mmap.md.

(defun lock-timeout-p (thunk)
  "True when THUNK signals FILE-LOCK-TIMEOUT."
  (handler-case (progn (funcall thunk) nil)
    (file-lock-timeout () t)))

(deftest-parametrize file-lock-exclusion
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let* ((f (join work "app.lock"))
           (a (lock-file f)))
      (ok (file-lock-p a))
      (ok (eq :exclusive (file-lock-mode a)))
      (ok (file-lock-held-p a))
      (ok (file-p f) "the lock file is created")
      (ok (= 0 (file-size f)) "and stays empty")
      (ok (posix= (file-lock-path a) (as-posix f)))
      (ok (lock-timeout-p (lambda () (lock-file f :timeout 0))) "exclusive excludes exclusive")
      (ok (lock-timeout-p (lambda () (lock-file f :mode :shared :timeout 0))) "and shared")
      (handler-case (lock-file f :timeout 0)
        (file-lock-timeout (c)
          (ok (eq :exclusive (file-lock-timeout-mode c)))
          (ok (eql 0 (file-lock-timeout-timeout c)))
          (ok (posix= (path-error-path c) (as-posix f)))))
      (ok (eq t (unlock-file a)))
      (ng (file-lock-held-p a))
      (ok (null (unlock-file a)) "idempotent")
      (let ((s1 (lock-file f :mode :shared :timeout 0))
            (s2 (lock-file f :mode :shared :timeout 0)))
        (ok (and (file-lock-held-p s1) (file-lock-held-p s2)) "shared locks coexist")
        (ok (lock-timeout-p (lambda () (lock-file f :timeout 0))) "shared excludes exclusive")
        (unlock-file s1)
        (unlock-file s2))
      (let ((b (lock-file f :timeout 0)))
        (ok (file-lock-held-p b) "released: the next lock gets in")
        (unlock-file b)))))

(deftest-parametrize file-lock-arguments
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let ((f (join work "x.lock")))
      (ok (signals (lock-file f :mode :read) 'type-error))
      (ok (signals (lock-file f :timeout -1) 'type-error))
      (mkdir (join work "d"))
      (ok (signals (lock-file (join work "d")) 'path-error)))))

(deftest-parametrize file-lock-timeout-waits
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let* ((f (join work "wait.lock"))
           (a (lock-file f))
           (fs *filesystem*)
           (th (concurrency-protocol:make-thread
                (lambda ()
                  (let ((*filesystem* fs))
                    (sleep 0.2)
                    (unlock-file a)))
                :name "unlocker")))
      (let ((b (lock-file f :timeout 5)))
        (ok (file-lock-held-p b) "taken once the holder releases")
        (unlock-file b))
      (concurrency-protocol:join-thread th))))

(deftest-parametrize with-file-lock-releases
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let ((f (join work "w.lock"))
          (seen nil))
      (ok (equal '(1 2) (multiple-value-list
                         (with-file-lock (l f)
                           (setf seen l)
                           (ok (file-lock-held-p l))
                           (values 1 2)))))
      (ng (file-lock-held-p seen))
      (catch 'out
        (with-file-lock (l f :mode :shared)
          (setf seen l)
          (throw 'out nil)))
      (ng (file-lock-held-p seen) "released on a non-local exit")
      (let ((b (lock-file f :timeout 0)))
        (ok (file-lock-held-p b))
        (unlock-file b)))))

(deftest-parametrize file-lock-retry-restart
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let* ((f (join work "r.lock"))
           (a (lock-file f))
           (tries 0))
      (let ((b (handler-bind ((file-lock-timeout
                                (lambda (c)
                                  (declare (ignore c))
                                  (incf tries)
                                  (when (= tries 2) (unlock-file a))
                                  (invoke-restart 'retry))))
                 (lock-file f :timeout 0))))
        (ok (= 2 tries) "RETRY waits again")
        (ok (file-lock-held-p b))
        (unlock-file b)))))

(deftest lock-and-map-unsupported-on-zip
  (clear-zip-filesystem-cache)
  (let ((fs (make-zip-filesystem "<mem>" :bytes (write-zip-bytes '(("a.txt" "a"))) :cache nil)))
    (with-filesystem (fs)
      (ok (signals (lock-file "/a.txt") 'unsupported-operation))
      (ok (signals (map-file "/a.txt") 'unsupported-operation)))))

(deftest map-file-unsupported-on-memory
  (with-memory-fs ()
    (write-text "/m.bin" "abc")
    (ok (signals (map-file "/m.bin") 'unsupported-operation))))

(defun python3-available-p ()
  (and (uiop:os-unix-p)
       (ignore-errors
        (zerop (nth-value 2 (uiop:run-program '("python3" "-c" "import fcntl")
                                              :ignore-error-status t))))))

(deftest file-lock-across-processes
  (if (or (not (python3-available-p))
          ;; #142: ABCL takes FileChannel (fcntl) locks, which Linux keeps apart
          ;; from flock(2). Drop this once ABCL has the flock family.
          #+abcl (uiop:featurep :linux))
      (skip "needs POSIX and python3 on PATH (ABCL on Linux: #142)")
      (with-backend (work :local)
        (let* ((f (join work "proc.lock"))
               (child (uiop:launch-program
                       (list "python3" "-c"
                             "import fcntl,sys,time
f=open(sys.argv[1],'a')
fcntl.flock(f,fcntl.LOCK_EX)
print('locked',flush=True)
sys.stdin.readline()"
                             (as-posix f))
                       :input :stream :output :stream)))
          (unwind-protect
               (progn
                 (ok (equal "locked" (read-line (uiop:process-info-output child))))
                 (ok (lock-timeout-p (lambda () (lock-file f :timeout 0)))
                     "another process's flock excludes us")
                 (write-line "go" (uiop:process-info-input child))
                 (finish-output (uiop:process-info-input child))
                 (uiop:wait-process child)
                 (let ((l (lock-file f :timeout 5)))
                   (ok (file-lock-held-p l) "taken once the child exits")
                   (unlock-file l)))
            (when (uiop:process-alive-p child)
              (uiop:terminate-process child)
              (uiop:wait-process child)))))))

(deftest map-file-read
  (with-backend (work :local)
    (let ((f (join work "data.bin"))
          (bytes (octets "0123456789abcdef")))
      (write-bytes f bytes)
      (let ((b (map-file f)))
        (unwind-protect
             (progn
               (ok (= 16 (buffer-protocol:buffer-length b)))
               (ok (equalp bytes (buffer-protocol:buffer-to-vector b)))
               (ok (buffer-protocol:buffer-read-only-p b))
               (ok (signals (setf (buffer-protocol:buffer-ref b 0) 65)
                            'buffer-protocol:buffer-read-only-error)))
          (unmap-file b))
        (ok (buffer-protocol:buffer-released-p b)))
      (with-mapped-file (b f :offset 3 :length 5)
        (ok (equalp (octets "34567") (buffer-protocol:buffer-to-vector b))
            "an unaligned offset"))
      (with-mapped-file (b f :offset 10)
        (ok (equalp (octets "abcdef") (buffer-protocol:buffer-to-vector b)) "to the end"))
      (ok (signals (map-file f :offset 10 :length 7) 'path-error) "past the end")
      (ok (signals (map-file f :access :exec) 'type-error))
      (ok (signals (map-file (join work "none.bin")) 'path-not-found))
      (mkdir (join work "dir"))
      (ok (signals (map-file (join work "dir")) 'path-error))
      (write-bytes (join work "empty.bin") (octets))
      (with-mapped-file (b (join work "empty.bin"))
        (ok (= 0 (buffer-protocol:buffer-length b)) "an empty file maps to an empty buffer")))))

(deftest map-file-write-and-sync
  (with-backend (work :local)
    (let ((f (join work "rw.bin")))
      (write-bytes f (octets "hello world"))
      (with-mapped-file (b f :access :write)
        (ng (buffer-protocol:buffer-read-only-p b))
        (loop for i from 0 for c across "HELLO"
              do (setf (buffer-protocol:buffer-ref b i) (char-code c)))
        (ok (eq b (sync-mapped-file b)))
        (ok (equalp (octets "HELLO world") (read-bytes f)) "visible after sync"))
      (ok (= 11 (file-size f)) "a mapping never grows the file")
      (ok (equalp (octets "HELLO world") (read-bytes f))))))
