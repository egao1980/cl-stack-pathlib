(in-package #:cl-stack-pathlib/tests)

;;; #142 contract: lock families. Brief: docs/brief-locks-mmap.md, "Lock families".
;;; :FLOCK = the full level (default), :RECORD = the weaker level (fcntl record
;;; locks; the JVM's FileChannel locks). Both on every Lisp, chosen per lock.

(defun families-interact ()
  "Whether :FLOCK and :RECORD locks exclude each other on this OS: T, NIL,
or :UNKNOWN (brief: the per-OS table)."
  (cond ((uiop:os-windows-p) t)
        ((uiop:os-macosx-p) t)
        ((uiop:featurep :linux) nil)
        (t :unknown)))

(defun family-of-child (how)
  "The pathlib family a python3 child's lock call belongs to."
  (if (string= how "flock") :flock :record))

(defun expected-exclusion (family other-family)
  "T when a FAMILY lock and an OTHER-FAMILY lock exclude each other, NIL when
they do not, :UNKNOWN when the OS is not in the brief's table."
  (if (eq family other-family) t (families-interact)))

(defun try-lock (f family &optional (mode :exclusive))
  "Try once to lock F: :TAKEN (released again) or :BLOCKED."
  (handler-case (progn (unlock-file (lock-file f :family family :mode mode :timeout 0))
                       :taken)
    (file-lock-timeout () :blocked)))

(defparameter *python-hold-lock*
  "import fcntl,sys
f=open(sys.argv[1],'a')
op=fcntl.flock if sys.argv[2]=='flock' else fcntl.lockf
op(f,fcntl.LOCK_EX)
print('locked',flush=True)
sys.stdin.readline()"
  "python3 child: take an exclusive lock (flock or lockf) on argv[1], say so,
hold it until a line arrives on stdin.")

(defparameter *python-try-lock*
  "import fcntl,sys
f=open(sys.argv[1],'a')
op=fcntl.flock if sys.argv[2]=='flock' else fcntl.lockf
try:
    op(f,fcntl.LOCK_EX|fcntl.LOCK_NB)
    print('taken')
except OSError:
    print('blocked')"
  "python3 child: try once to take an exclusive lock (flock or lockf) on argv[1].")

(defun python-try-lock (f how)
  "Run a python3 child that tries once to lock F with HOW (\"flock\" or
\"lockf\"): :TAKEN or :BLOCKED."
  (let ((out (uiop:run-program (list "python3" "-c" *python-try-lock* (as-posix f) how)
                               :output '(:string :stripped t))))
    (cond ((string= out "taken") :taken)
          ((string= out "blocked") :blocked)
          (t (error "python3 child said ~S" out)))))

(defun call-with-python-holder (f how thunk)
  "Run THUNK while a python3 child holds an exclusive HOW lock on F; the child
is released and reaped afterwards."
  (let ((child (uiop:launch-program (list "python3" "-c" *python-hold-lock* (as-posix f) how)
                                    :input :stream :output :stream)))
    (unwind-protect
         (progn
           (assert (equal "locked" (read-line (uiop:process-info-output child))))
           (funcall thunk))
      (ignore-errors
       (write-line "go" (uiop:process-info-input child))
       (finish-output (uiop:process-info-input child)))
      (uiop:wait-process child))))

(defun excluded-or-taken (exclusion)
  "The outcome a lock attempt should have under EXCLUSION (T or NIL)."
  (if exclusion :blocked :taken))

;;; --- both levels, every backend --------------------------------------------

(deftest-parametrize lock-family-arguments
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let ((f (join work "fam.lock")))
      (ok (signals (lock-file f :family :fcntl) 'type-error) "an unknown family")
      (let ((l (lock-file f)))
        (ok (eq :flock (file-lock-family l)) "the default family is :flock")
        (unlock-file l))
      (let ((l (lock-file f :family :flock)))
        (ok (eq :flock (file-lock-family l)))
        (unlock-file l))
      (let ((l (lock-file f :family :record)))
        (ok (eq :record (file-lock-family l)))
        (ok (eq :exclusive (file-lock-mode l)))
        (unlock-file l))
      (ok (equal '(:record :shared)
                 ;; EVAL: before #142, WITH-FILE-LOCK rejects :FAMILY while it expands.
                 (eval `(with-file-lock (l ,f :family :record :mode :shared)
                          (list (file-lock-family l) (file-lock-mode l)))))
          "with-file-lock passes :family"))))

(deftest file-lock-families-reported
  (with-backend (work :local)
    (ok (equal '(:flock :record) (file-lock-families)) "local: both, on every Lisp")
    (ok (equal '(:flock :record) (file-lock-families (path-filesystem work)))))
  (with-backend (work :memory)
    (ok (equal '(:flock :record) (file-lock-families)) "memory: both")
    (ok (equal '(:flock :record) (file-lock-families (path-filesystem work)))))
  (clear-zip-filesystem-cache)
  (let ((fs (make-zip-filesystem "<mem>" :bytes (write-zip-bytes '(("a.txt" "a"))) :cache nil)))
    (ok (null (file-lock-families fs)) "zip: none")
    (with-filesystem (fs)
      (ok (null (file-lock-families))))))

(deftest-parametrize record-lock-exclusion
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let* ((f (join work "rec.lock"))
           (a (lock-file f :family :record)))
      (ok (file-lock-held-p a))
      (ok (file-p f) "the lock file is created")
      (ok (= 0 (file-size f)) "and stays empty")
      (ok (lock-timeout-p (lambda () (lock-file f :family :record :timeout 0)))
          "exclusive excludes exclusive in one image")
      (ok (lock-timeout-p (lambda () (lock-file f :family :record :mode :shared :timeout 0)))
          "and shared")
      (ok (eq t (unlock-file a)))
      (ok (null (unlock-file a)) "idempotent")
      (let ((s1 (lock-file f :family :record :mode :shared :timeout 0))
            (s2 (lock-file f :family :record :mode :shared :timeout 0)))
        (ok (and (file-lock-held-p s1) (file-lock-held-p s2)) "shared locks coexist")
        (ok (lock-timeout-p (lambda () (lock-file f :family :record :timeout 0)))
            "shared excludes exclusive")
        (unlock-file s1)
        (ok (lock-timeout-p (lambda () (lock-file f :family :record :timeout 0)))
            "one shared lock left still excludes")
        (unlock-file s2))
      (let ((b (lock-file f :family :record :timeout 0)))
        (ok (file-lock-held-p b) "released: the next lock gets in")
        (unlock-file b)))))

(deftest-parametrize record-lock-timeout-and-retry
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (with-backend (work kind)
    (let* ((f (join work "recw.lock"))
           (a (lock-file f :family :record))
           (fs *filesystem*)
           (th (concurrency-protocol:make-thread
                (lambda ()
                  (let ((*filesystem* fs))
                    (sleep 0.2)
                    (unlock-file a)))
                :name "unlocker")))
      (let ((b (lock-file f :family :record :timeout 5)))
        (ok (file-lock-held-p b) "taken once the holder releases")
        (concurrency-protocol:join-thread th)
        (let ((tries 0))
          (let ((c (handler-bind ((file-lock-timeout
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf tries)
                                      (when (= tries 2) (unlock-file b))
                                      (invoke-restart 'retry))))
                     (lock-file f :family :record :timeout 0))))
            (ok (= 2 tries) "RETRY waits again")
            (ok (eq :record (file-lock-family c)))
            (unlock-file c)))))))

;;; --- unavailable family ----------------------------------------------------

(defclass record-only-filesystem (local-filesystem) ()
  (:documentation "A local filesystem that can take record locks only, as ABCL
without a working CFFI would."))

(defmethod fs-lock-families ((fs record-only-filesystem))
  '(:record))

(deftest lock-family-unavailable
  (with-backend (work :local)
    (let ((name (as-posix (join work "u.lock")))
          (*filesystem* (make-instance 'record-only-filesystem)))
      (ok (equal '(:record) (file-lock-families)))
      (let ((c (handler-case (progn (unlock-file (lock-file name)) nil)
                 (file-lock-family-unavailable (c) c))))
        (ok c "the default :flock is refused")
        (when c
          (ok (typep c 'unsupported-operation))
          (ok (eq :flock (file-lock-family-unavailable-family c)))
          (ok (equal '(:record) (file-lock-family-unavailable-available c)))
          (ok (posix= (path-error-path c) name))))
      (ok (signals (lock-file name :family :flock :timeout 0) 'file-lock-family-unavailable))
      (let ((l (handler-bind ((file-lock-family-unavailable
                                (lambda (c)
                                  (declare (ignore c))
                                  (use-value :record))))
                 (lock-file name))))
        (ok (eq :record (file-lock-family l)) "USE-VALUE takes the other family")
        (ok (file-lock-held-p l))
        (unlock-file l))
      (ok (signals (with-file-lock (l name) l) 'file-lock-family-unavailable))
      (let ((l (lock-file name :family :record)))
        (ok (eq :record (file-lock-family l)) "the family it has works")
        (unlock-file l)))))

;;; --- across processes (POSIX, python3) ---------------------------------------

(deftest-parametrize lock-family-against-child-holder
    ((family how) :ids ("flock-vs-flock" "record-vs-lockf" "record-vs-flock" "flock-vs-lockf")
     (:flock "flock") (:record "lockf") (:record "flock") (:flock "lockf"))
  (let ((exclusion (expected-exclusion family (family-of-child how))))
    (cond ((not (python3-available-p)) (skip "needs POSIX and python3 on PATH"))
          ((eq exclusion :unknown) (skip "the brief does not state this OS"))
          (t
           (with-backend (work :local)
             (let ((f (join work "child.lock")))
               (call-with-python-holder
                f how
                (lambda ()
                  (ok (eq (excluded-or-taken exclusion) (try-lock f family))
                      (format nil "a child's ~A holder vs our ~S lock" how family))))
               (ok (eq :taken (try-lock f family)) "free once the child is gone")))))))

(deftest-parametrize lock-family-against-child-taker
    ((family how) :ids ("flock-vs-flock" "record-vs-lockf" "record-vs-flock" "flock-vs-lockf")
     (:flock "flock") (:record "lockf") (:record "flock") (:flock "lockf"))
  (let ((exclusion (expected-exclusion family (family-of-child how))))
    (cond ((not (python3-available-p)) (skip "needs POSIX and python3 on PATH"))
          ((eq exclusion :unknown) (skip "the brief does not state this OS"))
          (t
           (with-backend (work :local)
             (let ((f (join work "taker.lock")))
               (let ((l (lock-file f :family family)))
                 (unwind-protect
                      (ok (eq (excluded-or-taken exclusion) (python-try-lock f how))
                          (format nil "our ~S lock vs a child's ~A taker" family how))
                   (unlock-file l)))
               (ok (eq :taken (python-try-lock f how)) "free once we release")))))))

(deftest record-lock-keeps-its-os-lock
  (if (not (python3-available-p))
      (skip "needs POSIX and python3 on PATH")
      (with-backend (work :local)
        (let* ((f (join work "keep.lock"))
               (s1 (lock-file f :family :record :mode :shared))
               (s2 (lock-file f :family :record :mode :shared)))
          (ok (eq :blocked (python-try-lock f "lockf")) "two shared record locks")
          (unlock-file s1)
          (ok (eq :blocked (python-try-lock f "lockf"))
              "releasing one leaves the image's record lock in place")
          (unlock-file s2)
          (ok (eq :taken (python-try-lock f "lockf")) "the last release frees the file")))))

;;; --- across families in one image --------------------------------------------

(deftest-parametrize lock-families-in-one-image
    ((kind held other) :ids ("local-flock-then-record" "local-record-then-flock"
                             "memory-flock-then-record" "memory-record-then-flock")
     (:local :flock :record) (:local :record :flock)
     (:memory :flock :record) (:memory :record :flock))
  ;; Memory: one in-image table for both families, so they exclude each other.
  (let ((exclusion (if (eq kind :memory) t (expected-exclusion held other))))
    (if (eq exclusion :unknown)
        (skip "the brief does not state this OS")
        (with-backend (work kind)
          (let* ((f (join work "mixed.lock"))
                 (l (lock-file f :family held)))
            (unwind-protect
                 (ok (eq (excluded-or-taken exclusion) (try-lock f other))
                     (format nil "~(~A~): our ~S lock vs our ~S lock" kind held other))
              (unlock-file l))
            (ok (eq :taken (try-lock f other)) "free once released"))))))
