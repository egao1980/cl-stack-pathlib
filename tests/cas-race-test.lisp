(in-package #:cl-stack-pathlib/tests)

;;; #51: a compare-and-swap write is atomic against other CAS writes on the
;;; same path in one image. FS-CONTENT-HASH waits at a two-thread barrier
;;; (with a deadline): without a per-path lock both threads pass the check
;;; before either writes; with it, the second check sees the first write.

(defclass barrier-local-fs (local-filesystem)
  ((barrier :initform nil :accessor fs-barrier)))

(defclass barrier-memory-fs (memory-filesystem)
  ((barrier :initform nil :accessor fs-barrier)))

(defun barrier-wait (counter parties &key (deadline 1.0))
  "Arrive at COUNTER; wait until PARTIES arrived or DEADLINE seconds passed."
  (stack-atomic:atomic-integer-incf counter)
  (loop with end = (+ (get-internal-real-time)
                      (* deadline internal-time-units-per-second))
        until (or (>= (stack-atomic:atomic-integer-value counter) parties)
                  (> (get-internal-real-time) end))
        do (sleep 0.001)))

(defmethod fs-content-hash :around ((fs barrier-local-fs) pathname)
  (declare (ignore pathname))
  (let ((h (call-next-method)))
    (when (fs-barrier fs) (barrier-wait (fs-barrier fs) 2))
    h))

(defmethod fs-content-hash :around ((fs barrier-memory-fs) pathname)
  (declare (ignore pathname))
  (let ((h (call-next-method)))
    (when (fs-barrier fs) (barrier-wait (fs-barrier fs) 2))
    h))

(defun call-with-race-fs (kind fn)
  "Call FN with a barrier filesystem of KIND and a pathname on it."
  (ecase kind
    (:memory
     (let ((fs (change-class (make-memory-filesystem) 'barrier-memory-fs)))
       (fs-mkdir fs "/work" :parents t :exist-ok t)
       (funcall fn fs (fs-parse fs "/work/f.txt"))))
    (:local
     (let ((dir (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "cl-stack-pathlib-cas-~36R" (random (expt 36 8)))
                                  (uiop:temporary-directory)))))
       (ensure-directories-exist dir)
       (unwind-protect
            (let ((fs (make-instance 'barrier-local-fs)))
              (funcall fn fs (merge-pathnames "f.txt" (truename dir))))
         (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))))

(defun cas-write-outcome (fs pn text expected)
  (handler-case (if (nth-value 2 (fs-write-atomic fs pn (octets text) :expected-hash expected))
                    :written
                    :not-written)
    (content-hash-mismatch () :mismatch)))

(deftest-parametrize cas-write-race-one-winner
    ((kind) :ids ("local" "memory") (:local) (:memory))
  (call-with-race-fs
   kind
   (lambda (fs pn)
     (let ((h0 (nth-value 1 (fs-write-atomic fs pn (octets "v0")))))
       (dotimes (round 3)
         (fs-write-atomic fs pn (octets "v0"))
         (setf (fs-barrier fs) (stack-atomic:make-atomic-integer))
         (let* ((threads (loop for text in '("a" "b")
                               collect (let ((text text))
                                         (stack-concurrency:make-thread
                                          (lambda () (cons text (cas-write-outcome fs pn text h0)))
                                          :name "cas-race"))))
                (results (mapcar #'stack-concurrency:join-thread threads))
                (winners (remove :mismatch results :key #'cdr)))
           (setf (fs-barrier fs) nil)
           (ok (= 1 (length winners)) (format nil "round ~D: exactly one write: ~S" round results))
           (ok (= 1 (count :mismatch results :key #'cdr)) "the other CAS is refused")
           (when (= 1 (length winners))
             (ok (string= (octets-hash (octets (car (first winners))))
                          (fs-content-hash fs pn))
                 "the file holds the winner's bytes"))))))))

;;; #170: the hash check runs under the path lock; a write of the same path
;;; from inside it takes the lock again instead of waiting for itself.

(defclass nested-write-fs (memory-filesystem)
  ((nested :initform nil :accessor fs-nested)))

(defmethod fs-content-hash :around ((fs nested-write-fs) pathname)
  (when (fs-nested fs)
    (setf (fs-nested fs) nil)
    (fs-write-atomic fs pathname (octets "inner")))
  (call-next-method))

(deftest cas-nested-write-takes-its-own-lock-again
  (let ((fs (change-class (make-memory-filesystem) 'nested-write-fs)))
    (fs-mkdir fs "/work" :parents t :exist-ok t)
    (let ((pn (fs-parse fs "/work/f.txt")))
      (fs-write-atomic fs pn (octets "v0"))
      (setf (fs-nested fs) t)
      (ok (eq :written (cas-write-outcome fs pn "outer" (octets-hash (octets "inner")))))
      (ok (string= (octets-hash (octets "outer")) (fs-content-hash fs pn))))))

(deftest-parametrize cas-mismatch-signalled-outside-the-lock
    ((kind) :ids ("local" "memory") (:local) (:memory))
  ;; A handler for CONTENT-HASH-MISMATCH may wait for another thread that
  ;; writes the same path: the lock is not held while the condition is out.
  (call-with-race-fs
   kind
   (lambda (fs pn)
     (fs-write-atomic fs pn (octets "v0"))
     (let ((done (stack-atomic:make-atomic-flag)))
       (handler-bind ((content-hash-mismatch
                        (lambda (c)
                          (stack-concurrency:make-thread (lambda ()
                                                           (fs-write-atomic fs pn (octets "other"))
                                                           (stack-atomic:atomic-flag-test-and-set done))
                                                         :name "cas-other")
                          (loop repeat 2000
                                until (stack-atomic:atomic-flag-value done)
                                do (sleep 0.001))
                          (invoke-use-current c))))
         (fs-write-atomic fs pn (octets "mine") :expected-hash :absent))
       (ok (stack-atomic:atomic-flag-value done) "the other writer was not blocked")
       ;; Let a blocked writer finish before the directory goes away.
       (loop repeat 2000 until (stack-atomic:atomic-flag-value done) do (sleep 0.001))
       (ok (string= (octets-hash (octets "other")) (fs-content-hash fs pn)))))))

;;; #159: one lock for every spelling of a path.

(defun racing-increments (fs increment count)
  "Two threads call INCREMENT (of 0 or 1, the thread; true when it wrote)
COUNT times each. → how many calls wrote."
  (let ((threads (loop for i below 2
                       collect (let ((i i))
                                 (stack-concurrency:make-thread
                                  (lambda ()
                                    (let ((*filesystem* fs))
                                      (loop repeat count count (funcall increment i))))
                                  :name "cas-spelling")))))
    (reduce #'+ (mapcar #'stack-concurrency:join-thread threads))))

(defun increment-file (path)
  "Read the number in PATH and write its successor, compare-and-swap."
  (let ((old (read-bytes path)))
    (handler-case
        (progn (write-bytes path (octets (princ-to-string
                                          (1+ (parse-integer (map 'string #'code-char old)))))
                            :atomic t :expected-hash (octets-hash old))
          t)
      (content-hash-mismatch () nil))))

(deftest-parametrize cas-other-spelling-same-lock
    ((kind spelling) :ids ("local-directory-link" "local-case" "memory-directory-link")
     (:local :link) (:local :case) (:memory :link))
  (with-backend (work kind)
    (let* ((dir (join work "root"))
           (f (join dir "n.txt"))
           (other (if (eq spelling :case) (join work "ROOT" "N.TXT") (join work "link" "n.txt"))))
      (mkdir dir)
      (write-text f "0")
      (if (not (and (or (eq spelling :case)
                        (handler-case (progn (create-symlink (join work "link") dir) t)
                          (unsupported-operation () nil)))
                    (file-p other)))
          (skip "no other spelling here")
          (let ((wrote (racing-increments
                        *filesystem* (lambda (i) (increment-file (if (zerop i) f other))) 200)))
            (ok (= wrote (parse-integer (read-text f)))
                "every write that was reported is in the file"))))))

(deftest cas-beneath-other-spelling-same-lock
  (with-backend (work :local)
    (let* ((dir (join work "root"))
           (link (join work "link"))
           (f (join dir "n.txt")))
      (mkdir dir)
      (write-text f "0")
      (if (not (handler-case (progn (create-symlink link dir) t)
                 (unsupported-operation () nil)))
          (skip "no symbolic links here")
          (let ((wrote (racing-increments
                        *filesystem*
                        (lambda (i)
                          (if (zerop i)
                              (increment-file f)
                              (let ((old (read-bytes-beneath link "n.txt")))
                                (handler-case
                                    (progn
                                      (write-text-beneath
                                       link "n.txt"
                                       (princ-to-string
                                        (1+ (parse-integer (map 'string #'code-char old))))
                                       :expected-hash (octets-hash old))
                                      t)
                                  (content-hash-mismatch () nil)))))
                        200)))
            (ok (= wrote (parse-integer (read-text f)))
                "every write that was reported is in the file"))))))
