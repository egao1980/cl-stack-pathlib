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
