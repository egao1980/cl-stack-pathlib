(in-package #:cl-stack-pathlib)

;;; UTF-8 codec (RFC 3629), the same on every backend and implementation.
;;;
;;; UTF8-DECODE-STRICT signals UTF8-DECODING-ERROR on ill-formed input:
;;; overlongs, surrogates, code points past U+10FFFF, stray or missing
;;; continuation octets, truncated sequences. UTF8-DECODE never signals: each
;;; maximal ill-formed subpart becomes one U+FFFD (Unicode 15, section 3.9,
;;; "U+FFFD Substitution of Maximal Subparts", the WHATWG Encoding choice).
;;;
;;; Decoding is encoding-protocol's (0.8.0: DECODE-UTF-8-CHUNK,
;;; UTF-8-SEQUENCE-LENGTH), the stack's one UTF-8 decoder. These functions
;;; keep pathlib's API: its condition, restarts and :PARTIAL.

(define-condition utf8-decoding-error (error)
  ((octets :initarg :octets :reader utf8-decoding-error-octets
           :documentation "The octet vector being decoded.")
   (position :initarg :position :reader utf8-decoding-error-position
             :documentation "Index in OCTETS of the first octet of the ill-formed sequence."))
  (:documentation "OCTETS are not well-formed UTF-8. UTF8-DECODE-STRICT (and
READ-TEXT) signal it with the restarts USE-VALUE (return a string instead) and
CONTINUE (decode with U+FFFD replacement characters).")
  (:report (lambda (c s)
             (let* ((v (utf8-decoding-error-octets c))
                    (i (utf8-decoding-error-position c)))
               (format s "invalid UTF-8 at octet ~D~@[ (~{#x~2,'0X~^ ~})~]"
                       i (and v (< i (length v))
                              (coerce (subseq v i (min (length v) (+ i 4))) 'list)))))))

(defun %utf8-first-error (octets start end)
  "Index of the first ill-formed sequence in OCTETS[START, END), or NIL."
  (loop with i = start
        while (< i end)
        do (let ((len (encoding-protocol:utf-8-sequence-length octets i end)))
             (if (zerop len)
                 (return i)
                 (incf i len)))))

(defun %utf8-decode (octets start end on-error &optional partial)
  "Decode OCTETS[START, END). ON-ERROR is :REPLACE (U+FFFD), :NIL (return NIL)
or a function of the octet index whose value is returned from the decode.
With PARTIAL, a sequence cut short by END is left undecoded.
→ (values string index-after-the-decoded-octets)."
  (let ((end (or end (length octets))))
    (if (eq on-error :replace)
        (encoding-protocol:decode-utf-8-chunk octets :start start :end end
                                                     :final (not partial))
        (let ((bad (%utf8-first-error octets start end)))
          (cond ((null bad)
                 (values (encoding-protocol:decode-utf-8-lenient octets :start start :end end)
                         end))
                ((eq on-error :nil) nil)
                (t (funcall on-error bad)))))))

(defun %check-octet-range (octets start end)
  (check-type octets vector)
  (check-type start (integer 0))
  (check-type end (or null (integer 0)))
  (unless (<= start (or end (length octets)) (length octets))
    (error "bounding indices ~D, ~S are invalid for a vector of length ~D"
           start end (length octets))))

(defun utf8-decode (octets &key (start 0) end partial)
  "String from the UTF-8 OCTETS[START, END). Never signals on bad input: each
maximal ill-formed subpart decodes to one U+FFFD REPLACEMENT CHARACTER.
PARTIAL (for octets arriving in chunks): a sequence cut short by END is left
undecoded instead of replaced. Second value: the index after the decoded
octets (END unless PARTIAL left a tail)."
  (%check-octet-range octets start end)
  (%utf8-decode octets start end :replace partial))

(defun utf8-decode-strict (octets &key (start 0) end)
  "String from the UTF-8 OCTETS[START, END). Ill-formed input signals
UTF8-DECODING-ERROR with the restarts USE-VALUE (return the given string) and
CONTINUE (decode as UTF8-DECODE does)."
  (%check-octet-range octets start end)
  (%utf8-decode octets start end
                (lambda (i)
                  (restart-case (error 'utf8-decoding-error :octets octets :position i)
                    (use-value (value)
                      :report "Return a string supplied instead of the decoded text."
                      :interactive (lambda ()
                                     (format *query-io* "String: ")
                                     (force-output *query-io*)
                                     (list (read-line *query-io*)))
                      value)
                    (continue ()
                      :report "Decode with U+FFFD for each ill-formed sequence."
                      (%utf8-decode octets start end :replace))))))

(defun %utf8-decode-or-nil (octets)
  "Strict decode of OCTETS, or NIL when they are not well-formed UTF-8."
  (%utf8-decode octets 0 nil :nil))

(declaim (inline %utf8-char-length))
(defun %utf8-char-length (code)
  (cond ((< code #x80) 1)
        ((< code #x800) 2)
        ((< code #x10000) 3)
        (t 4)))

(defun %check-string-range (string start end)
  (check-type string string)
  (check-type start (integer 0))
  (check-type end (or null (integer 0)))
  (unless (<= start (or end (length string)) (length string))
    (error "bounding indices ~D, ~S are invalid for a string of length ~D"
           start end (length string))))

(defun %utf8-code-at (string i end)
  "Code point at STRING[I] and the index after it. Where characters are
UTF-16 code units (ABCL: CHAR-CODE-LIMIT #x10000), a high surrogate followed
by a low one is one code point. Any other surrogate is U+FFFD."
  (let ((c (char-code (char string i))))
    (cond ((not (<= #xD800 c #xDFFF)) (values c (1+ i)))
          ((and (<= char-code-limit #x10000)
                (<= c #xDBFF)
                (< (1+ i) end)
                (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
           (values (+ #x10000
                      (ash (- c #xD800) 10)
                      (- (char-code (char string (1+ i))) #xDC00))
                   (+ i 2)))
          (t (values #xFFFD (1+ i))))))

(defun utf8-length (string &key (start 0) end)
  "Number of octets UTF8-ENCODE makes from STRING[START, END)."
  (%check-string-range string start end)
  (let ((end (or end (length string))))
    (loop with i = start
          while (< i end)
          sum (multiple-value-bind (c next) (%utf8-code-at string i end)
                (setf i next)
                (%utf8-char-length c)))))

(defun utf8-encode (string &key (start 0) end)
  "UTF-8 octets of STRING[START, END) as a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)).
A lone surrogate code point (possible in some implementations' strings) is
encoded as U+FFFD, so the result is always well-formed UTF-8. Where strings
are UTF-16 (ABCL), a surrogate pair is one 4-octet sequence."
  (%check-string-range string start end)
  (let* ((end (or end (length string)))
         (out (make-array (utf8-length string :start start :end end)
                          :element-type '(unsigned-byte 8)))
         (j 0)
         (i start))
    (flet ((put (b) (setf (aref out j) b) (incf j)))
      (loop while (< i end)
            do (multiple-value-bind (c next) (%utf8-code-at string i end)
                 (setf i next)
                 (case (%utf8-char-length c)
                   (1 (put c))
                   (2 (put (logior #xC0 (ash c -6)))
                    (put (logior #x80 (logand c #x3F))))
                   (3 (put (logior #xE0 (ash c -12)))
                    (put (logior #x80 (logand (ash c -6) #x3F)))
                    (put (logior #x80 (logand c #x3F))))
                   (t (put (logior #xF0 (ash c -18)))
                      (put (logior #x80 (logand (ash c -12) #x3F)))
                      (put (logior #x80 (logand (ash c -6) #x3F)))
                      (put (logior #x80 (logand c #x3F))))))))
    out))

;;; Internal names used before 0.6.0 (kept for callers that reached in).
(defun utf8-octets-to-string (bytes) (utf8-decode bytes))
(defun utf8-string-to-octets (text) (utf8-encode text))
