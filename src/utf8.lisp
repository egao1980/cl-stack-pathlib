(in-package #:cl-stack-pathlib)

;;; UTF-8 text (RFC 3629): thin wrappers over encoding-protocol, the stack's
;;; one UTF-8 codec. They keep pathlib's API: its condition (a subtype of
;;; ENCODING-DECODE-ERROR), its whole-string restarts and :PARTIAL.
;;;
;;; UTF8-DECODE-STRICT signals UTF8-DECODING-ERROR on ill-formed input.
;;; UTF8-DECODE never signals: each maximal ill-formed subpart becomes one
;;; U+FFFD (Unicode 15, section 3.9).

(define-condition utf8-decoding-error (encoding-protocol:encoding-decode-error) ()
  (:documentation "OCTETS are not well-formed UTF-8: an ENCODING-DECODE-ERROR whose
SOURCE is the octet vector and POSITION the index of the first octet of the
ill-formed sequence. UTF8-DECODE-STRICT (and READ-TEXT) signal it with the
restarts USE-VALUE (return a string instead) and CONTINUE (decode with U+FFFD
replacement characters).")
  (:report (lambda (c s)
             (let* ((v (utf8-decoding-error-octets c))
                    (i (utf8-decoding-error-position c)))
               (format s "invalid UTF-8 at octet ~D~@[ (~{#x~2,'0X~^ ~})~]"
                       i (and v (< i (length v))
                              (coerce (subseq v i (min (length v) (+ i 4))) 'list)))))))

(defun utf8-decoding-error-octets (condition)
  "The octet vector being decoded (ENCODING-DECODE-ERROR-SOURCE)."
  (encoding-protocol:encoding-decode-error-source condition))

(defun utf8-decoding-error-position (condition)
  "Index of the first octet of the ill-formed sequence (ENCODING-DECODE-ERROR-POSITION)."
  (encoding-protocol:encoding-decode-error-position condition))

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
  (encoding-protocol:decode-utf-8-chunk octets :start start :end (or end (length octets))
                                               :final (not partial)))

(defun utf8-decode-strict (octets &key (start 0) end)
  "String from the UTF-8 OCTETS[START, END). Ill-formed input signals
UTF8-DECODING-ERROR with the restarts USE-VALUE (return the given string) and
CONTINUE (decode the whole range as UTF8-DECODE does)."
  (%check-octet-range octets start end)
  (let ((position (handler-case
                      (return-from utf8-decode-strict
                        (encoding-protocol:decode-utf-8-strict octets :start start :end end))
                    (encoding-protocol:encoding-decode-error (e)
                      (encoding-protocol:encoding-decode-error-position e)))))
    (restart-case (error 'utf8-decoding-error :source octets :position position)
      (use-value (value)
        :report "Return a string supplied instead of the decoded text."
        :interactive (lambda ()
                       (format *query-io* "String: ")
                       (force-output *query-io*)
                       (list (read-line *query-io*)))
        value)
      (continue ()
        :report "Decode with U+FFFD for each ill-formed sequence."
        (values (utf8-decode octets :start start :end end))))))

(defun %utf8-decode-or-nil (octets)
  "Strict decode of OCTETS, or NIL when they are not well-formed UTF-8."
  (handler-case (encoding-protocol:decode-utf-8-strict octets)
    (encoding-protocol:encoding-decode-error () nil)))

(defun utf8-length (string &key (start 0) end)
  "Number of octets UTF8-ENCODE makes from STRING[START, END)."
  (encoding-protocol:utf-8-length string :start start :end end))

(defun utf8-encode (string &key (start 0) end)
  "UTF-8 octets of STRING[START, END) as a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)).
Always well-formed: a lone surrogate becomes U+FFFD; where strings are UTF-16
(ABCL) a surrogate pair is one 4-octet sequence."
  (encoding-protocol:encode-utf-8 string :start start :end end))
