(in-package #:cl-stack-pathlib)

;;; Content hashes (H2a). SHA-256 comes from crypto-protocol: its built-in
;;; pure-Lisp code when no crypto backend is loaded (no backend dependency
;;; here), or the loaded backend, which takes over. Digest strings use the
;;; OCI form "sha256:<64 hex>", lowercase, so they can serve as
;;; content-addressed blob ids (R4a) and as EXPECTED-HASH tokens for
;;; compare-and-swap writes. FS-CONTENT-HASH on the local backend streams a
;;; file through the incremental hasher (init / update / final).

(deftype %octet-buffer () '(simple-array (unsigned-byte 8) (*)))

(defun %sha256-init ()
  "A fresh incremental SHA-256 hasher (crypto-protocol)."
  (crypto-protocol:make-hasher crypto-protocol:*crypto-backend* :sha256))

(defun %sha256-update (state octets &key (start 0) end)
  "Feed OCTETS[START, END) into STATE and return STATE."
  (crypto-protocol:update! state octets :start start :end end)
  state)

(defun %digest-string (digest)
  "32 digest octets as \"sha256:\" + 64 lowercase hex digits."
  (concatenate 'string "sha256:"
               (string-downcase (encoding-protocol:encode digest :encoding :base16))))

(defun %sha256-final (state)
  "Finish STATE and return the digest string \"sha256:\" + 64 hex."
  (%digest-string (crypto-protocol:finalize state)))

(defun octets-hash (octets &key (start 0) end)
  "SHA-256 of OCTETS[START, END) as \"sha256:\" + 64 lowercase hex digits."
  (%digest-string (crypto-protocol:digest octets :start start :end end)))

(defun %coerce-octets (bytes)
  "BYTES as a simple (UNSIGNED-BYTE 8) vector; a TYPE-ERROR for any element
that is not an octet (checked before any write starts)."
  (if (typep bytes '%octet-buffer)
      bytes
      (map-into (make-array (length bytes) :element-type '(unsigned-byte 8))
                (lambda (b) (check-type b (unsigned-byte 8)) b)
                bytes)))

;;; --- compare-and-swap ------------------------------------------------------

(defun %check-expected-hash (fs pathname expected-hash current-hash-fn)
  "CAS gate for FS-WRITE-ATOMIC. EXPECTED-HASH NIL: proceed, CURRENT-HASH-FN is
not called. Otherwise compare it with (FUNCALL CURRENT-HASH-FN) (a digest, or
NIL when the file is missing; :ABSENT expects NIL). On mismatch signal
CONTENT-HASH-MISMATCH with restarts OVERWRITE and USE-CURRENT.
Returns (values proceed-p current-hash)."
  (check-type expected-hash (or null string (eql :absent)))
  (if (null expected-hash)
      (values t nil)
      (let ((actual (funcall current-hash-fn)))
        (if (if (eq expected-hash :absent)
                (null actual)
                (equal actual expected-hash))
            (values t actual)
            (restart-case
                (error 'content-hash-mismatch
                       :filesystem fs :path pathname
                       :expected expected-hash :actual actual
                       :message "compare-and-swap write refused")
              (overwrite ()
                :report (lambda (s) (format s "Write ~A anyway" pathname))
                (values t actual))
              (use-current ()
                :report (lambda (s) (format s "Keep the current content of ~A, write nothing"
                                            pathname))
                (values nil actual)))))))
