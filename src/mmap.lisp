(in-package #:cl-stack-pathlib)

;;; Memory-mapped files (#52). MAP-FILE → a buffer-protocol :FOREIGN :U8
;;; buffer over the mapped bytes, from WRAP-FOREIGN with a RELEASE that
;;; unmaps. Shared mappings: a :WRITE mapping's stores reach the file.
;;;
;;; SYNC-MAPPED-FILE gets only the buffer: each live mapping has a record in
;;; *MAPPINGS* (an immutable list behind an atomic reference) found by the
;;; buffer's address. No record holds the buffer, so buffer-protocol's leak
;;; finalizer still unmaps a dropped one. RELEASE removes the record, then
;;; unmaps.

(defstruct (%mapping (:constructor %make-mapping (filesystem pathname base length handle)))
  filesystem pathname base length handle)

(defvar *mappings* (stack-atomic:make-atomic-reference :value '())
  "Records of the live mappings MAP-FILE made.")

(defgeneric fs-map-file (fs pathname access offset length)
  (:documentation "Map LENGTH octets (NIL: to the end) of the file PATHNAME on
FS from OFFSET, shared, ACCESS :READ (a read-only buffer) or :WRITE. The range
lies inside the file; LENGTH 0 gives an empty buffer without a mapping. → a
buffer-protocol :FOREIGN :U8 buffer whose release unmaps."))

(defgeneric fs-sync-mapped-file (fs buffer)
  (:documentation "Write BUFFER's mapping (from FS-MAP-FILE on FS) back to its file
and wait for it."))

(defmethod fs-map-file ((fs filesystem) pathname access offset length)
  (declare (ignore access offset length))
  (%unsupported fs 'fs-map-file pathname))

(defmethod fs-sync-mapped-file ((fs filesystem) buffer)
  (declare (ignore buffer))
  (%unsupported fs 'fs-sync-mapped-file nil))

(defun %find-mapping (buffer)
  "The record of the mapping BUFFER (a MAP-FILE buffer, or a slice of one)
lies in, or NIL. A released BUFFER signals BUFFER-RELEASED-ERROR."
  #+cl-stack-pathlib-mapped-files
  (let ((address (%os-address (buffer-protocol:buffer-pointer buffer))))
    (find-if (lambda (m)
               (and (<= (%mapping-base m) address)
                    (< address (+ (%mapping-base m) (%mapping-length m)))))
             (stack-atomic:atomic-reference-value *mappings*)))
  #-cl-stack-pathlib-mapped-files
  (progn (buffer-protocol:buffer-pointer buffer) nil))

(defun %mapped-buffer-p (x)
  (and (typep x 'buffer-protocol:buffer)
       (or (zerop (buffer-protocol:buffer-length x))
           (and (eq (buffer-protocol:buffer-kind x) :foreign)
                (%find-mapping x)
                t))))

#+cl-stack-pathlib-mapped-files
(progn
  (defun %wrap-mapping (record delta length read-only)
    "The buffer of LENGTH octets at DELTA in the mapping RECORD describes, which
is unmapped when no buffer comes of it."
    (let ((done nil))
      (flet ((unmap ()
               (stack-atomic:atomic-reference-update
                *mappings* (lambda (list) (remove record list)))
               (%os-munmap (%mapping-base record) (%mapping-length record)
                           (%mapping-handle record))))
        (unwind-protect
             (progn
               (stack-atomic:atomic-push record *mappings*)
               (prog1 (buffer-protocol:wrap-foreign
                       (%os-pointer (+ (%mapping-base record) delta)) length
                       :element-type :u8 :read-only read-only
                       :description (format nil "mapping of ~A"
                                            (%native (%mapping-pathname record)))
                       :release #'unmap)
                 (setf done t)))
          (unless done (unmap))))))
  (defmethod fs-map-file ((fs local-filesystem) pathname access offset length)
    (let ((pn (fs-parse fs pathname))
          (read-only (eq access :read)))
      (%local-target-or-error fs pn)
      (unless (fs-exists-p fs pn)
        (error 'path-not-found :filesystem fs :path pn :message "file does not exist"))
      (when (fs-directory-p fs pn)
        (error 'path-error :filesystem fs :path pn :message "cannot map a directory"))
      (let* ((size (fs-file-size fs pn))
             (length (or length (max 0 (- size offset)))))
        (unless (<= (+ offset length) size)
          (error 'path-error :filesystem fs :path pn
                             :message (format nil "range [~D, ~D) lies outside the file (~D octets)"
                                              offset (+ offset length) size)))
        (if (zerop length)
            (buffer-protocol:wrap-foreign (%os-pointer 0) 0 :element-type :u8
                                                            :read-only read-only
                                                            :description "empty mapping")
            (let* ((delta (mod offset (%os-map-granularity)))
                   (mapped (+ delta length)))
              (multiple-value-bind (base handle)
                  (%os-mmap fs pn (not read-only) (- offset delta) mapped)
                (%wrap-mapping (%make-mapping fs pn base mapped handle)
                               delta length read-only)))))))

  (defmethod fs-sync-mapped-file ((fs local-filesystem) buffer)
    (let ((record (%find-mapping buffer)))
      (unless record
        (error 'type-error :datum buffer
                           :expected-type '(satisfies %mapped-buffer-p)))
      (%os-msync fs (%mapping-pathname record) (%mapping-base record)
                 (%mapping-length record) (%mapping-handle record))
      buffer)))

;;; --- facade --------------------------------------------------------------------

(defun map-file (designator &key (access :read) (offset 0) length)
  "Map the file DESIGNATOR names into memory: LENGTH octets (default: to the
end) from OFFSET (any octet, not only a page boundary), shared. ACCESS :READ
gives a read-only buffer; :WRITE one whose stores reach the file. The range
lies inside the file (a mapping never grows it). → a buffer-protocol
:FOREIGN :U8 buffer; UNMAP-FILE (or BUFFER-PROTOCOL:RELEASE) unmaps it."
  (check-type access (member :read :write))
  (check-type offset (integer 0))
  (check-type length (or null (integer 0)))
  (with-path-parts ((fs pn) designator)
    (with-path-restarts
      (fs-map-file fs pn access offset length))))

(defun unmap-file (buffer)
  "Unmap BUFFER (BUFFER-PROTOCOL:RELEASE); a released BUFFER is left alone."
  (check-type buffer buffer-protocol:buffer)
  (unless (buffer-protocol:buffer-released-p buffer)
    (buffer-protocol:release buffer))
  (values))

(defun sync-mapped-file (buffer)
  "Write the :WRITE mapping BUFFER back to its file and wait (msync MS_SYNC):
READ-BYTES sees the stores afterwards. → BUFFER."
  (check-type buffer buffer-protocol:buffer)
  (unless (zerop (buffer-protocol:buffer-length buffer))
    (let ((record (%find-mapping buffer)))
      (unless record
        (error 'type-error :datum buffer
                           :expected-type '(satisfies %mapped-buffer-p)))
      (fs-sync-mapped-file (%mapping-filesystem record) buffer)))
  buffer)

(defmacro with-mapped-file ((var designator &rest keys &key access offset length) &body body)
  "Bind VAR to (MAP-FILE DESIGNATOR . KEYS), run BODY, unmap on every exit.
BODY's values."
  (declare (ignore access offset length))
  `(let ((,var (map-file ,designator ,@keys)))
     (unwind-protect (progn ,@body)
       (unmap-file ,var))))
