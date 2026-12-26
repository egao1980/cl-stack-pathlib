(in-package #:cl-stack-pathlib/tests)

;;; The local filesystem on Windows: drives (#158), times and links (#162),
;;; reparse points that are no links (#164).

(deftest windows-absolute-needs-a-drive
  (if (not (uiop:os-windows-p))
      (skip "drives")
      (let ((*filesystem* (local-filesystem)))
        (ng (absolute-p "/srv/www/"))
        (ok (absolute-p "D:/srv/www/"))
        (ok (posix= (absolute "/srv/www" :defaults "D:/x/") "/D:/srv/www"))
        (ok (posix= (absolute "www" :defaults "D:/x/") "/D:/x/www"))
        (ok (posix= (absolute "E:/srv" :defaults "D:/x/") "/E:/srv"))
        (ok (absolute-p (absolute "/srv")))
        (ok (absolute-p (absolute "/srv" :defaults "/x/")) "the current drive"))))

(deftest windows-set-mtime
  (with-windows-tree (work root)
    (let ((file (join root "index.html")))
      (ok (eq t (set-mtime file 3000000000)))
      (ok (= 3000000000 (last-modified file)))
      (ok (eq t (set-mtime root 3000000000)) "a directory")
      (ok (= 3000000000 (file-stat-mtime (stat root))))
      (ok (signals (set-mtime file (- (expt 10 12))) 'path-error) "before 1601")
      (ok (signals (set-mtime (join root "missing") 3000000000) 'path-not-found)))))

(deftest windows-atomic-write-over-an-open-file
  ;; Every handle beneath.lisp's Windows side opens shares deletion, as here.
  (with-windows-tree (work root)
    (let ((file (join root "index.html")))
      (with-open-stream (in (open-beneath root "index.html"))
        (fs-write-atomic (path-filesystem file) (path-pathname file) (utf8-encode "new"))
        (ok (equal "new" (read-text file)))
        (ok (= (char-code #\i) (read-byte in)) "the reader keeps the old file")))))

(deftest windows-symlinks
  (with-windows-tree (work root)
    (let ((link (join root "link.html"))
          (dir (join root "dir-link"))
          (gone (join root "gone"))
          (error nil))
      (handler-case (create-symlink link "index.html")
        (path-error (e) (setf error e)))
      (if (and error (search "privilege" (path-error-message error)))
          (skip "no privilege to make a symbolic link here")
          (unwind-protect
               (progn
                 (ok (null error))
                 (ok (symlink-p link))
                 (ok (posix= (read-symlink link) "index.html"))
                 (ok (equal "index" (read-text link)))
                 (fs-write-atomic (path-filesystem link) (path-pathname link) (utf8-encode "new"))
                 (ok (symlink-p link) "written through")
                 (ok (equal "new" (read-text (join root "index.html"))))
                 (create-symlink dir (join root "assets"))
                 (ok (symlink-p dir))
                 (ok (directory-p dir))
                 (ok (posix= (read-symlink dir) (as-posix (join root "assets"))))
                 (ok (equal "app" (read-text (join dir "app.js"))))
                 (create-symlink gone "nowhere")
                 (ok (symlink-p gone))
                 (ng (exists-p gone))
                 (unlink dir)
                 (ng (symlink-p dir))
                 (ok (file-p (join root "assets/app.js")) "only the link is gone")
                 (ok (signals (read-symlink (join root "index.html")) 'path-error)))
            (dolist (l (list link dir gone))
              (when (symlink-p l) (unlink l))))))))

(deftest windows-junction-is-read-and-unlinked
  (with-windows-tree (work root)
    (let ((junction (join root "j")))
      (mklink "/J" junction (join root "assets"))
      (ok (symlink-p junction))
      (ok (posix= (read-symlink junction) (as-posix (join root "assets"))))
      (unlink junction)
      (ng (symlink-p junction))
      (ok (file-p (join root "assets/app.js"))))))

#+(and sbcl win32)
(defun mark-as-reparse-point (path tag)
  "Give the file PATH a reparse point of TAG, a tag that is not Microsoft's."
  (let* ((name (map '(vector (unsigned-byte 16)) #'char-code
                    (format nil "~A~C" (guard-test-folder (native path)) (code-char 0))))
         (name (make-array (length name) :element-type '(unsigned-byte 16) :initial-contents name))
         ;; REPARSE_GUID_DATA_BUFFER: tag, length 4, reserved, a GUID, the data.
         (data (make-array 28 :element-type '(unsigned-byte 8) :initial-element 7)))
    (sb-sys:with-pinned-objects (name data)
      (let ((sap (sb-sys:vector-sap data)))
        (setf (sb-sys:sap-ref-32 sap 0) tag
              (sb-sys:sap-ref-32 sap 4) 4)
        (let ((handle (sb-alien:alien-funcall
                       (sb-alien:extern-alien "CreateFileW"
                                              (function (sb-alien:unsigned 64) sb-sys:system-area-pointer
                                                        (sb-alien:unsigned 32) (sb-alien:unsigned 32)
                                                        (sb-alien:unsigned 64) (sb-alien:unsigned 32)
                                                        (sb-alien:unsigned 32) (sb-alien:unsigned 64)))
                       (sb-sys:vector-sap name) #x40000000 7 0 3 #x2200000 0)))
          (sb-alien:with-alien ((count (sb-alien:unsigned 32) 0))
            (prog1 (/= 0 (sb-alien:alien-funcall
                          (sb-alien:extern-alien "DeviceIoControl"
                                                 (function sb-alien:int (sb-alien:unsigned 64)
                                                           (sb-alien:unsigned 32) sb-sys:system-area-pointer
                                                           (sb-alien:unsigned 32) (sb-alien:unsigned 64)
                                                           (sb-alien:unsigned 32) sb-sys:system-area-pointer
                                                           (sb-alien:unsigned 64)))
                          handle #x900A4 sap 28 0 0 ; FSCTL_SET_REPARSE_POINT
                          (sb-alien:alien-sap (sb-alien:addr count)) 0))
              (sb-alien:alien-funcall
               (sb-alien:extern-alien "CloseHandle" (function sb-alien:int (sb-alien:unsigned 64)))
               handle))))))))

(deftest windows-reparse-point-that-is-no-link
  (with-windows-tree (work root)
    #+(and sbcl win32)
    (let ((file (join root "index.html"))
          (surrogate (join root "longfilename.html")))
      (ok (mark-as-reparse-point file #x1234))
      (ok (mark-as-reparse-point surrogate #x20001234))
      (ng (symlink-p file))
      (ok (symlink-p surrogate))
      (let ((entries (iterdir-beneath root ".")))
        (ok (equal :file (cdr (assoc "index.html" entries :test #'string=))))
        (ok (equal :symlink (cdr (assoc "longfilename.html" entries :test #'string=)))))
      (ok (eq :file (file-stat-kind (stat-beneath root "index.html"))))
      (ok (eql :link (refusal (lambda () (stat-beneath root "longfilename.html")))))
      ;; No driver here supplies its content: an error of the open, no refusal.
      (ok (equal '(:signalled path-error)
                 (refusal (lambda () (read-beneath-string root "index.html")))))
      (ok (equal "index.html" (nth-value 2 (write-text-beneath root "index.html" "new")))
          "replaced by a write")
      (ok (equal "new" (read-text file))))))
