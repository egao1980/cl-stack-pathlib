(in-package #:cl-stack-pathlib/tests)

;;; #35 SYMLINK-P on the local filesystem answers without signalling: a
;;; symlink (unix) or junction (Windows, a reparse point) is a link; a plain
;;; file or directory is not.

(defun %native-link-name (path)
  (let ((s (string-right-trim "/\\" (as-namestring path))))
    (if (uiop:os-windows-p) (substitute #\\ #\/ s) s)))

(defun %make-local-link (link target)
  "LINK → TARGET (a directory): a junction on Windows (no privilege needed),
else a symlink."
  (if (uiop:os-windows-p)
      (uiop:run-program (list "cmd" "/c" "mklink" "/J" (%native-link-name link) (%native-link-name target))
                        :output nil :error-output :interactive)
      (create-symlink link target)))

(defun %remove-local-link (link)
  (when (uiop:os-windows-p)
    (uiop:run-program (list "cmd" "/c" "rmdir" (%native-link-name link))
                      :output nil :error-output nil :ignore-error-status t)))

(deftest local-symlink-p-portable
  (with-backend (root :local)
    (make-tree root '(("f.txt" "abc") "d/"))
    (let ((link (join root "j")))
      (%make-local-link link (join root "d"))
      (unwind-protect
           (progn
             (ok (not (symlink-p (join root "f.txt"))) "a file is not a link")
             (ok (not (symlink-p (join root "d"))) "a directory is not a link")
             (ok (not (symlink-p (join root "missing"))) "a missing path is not a link")
             (ok (symlink-p link) "the link (junction on Windows) is a link"))
        (%remove-local-link link)))))

(deftest-parametrize a-name-with-a-nul-is-refused
    ((kind) :ids ("local" "memory") (:local) (:memory))
  "#176: the system calls end a name at a NUL, so f.txt<NUL>.png would be f.txt."
  (with-backend (root kind)
    (make-tree root '(("f.txt" "abc")))
    (let* ((name (format nil "f.txt~a.png" (code-char 0)))
           (text (format nil "~a/~a" (as-posix root) name))
           (pathname (make-pathname :name (format nil "f.txt~a" (code-char 0)) :type "png"
                                    :defaults (path-pathname (join root "f.txt"))))
           (fs (path-filesystem root)))
      (ok (signals (join root name) 'path-error))
      (ok (signals (path text :filesystem fs) 'path-error) "a string")
      (ok (signals (path pathname :filesystem fs) 'path-error) "a pathname")
      (ok (signals (path (format nil "~a/d~a/" (as-posix root) (code-char 0)) :filesystem fs)
                   'path-error)
          "a directory")
      (dolist (operation (list #'fs-exists-p #'fs-read-bytes #'fs-file-identity #'fs-unlink))
        (ok (signals (funcall operation fs pathname) 'path-error) (princ-to-string operation)))
      (ok (equal "abc" (read-text (join root "f.txt")))))))
