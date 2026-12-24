(in-package #:cl-stack-pathlib)

;;; One ranked registry of named mechanisms (watch: journal.lisp, clone:
;;; clone.lisp). A registry is a special variable holding a list that is never
;;; modified in place, so a LET binding of it scopes registrations.

(defstruct (%mechanism (:constructor %make-mechanism (name rank probe function &optional tree))
                       (:copier nil) (:predicate nil))
  (name nil :read-only t)          ; keyword
  (rank 0 :read-only t)            ; integer, highest first
  (probe nil :read-only t)         ; AVAILABLE-P: NIL (always) or a function
  (function nil :read-only t)      ; the mechanism's main function
  (tree nil :read-only t))         ; an optional second hook (clone: CLONE-TREE)

(defun %check-mechanism-args (name reserved function rank available-p tree)
  "TYPE-ERROR unless NAME is a keyword outside RESERVED, FUNCTION a function
designator, RANK an integer and AVAILABLE-P and TREE NIL or function designators."
  (unless (and (keywordp name) (not (member name reserved)))
    (error 'type-error :datum name :expected-type `(and keyword (not (member ,@reserved)))))
  (check-type function (and (or function symbol) (not null)))
  (check-type rank integer)
  (check-type available-p (or null function symbol))
  (check-type tree (or null function symbol)))

(defun %find-mechanism (registry name)
  "The %MECHANISM NAME in the registry variable REGISTRY, or NIL."
  (find name (symbol-value registry) :key #'%mechanism-name))

(defun %register-mechanism (registry mechanism)
  "Add MECHANISM to REGISTRY, or replace the one of its name in its place.
SUBSTITUTE and APPEND return a fresh list: an outer LET binding keeps its
value. → the mechanism's name."
  (let ((name (%mechanism-name mechanism)))
    (setf (symbol-value registry)
          (if (%find-mechanism registry name)
              (substitute mechanism name (symbol-value registry) :key #'%mechanism-name)
              (append (symbol-value registry) (list mechanism))))
    name))

(defun %unregister-mechanism (registry name)
  "Remove NAME from REGISTRY. → T when it was there, else NIL."
  (when (%find-mechanism registry name)
    (setf (symbol-value registry) (remove name (symbol-value registry) :key #'%mechanism-name))
    t))

(defun %ranked-mechanisms (registry &optional (keep (constantly t)))
  "The mechanisms of REGISTRY that KEEP accepts, best first (rank, then
registration order). A fresh list: STABLE-SORT never sees the registry."
  (stable-sort (loop for m in (symbol-value registry) when (funcall keep m) collect m) #'> :key #'%mechanism-rank))
