(defpackage #:mallet/core/analysis/definition
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:project #:mallet/core/analysis/project)
                    (#:packages #:mallet/core/analysis/package-table))
  (:export #:build-table #:definition-form #:definition-kind #:definition-name
           #:definition-docstring-required-p #:definition-documented-p
           #:definition-exported-p #:build-metric-table #:definition-complexity-p))
(in-package #:mallet/core/analysis/definition)

(defstruct definition
  (form nil :read-only t)
  (kind nil :read-only t)
  (name nil :read-only t)
  (package nil :read-only t)
  (export-name nil :read-only t)
  (docstring-required-p nil :read-only t)
  (documented-p nil :read-only t)
  (complexity-p nil :read-only t))

(defun legacy-string (node)
  (when (and node
             (member (node:node-kind node) '(:string :symbol)))
    (let ((text (packages:designator-spelling node)))
      (if (and (eq :symbol (node:node-kind node))
               (not (eq :uninterned (node:node-marker node)))
               (not (find #\: text)))
          (concatenate 'string ":" text)
          text))))

(defun legacy-name (node)
  (let ((text (legacy-string node)))
    (when text
      (subseq text (1+ (or (position #\: text :from-end t) -1))))))

(defun definition-kind-for-head (head)
  (let ((text (legacy-string head)))
    (when (and text (find #\: text))
      (cdr (assoc (legacy-name head)
                  '(("DEFUN" . :defun) ("DEFMACRO" . :defmacro)
                    ("DEFGENERIC" . :defgeneric) ("DEFCLASS" . :defclass)
                    ("DEFMETHOD" . :defmethod) ("DEFTYPE" . :deftype)
                    ("DEFINE-CONDITION" . :define-condition)
                    ("DEFVAR" . :defvar) ("DEFPARAMETER" . :defparameter)
                    ("DEFSTRUCT" . :defstruct) ("IN-PACKAGE" . :in-package))
                  :test #'string-equal)))))

(defun list-elements (node)
  (when (and node (eq :list (node:node-kind node)))
    (project:legacy-children node)))

(defun declaration-p (node)
  (string-equal "DECLARE" (legacy-name (first (list-elements node)))))

(defun docstring-p (node)
  (and node (eq :string (node:node-kind node))))

(defun documented-body-p (body)
  (let ((forms (member-if-not #'declaration-p body)))
    (and (rest forms) (docstring-p (first forms)))))

(defun documented-options-p (options)
  (loop for option in options
        for (head value) = (list-elements option)
        thereis (and (string-equal "DOCUMENTATION" (legacy-name head))
                     (find #\: (legacy-string head))
                     (docstring-p value))))

(defun documented-p (kind name tail)
  (case kind
    ((:defun :defmacro :deftype) (documented-body-p (rest tail)))
    (:defgeneric (documented-options-p (rest tail)))
    ((:defclass :define-condition) (documented-options-p (cddr tail)))
    ((:defvar :defparameter) (docstring-p (second tail)))
    (:defstruct
     (or (documented-options-p (rest (list-elements name)))
         (docstring-p (first tail))))
    (:defmethod t)))

(defun make-definition-entry (form kind name tail package)
  (let* ((setf-name (and (not (eq kind :defstruct)) (list-elements name)))
         (display (if (eq kind :defstruct)
                      (legacy-name (or (first (list-elements name)) name))
                      (or (legacy-name name)
                          (and setf-name (packages:definition-name name))))))
    (when display
      (make-definition :form form :kind kind :name display
                       :package package
                       :export-name (if setf-name (legacy-name (second setf-name)) display)
                       :docstring-required-p (case kind
                                               (:defmethod nil)
                                               (:deftype (not (null (cddr tail))))
                                               (:defvar (not (null tail)))
                                               (otherwise t))
                       :documented-p (not (null (documented-p kind name tail)))))))

(defun coalton-lisp-forms (form visit)
  (let ((parts (list-elements form)))
    (when (and (string-equal "LISP" (legacy-name (first parts)))
               (find #\: (legacy-string (first parts))))
      (dolist (body (cdddr parts))
        (funcall visit body))))
  (when (member (node:node-kind form) (cons :list node:*form-wrapper-kinds*))
    (dolist (child (project:legacy-children form))
      (coalton-lisp-forms child visit))))

(defun build-table (tree)
  (let ((table (make-hash-table :test #'eq))
        (package nil))
    (flet ((record-definition (form)
             (destructuring-bind (&optional head name &rest tail) (list-elements form)
               (let ((kind (definition-kind-for-head head)))
                 (cond
                   ((eq kind :in-package)
                    (when name (setf package (legacy-name name))))
                   (kind
                    (let ((entry (make-definition-entry form kind name tail package)))
                      (when entry (setf (gethash form table) entry)))))))))
      (dolist (form (project:legacy-children tree))
        (if (string-equal "COALTON-TOPLEVEL" (legacy-name (first (list-elements form))))
            (coalton-lisp-forms form #'record-definition)
            (record-definition form))))
    table))

(defun definition-exported-p (entry project-index)
  (check-type entry definition)
  (let ((package (definition-package entry))
        (name (definition-export-name entry)))
    (and package name (project:exported-symbol-p project-index package name))))

(defun coalton-function-name (parts)
  (and (string-equal "DEFINE" (legacy-name (first parts)))
       (first (list-elements (second parts)))))

(defun build-metric-table (tree)
  "Index the function scopes measured by the metric rules."
  (let ((table (make-hash-table :test #'eq))
        (comment-ends (node:tree-comment-ends tree)))
    (labels ((record (form kind name complexity-p)
               (setf (gethash form table)
                     (make-definition :form form :kind kind :name name
                                      :complexity-p complexity-p)))
             (visit (form complexity-p)
               (case (node:node-kind form)
                 (:list
                  (let* ((parts (list-elements form))
                         (head (legacy-name (first parts)))
                         (kind (definition-kind-for-head (first parts)))
                         (cl-function (member kind '(:defun :defmacro :defmethod :defgeneric)))
                         (coalton-name (coalton-function-name parts)))
                    (unless (or (string-equal head "QUOTE")
                                (node:dotted-list-dot (node:node-children form) comment-ends))
                      (cond
                        (cl-function
                         (record form kind (or (legacy-name (second parts)) "CL:LAMBDA")
                                 (eq complexity-p t)))
                        (coalton-name
                         (record form :coalton-function (string-upcase (legacy-name coalton-name))
                                 (eq complexity-p :coalton))))
                      (cond
                        ((member head '("FLET" "LABELS") :test #'string-equal)
                         (dolist (local (list-elements (second parts)))
                           (let ((binding (list-elements local)))
                             (when binding
                               (record local :local-function
                                       (or (legacy-name (first binding)) "CL:LAMBDA")
                                       (eq complexity-p t)))))
                         (dolist (body (cddr parts)) (visit body complexity-p)))
                        (t
                         (let ((child-complexity
                                 (cond
                                   ((string-equal head "COALTON-TOPLEVEL")
                                    (when (eq complexity-p t) :coalton))
                                   (cl-function nil)
                                   ((eq complexity-p :coalton)
                                    (when coalton-name :coalton))
                                   (t complexity-p))))
                           (dolist (child (rest parts))
                             (visit child child-complexity))))))))
                 ((:bracket :clause :backquote :unquote :unquote-splicing :function)
                  (dolist (child (node:node-children form))
                    (visit child complexity-p))))))
      (dolist (form (project:legacy-children tree))
        (visit form t)))
    table))
