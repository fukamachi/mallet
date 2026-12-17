(defpackage #:mallet/core/analysis/cl-shapes
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:shape #:mallet/core/analysis/shape))
  (:export #:form-roles #:part-roles))
(in-package #:mallet/core/analysis/cl-shapes)

(defparameter *form-shapes*
  '(("LET" (:bindings))
    ("LET*" (:bindings))
    ("DO" (:do-bindings :do-termination))
    ("DO*" (:do-bindings :do-termination))
    ("DOLIST" (:iteration))
    ("DOTIMES" (:iteration))
    ("SYMBOL-MACROLET" (:bindings))
    ("MULTIPLE-VALUE-BIND" (:part))
    ("DESTRUCTURING-BIND" (:destructuring-lambda))
    ("WITH-SLOTS" (:part))
    ("WITH-ACCESSORS" (:part))
    ("WITH-OPEN-FILE" (:file-binding))
    ("FLET" (:function-definitions))
    ("LABELS" (:function-definitions))
    ("MACROLET" (:macro-definitions))
    ("LAMBDA" (:lambda-list))
    ("DEFUN" (:form :lambda-list))
    ("DEFMACRO" (:form :destructuring-lambda))
    ("DEFINE-COMPILER-MACRO" (:form :destructuring-lambda))
    ("COND" () :cond-clause)
    ("CASE" (:form) :key-clause)
    ("CCASE" (:form) :key-clause)
    ("ECASE" (:form) :key-clause)
    ("TYPECASE" (:form) :key-clause)
    ("CTYPECASE" (:form) :key-clause)
    ("ETYPECASE" (:form) :key-clause)
    ("HANDLER-CASE" (:form) :handler-clause)
    ("RESTART-CASE" (:form) :restart-clause)
    ("HANDLER-BIND" (:handler-clauses))
    ("DEFCLASS" (:form :part :slot-specs) :class-option)
    ("DEFINE-CONDITION" (:form :part :slot-specs) :condition-option)))

(defparameter *part-shapes*
  '((:bindings () :binding)
    (:binding (:part :form) :part)
    (:do-bindings () :do-binding)
    (:do-binding (:part :form :form) :part)
    (:do-termination () :form)
    (:iteration (:part :form :form) :part)
    (:file-binding (:part) :form)
    (:function-definitions () :function-definition)
    (:function-definition (:part :lambda-list) :form)
    (:macro-definitions () :macro-definition)
    (:macro-definition (:part :destructuring-lambda) :form)
    (:method-parameter (:part :specializer) :part)
    (:parameter (:part :form) :part)
    (:destructuring-parameter (:destructuring-lambda :form) :part)
    (:destructuring-key (:key-name :form) :part)
    (:key-name (:part :destructuring-lambda) :part)
    (:cond-clause () :form)
    (:key-clause (:data) :form)
    (:handler-clauses () :handler-binding)
    (:handler-binding (:part :form) :part)
    (:slot-specs () :slot-spec)
    (:struct-name (:part) :struct-option)
    (:struct-slot (:part :form) :part)))

(defun cl-head-p (resolver node name)
  (and node (eq :yes (resolve:names-symbol-p resolver node '("COMMON-LISP") name))))

(defun method-roles (resolver arguments)
  (loop with lambda-list-p = nil
        for group in arguments
        for operand = (shape:operand-node (first group))
        collect (cond
                  ((and (not lambda-list-p) operand
                        (or (eq (node:node-kind operand) :list)
                            (cl-head-p resolver operand "NIL")))
                   (setf lambda-list-p t)
                   :method-lambda)
                  (t :form))))

(defun struct-roles (arguments)
  (let ((first-slot (shape:operand-node (first (second arguments)))))
    (shape:positional-roles arguments
                            (if (and first-slot (eq (node:node-kind first-slot) :string))
                                '(:struct-name :form)
                                '(:struct-name))
                            :struct-slot)))

(defun keyword-option-p (group names)
  (let ((node (shape:operand-node (first group))))
    (and node (eq (node:node-kind node) :symbol)
         (or (eq (node:node-marker node) :keyword)
             (shape:package-prefix-p node "KEYWORD"))
         (member (node:node-name node) names :test #'equal))))

(defun generic-roles (arguments)
  (list* :form :lambda-list
         (loop for option in (cddr arguments)
               for node = (first option)
               collect (if (and (eq (node:node-kind node) :list)
                                (keyword-option-p (node:node-children node) '("METHOD")))
                           :inline-method
                           :form))))

(defun form-roles (resolver groups)
  (check-type groups list)
  (let* ((head (first (first groups)))
         (name (when head (node:node-name head)))
         (entry (assoc name *form-shapes* :test #'equal))
         (arguments (rest groups)))
    (cons :form
          (cond
            ((and (equal name "DEFGENERIC") (cl-head-p resolver head name))
             (generic-roles arguments))
            ((and entry (cl-head-p resolver head name))
             (shape:positional-roles arguments (second entry) (or (third entry) :form)))
            ((and (equal name "DEFSTRUCT") (cl-head-p resolver head name))
             (struct-roles arguments))
            ((and (equal name "DEFMETHOD") (cl-head-p resolver head name))
             (cons :form (method-roles resolver (rest arguments))))
            (t (shape:positional-roles arguments nil :form))))))

(defun lambda-roles (groups kind)
  (let ((destructuring-p (eq kind :destructuring-lambda))
        (mode :required)
        (next-role nil))
    (loop for group in groups
          for name = (shape:operand-name group)
          collect (cond
                    (next-role
                     (prog1 next-role
                       (setf next-role nil)))
                    ((member name '("&OPTIONAL" "&KEY" "&AUX") :test #'equal)
                     (setf mode (if (equal name "&KEY") :key :defaulted))
                     :part)
                    ((member name '("&REST" "&BODY" "&WHOLE" "&ENVIRONMENT") :test #'equal)
                     (setf next-role (if (and destructuring-p (not (equal name "&ENVIRONMENT")))
                                         :destructuring-lambda
                                         :part))
                     :part)
                    ((equal name "&ALLOW-OTHER-KEYS") :part)
                    ((eq mode :required)
                     (case kind
                       (:method-lambda :method-parameter)
                       (:destructuring-lambda :destructuring-lambda)
                       (otherwise :part)))
                    ((and destructuring-p (eq mode :key)) :destructuring-key)
                    (destructuring-p :destructuring-parameter)
                    (t :parameter)))))

(defun pair-roles (groups value-role)
  (loop for (key value) on groups by #'cddr
        collect :part
        when value collect (funcall value-role key)))

(defun class-option-roles (groups condition-p)
  (cons :part
        (cond
          ((keyword-option-p (first groups) '("DEFAULT-INITARGS"))
           (pair-roles (rest groups) (constantly :form)))
          ((and condition-p (keyword-option-p (first groups) '("REPORT")))
           (shape:positional-roles (rest groups) '(:form) :part))
          (t (shape:positional-roles (rest groups) nil :part)))))

(defun restart-roles (groups)
  (list* :data :lambda-list
         (loop while (keyword-option-p (first groups) '("REPORT" "INTERACTIVE" "TEST"))
               collect :part into roles
               do (pop groups)
               when groups collect :form into roles and do (pop groups)
               finally (return (nconc roles (shape:positional-roles groups nil :form))))))

(defun part-roles (resolver role groups)
  (check-type role keyword)
  (check-type groups list)
  (let ((entry (assoc role *part-shapes*)))
    (case role
      ((:lambda-list :destructuring-lambda :method-lambda) (lambda-roles groups role))
      (:specializer
       (shape:positional-roles groups
                               (when (cl-head-p resolver (first (first groups)) "EQL")
                                 '(:part :form))
                               :part))
      (:slot-spec
       (cons :part (pair-roles (rest groups)
                               (lambda (key)
                                 (if (keyword-option-p key '("INITFORM")) :form :part)))))
      (:class-option (class-option-roles groups nil))
      (:condition-option (class-option-roles groups t))
      (:struct-option
       (shape:positional-roles groups '(:part :part)
                               (if (keyword-option-p (first groups) '("INCLUDE"))
                                   :struct-slot
                                   :part)))
      (:handler-clause
       (shape:positional-roles groups
                               (if (keyword-option-p (first groups) '("NO-ERROR"))
                                   '(:part :lambda-list)
                                   '(:data :part))
                               :form))
      (:inline-method (cons :part (method-roles resolver (rest groups))))
      (:restart-clause (restart-roles (cddr groups)))
      (otherwise (shape:positional-roles groups (second entry) (or (third entry) :part))))))
