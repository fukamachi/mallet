(defpackage #:mallet/core/syntax/feature
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:make-symbol-token #:symbol-token #:symbol-token-name
           #:expression-condition #:evaluable-p #:guard-condition #:condition-possible-p
           #:condition-features #:condition-holds-p))
(in-package #:mallet/core/syntax/feature)

(defstruct (symbol-token (:constructor make-symbol-token (package name)))
  package
  name)

(defun feature-package-name (token)
  (when (symbol-token-p token)
    (let ((package (symbol-token-package token)))
      (case package
        ((:current :keyword) "KEYWORD")
        (otherwise package)))))

(defun feature-operator (token)
  (when (equal (feature-package-name token) "KEYWORD")
    (cdr (assoc (symbol-token-name token) '(("AND" . :and) ("OR" . :or) ("NOT" . :not))
                :test #'string=))))

(defun expression-condition (expression node)
  "Return the condition of the feature EXPRESSION read from NODE.  Each part that
cannot be evaluated stands as a feature named by its source text."
  (let ((operator (when (and (consp expression) (null (cdr (last expression))))
                    (feature-operator (first expression)))))
    (cond
      ((feature-package-name expression)
       (list :feature (feature-package-name expression) (symbol-token-name expression)))
      ((and operator (or (not (eq operator :not)) (= 2 (length expression))))
       (cons operator (mapcar #'expression-condition
                              (rest expression) (rest (node:node-children node)))))
      (t (list :feature :unevaluable (node:node-text node))))))

(defun evaluable-p (condition)
  "Return true when no part of CONDITION comes from an expression that cannot be evaluated."
  (if (eq :feature (first condition))
      (not (eq :unevaluable (second condition)))
      (every #'evaluable-p (rest condition))))

(defun guard-condition (outer condition negated-p)
  (let ((guard (if negated-p (list :not condition) condition)))
    (if outer (list :and outer guard) guard)))

(defun never-feature-p (operands)
  (member operands '(("KEYWORD" "NIL") ("COMMON-LISP" "NIL") ("CL" "NIL")) :test #'equal))

(defun condition-features (condition)
  "The features CONDITION names, each a list of package and name."
  (when (consp condition)
    (destructuring-bind (operator &rest operands) condition
      (if (eq operator :feature)
          (unless (never-feature-p operands) (list operands))
          (reduce (lambda (found operand)
                    (union found (condition-features operand) :test #'equal))
                  operands :initial-value nil)))))

(defun condition-holds-p (condition present)
  "Return true when CONDITION holds with just the features in PRESENT."
  (and (consp condition)
       (destructuring-bind (operator &rest operands) condition
         (flet ((holds (operand) (condition-holds-p operand present)))
           (ecase operator
             (:feature (not (null (member operands present :test #'equal))))
             (:not (not (holds (first operands))))
             (:and (every #'holds operands))
             (:or (some #'holds operands)))))))

(defun condition-possible-p (condition)
  (check-type condition list)
  (labels ((satisfy (form expected bindings next)
             (cond
               ((null form) (and expected (funcall next bindings)))
               (t
                (destructuring-bind (operator &rest operands) form
                  (ecase operator
                    (:feature
                     (let ((known (assoc operands bindings :test #'equal)))
                       (cond
                         ((never-feature-p operands)
                          (and (not expected) (funcall next bindings)))
                         (known
                          (and (eq expected (cdr known)) (funcall next bindings)))
                         (t (funcall next (acons operands expected bindings))))))
                    (:not (satisfy (first operands) (not expected) bindings next))
                    ((:and :or)
                     (if (eq expected (eq operator :and))
                         (satisfy-all operands expected bindings next)
                         (some (lambda (operand) (satisfy operand expected bindings next))
                               operands))))))))
           (satisfy-all (forms expected bindings next)
             (if forms
                 (satisfy (first forms) expected bindings
                          (lambda (updated)
                            (satisfy-all (rest forms) expected updated next)))
                 (funcall next bindings))))
    (satisfy condition t nil (constantly t))))
