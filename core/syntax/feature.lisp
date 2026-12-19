(defpackage #:mallet/core/syntax/feature
  (:use #:cl)
  (:export #:make-symbol-token #:symbol-token #:symbol-token-name
           #:expression-condition #:guard-condition #:condition-possible-p))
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

(defun expression-condition (expression)
  (cond
    ((feature-package-name expression)
     (list :feature (feature-package-name expression) (symbol-token-name expression)))
    ((consp expression)
     (let ((operator (feature-operator (car expression))))
       (when operator
         (loop for tail = (cdr expression) then (cdr tail)
               for condition = (when (consp tail) (expression-condition (car tail)))
               while (consp tail)
               unless condition do (return nil)
               collect condition into operands
               finally (when (and (null tail)
                                  (or (not (eq operator :not))
                                      (and operands (null (rest operands)))))
                         (return (cons operator operands)))))))))

(defun guard-condition (outer condition negated-p)
  (let ((guard (cond
                 ((null condition) :invalid-feature-expression)
                 (negated-p (list :not condition))
                 (t condition))))
    (if outer (list :and outer guard) guard)))

(defun condition-possible-p (condition)
  (check-type condition (or list (eql :invalid-feature-expression)))
  (labels ((satisfy (form expected bindings next)
             (cond
               ((null form) (and expected (funcall next bindings)))
               ((eq form :invalid-feature-expression) nil)
               (t
                (destructuring-bind (operator &rest operands) form
                  (ecase operator
                    (:feature
                     (let ((known (assoc operands bindings :test #'equal)))
                       (cond
                         ((member operands '(("KEYWORD" "NIL") ("COMMON-LISP" "NIL") ("CL" "NIL"))
                                  :test #'equal)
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
