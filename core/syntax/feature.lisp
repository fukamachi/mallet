(defpackage #:mallet/core/syntax/feature
  (:use #:cl)
  (:export #:make-symbol-token #:symbol-token #:symbol-token-name
           #:expression-condition #:guard-condition))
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
