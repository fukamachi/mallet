(defpackage #:mallet/core/rules/progn-in-conditional
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*progn-in-conditional-rules*))
(in-package #:mallet/core/rules/progn-in-conditional)

(defparameter *progn-in-conditional-rules*
  (read-rules
   "(define-rule progn-in-conditional
      (:match (cl:if _ (cl:progn . _) . _)
              (cl:if _ _ (cl:progn . _)))
      (:dialect :common-lisp :coalton)
      (:severity :info)
      (:message \"Use 'cond' instead of 'if' with bare 'progn'\"))
    (define-rule progn-in-conditional
      (:match (cl:and _ _* (cl:progn . _)))
      (:dialect :common-lisp :coalton)
      (:severity :info)
      (:message \"Use 'when' instead of 'and' with bare 'progn'\"))
    (define-rule progn-in-conditional
      (:match (cl:or _ _* (cl:progn . _)))
      (:dialect :common-lisp :coalton)
      (:severity :info)
      (:message \"Use 'unless' instead of 'or' with bare 'progn'\"))"))
