(defpackage #:mallet/core/rules/redundant-progn
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*redundant-progn-rules*))
(in-package #:mallet/core/rules/redundant-progn)

(defparameter *redundant-progn-rules*
  (read-rules
   "(define-rule redundant-progn
      (:match (cl:progn (:and ?x (:not (:kind :unquote-splicing)))))
      (:dialect :common-lisp :coalton)
      (:severity :warning)
      (:message \"PROGN with a single body form is redundant\"))"))
