(defpackage #:mallet/core/rules/missing-else
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*missing-else-rules*))
(in-package #:mallet/core/rules/missing-else)

(defparameter *missing-else-rules*
  (read-rules
   "(define-rule missing-else
      (:match (cl:if _ _))
      (:severity :warning)
      (:message \"Use 'when' or 'unless' instead of 'if' without else clause\"))"))
