(defpackage #:mallet/core/rules/missing-otherwise
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*missing-otherwise-rules*))
(in-package #:mallet/core/rules/missing-otherwise)

(defparameter *missing-otherwise-rules*
  (read-rules
   "(define-rule missing-otherwise
      (:match (cl:case _ _* (cl:t . _) _*))
      (:severity :warning)
      (:message \"Use 'otherwise' instead of 't' in 'case'\"))
    (define-rule missing-otherwise
      (:match (cl:case _ (:none (:or (cl:otherwise . _) (cl:t . _)))))
      (:severity :warning)
      (:message \"'case' should have 'otherwise' clause\"))
    (define-rule missing-otherwise
      (:match (cl:typecase _ _* (cl:t . _) _*))
      (:severity :warning)
      (:message \"Use 'otherwise' instead of 't' in 'typecase'\"))
    (define-rule missing-otherwise
      (:match (cl:typecase _ (:none (:or (cl:otherwise . _) (cl:t . _)))))
      (:severity :warning)
      (:message \"'typecase' should have 'otherwise' clause\"))"))
