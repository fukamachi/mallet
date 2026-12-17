(defpackage #:mallet/core/rules/no-eval
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*no-eval-rules*))
(in-package #:mallet/core/rules/no-eval)

(defparameter *no-eval-rules*
  (read-rules
   "(define-rule no-eval
      (:function-reference cl:eval)
      (:severity :warning)
      (:message \"Avoid using cl:eval?via at runtime for safety\"))"))
