(defpackage #:mallet/core/rules/no-ignore-errors
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*no-ignore-errors-rules*))
(in-package #:mallet/core/rules/no-ignore-errors)

(defparameter *no-ignore-errors-rules*
  (read-rules
   "(define-rule no-ignore-errors
      (:match (cl:ignore-errors . _))
      (:severity :warning)
      (:message \"Avoid using ignore-errors; use handler-case to handle specific conditions\")
      (:not-inside (cl:defmacro . _)))"))
