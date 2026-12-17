(defpackage #:mallet/core/rules/runtime-unintern
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*runtime-unintern-rules*))
(in-package #:mallet/core/rules/runtime-unintern)

(defparameter *runtime-unintern-rules*
  (read-rules
   "(define-rule runtime-unintern
      (:function-reference cl:unintern)
      (:severity :warning)
      (:message \"Avoid calling cl:unintern?via at runtime\")
      (:not-inside (cl:defmacro . _)))"))
