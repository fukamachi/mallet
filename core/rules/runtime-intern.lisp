(defpackage #:mallet/core/rules/runtime-intern
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*runtime-intern-rules*))
(in-package #:mallet/core/rules/runtime-intern)

(defparameter *runtime-intern-rules*
  (read-rules
   (format nil
           "~{(define-rule runtime-intern
                (:function-reference ~A)
                (:severity :warning)
                (:message \"Avoid using ~A at runtime\")
                (:not-inside (:or (cl:defmacro . _) (cl:eval-when ((:none :execute)) . _))))
             ~}"
           (loop for name in '("cl:intern" "cl:unintern" "uiop:intern*" "alexandria:symbolicate"
                               "alexandria:format-symbol" "alexandria:make-keyword")
                 append (list name name)))))
