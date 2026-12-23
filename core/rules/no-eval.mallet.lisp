(define-rule no-eval
  (:function-reference cl:eval)
  (:category :suspicious)
  (:severity :warning)
  (:message "Avoid using cl:eval?via at runtime for safety")
  (:not-inside (:or (cl:defmacro . _) (cl:eval-when ((:none (:or :execute cl:eval))) . _))))
