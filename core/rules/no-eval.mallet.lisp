(define-rule no-eval
  (:function-reference cl:eval)
  (:category :suspicious)
  (:severity :warning)
  (:message "Avoid using cl:eval?via at runtime for safety"))
