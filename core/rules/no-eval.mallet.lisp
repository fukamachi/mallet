(define-rule no-eval
  (:function-reference cl:eval)
  (:severity :warning)
  (:message "Avoid using cl:eval?via at runtime for safety"))
