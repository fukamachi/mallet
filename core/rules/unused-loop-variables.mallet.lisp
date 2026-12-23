(define-rule unused-loop-variables
  (:binding :unused-loop-variable)
  (:category :cleanliness)
  (:severity :info)
  (:dialect :common-lisp)
  (:message "Variable '?variable' is unused"))
