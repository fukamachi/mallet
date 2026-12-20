(define-rule unused-variables
  (:binding :unused-variable)
  (:category :cleanliness)
  (:severity :warning)
  (:dialect :common-lisp)
  (:message "Variable '?variable' is unused"))
