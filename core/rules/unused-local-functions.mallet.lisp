(define-rule unused-local-functions
  (:binding :unused-local-function)
  (:category :cleanliness)
  (:severity :warning)
  (:dialect :common-lisp)
  (:message "Local function '?function' is unused"))
