;; mallet:suppress :no-ignore-errors -- The rule pattern matches IGNORE-ERRORS calls.
(define-rule no-ignore-errors
  (:match (cl:ignore-errors . _))
  (:category :practice)
  (:severity :warning)
  (:message "Avoid using ignore-errors; use handler-case to handle specific conditions")
  (:not-inside (:or (cl:defmacro . _) (cl:eval-when ((:none (:or :execute cl:eval))) . _))))
