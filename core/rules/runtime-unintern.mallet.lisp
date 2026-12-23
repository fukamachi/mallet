(define-rule runtime-unintern
  (:function-reference cl:unintern)
  (:category :suspicious)
  (:severity :warning)
  (:message "Avoid calling cl:unintern?via at runtime")
  (:not-inside (:or (cl:defmacro . _) (cl:eval-when ((:none (:or :execute cl:eval))) . _))))
