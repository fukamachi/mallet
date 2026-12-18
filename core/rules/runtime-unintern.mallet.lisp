(define-rule runtime-unintern
  (:function-reference cl:unintern)
  (:category :suspicious)
  (:severity :warning)
  (:message "Avoid calling cl:unintern?via at runtime")
  (:not-inside (cl:defmacro . _)))
