(define-rule needless-let*
  (:binding :independent-let-star)
  (:category :style)
  (:severity :warning)
  (:dialect :common-lisp)
  (:message "Use 'let' instead of 'let*' when bindings don't depend on each other"))
