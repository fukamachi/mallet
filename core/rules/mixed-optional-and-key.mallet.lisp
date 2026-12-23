(define-rule mixed-optional-and-key
  (:lambda-list ("&optional" "&key") :including-destructuring)
  (:category :correctness)
  (:severity :error)
  (:message "Lambda list in ?context mixes &optional and &key (confusing and problematic)"))
