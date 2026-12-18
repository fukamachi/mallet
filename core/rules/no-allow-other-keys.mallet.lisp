(define-rule no-allow-other-keys
  (:lambda-list ("&allow-other-keys"))
  (:category :practice)
  (:severity :warning)
  (:message "Lambda list in ?context uses &allow-other-keys, which silently ignores unknown keyword arguments"))
