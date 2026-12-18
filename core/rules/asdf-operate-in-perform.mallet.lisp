(define-rule asdf-operate-in-perform
  (:function-reference asdf:operate asdf:oos asdf:load-system asdf:test-system
                       asdf:clear-system asdf:require-system asdf:make asdf:compile-system)
  (:category :suspicious)
  (:severity :warning)
  (:files "*.asd")
  (:inside (asdf:defsystem _ _* :perform (:and ?inside (_ _ . _)) . _))
  (:at ?reference)
  (:message "Do not call ?reference inside :perform; use symbol-call instead"))

(define-rule asdf-operate-in-perform
  (:function-reference asdf:operate asdf:oos asdf:load-system asdf:test-system
                       asdf:clear-system asdf:require-system asdf:make asdf:compile-system)
  (:category :suspicious)
  (:severity :warning)
  (:files "*.asd")
  (:inside ((:kind :keyword) _ _* :perform (:and ?inside (_ _ . _)) . _))
  (:at ?reference)
  (:message "Do not call ?reference inside :perform; use symbol-call instead"))
