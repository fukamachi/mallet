(define-rule missing-else
  ;; mallet:suppress missing-else -- The pattern describes the form this rule flags.
  (:match (cl:if _ _))
  (:category :style)
  (:severity :warning)
  (:message "Use 'when' or 'unless' instead of 'if' without else clause"))
