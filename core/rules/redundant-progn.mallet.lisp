(define-rule redundant-progn
  ;; mallet:suppress redundant-progn -- The pattern describes the form this rule flags.
  (:match (cl:progn (:and ?x (:not (:kind :unquote-splicing)))))
  (:dialect :common-lisp :coalton)
  (:category :style)
  (:severity :warning)
  (:message "PROGN with a single body form is redundant"))
