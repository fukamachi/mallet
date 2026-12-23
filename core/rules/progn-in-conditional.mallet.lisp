;; mallet:suppress :redundant-progn -- The rule pattern matches this exact PROGN syntax.
(define-rule progn-in-conditional
  ;; mallet:suppress progn-in-conditional -- The pattern describes the form this rule flags.
  (:match (cl:if _ (cl:progn . _) . _)
          (cl:if _ _ (cl:progn . _)))
  (:dialect :common-lisp :coalton)
  (:category :style)
  (:severity :info)
  (:message "Use 'cond' instead of 'if' with bare 'progn'"))

;; mallet:suppress :redundant-progn -- The rule pattern matches this exact PROGN syntax.
(define-rule progn-in-conditional
  ;; mallet:suppress progn-in-conditional -- The pattern describes the form this rule flags.
  (:match (cl:and _ _* (cl:progn . _)))
  (:dialect :common-lisp :coalton)
  (:category :style)
  (:severity :info)
  (:message "Use 'when' instead of 'and' with bare 'progn'"))

;; mallet:suppress :redundant-progn -- The rule pattern matches this exact PROGN syntax.
(define-rule progn-in-conditional
  ;; mallet:suppress progn-in-conditional -- The pattern describes the form this rule flags.
  (:match (cl:or _ _* (cl:progn . _)))
  (:dialect :common-lisp :coalton)
  (:category :style)
  (:severity :info)
  (:message "Use 'unless' instead of 'or' with bare 'progn'"))
