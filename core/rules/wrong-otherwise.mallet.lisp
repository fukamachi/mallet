(define-rule wrong-otherwise
  (:match (cl:ecase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:severity :error)
  (:message "'ecase' should not have 'otherwise' or 't' clause"))

(define-rule wrong-otherwise
  (:match (cl:etypecase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:severity :error)
  (:message "'etypecase' should not have 'otherwise' or 't' clause"))
