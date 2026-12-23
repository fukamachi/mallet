(define-rule wrong-otherwise
  (:match (cl:ecase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:category :correctness)
  (:severity :error)
  (:message "'ecase' should not have 'otherwise' or 't' clause"))

(define-rule wrong-otherwise
  (:match (cl:etypecase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:category :correctness)
  (:severity :error)
  (:message "'etypecase' should not have 'otherwise' or 't' clause"))

(define-rule wrong-otherwise
  (:match (cl:ccase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:category :correctness)
  (:severity :error)
  (:message "'ccase' should not have 'otherwise' or 't' clause"))

(define-rule wrong-otherwise
  (:match (cl:ctypecase _ _* (:or (cl:otherwise . _) (cl:t . _)) _*))
  (:category :correctness)
  (:severity :error)
  (:message "'ctypecase' should not have 'otherwise' or 't' clause"))
