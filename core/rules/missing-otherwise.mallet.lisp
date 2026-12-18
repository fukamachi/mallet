(define-rule missing-otherwise
  (:match (cl:case _ _* (cl:t . _) _*))
  (:category :style)
  (:severity :warning)
  (:message "Use 'otherwise' instead of 't' in 'case'"))

(define-rule missing-otherwise
  (:match (cl:case _ (:none (:or (cl:otherwise . _) (cl:t . _)))))
  (:category :style)
  (:severity :warning)
  (:message "'case' should have 'otherwise' clause"))

(define-rule missing-otherwise
  (:match (cl:typecase _ _* (cl:t . _) _*))
  (:category :style)
  (:severity :warning)
  (:message "Use 'otherwise' instead of 't' in 'typecase'"))

(define-rule missing-otherwise
  (:match (cl:typecase _ (:none (:or (cl:otherwise . _) (cl:t . _)))))
  (:category :style)
  (:severity :warning)
  (:message "'typecase' should have 'otherwise' clause"))
