(define-rule runtime-intern
  (:function-reference cl:intern uiop:intern* alexandria:symbolicate
                       alexandria:format-symbol alexandria:make-keyword)
  (:category :suspicious)
  (:severity :warning)
  (:message "Avoid using ?listed?via at runtime")
  (:not-inside (:or (cl:defmacro . _) (cl:eval-when ((:none (:or :execute cl:eval))) . _))))
