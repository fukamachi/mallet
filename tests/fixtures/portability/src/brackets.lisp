(in-package #:cl-user)
(named-readtables:in-readtable :curry-compose-reader-macros)

(defun compose (x)
  (if x (mapcar «list #'car {+ 1} ‹numberp 1+ 1-›» x)))
