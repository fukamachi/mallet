(in-package #:cl-user)

(defun rebind (x)
  (let* ((** x)
         (- 1))
    (list ** -)))

(defun plain (x)
  (let* ((a x)
         (b 1))
    (list a b)))
