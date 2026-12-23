(in-package #:portability/shadowing)

;; This IF is not that of COMMON-LISP, which only package.lisp tells.
(defun run (x)
  (if x (eval x)))
