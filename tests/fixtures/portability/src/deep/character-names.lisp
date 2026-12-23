(in-package #:cl-user)

(defun arrow (x)
  (if x (list #\RIGHTWARDS_DOUBLE_ARROW #\LATIN_SMALL_LETTER_E_WITH_ACUTE #\Space)))

(defun after (form)
  (eval form))
