(defpackage #:portability/rules
  (:use #:cl))
(in-package #:portability/rules)

(defun greet (name)
  (let ((unused 1))
    (if name
        (format t "Hello, ~A~%" name))))

(defun run (form)
  (ignore-errors (eval form))
  (intern "NAME"))

(defun choose (x)
  (case x
    (1 :one)
    (otherwise :other)
    (2 :two)))

;; mallet:suppress no-eval -- No report below, so this one is stale.
(defun ratio ()
  (progn 1.5))
