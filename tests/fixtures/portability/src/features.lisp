(in-package #:cl-user)

(defun choose (x)
  (flet ((f () x))
    (let ((#+sbcl a #-sbcl b #'f))
      nil)))

(defun chosen (x)
  (let (#+sbcl (a x) #-sbcl (b x) #-miser (c x) #-clysm (d x))
    nil))
