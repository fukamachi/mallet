(defpackage #:mallet/spec/file-cases
  (:use #:cl)
  (:export #:do-file-cases))
(in-package #:mallet/spec/file-cases)

(defun call-with-file-cases (directory pattern function)
  (let ((files (directory pattern)))
    (if files
        (let* ((root (truename directory))
               (cases (loop for file in files
                            collect (cons (enough-namestring file root) file))))
          (dolist (case (sort cases #'string< :key #'car))
            (rove:testing (car case)
              (funcall function (cdr case)))))
        (rove:ok files (format nil "No files match ~A" pattern)))))

(defmacro do-file-cases ((file directory pattern) &body body)
  `(call-with-file-cases ,directory ,pattern (lambda (,file) ,@body)))
