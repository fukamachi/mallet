(defpackage #:mallet/spec/file-cases
  (:use #:cl)
  (:export #:do-file-cases #:source-marks))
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

(defun source-marks (source)
  (with-input-from-string (stream source)
    (loop with target-start
          for start = (file-position stream)
          for line = (read-line stream nil)
          while line
          for caret = (position #\^ line)
          when (and caret (position #\; line :end caret)
                    (every (lambda (char) (find char '(#\Space #\Tab #\;)))
                           (subseq line 0 caret)))
            collect (let ((end (or (position #\Space line :start caret) (length line))))
                      (list (string-trim " " (subseq line end))
                            (+ target-start caret) (+ target-start end)))
          else do (setf target-start start))))
