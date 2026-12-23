(defpackage #:mallet/core/source/text
  (:use #:cl)
  (:export #:make-source #:source-text #:line-offset #:offset-line-column))
(in-package #:mallet/core/source/text)

(defstruct (source (:constructor %make-source (text line-starts)))
  (text "" :type string :read-only t)
  (line-starts #() :type vector :read-only t))

(defun make-source (text)
  (check-type text string)
  (%make-source text
                (coerce (cons 0 (loop for char across text
                                      for offset from 1
                                      when (char= char #\Newline)
                                        collect offset))
                        'vector)))

(defun offset-line-column (source offset)
  (check-type source source)
  (check-type offset (integer 0))
  (assert (<= offset (length (source-text source))))
  (let* ((starts (source-line-starts source))
         (low 0)
         (high (length starts)))
    (loop while (< (1+ low) high)
          for middle = (floor (+ low high) 2)
          do (if (<= (aref starts middle) offset)
                 (setf low middle)
                 (setf high middle)))
    (values (1+ low) (- offset (aref starts low)))))

(defun line-offset (source line)
  "Return the start offset of the one-based LINE, or NIL outside SOURCE."
  (check-type source source)
  (check-type line (integer 0))
  (let ((starts (source-line-starts source)))
    (when (<= 1 line (length starts))
      (aref starts (1- line)))))
