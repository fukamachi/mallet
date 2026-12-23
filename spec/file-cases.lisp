(defpackage #:mallet/spec/file-cases
  (:use #:cl)
  (:export #:do-file-cases #:source-marks #:call-timed #:*case-times* #:print-slowest-cases))
(in-package #:mallet/spec/file-cases)

(defvar *case-times* nil)

(defun call-timed (name thunk)
  (check-type name string)
  (check-type thunk function)
  (let ((start (get-internal-real-time)))
    (unwind-protect (funcall thunk)
      (when *case-times*
        (incf (gethash name *case-times* 0) (- (get-internal-real-time) start))))))

(defun print-slowest-cases ()
  (let* ((entries (loop for name being the hash-keys of *case-times* using (hash-value ticks)
                        collect (cons name ticks)))
         (ordered (stable-sort (sort entries #'string< :key #'car) #'<
                               :key (lambda (entry) (- (cdr entry))))))
    (format t "~&Slowest spec cases (~D total):~%" (length ordered))
    (loop for (name . ticks) in ordered
          repeat 10
          do (format t "  ~D ms ~A~%" (floor (* ticks 1000) internal-time-units-per-second) name))))

(defun call-with-file-cases (directory pattern function)
  (let ((files (directory pattern)))
    (if files
        (let* ((root (truename directory))
               (repository (truename (asdf:system-source-directory "mallet/spec")))
               (cases (loop for file in files
                            collect (cons (enough-namestring file root) file))))
          (dolist (case (sort cases #'string< :key #'car))
            (rove:testing (car case)
              (call-timed (enough-namestring (cdr case) repository)
                          (lambda () (funcall function (cdr case)))))))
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
