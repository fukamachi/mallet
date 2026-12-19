(defpackage #:mallet/core/syntax/trivia
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text))
  (:export #:whitespace-p #:block-comment-end #:line-comment-end #:line-comment-marker
           #:comment-placement #:escaped-text-end #:raw-package-marker #:preserved-token-name))
(in-package #:mallet/core/syntax/trivia)

(defun whitespace-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun block-comment-end (text delimiter limit)
  (loop with depth = 1
        for position from (1+ delimiter) below (1- limit)
        for char = (char text position)
        for next = (char text (1+ position))
        do (cond
             ((and (char= char #\#) (char= next #\|))
              (incf depth)
              (incf position))
             ((and (char= char #\|) (char= next #\#))
              (decf depth)
              (incf position)
              (when (zerop depth)
                (return (1+ position)))))))

(defun line-comment-end (text start)
  (let ((newline (position #\Newline text :start start)))
    (cond
      ((null newline) (length text))
      ((char= (char text (1- newline)) #\Return) (1- newline))
      (t newline))))

(defun line-comment-marker (text start end)
  (- (or (position-if-not (lambda (char) (char= char #\;)) text :start start :end end)
         end)
     start))

(defun comment-placement (source start)
  (let ((column (nth-value 1 (text:offset-line-column source start))))
    (if (position-if-not #'whitespace-p (text:source-text source)
                         :start (- start column) :end start)
        :trailing
        :own-line)))


(defun escaped-text-end (text start end delimiter)
  (loop for index from (1+ start) below end
        for char = (char text index)
        do (cond
             ((char= char #\\) (incf index))
             ((char= char delimiter) (return (values (1+ index) t))))
        finally (return end)))

(defun raw-package-marker (text start end)
  (loop with escaped = nil
        for index from start below end
        for char = (char text index)
        do (case char
             (#\\ (incf index))
             (#\| (setf escaped (not escaped)))
             (#\: (unless escaped (return index))))))

(defun preserved-token-name (text &optional (start 0) (end (length text)))
  (with-output-to-string (out)
    (loop for index from start below end
          for char = (char text index)
          do (case char
               (#\\
                (incf index)
                (when (< index end)
                  (write-char (char text index) out)))
               (#\|)
               (otherwise (write-char char out))))))
