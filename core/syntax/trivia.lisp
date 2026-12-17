(defpackage #:mallet/core/syntax/trivia
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text))
  (:export #:whitespace-p #:block-comment-end #:line-comment-end #:line-comment-marker
           #:comment-placement))
(in-package #:mallet/core/syntax/trivia)

(defun whitespace-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun block-comment-end (text start limit)
  (loop with depth = 1
        for position from (+ start 2) below (1- limit)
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
