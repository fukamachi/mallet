(defpackage #:mallet/core/rules/text
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*text-rules*))
(in-package #:mallet/core/rules/text)

(defun line-diagnostics (source check-line)
  (loop for start = 0 then (1+ end)
        while (< start (length source))
        for end = (or (position #\Newline source :start start) (length source))
        for finding = (funcall check-line start end)
        when finding collect finding))

(defun horizontal-space-p (char)
  (member char '(#\Space #\Tab)))

(defun finding (rule offset message &key reported-line)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start offset :end offset
                        :reported-line reported-line))

(defun trailing-whitespace (rule source)
  (line-diagnostics
   source
   (lambda (start end)
     (when (and (< start end) (horizontal-space-p (char source (1- end))))
       (let ((last-content (position-if-not #'horizontal-space-p source
                                            :start start :end end :from-end t)))
         (finding rule (if last-content (1+ last-content) start)
                  "Line has trailing whitespace"))))))

(defun no-tabs (rule source)
  (line-diagnostics
   source
   (lambda (start end)
     (let ((tab (position #\Tab source :start start :end end)))
       (when tab
         (finding rule tab "Tab character found (use spaces instead)"))))))

(defun missing-final-newline (rule source)
  (let ((end (length source)))
    (when (and (plusp end) (char/= #\Newline (char source (1- end))))
      (list (finding rule end "File must end with a newline"
                     :reported-line (count #\Newline source))))))

(defun line-length (rule source)
  (let ((max (rule:rule-option rule :max)))
    (line-diagnostics
     source
     (lambda (start end)
       (let ((length (- end start)))
         (when (< max length)
           (finding rule start (format nil "Line exceeds maximum length of ~A (~A characters)"
                                       max length))))))))

(defun consecutive-blank-lines (rule source)
  (let ((max (rule:rule-option rule :max))
        (blank-count 0)
        (excess-start nil))
    (line-diagnostics
     source
     (lambda (start end)
       (cond
         ((position-if-not #'horizontal-space-p source :start start :end end)
          (prog1 (when excess-start
                   (finding rule excess-start
                            (format nil "More than ~A consecutive blank lines" max)))
            (setf blank-count 0 excess-start nil)))
         ((= (incf blank-count) (1+ max))
          (setf excess-start start)
          nil))))))

(defparameter *text-rules*
  (list (rule:make-text-rule "trailing-whitespace" :warning #'trailing-whitespace)
        (rule:make-text-rule "no-tabs" :warning #'no-tabs)
        (rule:make-text-rule "missing-final-newline" :warning #'missing-final-newline)
        (rule:make-text-rule "line-length" :info #'line-length :options '((:max (integer 1) 100)))
        (rule:make-text-rule "consecutive-blank-lines" :info #'consecutive-blank-lines
                             :options '((:max (integer 1) 2)))))
