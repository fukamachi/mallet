(defpackage #:mallet/core/rules/metrics
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule)
                    (#:forms #:mallet/core/rules/form-walk))
  (:export #:*metric-rules*))
(in-package #:mallet/core/rules/metrics)

(defun function-length (rule definition source kinds)
  (let ((length (rule:metric-line-counts definition source kinds nil))
        (max (rule:rule-option rule :max)))
    (when (< max length)
      (format nil "Function '~A' is ~D lines (max: ~D)"
              (rule:definition-name definition) length max))))

(defun comment-ratio (rule definition source kinds)
  (multiple-value-bind (code comments)
      (rule:metric-line-counts definition source kinds (rule:rule-option rule :include-docstrings))
    (let ((total (+ code comments))
          (max (rule:rule-option rule :max)))
      (when (<= (rule:rule-option rule :min-lines) total)
        (let ((ratio (coerce (/ comments total) 'double-float)))
          (when (< max ratio)
            (format nil "Function '~A' has comment ratio of ~,2F (max: ~,2F, ~D comment lines out of ~D non-blank lines)"
                    (rule:definition-name definition) ratio max comments total)))))))

(defun cyclomatic-complexity (rule definition source kinds)
  (declare (ignore source kinds))
  (let ((score (rule:metric-complexity definition (rule:rule-option rule :variant)))
        (max (rule:rule-option rule :max)))
    (when (and score (< max score))
      (format nil "Function '~A' has cyclomatic complexity of ~D (max: ~D)"
              (rule:definition-name definition) score max))))

(defun check-metrics (rule tree check count-lines)
  (rule:map-metric-definitions
   (lambda (definition source kinds)
     (let ((message (funcall check rule definition source kinds)))
       (when message
         (forms:finding rule (rule:definition-form definition) message))))
   tree :count-lines count-lines))

(defun make-metric-rule (name check options &key count-lines)
  (rule:make-tree-rule name :info :metrics nil
                       (lambda (rule tree path)
                         (let ((type (pathname-type (uiop:parse-native-namestring path))))
                           (when (or (null type) (string-equal type "lisp"))
                             (check-metrics rule tree check count-lines))))
                       :options options))

(defparameter *metric-rules*
  (list (make-metric-rule "function-length" #'function-length
                          '((:max (integer 1) 50)) :count-lines t)
        (make-metric-rule "cyclomatic-complexity" #'cyclomatic-complexity
                          '((:max (integer 1) 15) (:variant (member :standard :modified) :modified)))
        (make-metric-rule "comment-ratio" #'comment-ratio
                          '((:max real 0.5d0) (:min-lines (integer 1) 5)
                            (:include-docstrings boolean nil)) :count-lines t)))
