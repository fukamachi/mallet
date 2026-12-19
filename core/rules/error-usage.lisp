(defpackage #:mallet/core/rules/error-usage
  (:use #:cl)
  (:local-nicknames (#:walk #:mallet/core/rules/form-walk)
                    (#:rule #:mallet/rule))
  (:export #:*error-rules* #:cl-error-call-p))
(in-package #:mallet/core/rules/error-usage)

(defparameter *cl-condition-names*
  '("CONDITION" "SERIOUS-CONDITION" "ERROR" "WARNING" "SIMPLE-CONDITION"
    "SIMPLE-ERROR" "SIMPLE-WARNING" "SIMPLE-TYPE-ERROR"
    "PROGRAM-ERROR" "CONTROL-ERROR" "PACKAGE-ERROR" "TYPE-ERROR"
    "CELL-ERROR" "UNBOUND-VARIABLE" "UNDEFINED-FUNCTION"
    "ARITHMETIC-ERROR" "DIVISION-BY-ZERO" "FLOATING-POINT-OVERFLOW"
    "FLOATING-POINT-UNDERFLOW" "FLOATING-POINT-INEXACT" "FLOATING-POINT-INVALID-OPERATION"
    "STREAM-ERROR" "END-OF-FILE" "FILE-ERROR" "READER-ERROR"
    "PARSE-ERROR" "PRINT-NOT-READABLE" "STORAGE-CONDITION" "STYLE-WARNING"))

(defun cl-symbol-p (node unqualified-names)
  (let* ((spelling (walk:symbol-spelling node))
         (colon (when spelling (position #\: spelling :from-end t))))
    (when spelling
      (case (rule:node-marker node)
        (:none (and (null colon)
                    (member spelling unqualified-names :test #'string-equal)))
        ((:internal :external :uninterned)
         (when colon
           (let ((separator (if (eq :internal (rule:node-marker node))
                                (search "::" spelling)
                                colon)))
             (when (or (= separator colon) (= (1+ separator) colon))
               (member (subseq spelling 0 separator) '("CL" "COMMON-LISP")
                       :test #'string-equal)))))))))

(defun cl-error-call-p (head)
  (and (string-equal "ERROR" (walk:base-name head))
       (cl-symbol-p head '("ERROR"))))

(defun quoted-operand (node)
  (case (rule:node-kind node)
    (:quote (first (rule:node-children node)))
    (:list (let ((parts (walk:form-elements node)))
             (when (walk:operator-p (first parts) "QUOTE") (second parts))))))

(defun non-custom-condition-p (node)
  (or (case (rule:node-kind node)
        (:string t)
        (:symbol (and (eq :uninterned (rule:node-marker node))
                      (not (find #\: (walk:symbol-spelling node))))))
      (cl-symbol-p (quoted-operand node) *cl-condition-names*)))

(defun error-without-custom-condition (rule root comment-ends)
  (let ((findings nil))
    (walk:walk-forms
     root
     (lambda (form parts)
       (destructuring-bind (&optional head argument &rest rest) parts
         (declare (ignore rest))
         (when (and argument
                    (cl-error-call-p head)
                    (non-custom-condition-p argument))
           (push (walk:finding
                  rule (walk:form-location form)
                  "Define a custom condition type instead of using (error \"string\") or a built-in CL condition")
                 findings))))
     comment-ends :skip-head-form t)
    (nreverse findings)))

(defparameter *error-rules*
  (list (walk:make-form-rule "error-without-custom-condition" :warning :practice
                            #'error-without-custom-condition)))
