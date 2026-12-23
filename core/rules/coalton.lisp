(defpackage #:mallet/core/rules/coalton
  (:use #:cl)
  (:local-nicknames (#:walk #:mallet/core/rules/form-walk)
                    (#:rule #:mallet/rule))
  (:export #:*coalton-rules*))
(in-package #:mallet/core/rules/coalton)

(defun missing-declare (rule root comment-ends)
  (declare (ignore comment-ends))
  (loop with declared = (make-hash-table :test #'equalp)
        for form in (rest (walk:form-elements root))
        for parts = (walk:form-elements form)
        for head = (walk:base-name (first parts))
        for operand = (second parts)
        for declaration = (when (string-equal head "DECLARE") (walk:base-name operand))
        for function = (when (string-equal head "DEFINE")
                         (walk:base-name (first (walk:form-elements operand))))
        when declaration do (setf (gethash declaration declared) t)
        when (and function (not (gethash function declared)))
          collect (walk:finding
                   rule (walk:form-location form)
                   (format nil "Function ~A is missing a preceding declare type signature"
                           (string-upcase function)))))

(defun contains-to-boolean-p (node)
  (or (string-equal "TO-BOOLEAN" (walk:base-name node))
      (case (rule:node-kind node)
        (:list (some #'contains-to-boolean-p (walk:form-elements node)))
        (otherwise (when (member (rule:node-kind node) rule:*form-wrapper-kinds*)
                     (some #'contains-to-boolean-p (rule:node-children node)))))))

(defun missing-to-boolean (rule root comment-ends)
  (let ((findings nil))
    (walk:walk-forms
     root
     (lambda (form parts)
       (let ((body (cdddr parts)))
         (when (and (string-equal "LISP" (walk:base-name (first parts)))
                    (string-equal "BOOLEAN" (walk:base-name (second parts)))
                    body
                    (not (and (null (rest body))
                              (member (walk:base-name (first body)) '("TRUE" "FALSE")
                                      :test #'string-equal)))
                    (not (some #'contains-to-boolean-p body)))
           (push (walk:finding rule (walk:form-location form)
                               "Use to-boolean to convert a Lisp boolean to a Coalton Boolean")
                 findings))))
     comment-ends :skip-head-form t)
    (nreverse findings)))

(defparameter *coalton-rules*
  (list (walk:make-form-rule "coalton-missing-declare" :warning :practice #'missing-declare :coalton t)
        (walk:make-form-rule "coalton-missing-to-boolean" :warning :correctness #'missing-to-boolean :coalton t)))
