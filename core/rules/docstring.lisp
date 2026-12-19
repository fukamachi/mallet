(defpackage #:mallet/core/rules/docstring
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule)
                    (#:forms #:mallet/core/rules/form-walk))
  (:export #:*docstring-rules*))
(in-package #:mallet/core/rules/docstring)

(defun missing-docstring-finding (rule definition project-index kinds)
  (let ((exported-only (rule:rule-option rule :exported-only)))
    (when (and (member (rule:definition-kind definition) kinds)
               (rule:definition-docstring-required-p definition)
               (not (rule:definition-documented-p definition))
               (or (not exported-only) (rule:definition-exported-p definition project-index)))
      (list (forms:finding rule (forms:form-location (rule:definition-form definition))
                           (format nil "~A~A ~A is missing a docstring"
                                   (if exported-only "Exported " "")
                                   (rule:definition-kind definition)
                                   (rule:definition-name definition)))))))

(defparameter *docstring-rules*
  (loop for (name . kinds) in
        '(("missing-docstring" :defun :defmacro :defgeneric :defclass :deftype :define-condition)
          ("missing-variable-docstring" :defvar :defparameter)
          ("missing-struct-docstring" :defstruct))
        collect (let ((kinds kinds))
                  (rule:make-definition-rule
                   name :info :style
                   (lambda (rule definition project-index)
                     (missing-docstring-finding rule definition project-index kinds))
                   :options '((:exported-only boolean nil :severity :warning))
                   :project-index-option :exported-only))))
