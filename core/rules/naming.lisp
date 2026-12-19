(defpackage #:mallet/core/rules/naming
  (:use #:cl)
  (:local-nicknames (#:walk #:mallet/core/rules/form-walk)
                    (#:rule #:mallet/rule))
  (:export #:*naming-rules*))
(in-package #:mallet/core/rules/naming)

(defun marked-name-p (name marker)
  (and (char= marker (char name 0))
       (char= marker (char name (1- (length name))))))

(defun definition-name (node)
  (case (and node (rule:node-kind node))
    (:list
     (let ((head (first (walk:form-elements node))))
       (unless (and head (eq :string (rule:node-kind head)))
         (or (rule:designator-spelling head) (walk:base-name head) "NIL"))))
    (otherwise (walk:base-name node))))

(defun check-names (rule root comment-ends operators label marker)
  (let ((findings nil))
    (walk:walk-forms
     root
     (lambda (form parts)
       (when (some (lambda (name) (walk:operator-p (first parts) name)) operators)
         (let* ((operand (second parts))
                (name (definition-name operand)))
           (when (and name (plusp (length name))
                      (not (marked-name-p name #\+))
                      (not (and (char= marker #\*) (marked-name-p name #\*))))
             (push (walk:finding
                    rule
                    (if (eq form root) (walk:form-location operand) (walk:form-location root))
                    (format nil "~A '~A' should be named ~C~A~C"
                            label name marker (string-trim (string marker) name) marker))
                   findings)))))
     comment-ends)
    (nreverse findings)))

(defun special-variable-naming (rule root comment-ends)
  (check-names rule root comment-ends '("DEFVAR" "DEFPARAMETER" "DEFGLOBAL") "Special variable" #\*))

(defun constant-naming (rule root comment-ends)
  (check-names rule root comment-ends '("DEFCONSTANT" "DEFINE-CONSTANT") "Constant" #\+))

(defparameter *naming-rules*
  (list (walk:make-form-rule "special-variable-naming" :info :style #'special-variable-naming)
        (walk:make-form-rule "constant-naming" :info :style #'constant-naming)))
