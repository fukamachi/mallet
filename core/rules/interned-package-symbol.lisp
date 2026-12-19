(defpackage #:mallet/core/rules/interned-package-symbol
  (:use #:cl)
  (:local-nicknames (#:walk #:mallet/core/rules/form-walk)
                    (#:rule #:mallet/rule))
  (:export #:*interned-package-symbol-rule*))
(in-package #:mallet/core/rules/interned-package-symbol)

(defun symbol-type-description (node)
  (case (rule:node-kind node)
    (:symbol
     (case (rule:node-marker node)
       (:none "bare symbol")
       (:keyword "keyword")
       ((:external :internal) "qualified")))
    (:quote "bare symbol")
    (:string
     (let ((value (rule:node-value node)))
       (cond
         ((uiop:string-prefix-p "CURRENT:" value) "bare symbol")
         ((and (uiop:string-prefix-p ":" value) (not (position #\: value :start 1))) "keyword")
         ((position #\: value :start 1) "qualified"))))
    ((:number :character) "bare symbol")))

(defun check-symbol (rule node context)
  (when node
    (let ((type (symbol-type-description node)))
      (when type
        (let* ((location (walk:form-location node))
               (spelling (rule:node-text location))
               (name (or (walk:base-name node)
                         (walk:base-name (first (walk:form-elements node)))
                         (case (rule:node-kind node)
                           (:quote "QUOTE")
                           (otherwise (princ-to-string (rule:node-value node)))))))
          (list (walk:finding rule location
                              (format nil "Use uninterned symbol #:~A instead of ~A (~A) in ~A"
                                      (string-upcase name)
                                      (subseq spelling 0 (position #\Newline spelling))
                                      type context))))))))

(defun clause-operands (clause)
  (let* ((parts (walk:form-elements clause))
         (head (first parts))
         (name (when (and head (eq :symbol (rule:node-kind head))
                          (eq :keyword (rule:node-marker head)))
                 (walk:symbol-spelling head))))
    (values
     (cond
       ((string-equal name ":local-nicknames")
        (loop for pair in (rest parts)
              for operands = (walk:form-elements pair)
              when (= 2 (length operands)) append operands))
       ((member name '(":use" ":export" ":shadow" ":intern" ":nicknames" ":import-from"
                       ":shadowing-import-from" ":mix" ":reexport" ":use-reexport"
                       ":unintern" ":recycle") :test #'string-equal)
        (rest parts)))
     (if (member name '(":use" ":export" ":shadow" ":intern" ":nicknames" ":local-nicknames")
                 :test #'string-equal)
         (string-downcase name)
         name))))

(defun defpackage-interned-symbol (rule form comment-ends)
  (declare (ignore comment-ends))
  (let* ((parts (walk:form-elements form))
         (head (first parts)))
    (cond
      ((walk:operator-p head "IN-PACKAGE")
       (check-symbol rule (second parts) "in-package"))
      ((or (walk:operator-p head "DEFPACKAGE") (walk:operator-p head "DEFINE-PACKAGE"))
       (append (check-symbol rule (second parts) "defpackage")
               (loop for clause in (cddr parts)
                     append (multiple-value-bind (operands name) (clause-operands clause)
                              (when operands
                                (let ((context (format nil "~A clause" name)))
                                  (loop for operand in operands
                                        append (check-symbol rule operand context)))))))))))

(defparameter *interned-package-symbol-rule*
  (walk:make-form-rule "defpackage-interned-symbol" :info :style #'defpackage-interned-symbol))
