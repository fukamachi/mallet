(defpackage #:mallet/core/engine/suppression
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule))
  (:import-from #:mallet/rule #:canonical-rule-name)
  (:export #:apply-form-suppressions #:suppression #:suppression-kind
           #:suppression-start #:suppression-end #:suppression-rules
           #:suppression-reason #:suppression-used-p))
(in-package #:mallet/core/engine/suppression)

(defstruct suppression
  kind start end rules reason targets used-p)

(defstruct target
  start end rules)

(defun active-operand (form)
  (loop while (and form (eq (node:node-kind form) :feature))
        when (char= (char (node:node-text form) 1) #\-)
          do (return-from active-operand nil)
        do (setf form (second (node:node-children form)))
        finally (return form)))

(defun active-forms (forms)
  (if (find :feature forms :key #'node:node-kind)
      (loop for form in forms for operand = (active-operand form)
            when operand collect operand)
      forms))

(defun list-operator (form)
  (when (eq (node:node-kind form) :list)
    (first (node:node-children form))))

(defun directive-kind (form)
  (let ((head (list-operator form)))
    (when (and head (shape:package-prefix-p head "MALLET"))
      (cdr (assoc (node:node-name head)
                  '(("SUPPRESS-NEXT" . :next) ("DISABLE" . :disable) ("ENABLE" . :enable)
                    ("SUPPRESS-FUNCTION" . :function) ("SUPPRESS" . :scope))
                  :test #'string-equal)))))

(defun declaim-directives (form)
  (let ((head (list-operator form)))
    (when (and head (equal (node:node-name head) "DECLAIM")
               (or (eq (node:node-marker head) :none)
                   (shape:package-prefix-p head "CL")
                   (shape:package-prefix-p head "CURRENT")))
      (remove-if-not (lambda (declaration)
                       (member (directive-kind declaration) '(:next :disable :enable :function)))
                     (active-forms (rest (node:node-children form)))))))

(defun legacy-rule-name (operand scope-p)
  (let ((name (case (node:node-kind operand)
                (:string (node:node-value operand))
                (:symbol
                 (when (or scope-p (member (node:node-marker operand) '(:keyword :uninterned)))
                   (node:node-name operand))))))
    (when name
      (let* ((colon (if scope-p (position #\: name :from-end t)
                        (when (and (plusp (length name)) (char= (char name 0) #\:)) 0)))
             (plain (string-downcase (subseq name (if colon (1+ colon) 0)))))
        (if scope-p plain (canonical-rule-name plain))))))

(defun directive-rules (directive kind)
  (let ((operands (active-forms (rest (node:node-children directive)))))
    (when (eq kind :function)
      (setf operands (when operands (list (first operands)))))
    (remove nil (mapcar (lambda (operand) (legacy-rule-name operand (eq kind :scope))) operands))))

(defun declaration-body (operator children)
  (cond
    ((member operator '("LET" "LET*" "FLET" "LABELS" "LAMBDA" "WITH-OPEN-FILE"
                        "WITH-OUTPUT-TO-STRING" "WITH-INPUT-FROM-STRING"
                        "HANDLER-BIND" "RESTART-BIND") :test #'equal)
     (nthcdr 2 children))
    ((equal operator "LOCALLY") (rest children))
    ((member operator '("DEFUN" "DEFMACRO") :test #'equal) (nthcdr 3 children))
    ((equal operator "DEFMETHOD")
     (rest (member-if (lambda (form)
                        (or (eq (node:node-kind form) :list) (equal (node:node-name form) "NIL")))
                      (nthcdr 2 children))))
    ((member operator '("HANDLER-CASE" "RESTART-CASE") :test #'equal)
     (when (second children) (list (second children))))))

(defun function-key (form)
  (when form
    (case (node:node-kind form)
      (:symbol (list (when (node:node-prefix form) (string-upcase (node:node-prefix form)))
                     (node:node-name form)))
      (:string (node:node-value form))
      (:list (mapcar #'function-key (node:node-children form))))))

(defun add-target (suppression form &optional (rules (suppression-rules suppression)))
  (push (make-target :start (node:node-start form) :end (node:node-end form) :rules rules)
        (suppression-targets suppression)))

(defun collect-form-suppressions (tree analysis)
  (let ((suppressions nil)
        (regions (make-hash-table :test #'equal))
        (functions (make-hash-table :test #'equal)))
    (labels ((record (directive kind)
               (let ((entry (make-suppression :kind kind :start (node:node-start directive)
                                              :end (node:node-end directive)
                                              :rules (directive-rules directive kind))))
                 (push entry suppressions)
                 entry))
             (region-or-function (directive)
               (let ((kind (directive-kind directive)))
                 (case kind
                   (:disable
                    (let ((entry (record directive kind)))
                      (dolist (name (suppression-rules entry))
                        (let ((target (make-target :start (node:node-end (node:node-parent directive))
                                                   :end (node:node-end tree) :rules (list name))))
                          (push target (suppression-targets entry))
                          (push target (gethash name regions))))))
                   (:enable
                    (dolist (name (directive-rules directive kind))
                      (let ((target (pop (gethash name regions))))
                        (when target
                          (setf (target-end target) (node:node-start directive))))))
                   (:function
                    (let ((entry (record directive kind)))
                      (dolist (name (nthcdr 2 (active-forms (node:node-children directive))))
                        (push entry (gethash (function-key name) functions))))))))
             (visit-form (form)
               (let* ((children (active-forms (node:node-children form)))
                      (head (first children))
                      (operator (when head (node:node-name head))))
                 (when (and (eq (node:node-kind form) :list) operator)
                   (when (equal operator "DEFUN")
                     (dolist (entry (gethash (function-key (second children)) functions))
                       (add-target entry form)))
                   (loop for declaration in (declaration-body operator children)
                         for declare-head = (list-operator declaration)
                         while (and declare-head (string-equal (node:node-name declare-head) "DECLARE"))
                         do (dolist (directive (active-forms (rest (node:node-children declaration))))
                              (when (eq (directive-kind directive) :scope)
                                (add-target (record directive :scope) form)))))
                 (visit-siblings children nil)))
             (visit-siblings (forms top-level-p)
               (let ((pending nil))
                 (dolist (form forms)
                   (unless (eq :data (nth-value 2 (region:node-region analysis form)))
                     (let* ((directives (declaim-directives form))
                            (next (remove-if-not (lambda (directive) (eq (directive-kind directive) :next))
                                                 directives)))
                       (cond
                         (next
                          (unless top-level-p (setf pending nil))
                          (dolist (directive next) (push (record directive :next) pending)))
                         ((and directives top-level-p)
                          (setf pending nil)
                          (mapc #'region-or-function directives))
                         (t
                          (dolist (entry pending) (add-target entry form))
                          (setf pending nil)
                          (when (node:node-children form) (visit-form form))))))))))
      (visit-siblings (active-forms (node:node-children tree)) t))
    suppressions))

(defun applies-to-rule-p (kind name)
  (case kind
    (:function
     (not (member name '("no-eval" "no-ignore-errors" "runtime-intern" "runtime-unintern"
                         "missing-else" "missing-otherwise" "wrong-otherwise" "progn-in-conditional"
                         "redundant-progn" "asdf-operate-in-perform") :test #'string-equal)))
    ((:disable :scope) (not (string-equal name "asdf-operate-in-perform")))
    (otherwise t)))

(defun suppresses-p (entry diagnostic)
  (let ((name (rule:diagnostic-rule-name diagnostic))
        (start (rule:diagnostic-start diagnostic)))
    (when (and (applies-to-rule-p (suppression-kind entry) name)
               (some (lambda (target)
                       (and (<= (target-start target) start)
                            (< start (target-end target))
                            (or (member name (target-rules target) :test #'string-equal)
                                (member "all" (target-rules target) :test #'string=))))
                     (suppression-targets entry)))
      (setf (suppression-used-p entry) t))))

(defun apply-form-suppressions (tree analysis diagnostics)
  (let ((suppressions (collect-form-suppressions tree analysis)))
    (values (if suppressions
                (remove-if (lambda (diagnostic)
                             (some (lambda (entry) (suppresses-p entry diagnostic)) suppressions))
                           diagnostics)
                diagnostics)
            suppressions)))
