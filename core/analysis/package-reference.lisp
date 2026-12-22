(defpackage #:mallet/core/analysis/package-reference
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:packages #:mallet/core/analysis/package-table)
                    (#:project #:mallet/core/analysis/project))
  (:export #:package-references))
(in-package #:mallet/core/analysis/package-reference)

(defun operand (node)
  "NODE without the reader conditionals around it."
  (if (and node (eq :feature (node:node-kind node)))
      (operand (second (node:node-children node)))
      node))

(defun operands (node)
  (when (and node (eq :list (node:node-kind node)))
    (remove nil (mapcar #'operand (node:node-children node)))))

(defun operator-named-p (head &rest names)
  (and head (eq :symbol (node:node-kind head))
       (member (node:node-marker head) '(:none :external :internal))
       (member (node:node-name head) names :test #'string-equal)))

(defun name-operands (clause)
  "The package name operands of CLAUSE, a clause of a package definition."
  (destructuring-bind (&optional option &rest arguments) (operands clause)
    (flet ((option-p (&rest names)
             (some (lambda (name) (node:keyword-named-p option name)) names)))
      (cond
        ((option-p "USE" "MIX" "REEXPORT" "USE-REEXPORT" "MIX-REEXPORT") arguments)
        ((option-p "IMPORT-FROM" "SHADOWING-IMPORT-FROM")
         (when arguments (list (first arguments))))
        ((option-p "LOCAL-NICKNAMES")
         (loop for pair in arguments
               for target = (second (operands pair))
               when target collect target))))))

(defun package-references (tree skip-p)
  "Return the packages that TREE defines and those it names, both in source order.
A definition is (name node).  A reference is (referrer target node), where REFERRER is
the package of the definition or of the IN-PACKAGE the reference is in, or NIL.  Names
are as written.  A reader conditional that SKIP-P accepts is left out."
  (let ((definitions nil)
        (references nil)
        (current nil)
        ;; The name operands of package clauses, each with the package it belongs to.
        (clause-operands (make-hash-table :test #'eq))
        (local-nicknames (make-hash-table :test #'equalp))
        (global-nicknames (make-hash-table :test #'equalp)))
    (labels ((define (name-node clauses)
               (let ((name (packages:designator-name name-node)))
                 (when name
                   (push (list name name-node) definitions))
                 (dolist (clause clauses)
                   (dolist (target (name-operands clause))
                     (setf (gethash target clause-operands) (list name))))
                 (when name
                   (dolist (clause clauses)
                     (destructuring-bind (&optional option &rest arguments) (operands clause)
                       (cond
                         ((node:keyword-named-p option "NICKNAMES")
                          (dolist (argument arguments)
                            (let ((nickname (packages:designator-name argument)))
                              (when nickname
                                (setf (gethash nickname global-nicknames) name)))))
                         ((node:keyword-named-p option "LOCAL-NICKNAMES")
                          (dolist (pair arguments)
                            (destructuring-bind (&optional nickname target &rest extra) (operands pair)
                              (declare (ignore extra))
                              (let ((from (packages:designator-name nickname))
                                    (to (packages:designator-name target)))
                                (when (and from to)
                                  (push (cons from to) (gethash name local-nicknames)))))))))))))
             (record-symbol (node)
               (when (member (node:node-marker node) '(:external :internal))
                 (let* ((prefix (packages:designator-prefix node))
                        (nickname (assoc prefix (gethash current local-nicknames)
                                         :test #'string-equal)))
                   (push (list current (if nickname (cdr nickname) prefix) node) references))))
             (visit (node toplevel-p data-p)
               (let ((clause (gethash node clause-operands)))
                 (cond
                   (clause
                    (let ((target (packages:designator-name node)))
                      (when target
                        (push (list (first clause) target node) references))))
                   (t
                    (case (node:node-kind node)
                      (:feature
                       (unless (funcall skip-p node)
                         (let ((body (operand node)))
                           (when body (visit body toplevel-p data-p)))))
                      (:symbol (record-symbol node))
                      (:list (visit-list node toplevel-p data-p))
                      (otherwise
                       (let ((data-p (or data-p (member (node:node-kind node) '(:quote :backquote)))))
                         (dolist (child (node:node-children node))
                           (visit child nil data-p))
                         (node:map-interpolation-forms
                          (lambda (delimiter start end forms)
                            (declare (ignore delimiter start end))
                            (dolist (form forms)
                              (visit form nil data-p)))
                          node))))))))
             (visit-list (node toplevel-p data-p)
               (destructuring-bind (&optional head name &rest clauses) (operands node)
                 (let ((inner-toplevel-p nil))
                   (cond
                     (data-p)
                     ((and head (project:package-definition-p head))
                      (when name (define name clauses)))
                     ((and toplevel-p (operator-named-p head "IN-PACKAGE"))
                      (let ((package (and name (packages:designator-name name))))
                        (setf current (when package
                                        (gethash package global-nicknames package)))))
                     ((and toplevel-p (operator-named-p head "PROGN" "EVAL-WHEN"))
                      (setf inner-toplevel-p t)))
                   (dolist (child (node:node-children node))
                     (visit child inner-toplevel-p data-p))))))
      (dolist (form (node:node-children tree))
        (visit form t nil)))
    (values (nreverse definitions) (nreverse references))))
