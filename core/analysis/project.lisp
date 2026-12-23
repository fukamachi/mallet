(defpackage #:mallet/core/analysis/project
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:project-index #:make-project-index #:index-packages
           #:exported-symbol-p #:test-package-p #:test-framework-p
           #:legacy-children #:legacy-feature-operand #:package-definition-p #:symbol-named-p))
(in-package #:mallet/core/analysis/project)

(defstruct project-index
  ;; False when only some of the project's files were indexed.
  (complete-p t :type boolean :read-only t)
  (exports (make-hash-table :test #'equal) :type hash-table :read-only t)
  (test-packages (make-hash-table :test #'equal) :type hash-table :read-only t))

(defparameter *test-frameworks*
  '("ROVE" "FIVEAM" "5AM" "FIASCO" "PARACHUTE" "COALTON-TESTING" "LISP-UNIT2" "CLUNIT" "TRY"))

(defun test-framework-p (name)
  (member name *test-frameworks* :test #'string-equal))

(defun normalize-name (name)
  (let ((colon (position #\: name :from-end t)))
    (string-upcase (if colon (subseq name (1+ colon)) name))))

(defun exported-symbol-p (index package-name symbol-name)
  (check-type index (or null project-index))
  (when index
    (let ((exports (gethash (string-upcase package-name) (project-index-exports index))))
      (when exports (gethash (string-upcase symbol-name) exports)))))

(defun test-package-p (index package-name)
  "True when PACKAGE-NAME is a test package. Callers stay silent on test packages,
so an incomplete INDEX answers true: an unread file may declare the framework."
  (check-type index (or null project-index))
  (when index
    (or (not (project-index-complete-p index))
        (values (gethash (string-upcase package-name) (project-index-test-packages index))))))

(defun designator (node)
  (case (and node (node:node-kind node))
    (:string (string-upcase (node:node-value node)))
    (:symbol (normalize-name (node:node-name node)))))

(defun symbol-named-p (node name)
  (and node (eq :symbol (node:node-kind node))
       (string-equal name (designator node))))

(defun legacy-feature-operand (node)
  (when (char= #\+ (char (node:node-text node) 1))
    (second (node:node-children node))))

(defun legacy-operand (node)
  (cond
    ((null node) nil)
    ((eq :feature (node:node-kind node))
     (legacy-operand (legacy-feature-operand node)))
    (t node)))

(defun legacy-children (node)
  (mapcan (lambda (child)
            (let ((operand (legacy-operand child)))
              (when operand (list operand))))
          (node:node-children node)))

(defun package-definition-p (head)
  (and head (eq :symbol (node:node-kind head))
       (case (node:node-marker head)
         (:keyword nil)
         (:uninterned (not (uiop:string-prefix-p ":" (node:node-name head))))
         (otherwise t))
       (member (designator head) '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal)))

(defun index-package-clause (index package-name exports clause)
  (when (eq :list (node:node-kind clause))
    (destructuring-bind (&optional option &rest arguments) (legacy-children clause)
      (cond
        ((node:keyword-named-p option "EXPORT")
         (dolist (argument arguments)
           (let ((name (designator argument)))
             (when name (setf (gethash name exports) t)))))
        ((or (node:keyword-named-p option "USE") (node:keyword-named-p option "IMPORT-FROM"))
         (when (some (lambda (argument) (test-framework-p (designator argument)))
                     (if (node:keyword-named-p option "USE") arguments (list (first arguments))))
           (setf (gethash package-name (project-index-test-packages index)) t)))))))

(defun index-packages (index tree)
  (check-type index project-index)
  (check-type tree node:node)
  (dolist (form (legacy-children tree))
    (when (eq :list (node:node-kind form))
      (destructuring-bind (&optional operator package &rest clauses) (legacy-children form)
        (let ((package-name (designator package)))
          (when (and package-name (package-definition-p operator))
            (let* ((packages (project-index-exports index))
                   (exports (or (gethash package-name packages)
                                (setf (gethash package-name packages) (make-hash-table :test #'equal)))))
              (dolist (clause clauses)
                (index-package-clause index package-name exports clause))))))))
  index)
