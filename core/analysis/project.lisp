(defpackage #:mallet/core/analysis/project
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:project-index #:make-project-index #:index-packages
           #:exported-symbol-p #:test-package-p #:test-framework-p
           #:legacy-children #:legacy-feature-operand #:package-definition-p))
(in-package #:mallet/core/analysis/project)

(defstruct project-index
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
  (let ((package-key (normalize-name (string package-name)))
        (symbol-key (normalize-name (string symbol-name))))
    (when index
      (let ((exports (gethash package-key (project-index-exports index))))
        (and exports (gethash symbol-key exports))))))

(defun test-package-p (index package-name)
  (check-type index (or null project-index))
  (let ((key (normalize-name (string package-name))))
    (when index
      (gethash key (project-index-test-packages index)))))

(defun designator (node)
  (when node
    (case (node:node-kind node)
      (:string (node:node-value node))
      (:symbol
       (let ((name (node:node-name node)))
         (cond
           ((eq :keyword (node:node-marker node)) (concatenate 'string ":" name))
           ((member (node:node-marker node) '(:none :external :internal))
            (concatenate 'string (or (node:node-prefix node) "CURRENT") ":" name))
           (t name)))))))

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
  (and head (not (uiop:string-prefix-p ":" head))
       (member (normalize-name head) '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal)))

(defun index-package-clause (index package-name exports clause)
  (when (eq :list (node:node-kind clause))
    (destructuring-bind (&optional option &rest arguments) (legacy-children clause)
      (let ((key (designator option)))
        (cond
          ((string-equal key ":export")
           (dolist (argument arguments)
             (let ((name (designator argument)))
               (when name
                 (setf (gethash (normalize-name name) exports) t)))))
          ((or (string-equal key ":use") (string-equal key ":import-from"))
           (when (some (lambda (argument)
                         (let ((name (designator argument)))
                           (and name (test-framework-p (normalize-name name)))))
                       (if (string-equal key ":use") arguments (list (first arguments))))
             (setf (gethash package-name (project-index-test-packages index)) t))))))))

(defun index-packages (index tree)
  (check-type index project-index)
  (check-type tree node:node)
  (dolist (form (legacy-children tree))
    (when (eq :list (node:node-kind form))
      (destructuring-bind (&optional operator package &rest clauses) (legacy-children form)
        (let ((name (designator package)))
          (when (and name (package-definition-p (designator operator)))
            (let* ((package-name (normalize-name name))
                   (packages (project-index-exports index))
                   (exports (or (gethash package-name packages)
                                (setf (gethash package-name packages) (make-hash-table :test #'equal)))))
              (dolist (clause clauses)
                (index-package-clause index package-name exports clause))))))))
  index)
