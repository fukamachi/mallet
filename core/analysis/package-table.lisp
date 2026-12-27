(defpackage #:mallet/core/analysis/package-table
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:project #:mallet/core/analysis/project))
  (:export #:build-table #:package-entry-form #:package-entry-kind
           #:package-entry-definition-p #:package-entry-name #:package-entry-operator-name
           #:package-entry-documented-p
           #:package-entry-preceded-by-definition-p #:package-clauses #:package-operand-name
           #:package-operand-location #:package-entry-code-start #:package-entry-designator
           #:designator-spelling #:designator-name #:designator-plain-name
           #:designator-written-name #:pythonic-string-node-p #:designator-prefix #:package-operand-children
           #:definition-name))
(in-package #:mallet/core/analysis/package-table)

(defstruct package-entry
  form
  kind
  operator
  designator
  clauses
  preceded-by-definition-p
  code-start)

(defun preserved-symbol-name (node)
  (trivia:preserved-token-name (node:node-text node) (marker-length node)))

(defun designator-prefix (node)
  (let ((prefix (node:node-prefix node)))
    (when prefix (trivia:preserved-token-name prefix))))

(defun designator-spelling (node)
  (case (and node (node:node-kind node))
    (:string (node:node-value node))
    (:symbol
     (let ((name (preserved-symbol-name node)))
       (case (node:node-marker node)
         (:keyword (concatenate 'string ":" name))
         ((:external :internal)
          (concatenate 'string (designator-prefix node) ":" name))
         (otherwise name))))))

(defun marker-length (node)
  (case (node:node-marker node)
    (:external (1+ (length (node:node-prefix node))))
    (:internal (+ 2 (length (node:node-prefix node))))
    (:keyword 1)
    (:uninterned 2)
    (otherwise 0)))

(defun designator-plain-name (node)
  "The name a designator stands for, whether written as a symbol of any kind or as a string."
  (case (and node (node:node-kind node))
    (:string (node:node-value node))
    (:symbol (preserved-symbol-name node))))

(defun pythonic-string-node-p (node)
  "True when NODE is a string written with three or four double quotes on each side."
  (and (eq :string (node:node-kind node))
       (uiop:string-prefix-p "\"\"\"" (node:node-text node))))

(defun designator-written-name (node)
  "The name as the source spells it, escapes included."
  (case (and node (node:node-kind node))
    (:string (if (pythonic-string-node-p node)
                 (node:node-value node)
                 (let ((text (node:node-text node)))
                   (subseq text 1 (1- (length text))))))
    (:symbol (subseq (node:node-text node) (marker-length node)))))

(defun designator-name (node)
  (case (and node (node:node-kind node))
    (:string (node:node-value node))
    (:symbol
     (let ((name (preserved-symbol-name node)))
       (subseq name (1+ (or (position #\: name :from-end t) -1)))))))

(defun package-operand-name (node)
  (or (designator-name node)
      (case (and node (node:node-kind node))
        (:character (string (node:node-value node)))
        (:list (designator-spelling (first (project:legacy-children node)))))))

(defun package-spelling-p (node)
  (and node (eq :symbol (node:node-kind node))
       (or (not (eq :uninterned (node:node-marker node)))
           (find #\: (preserved-symbol-name node)))))

(defun definition-name (node)
  (or (designator-name node)
      (when (and node (eq :list (node:node-kind node)))
        (destructuring-bind (&optional head name &rest extra) (project:legacy-children node)
          (let ((name (designator-name name)))
            (when (and (null extra) (package-spelling-p head)
                       (project:symbol-named-p head "SETF") name)
              (format nil "(setf ~A)" name)))))))

(defun package-entry-definition-p (entry)
  (and (eq :definition (package-entry-kind entry))
       (package-spelling-p (package-entry-operator entry))))

(defun package-entry-operator-name (entry)
  (string-upcase (designator-name (package-entry-operator entry))))

(defun package-entry-name (entry)
  (when (project:package-definition-p (package-entry-operator entry))
    (definition-name (package-entry-designator entry))))

(defun package-clauses (entry name)
  (loop for (key . arguments) in (package-entry-clauses entry)
        when (node:keyword-named-p key name)
          collect arguments))

(defun package-entry-documented-p (entry)
  (loop for (key value) in (package-entry-clauses entry)
        thereis (and (package-spelling-p key)
                     (project:symbol-named-p key "DOCUMENTATION")
                     (and value (eq :string (node:node-kind value))))))

(defun package-operand-children (node)
  (when (eq :list (node:node-kind node))
    (project:legacy-children node)))

(defun package-operand-location (node)
  (loop for operand = node then parent
        for parent = (node:node-parent operand)
        while (and parent (eq :feature (node:node-kind parent)))
        finally (return operand)))

(defun form-entry (form preceded-by-definition-p)
  (when (eq :list (node:node-kind form))
    (destructuring-bind (&optional head designator &rest options) (project:legacy-children form)
      (let ((kind (cond
                     ((or (project:symbol-named-p head "DEFPACKAGE")
                          (project:symbol-named-p head "DEFINE-PACKAGE")) :definition)
                     ((and (package-spelling-p head) (project:symbol-named-p head "IN-PACKAGE")) :switch))))
        (when kind
          (make-package-entry
           :form (package-operand-location form) :kind kind :operator head :designator designator
           :preceded-by-definition-p preceded-by-definition-p
           :clauses (loop for clause in options
                          when (eq :list (node:node-kind clause))
                            collect (destructuring-bind (&optional option &rest arguments)
                                        (project:legacy-children clause)
                                      (cons option arguments)))))))))

(defun build-table (tree)
  (let ((table (make-hash-table :test #'eq))
        (seen-definition nil)
        (pending-definitions nil))
    (loop for (form next) on (project:legacy-children tree)
          for entry = (form-entry form seen-definition)
          when (some #'project:package-definition-p (node:node-recovery-heads form))
            do (setf seen-definition t)
          when entry
            do (setf (gethash form table) entry)
               (case (package-entry-kind entry)
                 (:definition
                  (when (package-entry-definition-p entry)
                    (setf seen-definition t)
                    (push entry pending-definitions)))
                 (:switch
                  (when next
                    (dolist (definition pending-definitions)
                      (setf (package-entry-code-start definition) (node:node-start next))))
                  (setf pending-definitions nil))))
    table))
