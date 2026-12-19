(defpackage #:mallet/core/analysis/package-table
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:project #:mallet/core/analysis/project))
  (:export #:build-table #:package-entry-form #:package-entry-kind
           #:package-entry-definition-p #:package-entry-name #:package-entry-operator-name
           #:package-entry-documented-p
           #:package-entry-preceded-by-definition-p #:package-clauses #:package-operand-name
           #:package-operand-location #:package-entry-code-start
           #:legacy-designator #:unqualified-name #:package-operand-children))
(in-package #:mallet/core/analysis/package-table)

(defstruct package-entry
  form
  kind
  operator
  designator
  clauses
  preceded-by-definition-p
  code-start)

(defun preserved-token-name (text &optional (start 0))
  (with-output-to-string (out)
    (loop for index from start below (length text)
          for char = (char text index)
          do (case char
               (#\\
                (incf index)
                (when (< index (length text))
                  (write-char (char text index) out)))
               (#\|)
               (otherwise (write-char char out))))))

(defun preserved-symbol-name (node)
  (preserved-token-name (node:node-text node)
                        (case (node:node-marker node)
                          (:external (1+ (length (node:node-prefix node))))
                          (:internal (+ 2 (length (node:node-prefix node))))
                          (:keyword 1)
                          (:uninterned 2)
                          (otherwise 0))))

(defun legacy-designator (node)
  (when node
    (case (node:node-kind node)
      (:string (node:node-value node))
      (:symbol
       (let ((name (preserved-symbol-name node)))
         (case (node:node-marker node)
           (:uninterned name)
           (:keyword (concatenate 'string ":" name))
           (otherwise
            (let ((prefix (node:node-prefix node)))
              (concatenate 'string (if prefix (preserved-token-name prefix) "CURRENT")
                           ":" name)))))))))

(defun unqualified-name (name)
  (when name
    (subseq name (1+ (or (position #\: name :from-end t) -1)))))

(defun package-operand-name (node)
  (or (unqualified-name (legacy-designator node))
      (case (node:node-kind node)
        (:character (string (node:node-value node)))
        (:list (legacy-designator (first (project:legacy-children node)))))))

(defun definition-name (node)
  (or (unqualified-name (legacy-designator node))
      (when (and node (eq :list (node:node-kind node)))
        (destructuring-bind (&optional head name &rest extra) (project:legacy-children node)
          (let ((operator (legacy-designator head))
                (name (unqualified-name (legacy-designator name))))
            (when (and (null extra) operator (find #\: operator)
                       (string-equal "SETF" (unqualified-name operator)) name)
              (format nil "(setf ~A)" name)))))))

(defun package-entry-definition-p (entry)
  (and (eq :definition (package-entry-kind entry))
       (find #\: (package-entry-operator entry))))

(defun package-entry-operator-name (entry)
  (string-upcase (unqualified-name (package-entry-operator entry))))

(defun package-entry-name (entry)
  (when (project:package-definition-p (package-entry-operator entry))
    (definition-name (package-entry-designator entry))))

(defun package-clauses (entry name)
  (loop for (key . arguments) in (package-entry-clauses entry)
        when (string-equal name key)
          collect arguments))

(defun package-entry-documented-p (entry)
  (loop for (key value) in (package-entry-clauses entry)
        thereis (and key (find #\: key)
                     (string-equal "DOCUMENTATION" (unqualified-name key))
                     (legacy-designator value))))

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
      (let* ((operator (legacy-designator head))
             (name (unqualified-name operator))
             (kind (cond
                     ((member name '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'string-equal) :definition)
                     ((and operator (find #\: operator) (string-equal "IN-PACKAGE" name)) :switch))))
        (when kind
          (make-package-entry
           :form (package-operand-location form) :kind kind :operator operator :designator designator
           :preceded-by-definition-p preceded-by-definition-p
           :clauses (loop for clause in options
                          when (eq :list (node:node-kind clause))
                            collect (destructuring-bind (&optional option &rest arguments)
                                        (project:legacy-children clause)
                                      (cons (legacy-designator option) arguments)))))))))

(defun build-table (tree)
  (let ((table (make-hash-table :test #'eq))
        (seen-definition nil)
        (pending-definitions nil))
    (loop for (form next) on (project:legacy-children tree)
          for entry = (form-entry form seen-definition)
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
