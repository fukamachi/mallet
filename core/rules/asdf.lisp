(defpackage #:mallet/core/rules/asdf
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*asdf-rules*))
(in-package #:mallet/core/rules/asdf)

(defun base-name (spelling)
  (when spelling
    (subseq spelling (1+ (or (position #\: spelling :from-end t) -1)))))

(defun designator-name (node)
  (case (and node (rule:node-kind node))
    (:string (rule:node-value node))
    (:symbol (base-name (rule:node-name node)))))

(defun option-name-p (node name)
  (and node (eq :symbol (rule:node-kind node))
       (string-equal (designator-name node) name)))

(defun positive-feature-p (node)
  (char= #\+ (char (rule:node-text node) 1)))

(defun form-rule-operand (node)
  (if (eq (rule:node-kind node) :feature)
      (let ((operand (second (rule:node-children node))))
        (when (and operand (positive-feature-p node))
          (form-rule-operand operand)))
      node))

(defun form-elements (node)
  (when (and node (member (rule:node-kind node) '(:list :root)))
    (loop for child in (rule:node-children node)
          for operand = (form-rule-operand child)
          when operand collect operand)))

(defun defsystem-elements (node)
  (let* ((parts (form-elements node))
         (head (first parts)))
    (when (option-name-p head "DEFSYSTEM")
      parts)))

(defun check-systems (tree check)
  (loop for node in (form-elements tree)
        for parts = (defsystem-elements node)
        when parts append (funcall check (second parts) (cddr parts))))

(defun form-rule-location (node)
  (let ((parent (rule:node-parent node)))
    (if (and parent (eq (rule:node-kind parent) :feature)
             (eq node (second (rule:node-children parent))))
        (form-rule-location parent)
        node)))

(defun finding (rule node message &optional end)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start (rule:node-start node)
                        :end (or end (rule:node-end node))))

(defun form-finding (rule node message)
  (let ((location (form-rule-location node)))
    (finding rule location message
             (unless (eq node location) (+ 2 (rule:node-start location))))))

(defun secondary-system-name (rule tree path)
  (let* ((primary (string-downcase (pathname-name (pathname path))))
         (prefix (concatenate 'string primary "/")))
    (check-systems
     tree
     (lambda (name options)
       (declare (ignore options))
       (let ((spelling (designator-name name)))
         (when spelling
           (let ((display (string-downcase spelling)))
             (unless (or (string= display primary)
                         (and (< (length prefix) (length display))
                              (uiop:string-prefix-p prefix display)))
               (list (form-finding rule name
                              (format nil "Secondary system ~S should be named ~S or follow ~S convention"
                                      display primary (concatenate 'string prefix "suffix"))))))))))))

(defun feature-findings (rule expression)
  (let* ((parts (form-elements expression))
         (head (first parts))
         (name (designator-name expression)))
    (cond
      ((and head (eq :keyword (rule:node-marker head))
            (member (rule:node-name head) '("AND" "OR" "NOT") :test #'string-equal))
       (mapcan (lambda (operand) (feature-findings rule operand)) (rest parts)))
      ((and name (eq :symbol (rule:node-kind expression))
            (not (eq :keyword (rule:node-marker expression))))
       (let ((name (string-downcase name)))
         (list (form-finding rule expression
                             (format nil "Feature symbol ~S should be a keyword (e.g., :~A)"
                                     name name))))))))

(defun plist-feature-findings (rule options)
  (loop for (key value) on options by #'cddr
        when (rule:keyword-named-p key "IF-FEATURE")
          append (feature-findings rule value)))

(defun dependency-feature-findings (rule dependencies)
  (loop for dependency in (form-elements dependencies)
        for (kind feature operand) = (form-elements dependency)
        when (and operand (option-name-p kind "FEATURE"))
          append (feature-findings rule feature)))

(defun component-feature-findings (rule components)
  (loop for component in (form-elements components)
        for options = (cddr (form-elements component))
        append (plist-feature-findings rule options)
        append (loop for (key value) on options by #'cddr
                     when (option-name-p key "COMPONENTS")
                       append (component-feature-findings rule value))))

(defun if-feature-keyword (rule tree path)
  (declare (ignore path))
  (check-systems
   tree
   (lambda (name options)
     (declare (ignore name))
     (nconc (plist-feature-findings rule options)
            (loop for (key value) on options by #'cddr
                  when (option-name-p key "DEPENDS-ON")
                    append (dependency-feature-findings rule value)
                  when (option-name-p key "COMPONENTS")
                    append (component-feature-findings rule value))))))

(defun string-finding (rule node kind)
  (when (and node (eq :symbol (rule:node-kind node)))
    (let* ((marker (rule:node-marker node))
           (prefix (cond ((eq marker :keyword) ":")
                         ((or (eq marker :uninterned)
                              (not (eq node (form-rule-location node)))) "#:")
                         (t "")))
           (name (string-downcase (if (eq marker :keyword)
                                      (rule:node-name node)
                                      (designator-name node)))))
      (list (form-finding rule node
                          (format nil "~A should be string \"~A\", instead of symbol ~A~A"
                                  kind name prefix name))))))

(defun dependency-string-findings (rule dependency)
  (destructuring-bind (&optional kind name operand &rest extra) (form-elements dependency)
    (declare (ignore extra))
    (cond
      ((option-name-p kind "VERSION") (string-finding rule name "System name"))
      ((option-name-p kind "REQUIRE") (string-finding rule name "Module name"))
      ((option-name-p kind "FEATURE") (when operand (dependency-string-findings rule operand)))
      (t (string-finding rule dependency "Dependency")))))

(defun dependency-names (rule dependencies)
  (loop for dependency in (form-elements dependencies)
        append (dependency-string-findings rule dependency)))

(defun component-names (rule components)
  (loop for component in (form-elements components)
        for parts = (form-elements component)
        append (string-finding rule (second parts) "Component name")
        append (loop for (key value) on (cddr parts) by #'cddr
                     when (option-name-p key "COMPONENTS")
                       append (component-names rule value)
                     when (option-name-p key "DEPENDS-ON")
                       append (dependency-names rule value))))

(defun ordering-system-names (rule clauses)
  (loop for clause in (form-elements clauses)
        append (loop for dependency in (rest (form-elements clause))
                     append (string-finding rule (second (form-elements dependency)) "System name"))))

(defun component-strings (rule tree path)
  (declare (ignore path))
  (check-systems
   tree
   (lambda (name options)
     (nconc (string-finding rule name "System name")
            (loop for (key value) on options by #'cddr
                  when (option-name-p key "DEPENDS-ON")
                    append (dependency-names rule value)
                  when (option-name-p key "COMPONENTS")
                    append (component-names rule value)
                  when (option-name-p key "IN-ORDER-TO")
                    append (ordering-system-names rule value))))))

(defun opens-parens-p (node)
  (or (member (rule:node-kind node) '(:list :vector))
      (let ((end (rule:node-prefix-end node)))
        (and end (find #\( (rule:node-text node) :end (- end (rule:node-start node)))))))

(defun reader-conditional (rule tree path)
  (declare (ignore path))
  (let ((findings nil)
        (system-depth nil)
        (runtime-depth nil)
        (runtime-pending nil))
    (labels ((check-token (token depth)
               (cond
                 ((null system-depth)
                  (when (and (char/= #\: (char token 0))
                             (string-equal (base-name token) "DEFSYSTEM"))
                    (setf system-depth depth)))
                 ((member token '(":PERFORM" ":AROUND-COMPILE") :test #'string-equal)
                  (setf runtime-pending t))))
             (close-parens (depth)
               (when (eql runtime-depth depth)
                 (setf runtime-depth nil))
               (when (eql system-depth depth)
                 (setf system-depth nil runtime-pending nil runtime-depth nil)))
             (visit-parens (node depth)
               (let ((inner-depth (1+ depth)))
                 (when runtime-pending
                   (setf runtime-pending nil)
                   (unless runtime-depth
                     (setf runtime-depth inner-depth)))
                 (dolist (child (rule:node-children node))
                   (visit child inner-depth))
                 (close-parens inner-depth)))
             (visit (node depth)
               (case (rule:node-kind node)
                 (:feature
                  (when (and system-depth (not (eql system-depth depth)) (null runtime-depth))
                    (push (finding rule node
                                   (format nil "Reader conditional ~A found in defsystem; use :if-feature or (:feature ...) instead"
                                           (if (positive-feature-p node) "#+" "#-"))
                                   (+ 2 (rule:node-start node)))
                          findings))
                  (mapc (lambda (child) (visit child depth)) (rule:node-children node)))
                 (:symbol (check-token (rule:node-text node) depth))
                 (otherwise
                  (if (opens-parens-p node)
                      (visit-parens node depth)
                      (mapc (lambda (child) (visit child depth)) (rule:node-children node)))))))
      (dolist (node (rule:node-children tree))
        (visit node 0)))
    (nreverse findings)))

(defun uninterned-prefix (node)
  (when (eq :uninterned (rule:node-marker node))
    (let* ((text (rule:node-text node))
           (colon (position #\: text :start 2)))
      (when colon
        (loop with in-bars = nil
              for offset from 2 below colon
              do (case (char text offset)
                   (#\\ (incf offset))
                   (#\| (setf in-bars (not in-bars))))
              finally (unless in-bars
                        (let ((name (rule:node-name node)))
                          (return (subseq name 0 (position #\: name))))))))))

(defun redundant-prefix (node)
  (let ((raw (or (rule:designator-prefix node) (uninterned-prefix node))))
    (when raw
      (let* ((prefix (string-downcase raw))
             (base (subseq prefix 0 (position #\/ prefix))))
        (when (member base '("asdf" "cl" "common-lisp" "uiop") :test #'string=)
          prefix)))))

(defun redundant-prefix-location (node)
  (let ((parent (rule:node-parent node)))
    (if (and parent (rule:node-label-number parent #\=))
        (let ((location (redundant-prefix-location parent)))
          (if (eq location parent) node location))
        (form-rule-location node))))

(defun redundant-prefix-findings (rule form)
  (let ((findings nil)
        (labels (make-hash-table))
        (visited (make-hash-table :test #'eq)))
    (labels ((visit (node &optional references)
               (case (rule:node-kind node)
                 (:symbol
                  (let ((prefix (redundant-prefix node)))
                    (when prefix
                      (let ((location (redundant-prefix-location node)))
                        (push (finding rule location
                                       (format nil "Redundant package prefix ~A: is unnecessary in .asd files"
                                               prefix)
                                       (unless (eq node location) (+ 2 (rule:node-start location))))
                              findings)))))
                 (:feature
                  (let ((operand (form-rule-operand node)))
                    (when operand (visit operand references))))
                 (:opaque
                  (rule:map-interpolation-forms
                   (lambda (delimiter start end forms)
                     (declare (ignore delimiter start end))
                     (dolist (form forms)
                       (visit form references)))
                   node))
                 (:dispatch
                  (let ((definition (rule:node-label-number node #\=))
                        (reference (rule:node-label-number node #\#)))
                    (cond
                      ((and definition (not (gethash node visited)))
                       (setf (gethash node visited) t
                             (gethash definition labels) (first (rule:node-children node)))
                       (visit (first (rule:node-children node)) references))
                      (reference
                       (let ((target (gethash reference labels)))
                         (when (and target (not (member reference references)))
                           (visit target (cons reference references))))))))
                 (otherwise
                  (when (and (member (rule:node-kind node)
                                     (list* :list :read-eval rule:*form-wrapper-kinds*))
                             (not (gethash node visited)))
                    (setf (gethash node visited) t)
                    (mapc #'visit (rule:node-children node)))))))
      (visit form))
    (nreverse findings)))

(defun redundant-package-prefix (rule tree path)
  (declare (ignore path))
  (loop for form in (rule:node-children tree)
        append (redundant-prefix-findings rule form)))

(defparameter *asdf-rules*
  (list (rule:make-tree-rule "asdf-redundant-package-prefix" :info :style '("*.asd")
                             #'redundant-package-prefix)
        (rule:make-tree-rule "asdf-if-feature-keyword" :warning :correctness '("*.asd") #'if-feature-keyword)
        (rule:make-tree-rule "asdf-secondary-system-name" :warning :correctness '("*.asd") #'secondary-system-name)
        (rule:make-tree-rule "asdf-component-strings" :warning :practice '("*.asd") #'component-strings)
        (rule:make-tree-rule "asdf-reader-conditional" :info :practice '("*.asd") #'reader-conditional)))
