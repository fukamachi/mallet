(defpackage #:mallet/core/rules/asdf
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*asdf-rules*))
(in-package #:mallet/core/rules/asdf)

(defun parsed-spelling (node)
  (case (and node (rule:node-kind node))
    (:string (rule:node-value node))
    (:symbol (concatenate 'string
                          (if (eq (rule:node-marker node) :keyword) ":" "CURRENT:")
                          (rule:node-name node)))))

(defun base-name (spelling)
  (when spelling
    (subseq spelling (1+ (or (position #\: spelling :from-end t) -1)))))

(defun option-name-p (node name)
  (string-equal (base-name (parsed-spelling node)) name))

(defun keyword-spelling-p (spelling)
  (and spelling (plusp (length spelling)) (char= #\: (char spelling 0))))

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
    (when (and head (option-name-p head "DEFSYSTEM")
               (find #\: (parsed-spelling head)))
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
       (let ((spelling (parsed-spelling name)))
         (when spelling
           (let ((display (string-downcase (base-name spelling))))
             (unless (or (string= display primary)
                         (and (< (length prefix) (length display))
                              (uiop:string-prefix-p prefix display)))
               (list (form-finding rule name
                              (format nil "Secondary system ~S should be named ~S or follow ~S convention"
                                      display primary (concatenate 'string prefix "suffix"))))))))))))

(defun feature-findings (rule expression)
  (let ((parts (form-elements expression))
        (spelling (parsed-spelling expression)))
    (cond
      ((member (parsed-spelling (first parts)) '(":and" ":or" ":not") :test #'string-equal)
       (mapcan (lambda (operand) (feature-findings rule operand)) (rest parts)))
      ((and spelling (not (keyword-spelling-p spelling)))
       (let ((name (string-downcase (base-name spelling))))
         (list (form-finding rule expression
                        (format nil "Feature symbol ~S should be a keyword (e.g., :~A)"
                                name name))))))))

(defun plist-feature-findings (rule options)
  (loop for (key value) on options by #'cddr
        when (string-equal (parsed-spelling key) ":if-feature")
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
  (let* ((spelling (parsed-spelling node))
         (hash-prefix (and spelling
                           (or (eq (rule:node-marker node) :uninterned)
                               (not (eq node (form-rule-location node)))))))
    (when (and spelling (or hash-prefix (find #\: spelling)))
      (let* ((keyword (keyword-spelling-p spelling))
             (prefix (cond (keyword ":")
                           (hash-prefix "#:")
                           (t "")))
             (name (string-downcase (if keyword (subseq spelling 1) (base-name spelling)))))
        (list (form-finding rule node
                            (format nil "~A should be string \"~A\", instead of symbol ~A~A"
                                    kind name prefix name)))))))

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

(defun runtime-body-keyword-p (token)
  (member token '(":perform" ":around-compile") :test #'string-equal))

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
                  (when (and (not (keyword-spelling-p token))
                             (string-equal (base-name token) "DEFSYSTEM"))
                    (setf system-depth depth)))
                 ((runtime-body-keyword-p token)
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

(defparameter *asdf-rules*
  (list (rule:make-tree-rule "asdf-if-feature-keyword" :warning :correctness '("*.asd") #'if-feature-keyword)
        (rule:make-tree-rule "asdf-secondary-system-name" :warning :correctness '("*.asd") #'secondary-system-name)
        (rule:make-tree-rule "asdf-component-strings" :warning :practice '("*.asd") #'component-strings)
        (rule:make-tree-rule "asdf-reader-conditional" :info :practice '("*.asd") #'reader-conditional)))
