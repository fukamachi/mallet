(defpackage #:mallet/core/rules/package
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*package-rules*))
(in-package #:mallet/core/rules/package)

(defun finding (rule node message &optional (end (rule:node-end node)) edits)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start (rule:node-start node) :end end :edits edits))

(defun exempt-package-p (name allowed)
  (or (member name '("CL" "COMMON-LISP" "COALTON" "COALTON-PRELUDE") :test #'string-equal)
      (rule:test-framework-p name)
      (member name allowed :test #'string-equal)))

(defun check-use-clause (rule arguments allowed)
  (loop with first-location = nil
        for argument in arguments
        for name = (rule:package-operand-name argument)
        unless (exempt-package-p name allowed)
          do (unless first-location
               (setf first-location (rule:package-operand-location argument)))
          and collect name into names
        finally (return (when first-location
                          (finding rule first-location
                                   (format nil "Avoid :use of ~{~A~^, ~}; prefer :import-from or :local-nicknames"
                                           names)
                                   (1+ (rule:node-start first-location)))))))

(defun no-package-use (rule entry)
  (when (rule:package-entry-definition-p entry)
    (let ((allowed (rule:rule-option rule :allow)))
      (loop for arguments in (rule:package-clauses entry "USE")
            for finding = (check-use-clause rule arguments allowed)
            when finding collect finding))))

(defun missing-package-docstring (rule entry)
  (let ((name (rule:package-entry-name entry)))
    (when (and name (not (rule:package-entry-documented-p entry)))
      (list (finding rule (rule:package-entry-form entry)
                     (format nil "~A ~A is missing a docstring"
                             (rule:package-entry-operator-name entry) name))))))

(defun one-package-per-file (rule entry)
  (when (and (eq :switch (rule:package-entry-kind entry))
             (not (rule:package-entry-preceded-by-definition-p entry)))
    (list (finding rule (rule:package-entry-form entry)
                   "File uses in-package without a defpackage in the same file; each file should define its own package"))))

(defun horizontal-space-p (character)
  (member character '(#\Space #\Tab #\Return)))

(defun source-root (node)
  (loop for current = node then parent
        for parent = (rule:node-parent current)
        while parent
        finally (return current)))

(defun remove-package-operand (operand clause-header-size name &rest own-nodes)
  (let* ((clause (rule:node-parent operand))
         (target (if (and clause
                          (= (length (rule:node-children clause)) (1+ clause-header-size)))
                     clause
                     operand))
         (start (rule:node-start target))
         (end (rule:node-end target))
         (source (rule:node-text (source-root target)))
         (previous-newline (position #\Newline source :end start :from-end t))
         (line-start (if previous-newline (1+ previous-newline) 0))
         (line-end (or (position #\Newline source :start end) (length source)))
         (standalone (not (position-if-not #'horizontal-space-p source :start line-start :end start)))
         (suffix (position-if-not #'horizontal-space-p source :start end :end line-end)))
    (when (and (eq operand (rule:package-operand-location operand))
               (eq target (rule:package-operand-location target)))
      (multiple-value-bind (from to)
          (cond
            ((and standalone (null suffix))
             (values line-start (min (length source) (1+ line-end))))
            ((and standalone previous-newline suffix
                  (loop for index from suffix below line-end
                        always (or (horizontal-space-p (char source index))
                                   (char= (char source index) #\))))
                  (let ((previous-start (position #\Newline source :end previous-newline :from-end t)))
                    (not (find #\; source :start (if previous-start (1+ previous-start) 0)
                                          :end previous-newline))))
             (values (if (and (plusp previous-newline)
                              (char= (char source (1- previous-newline)) #\Return))
                         (1- previous-newline)
                         previous-newline)
                     suffix))
            (t (values start (or suffix line-end))))
        (list (rule:make-edit :start from :end to
                              :package-entry
                              (cons (rule:designator-plain-name name)
                                    (loop for node in (cons operand own-nodes)
                                          collect (cons (rule:node-start node)
                                                        (rule:node-end node))))))))))

(defun occurs-elsewhere-p (uses designator own-nodes)
  (rule:package-name-in-code-p uses
                               (list (rule:designator-plain-name designator)
                                     (rule:designator-written-name designator))
                               own-nodes))

(defun unused-local-nicknames (rule entry uses)
  (loop for arguments in (rule:package-clauses entry "LOCAL-NICKNAMES")
        append (loop for pair in arguments
                     for operands = (rule:package-operand-children pair)
                     when (= 2 (length operands))
                       append (destructuring-bind (name package) operands
                                (let ((nickname (rule:designator-spelling name))
                                      (plain (rule:designator-plain-name name)))
                                  (unless (or (rule:package-nickname-used-p
                                               entry uses plain
                                               (if (eq :uninterned (rule:node-marker name))
                                                   nickname
                                                   (rule:designator-name name))
                                               (eq :symbol (rule:node-kind name)))
                                              (occurs-elsewhere-p uses name (list pair)))
                                    (list (finding rule (rule:package-operand-location pair)
                                                   (format nil "Local nickname '~A' (for ~A) is unused"
                                                           nickname (rule:designator-spelling package))
                                                   (rule:node-end pair)
                                                   (remove-package-operand
                                                    pair 1 name)))))))))

(defun same-name-p (left right)
  (string-equal (rule:designator-plain-name left) (rule:designator-plain-name right)))

(defun import-used-p (entry uses package symbol)
  (or (rule:package-import-used-p
       entry uses
       (rule:designator-plain-name symbol)
       (if (eq :uninterned (rule:node-marker symbol))
           (rule:designator-spelling symbol)
           (rule:designator-name symbol)))
      (occurs-elsewhere-p uses symbol (list package symbol))))

(defun unused-imported-symbols (rule entry uses)
  (let ((exports (apply #'append (rule:package-clauses entry "EXPORT")))
        (reexports (loop for kind in '("REEXPORT" "USE-REEXPORT" "MIX-REEXPORT")
                         append (apply #'append (rule:package-clauses entry kind)))))
    (loop for (package . symbols) in (rule:package-clauses entry "IMPORT-FROM")
          for source = (rule:designator-spelling package)
          unless (member package reexports :test #'same-name-p)
            append (loop for symbol in symbols
                         unless (or (member symbol exports :test #'same-name-p)
                                    (import-used-p entry uses package symbol))
                           collect (finding rule (rule:package-operand-location symbol)
                                            (format nil "Imported symbol '~A' from ~A is unused"
                                                    (rule:designator-name symbol) source)
                                            (rule:node-end symbol)
                                            (remove-package-operand
                                             symbol 2 symbol package))))))

(defparameter *package-rules*
  (list (rule:make-package-rule "no-package-use" :warning :practice #'no-package-use
                                :options '((:allow :names nil)))
        (rule:make-package-rule "missing-package-docstring" :info :style #'missing-package-docstring)
        (rule:make-package-rule "one-package-per-file" :info :style #'one-package-per-file)
        (rule:make-package-rule "unused-local-nicknames" :warning :cleanliness #'unused-local-nicknames
                                :symbol-uses t)
        (rule:make-package-rule "unused-imported-symbols" :warning :cleanliness #'unused-imported-symbols
                                :symbol-uses t)))
