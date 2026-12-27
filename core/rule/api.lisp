(defpackage #:mallet/rule
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/core/rule/rule))
  (:import-from #:mallet/core/rule/rule
                #:package-nickname-used-p #:package-import-used-p #:package-name-in-code-p
                #:disabled-conditional-p
                #:make-rule #:make-text-rule #:make-package-rule #:make-definition-rule #:make-tree-rule
                #:rule-name #:rule-category #:rule-severity #:rule-option #:with-rule-options
                #:function-reference #:lambda-list #:binding-match #:any-of #:read-rules #:run-rule #:rule-error
                #:exported-symbol-p #:test-package-p
                #:diagnostic #:make-diagnostic #:diagnostic-rule-name #:diagnostic-severity
                #:diagnostic-message #:diagnostic-help #:diagnostic-start #:diagnostic-end
                #:diagnostic-edits #:edit #:make-edit #:edit-start #:edit-end #:edit-replacement)
  (:import-from #:mallet/core/analysis/package-table
                #:package-entry-form #:package-entry-kind #:package-entry-operator-name
                #:package-entry-definition-p #:package-entry-name #:package-entry-documented-p
                #:package-entry-preceded-by-definition-p #:package-clauses #:package-operand-name
                #:package-operand-location #:package-operand-children #:designator-spelling #:designator-name #:designator-plain-name
                #:designator-written-name #:designator-prefix)
  (:import-from #:mallet/core/analysis/package-reference #:package-references)
  (:import-from #:mallet/core/analysis/definition
                #:definition-form #:definition-kind #:definition-name
                #:definition-docstring-required-p #:definition-documented-p #:definition-exported-p)
  (:import-from #:mallet/core/analysis/metrics
                #:map-metric-definitions #:metric-line-counts #:metric-complexity)
  (:import-from #:mallet/core/analysis/project #:test-framework-p)
  (:import-from #:mallet/core/analysis/symbol-resolve #:symbol-prefix)
  (:import-from #:mallet/core/rule/template #:template)
  (:import-from #:mallet/core/rule/pattern #:pattern #:pattern-error)
  (:import-from #:mallet/core/rule/match #:capture)
  (:import-from #:mallet/core/syntax/node
                #:node-kind #:node-start #:node-end #:node-text #:node-name #:node-value
                #:node-children #:node-parent #:node-marker #:node-prefix-end
                #:keyword-named-p #:dotted-list-dot #:tree-comment-ends #:tree-comments
                #:node-close-start #:node-feature-condition #:node-recovery-text #:node-label-number
                #:map-interpolation-forms #:unchecked-name-operand #:*form-wrapper-kinds*)
  (:export #:make-rule #:make-text-rule #:make-package-rule #:make-definition-rule #:make-tree-rule #:define-rule #:pattern
           #:map-metric-definitions #:metric-line-counts #:metric-complexity
           #:definition-form #:definition-kind #:definition-name
           #:definition-docstring-required-p #:definition-documented-p #:definition-exported-p
           #:function-reference #:lambda-list #:binding-match #:any-of #:template
           #:package-entry-form #:package-entry-kind #:package-entry-operator-name
           #:package-entry-definition-p #:package-entry-name #:package-entry-documented-p
           #:package-entry-preceded-by-definition-p #:package-clauses #:package-operand-name
           #:package-operand-location #:package-operand-children #:test-framework-p #:designator-spelling #:designator-name #:designator-plain-name
           #:designator-written-name #:designator-prefix #:symbol-prefix #:package-name-in-code-p
           #:package-nickname-used-p #:package-import-used-p
           #:capture #:read-rules #:run-rule #:exported-symbol-p #:test-package-p
           #:rule-name #:rule-category #:rule-severity #:rule-option #:with-rule-options
           #:node-kind #:node-start #:node-end #:node-text #:node-name #:node-value
           #:node-children #:node-parent #:node-marker #:node-prefix-end
           #:keyword-named-p #:dotted-list-dot #:tree-comment-ends #:tree-comments
           #:node-close-start #:node-feature-condition #:node-recovery-text #:node-label-number
           #:map-interpolation-forms #:unchecked-name-operand #:*form-wrapper-kinds* #:disabled-conditional-p
           #:package-references
           #:diagnostic #:make-diagnostic #:diagnostic-rule-name #:diagnostic-severity
           #:diagnostic-message #:diagnostic-help #:diagnostic-start #:diagnostic-end
           #:diagnostic-edits #:edit #:make-edit #:edit-start #:edit-end #:edit-replacement
           #:rule-error #:pattern-error))
(in-package #:mallet/rule)

(defun canonical-rule-name (name)
  "Return the canonical name and whether NAME is an alias for a ported rule."
  (check-type name (or string symbol))
  (let ((alias (assoc name '(("eval-usage" "no-eval" t)
                            ("ignore-errors-usage" "no-ignore-errors" t)
                            ("if-without-else" "missing-else" t)
                            ("allow-other-keys" "no-allow-other-keys")
                            ("final-newline" "missing-final-newline")
                            ("interned-package-symbol" "defpackage-interned-symbol" t)
                            ("error-with-string-only" "error-without-custom-condition" t))
                      :test #'string-equal)))
    (if alias
        (values (second alias) (third alias))
        (values name nil))))

(defun clause-options (clauses)
  (let ((options nil))
    (dolist (clause clauses)
      (destructuring-bind (key &rest arguments) clause
        (unless (or (member key '(:when :project-index)) (member key rule:*data-clause-keys*))
          (rule:invalid-rule "Unknown rule clause ~S" key))
        (unless (rule:clause-arguments-p key arguments)
          (rule:invalid-rule "Wrong number of arguments in ~S" clause))
        (when (get-properties options (list key))
          (rule:invalid-rule "Repeated rule clause ~S" key))
        (setf (getf options key) arguments)))
    options))

(defun capture-symbols (form)
  (typecase form
    (cons (nconc (capture-symbols (car form)) (capture-symbols (cdr form))))
    (symbol (let ((name (symbol-name form)))
              (when (and (symbol-package form) (< 1 (length name))
                         (char= (char name 0) #\?))
                (list form))))))

;; mallet:suppress :runtime-intern -- Rule definitions create symbols from names in the rule configuration.
(defun predicate-form (expression name patterns references lambda-lists binding-clause project-index)
  (let* ((alternatives (append (mapcar #'pattern patterns)
                               (mapcar #'function-reference references)
                               (when lambda-lists (list (apply #'lambda-list lambda-lists)))
                               (when binding-clause (list (apply #'binding-match binding-clause)))))
         (package (or (symbol-package name) *package*))
         (symbols (append (mapcan #'capture-symbols patterns)
                          (when references (list (intern "?REFERENCE" package)))
                          (when lambda-lists (list (intern "?LAMBDA-LIST" package)))
                          (when binding-clause (list (intern "?BINDING" package)))))
         (match (gensym "MATCH"))
         (bindings (loop for symbol in (remove-duplicates symbols)
                         when (every (lambda (alternative)
                                       (rule:alternative-binds-p alternative (symbol-name symbol) #'string=))
                                     alternatives)
                           collect `(,symbol (capture ,match ',symbol)))))
    (when project-index
      (push (list (intern "MATCH" (or (symbol-package name) *package*)) match) bindings))
    `(lambda (,match)
       (declare (ignorable ,match))
       (let ,bindings
         (declare (ignorable ,@(mapcar #'first bindings)))
         ,expression))))

(defmacro define-rule (name &rest clauses)
  "Define NAME from CLAUSES. In (:OPTIONS declaration ...), use the option
declarations accepted by MAKE-RULE. (:PROJECT-INDEX T) makes project facts
available in (:WHEN expression) through the lexically bound MATCH argument.
In messages and help for a function reference,
?reference prints the source reference, for example #'cl:print.
?via adds the indirect operator when present, for example \" via funcall\".
?listed prints the first matching entry as written in the rule,
for example \"cl:print\". Symbol entries use their lowercase home package
and symbol name, for example \"common-lisp:print\".
A (:LAMBDA-LIST keywords [context]) clause uses LAMBDA-LIST and binds
?lambda-list to the syntax node. In messages and help, ?context names
the defining form. A (:BINDING :UNUSED-LOCAL-FUNCTION) clause binds ?binding
to the function's syntax node. In messages and help, ?function names it.
The :UNUSED-VARIABLE and :UNUSED-LOOP-VARIABLE matchers bind ?binding to
the variable's syntax node and ?variable to its name in messages and help.
The :INDEPENDENT-LET-STAR matcher binds ?binding to the LET* form."
  (check-type name symbol)
  (let* ((options (clause-options clauses))
         (patterns (getf options :match))
         (references (getf options :function-reference))
         (lambda-lists (getf options :lambda-list))
         (binding-clause (getf options :binding))
         (matchers (append (loop for form in patterns collect `(pattern ',form))
                           (loop for reference in references collect `(function-reference ',reference))
                           (when lambda-lists
                             (list `(lambda-list ',(first lambda-lists) ,@(rest lambda-lists))))
                           (when binding-clause
                             (list `(binding-match ,(first binding-clause)))))))
    (unless (and matchers (getf options :message) (getf options :severity))
      (rule:invalid-rule "Expected matchers, a message and a severity in ~S" name))
    `(defparameter ,name
       (make-rule :name ,(string-downcase (symbol-name name))
                  :match ,(if (rest matchers) `(any-of ,@matchers) (first matchers))
                  ,@(loop for (key arguments) on options by #'cddr
                          unless (member key '(:match :function-reference :lambda-list :binding))
                            append (list key
                                         (case key
                                           (:when (predicate-form (first arguments) name patterns
                                                                  references lambda-lists binding-clause
                                                                  (first (getf options :project-index))))
                                           ((:inside :not-inside) `(pattern ',(first arguments)))
                                           ((:dialect :files :options) `',arguments)
                                           (:fix `(template ',(first arguments)))
                                           (:at `',(first arguments))
                                           (otherwise (first arguments)))))))))
