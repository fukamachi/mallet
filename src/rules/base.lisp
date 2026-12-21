(defpackage #:mallet/rules/base
  (:use #:cl)
  (:local-nicknames
   (#:a #:alexandria)
   (#:parser #:mallet/parser)
   (#:utils #:mallet/utils)
   (#:violation #:mallet/violation)
   (#:suppression #:mallet/suppression))
  (:import-from #:mallet/utils
                #:symbol-name-from-string)
  (:export #:rule
           #:rule-name
           #:rule-description
           #:rule-severity
           #:rule-category
           #:rule-type
           #:rule-enabled-p
           #:rule-file-types
           #:enable-rule
           #:disable-rule
           #:symbol-name-from-string
           #:symbol-matches-p
           #:body-docstring
           #:keyword-symbol-string-p
           #:coalton-form-p
           #:check-text
           #:check-tokens
           #:check-form
           #:check-form-recursive
           #:make-fix
           #:*lint-source*
           #:make-lint-source
           #:file-source-text
           #:file-source-forms
           #:traverse-expr
           #:with-safe-cons-expr
           #:with-safe-code-expr
           #:should-create-violation-p
           #:find-actual-position
           #:collect-violations-from-subexprs
           ;; Test framework detection
           #:*known-test-frameworks*
           #:defpackage-uses-test-framework-p
           #:tokens-use-test-framework-p
           ;; Coalton rule base class
           #:coalton-rule
           #:coalton-aware-p
           ;; Auto-fix helpers
           #:find-clause-boundaries
           #:find-clause-line-range
           #:find-expression-end-position
           #:find-comment-start))
(in-package #:mallet/rules/base)

(defstruct (lint-source (:constructor make-lint-source (file text forms)))
  (file nil :read-only t)
  (text nil :read-only t)
  (forms nil :read-only t))

(defvar *lint-source* nil)

(defun lint-source-for-file (file)
  (when (and *lint-source* (equal file (lint-source-file *lint-source*)))
    *lint-source*))

(defun file-source-text (file)
  (let ((source (lint-source-for-file file)))
    (if source
        (lint-source-text source)
        (uiop:read-file-string file))))

(defun file-source-forms (file &optional (text (file-source-text file)))
  (let ((source (lint-source-for-file file)))
    (if (and source (string= text (lint-source-text source)))
        (lint-source-forms source)
        (nth-value 0 (parser:parse-forms text file)))))

;;; Rule class

(defclass rule ()
  ((name
    :initarg :name
    :reader rule-name
    :type keyword
    :documentation "Rule identifier (keyword)")
   (description
    :initarg :description
    :reader rule-description
    :type string
    :documentation "Human-readable description")
   (severity
    :initarg :severity
    :accessor rule-severity
    :type (member :error :warning :info)
    :documentation "Default severity level")
   (category
    :initarg :category
    :initform nil
    :reader rule-category
    :type (or null (member :correctness :suspicious :cleanliness :style :practice :format :metrics))
    :documentation "Rule category for grouping and filtering")
   (type
    :initarg :type
    :initform :form
    :reader rule-type
    :type (member :text :token :form :pattern)
    :documentation "Rule type determines when it runs")
   (enabled
    :initarg :enabled
    :initform t
    :accessor rule-enabled-p
    :type boolean
    :documentation "Whether the rule is enabled")
   (file-types
    :initarg :file-types
    :initform '(:lisp)
    :reader rule-file-types
    :type list
    :documentation "List of file extensions this rule applies to (e.g., :lisp, :asd, :coal)"))
  (:documentation "Base class for linting rules."))

(defgeneric coalton-aware-p (rule)
  (:documentation "Return T if RULE can process Coalton toplevel forms.
By default rules skip Coalton forms (return NIL). Rules that understand Coalton
syntax can override this method to return T, which bypasses the Coalton skip.")
  (:method ((rule rule)) nil))

(defclass coalton-rule (rule)
  ()
  (:documentation "Base class for rules that only run inside coalton-toplevel forms.
Unlike the default rule class (which skips coalton-toplevel), coalton-rule subclasses
ONLY fire when check-form receives a coalton-toplevel form."))

(defun enable-rule (rule)
  "Enable RULE."
  (setf (rule-enabled-p rule) t))

(defun disable-rule (rule)
  "Disable RULE."
  (setf (rule-enabled-p rule) nil))

;;; Helper functions for string-based symbol handling

(defun symbol-matches-p (str name)
  "Check if string-based symbol STR matches NAME (case-insensitive).
Only matches package-qualified symbols (e.g., \"PACKAGE:IF\").
String literals without colons are not considered symbols and will not match.
This prevents false positives from string literals like \"IF\" in code.

Note: Automatically calls symbol-name-from-string on STR, so callers should pass
the full symbol string (e.g., \"CURRENT:IF\") not the extracted name."
  (and (stringp str)
       (find #\: str)  ; Require colon to distinguish symbols from string literals
       (string-equal (symbol-name-from-string str) name)))

(defun keyword-symbol-string-p (str)
  "Return T if STR represents a keyword symbol (starts with colon, e.g. \":let*\").
Keyword symbols are self-evaluating data values, not operators or form heads."
  (and (stringp str)
       (> (length str) 0)
       (char= (char str 0) #\:)))

(defun coalton-form-p (form)
  "Check if FORM is a Coalton toplevel form.
Coalton code is written in (coalton-toplevel ...) or (coalton:coalton-toplevel ...).
Form-level linting rules should skip Coalton forms as they have different semantics."
  (when form
    ;; Extract expression from form object (try form-expr accessor, fall back to form itself)
    (let ((expr (handler-case
                    (mallet/parser:form-expr form)
                  (error () form))))
      (when (consp expr)
        (let* ((head (first expr))
               (symbol-name (typecase head
                              (string (symbol-name-from-string head))
                              (symbol (symbol-name head))
                              (otherwise nil))))
          (and symbol-name
               (string-equal symbol-name "coalton-toplevel")))))))

;;; Generic functions for rule checking

(defgeneric check-text (rule text file)
  (:documentation "Check TEXT from FILE using RULE.
Returns a list of VIOLATION objects."))

(defgeneric check-tokens (rule tokens file)
  (:documentation "Check TOKENS from FILE using RULE.
Returns a list of VIOLATION objects."))

(defgeneric check-form (rule form file)
  (:documentation "Check FORM from FILE using RULE.
Returns a list of VIOLATION objects."))

;;; Generic function for fix generation

(defgeneric make-fix (rule text file violation)
  (:documentation "Generate fix metadata for VIOLATION from RULE.

RULE - The rule instance that detected the violation
TEXT - The full file text (for text-level fixes)
FILE - The file being fixed
VIOLATION - The violation to fix

Returns a VIOLATION-FIX struct if the violation is auto-fixable, NIL otherwise.

Rules can implement this method to provide auto-fix support. The default
implementation returns NIL (not fixable).

Example:
  (defmethod make-fix ((rule trailing-whitespace-rule) text file violation)
    (let* ((line-num (violation-line violation))
           (line (get-line text line-num)))
      (make-violation-fix
        :type :replace-line
        :line-number line-num
        :replacement-content (string-right-trim '(#\\Space #\\Tab) line))))")
  (:method ((rule rule) text file violation)
    "Default implementation - not auto-fixable."
    (declare (ignore text file violation))
    nil))

;; Skip Coalton forms for all form-level rules unless the rule opts in.
;; Coalton has different semantics (variable scoping, control flow, etc.)
;; so Common Lisp linting rules don't apply by default.
;; coalton-rule subclasses are excluded: they have their own :around below.
;; Rules may opt in by implementing (coalton-aware-p rule) => T.
(defmethod check-form :around ((rule rule) form file)
  "Skip Coalton toplevel forms unless the rule opts in via coalton-aware-p."
  (if (and (not (typep rule 'coalton-rule))
           (not (coalton-aware-p rule))
           (coalton-form-p form))
      nil  ; Return empty violations list for Coalton forms
      (call-next-method)))  ; Call the actual rule implementation

;; Coalton-specific rules only run inside coalton-toplevel forms.
(defmethod check-form :around ((rule coalton-rule) form file)
  "Only process Coalton toplevel forms; skip all other forms."
  (if (coalton-form-p form)
      (call-next-method)
      nil))

;;; Recursive form checking with suppression support

(defgeneric check-form-recursive (rule expr file line column &optional function-name position-map)
  (:documentation "Recursively check an expression and its nested forms.
This generic function is provided for rules to use when they need to recursively check nested forms.
It automatically handles declare-based suppressions through its :around method.

RULE - The rule doing the checking
EXPR - The expression to check (not a form object, but the actual list expression)
FILE - The file being checked
LINE - Line number of the expression
COLUMN - Column number of the expression
FUNCTION-NAME - Optional function name context for function-specific suppressions
POSITION-MAP - Optional position map for looking up exact positions of subexpressions

Rules should call this method when recursing into nested forms to ensure suppressions are handled."))

(defmethod check-form-recursive :around ((rule rule) expr file line column &optional function-name position-map)
  "Handle declare-based and next-form suppressions automatically for recursive checking.

This :around method:
- Detects (declaim (mallet:suppress-next ...)) sub-forms, registers them as next-form
  suppressions, and returns nil immediately (no rule checking on the declaim itself).
- Consumes any pending next-form suppression (set by a preceding suppress-next declaim
  sibling) and applies it as a temporary scope suppression for the current form.
- Checks for (declare (mallet:suppress ...)) forms in the expression body and applies
  them as scope suppressions."
  (declare (ignore position-map))
  ;; Use dynamic lookup to avoid circular dependency with engine package
  ;; The *suppression-state* special variable is bound by the engine during linting
  (let ((state-symbol (find-symbol "*SUPPRESSION-STATE*" "MALLET/ENGINE")))
    (if (not (and state-symbol (boundp state-symbol) (symbol-value state-symbol)))
        ;; No suppression state bound (e.g., in unit tests), just call method
        (call-next-method)
        (let ((state (symbol-value state-symbol)))
          (cond
            ;; Suppress-next declaim embedded in a form body: register it and return nil.
            ;; The next sibling call to check-form-recursive will consume the suppression.
            ((and (suppression:mallet-declaim-p expr)
                  (suppression:mallet-suppress-next-p expr))
             (suppression:set-next-form-suppression
               state (suppression:extract-suppress-next-rules expr))
             nil)

            (t
             ;; Consume any suppress-next set by a preceding declaim sibling.
             ;; This is a one-time consume: cleared here so deeper recursive calls
             ;; do not inherit it.
             (let ((next-rules (suppression:consume-next-form-suppression state))
                   (declare-suppressions (extract-declare-suppressions expr)))
               ;; Push suppressions onto scope (next-form first so it can be popped last)
               (when next-rules
                 (suppression:push-scope-suppression state next-rules))
               (when declare-suppressions
                 (suppression:push-scope-suppression state declare-suppressions))

               (unwind-protect
                    (if (suppression:rule-suppressed-p
                          state (rule-name rule)
                          :form-type (if function-name :function-body :lexical-scope)
                          :function-name function-name)
                        nil              ; suppressed — return empty violations list
                        (call-next-method))
                 ;; If a suppress-next declaim was the last sub-form in this body
                 ;; (no following sibling consumed it), clear the leaked state now
                 ;; so it does not silently suppress violations in the next form.
                 (setf (suppression:next-form-suppressions state) nil)
                 ;; Always pop in reverse push order
                 (when declare-suppressions
                   (suppression:pop-scope-suppression state))
                 (when next-rules
                   (suppression:pop-scope-suppression state))))))))))


(defun form-can-have-declarations-p (form-head)
  "Check if FORM-HEAD represents a form that can have declarations."
  (let ((form-head-name (typecase form-head
                          (string (symbol-name-from-string form-head))
                          (symbol (symbol-name form-head)))))
    (when form-head-name
      (member form-head-name
              '("LET" "LET*" "FLET" "LABELS" "LOCALLY"
                "LAMBDA" "DEFUN" "DEFMETHOD" "DEFMACRO"
                "WITH-OPEN-FILE" "WITH-OUTPUT-TO-STRING"
                "WITH-INPUT-FROM-STRING" "HANDLER-BIND"
                "HANDLER-CASE" "RESTART-BIND" "RESTART-CASE")
              :test #'string-equal))))

(defun declare-form-p (form)
  "Check if FORM is a DECLARE form."
  (and (consp form)
       (or (eq (first form) 'declare)
           (and (stringp (first form))
                (string-equal (symbol-name-from-string (first form)) "DECLARE")))))

(defun body-docstring (body)
  "Return the docstring in BODY, the forms following a lambda list, or NIL.
Per CLHS 3.4.11, the docstring may appear among the leading declare forms, and a
string is only a docstring when a declare form or another body form follows it."
  (let ((body (member-if-not #'declare-form-p body)))
    (when (and (consp body)
               (stringp (first body))
               (consp (rest body)))
      (first body))))

(defun mallet-suppress-declaration-p (decl-head)
  "Check if DECL-HEAD represents a mallet:suppress declaration."
  (or (and (symbolp decl-head)
           (eq (symbol-package decl-head) (find-package "MALLET"))
           (string-equal (symbol-name decl-head) "SUPPRESS"))
      (and (stringp decl-head)
           (search "MALLET:suppress" decl-head :test #'char-equal))))

;; mallet:suppress :runtime-intern -- Legacy suppression matching compares rule names as keywords.
(defun normalize-rule-to-keyword (rule)
  "Convert RULE to a keyword, handling various input formats."
  (typecase rule
    (keyword
     rule)
    (symbol
     (intern (symbol-name rule) :keyword))
    (string
     (let ((name (string-upcase (symbol-name-from-string rule))))
       (intern (if (utils:keyword-string-p name)
                   (subseq name 1)
                   name)
               :keyword)))
    (otherwise
     rule)))


(defun extract-declare-suppressions (expr)
  "Extract mallet:suppress declarations from the body of EXPR.
Returns a list of rule keywords to suppress, or NIL if no suppressions found.

Handles forms like:
  (let (...)
    (declare (mallet:suppress rule1 rule2))
    ...)
  (locally
    (declare (mallet:suppress rule1))
    ...)"
  (when (and (consp expr) (consp (cdr expr)))
    (let ((form-head (first expr))
          (form-body (find-form-body expr)))
      (when (and form-body (form-can-have-declarations-p form-head))
        (loop for form in form-body
              while (declare-form-p form)
              append (loop for declaration in (rest form)
                           when (and (consp declaration)
                                     (mallet-suppress-declaration-p (first declaration)))
                             append (mapcar #'normalize-rule-to-keyword
                                            (rest declaration))))))))


(defun find-form-body (expr)
  "Find the body of a form that may contain declarations.
Returns the body portion where declarations and code would be, or NIL if not applicable."
  (when (consp expr)
    (let ((form-head (first expr)))
      (cond
        ;; Forms where body starts after skipping one element (bindings/lambda-list)
        ;; LET, LET*, FLET, LABELS, LAMBDA, WITH-* forms, HANDLER-BIND, RESTART-BIND
        ((or (symbol-matches-p form-head "LET")
             (symbol-matches-p form-head "LET*")
             (symbol-matches-p form-head "FLET")
             (symbol-matches-p form-head "LABELS")
             (symbol-matches-p form-head "LAMBDA")
             (symbol-matches-p form-head "WITH-OPEN-FILE")
             (symbol-matches-p form-head "WITH-OUTPUT-TO-STRING")
             (symbol-matches-p form-head "WITH-INPUT-FROM-STRING")
             (symbol-matches-p form-head "HANDLER-BIND")
             (symbol-matches-p form-head "RESTART-BIND"))
         (when (consp (cdr expr))
           (cddr expr)))

        ;; LOCALLY - body starts immediately
        ((symbol-matches-p form-head "LOCALLY")
         (cdr expr))

        ;; DEFUN, DEFMACRO - skip name and lambda list (2 elements)
        ((or (symbol-matches-p form-head "DEFUN")
             (symbol-matches-p form-head "DEFMACRO"))
         (when (and (consp (cdr expr)) (consp (cddr expr)))
           (cdddr expr)))

        ;; DEFMETHOD - more complex due to qualifiers
        ((symbol-matches-p form-head "DEFMETHOD")
         (let ((rest (cdr expr)))
           (when rest
             (setf rest (cdr rest))  ; Skip method name
             ;; Skip qualifiers (symbols before lambda list)
             (loop while (and rest (not (listp (car rest))))
                   do (setf rest (cdr rest)))
             (when (consp rest)
               (cdr rest)))))  ; Skip lambda list

        ;; HANDLER-CASE, RESTART-CASE - only check protected form
        ((or (symbol-matches-p form-head "HANDLER-CASE")
             (symbol-matches-p form-head "RESTART-CASE"))
         (when (consp (cdr expr))
           (list (cadr expr))))

        (t nil)))))


;;; Suppression checking helper

(defun should-create-violation-p (rule)
  "Check if a violation should be created for RULE based on current suppression state.
Returns T if violation should be created, NIL if rule is currently suppressed.

This function checks the dynamic *SUPPRESSION-STATE* variable and determines
if the rule is suppressed at the current scope."
  ;; Use dynamic lookup to avoid circular dependency
  (let ((state-symbol (find-symbol "*SUPPRESSION-STATE*" "MALLET/ENGINE")))
    (if (and state-symbol (boundp state-symbol) (symbol-value state-symbol))
        ;; Check if rule is suppressed
        (not (funcall (find-symbol "RULE-SUPPRESSED-P" "MALLET/SUPPRESSION")
                      (symbol-value state-symbol)
                      (rule-name rule)
                      :form-type :lexical-scope))
        ;; No suppression state (e.g., in unit tests), allow violation
        t)))

;;; Helper functions for recursive form checking

(defun find-actual-position (expr position-map fallback-line fallback-column)
  "Find actual position for EXPR using POSITION-MAP, with fallback.
Returns two values: actual line and actual column.

If POSITION-MAP is provided and contains a position for EXPR, returns the mapped position.
Otherwise, returns the fallback position."
  (if position-map
      (mallet/parser:find-position expr position-map fallback-line fallback-column)
      (values fallback-line fallback-column)))

(defun collect-violations-from-subexprs (rule subexprs file line column position-map)
  "Recursively check SUBEXPRS (a list or single expr) and return collected violations.

SUBEXPRS can be:
  - A list of expressions (each checked in sequence, including single cons)
  - NIL (returns empty violations list)
  - An atom (returns empty violations list)

Uses single-pass traversal to avoid the performance issue of calling
a:proper-list-p before iterating. Stops immediately if SUBEXPRS has
an improper tail (not a cons).

This function is designed to replace these common patterns:

Pattern 1 - Checking head (single expression):
  (when (consp head)
    (let ((nested (check-form-recursive rule head ...)))
      (setf violations (nconc violations nested))))
Becomes:
  (a:nconcf violations (collect-violations-from-subexprs rule head ...))

Pattern 2 - Checking rest-args (list of expressions):
  (when (a:proper-list-p rest-args)  ; O(n) traversal
    (dolist (subexpr rest-args)       ; O(n) traversal again
      (let ((nested (check-form-recursive rule subexpr ...)))
        (setf violations (nconc violations nested)))))
Becomes:
  (a:nconcf violations (collect-violations-from-subexprs rule rest-args ...))"
  (cond
    ;; NIL - empty list, no violations
    ((null subexprs)
     nil)

    ;; List (including single cons) - iterate and check each element
    ((listp subexprs)
     (let ((violations '()))
       (loop for rest on subexprs
             while (consp rest)
             for subexpr = (car rest)
             do (a:nconcf violations
                          (check-form-recursive rule subexpr file line column nil position-map)))
       violations))

    ;; Atom - not a form to check, return empty
    (t
     nil)))

;;; Generic traversal with cycle detection

(defun traverse-expr (expr function &key (traverse-lists t))
  "Traverse EXPR, calling FUNCTION on each sub-expression with cycle detection.

FUNCTION is called with each expression encountered during traversal.
The traversal automatically handles circular structures by tracking visited cons cells.

If TRAVERSE-LISTS is T (default), recursively traverses both CAR and CDR of cons cells.
If TRAVERSE-LISTS is NIL, only traverses CAR of proper lists (useful for walking code).

Example usage:
  ;; Collect all strings in an expression
  (let ((strings '()))
    (traverse-expr expr
      (lambda (e) (when (stringp e) (push e strings))))
    strings)

  ;; Check if any subexpression matches a pattern
  (let ((found nil))
    (traverse-expr expr
      (lambda (e) (when (my-pattern-p e) (setf found t))))
    found)"
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((traverse (e)
               (cond
                 ;; Atoms - call function on them
                 ((not (consp e))
                  (funcall function e))
                 ;; Cons cells - check for cycles and recurse
                 (t
                  (unless (gethash e visited)
                    (setf (gethash e visited) t)
                    ;; Call function on the cons cell itself
                    (funcall function e)
                    ;; Traverse car
                    (traverse (car e))
                    ;; Traverse cdr based on mode
                    (if traverse-lists
                        ;; Full tree traversal mode - traverse any cdr
                        (traverse (cdr e))
                        ;; List traversal mode - only traverse cdr if it's a cons (proper list)
                        (when (consp (cdr e))
                          (traverse (cdr e)))))))))
      (traverse expr)
      nil)))

;;; Safe expression checking with cycle detection

(defmacro with-safe-cons-expr ((expr visited) &body body)
  "Execute BODY only if EXPR is safe to check (cons, proper list, not visited).
Automatically marks EXPR as visited before executing BODY.

This macro handles three common safety checks for recursive expression analysis:
1. EXPR must be a cons cell (not an atom)
2. EXPR must be a proper list (not a malformed dotted pair from parse errors)
3. EXPR must not have been visited yet (prevents infinite loops on circular structures)

Example usage:
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((check-expr (expr)
               (with-safe-cons-expr (expr visited)
                 ;; Your rule-specific logic here
                 (when (some-pattern-p expr)
                   (report-violation))
                 ;; Recurse on subexpressions
                 (dolist (subexpr (rest expr))
                   (check-expr subexpr)))))
      (check-expr my-form)))"
  (let ((expr-var (gensym "EXPR")))
    `(let ((,expr-var ,expr))
       (when (and (consp ,expr-var)
                  (a:proper-list-p ,expr-var)
                  (not (gethash ,expr-var ,visited)))
         (setf (gethash ,expr-var ,visited) t)
         ,@body))))

(defmacro with-safe-code-expr ((expr visited) &body body)
  "Execute BODY only if EXPR is safe to check (proper list, not visited, not quoted).
Automatically:
1. Checks EXPR is a cons and proper list (not dotted pair)
2. Marks EXPR as visited (cycle detection)
3. Skips QUOTE forms (data, not code)

The body can then decide how to handle string-headed forms and other cases.

Example usage:
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((check-expr (expr)
               (with-safe-code-expr (expr visited)
                 ;; Your rule-specific logic here
                 (when (some-pattern-p expr)
                   (report-violation))
                 ;; Recurse on subexpressions
                 (dolist (subexpr (rest expr))
                   (check-expr subexpr)))))
      (check-expr my-form)))"
  (let ((expr-var (gensym "EXPR"))
        (head-var (gensym "HEAD"))
        (block-name (gensym "BLOCK")))
    `(let ((,expr-var ,expr))
       (block ,block-name
         (when (and (consp ,expr-var)
                    (a:proper-list-p ,expr-var)
                    (not (gethash ,expr-var ,visited)))
           (setf (gethash ,expr-var ,visited) t)

           (let ((,head-var (first ,expr-var)))
             ;; Skip QUOTE forms - they contain data, not code
             (when (or (eq ,head-var 'cl:quote)
                       (eq ,head-var 'quote)
                       (symbol-matches-p ,head-var "QUOTE"))
               (return-from ,block-name nil)))

           ,@body)))))

;;; Test Framework Detection

(defparameter *known-test-frameworks*
  '("ROVE" "FIVEAM" "5AM" "FIASCO" "PARACHUTE" "COALTON-TESTING" "LISP-UNIT2" "CLUNIT" "TRY")
  "List of known Common Lisp test framework package names (uppercase, without package prefix).")

(defun normalize-framework-name (pkg)
  "Extract and uppercase the package name from PKG, stripping any package prefix.
Handles strings like \"#:ROVE\", \":CL\", \"CURRENT:CL\", \"rove\"."
  (let* ((str (string-upcase (if (stringp pkg) pkg (string pkg))))
         (colon-pos (position #\: str :from-end t)))
    (if colon-pos
        (subseq str (1+ colon-pos))
        str)))

(defun framework-name-p (name known extra)
  "Return T if NAME (already normalized/uppercased) is in KNOWN or EXTRA framework lists."
  (or (member name known :test #'string=)
      (and extra
           (member name extra :test #'string-equal))))

(defun defpackage-uses-test-framework-p (clauses &optional extra-frameworks)
  "Return T if CLAUSES contains a :USE or :IMPORT-FROM clause referencing a known test framework.
CLAUSES is the list of clauses from a parsed defpackage expression (i.e., cddr of the defpackage).
EXTRA-FRAMEWORKS is an optional list of additional framework names (strings, case-insensitive)."
  (dolist (clause clauses)
    (when (and (consp clause)
               (stringp (first clause))
               (or (string-equal (first clause) ":use")
                   (string-equal (first clause) ":import-from")))
      (let ((packages (if (string-equal (first clause) ":import-from")
                          ;; :import-from has the package name as first arg, rest are symbols
                          (list (second clause))
                          ;; :use has all args as package names
                          (rest clause))))
        (dolist (pkg packages)
          (when (stringp pkg)
            (let ((name (normalize-framework-name pkg)))
              (when (framework-name-p name *known-test-frameworks* extra-frameworks)
                (return-from defpackage-uses-test-framework-p t))))))))
  nil)

(defun defpackage-token-p (tok)
  "Return T if TOK is a DEFPACKAGE or DEFINE-PACKAGE symbol token."
  (and (eq (parser:token-type tok) :symbol)
       (let ((name (symbol-name-from-string (parser:token-raw tok))))
         (or (string-equal name "DEFPACKAGE")
             (string-equal name "DEFINE-PACKAGE")))))

(defun tokens-use-test-framework-p (tokens)
  "Return T if TOKENS contain a DEFPACKAGE or DEFINE-PACKAGE form that :USE or :IMPORT-FROM
a known test framework. Scans until the form's closing paren (tracked via paren depth)."
  (let ((toks (coerce tokens 'vector))
        (n (length tokens)))
    ;; Find DEFPACKAGE / DEFINE-PACKAGE token
    (loop for i from 0 below n
          for tok = (aref toks i)
          when (defpackage-token-p tok)
            do (let ((clause-state nil) ; NIL, :use, :import-from, or :skip
                     (depth 0)
                     (started nil))
                 (loop for j from (1+ i) below n
                       for t2 = (aref toks j)
                       for ttype = (parser:token-type t2)
                       do (cond
                            ;; Track paren depth to know when defpackage form ends
                            ((eq ttype :open-paren)
                             (incf depth)
                             (setf started t))
                            ((eq ttype :close-paren)
                             (decf depth)
                             ;; If we were inside the form and depth drops below 0,
                             ;; the defpackage form has ended.
                             (when (and started (minusp depth))
                               (return)))
                            ;; :use keyword starts a :use clause (check all symbols)
                            ((and (eq ttype :symbol)
                                  (string-equal (parser:token-raw t2) ":use"))
                             (setf clause-state :use))
                            ;; :import-from keyword starts an :import-from clause
                            ;; (check only first symbol = the package name)
                            ((and (eq ttype :symbol)
                                  (string-equal (parser:token-raw t2) ":import-from"))
                             (setf clause-state :import-from))
                            ;; Another keyword (like :export, :local-nicknames) resets
                            ((and (eq ttype :symbol)
                                  (utils:keyword-string-p (parser:token-raw t2)))
                             (setf clause-state nil))
                            ;; Check package name tokens when inside :use or :import-from
                            ((and (member clause-state '(:use :import-from))
                                  (eq ttype :symbol)
                                  (not (utils:keyword-string-p (parser:token-raw t2))))
                             (let ((name (normalize-framework-name (parser:token-raw t2))))
                               (when (framework-name-p name *known-test-frameworks* nil)
                                 (return-from tokens-use-test-framework-p t)))
                             ;; For :import-from, only the first symbol is the package name.
                             ;; After checking it, skip remaining symbols in this clause.
                             (when (eq clause-state :import-from)
                               (setf clause-state :skip)))))
                 ;; Reset for next DEFPACKAGE if any
                 (setf clause-state nil))))
  nil)

;;; Auto-Fix Helpers

(defun find-clause-boundaries (text violation-line clause-keyword)
  "Find the start and end line numbers of a clause.
TEXT is the full source text.
VIOLATION-LINE is a line number (1-based) that's within the clause.
CLAUSE-KEYWORD is a string to search for (e.g., \":local-nicknames\").

Returns (values start-line end-line) or (values nil nil) if not found.

This searches backwards from VIOLATION-LINE to find the clause keyword,
then scans forward counting parens to find where the clause ends."
  (check-type text string)
  (check-type violation-line integer)
  (check-type clause-keyword string)

  (let ((lines (uiop:split-string text :separator '(#\Newline)))
        (start-line nil)
        (end-line nil))

    ;; Search backwards from violation-line to find the clause keyword
    (loop for line-num from (1- violation-line) downto 1
          for line-text = (nth (1- line-num) lines)
          when (search clause-keyword line-text :test #'char-equal)
            do (setf start-line line-num)
               (return))

    (unless start-line
      (return-from find-clause-boundaries (values nil nil)))

    ;; Find where the clause ends by scanning forward and counting parens
    (let ((paren-depth 0)
          (found-open nil))
      (loop for line-num from start-line to (length lines)
            for line-text = (nth (1- line-num) lines)
            do (loop for ch across line-text
                     do (cond
                          ((char= ch #\()
                           (incf paren-depth)
                           (setf found-open t))
                          ((char= ch #\))
                           (decf paren-depth)
                           (when (and found-open (zerop paren-depth))
                             (setf end-line line-num)
                             (return)))))
            until end-line))

    (values start-line end-line)))

(defun find-clause-line-range (text violation-line clause-keyword)
  "Find the line range of a clause by searching for CLAUSE-KEYWORD.
TEXT is the full source text.
VIOLATION-LINE is a line number (1-based) that's within the clause.
CLAUSE-KEYWORD is a string to search for (e.g., \":local-nicknames\").

Returns a violation-fix with :type :delete-lines, or NIL if not found.

Useful for minimal auto-fixes that preserve comments and formatting."
  (multiple-value-bind (start-line end-line)
      (find-clause-boundaries text violation-line clause-keyword)
    (if (and start-line end-line)
        (violation:make-violation-fix
         :type :delete-lines
         :start-line start-line
         :end-line end-line)
        nil)))

(defun find-expression-end-position (text start-line start-column)
  "Find the end position of an expression starting at (START-LINE, START-COLUMN).
TEXT is the full source text.
START-LINE is 1-based.
START-COLUMN is 0-based, pointing to the opening paren.

Returns (values end-line end-column) where end-column is 0-based and points
one past the closing paren, or NIL if not found.

Uses paren counting with basic string/char literal handling."
  (check-type text string)
  (check-type start-line (integer 1))
  (check-type start-column (integer 0))

  (let ((lines (uiop:split-string text :separator '(#\Newline)))
        (paren-depth 0)
        (found-open nil)
        (in-string nil)
        (in-char nil)
        (escape-next nil))

    ;; Start from the specified position
    (loop for line-num from start-line to (length lines)
          for line-text = (nth (1- line-num) lines)
          for start-col = (if (= line-num start-line) start-column 0)
          do (loop for col from start-col below (length line-text)
                   for ch = (char line-text col)
                   do (cond
                        ;; Handle escape sequences
                        (escape-next
                         (setf escape-next nil))

                        ;; Inside string literal
                        (in-string
                         (cond
                           ((char= ch #\\)
                            (setf escape-next t))
                           ((char= ch #\")
                            (setf in-string nil))))

                        ;; Inside character literal
                        (in-char
                         (setf in-char nil))

                        ;; Start of string literal
                        ((char= ch #\")
                         (setf in-string t))

                        ;; Start of character literal (#\x)
                        ((and (char= ch #\#)
                              (< (1+ col) (length line-text))
                              (char= (char line-text (1+ col)) #\\))
                         (setf in-char t))

                        ;; Count parens only when not in string/char
                        ((char= ch #\()
                         (incf paren-depth)
                         (setf found-open t))

                        ((char= ch #\))
                         (decf paren-depth)
                         (when (and found-open (zerop paren-depth))
                           ;; Found the end - return position after the closing paren
                           (return-from find-expression-end-position
                             (values line-num (1+ col))))))))

    ;; Didn't find balanced expression
    nil))

(defun find-comment-start (text)
  "Find the position of the first comment character (;) in TEXT,
ignoring semicolons inside string literals.
Returns NIL if no comment found."
  (check-type text string)
  (let ((in-string nil)
        (escape-next nil))
    (loop for i from 0 below (length text)
          for ch = (char text i)
          do (cond
               ;; Handle escape sequences
               (escape-next
                (setf escape-next nil))
               ;; Inside string
               (in-string
                (cond
                  ((char= ch #\\)
                   (setf escape-next t))
                  ((char= ch #\")
                   (setf in-string nil))))
               ;; Start of string
               ((char= ch #\")
                (setf in-string t))
               ;; Found comment (not in string)
               ((char= ch #\;)
                (return-from find-comment-start i))))
    nil))
