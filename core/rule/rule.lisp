(defpackage #:mallet/core/rule/rule
  (:use #:cl)
  (:local-nicknames (#:shape #:mallet/core/analysis/shape)
                    (#:node #:mallet/core/syntax/node)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:source #:mallet/core/source/text)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:pat #:mallet/core/rule/pattern)
                    (#:matcher #:mallet/core/rule/match)
                    (#:fix #:mallet/core/rule/template)
                    (#:reference #:mallet/core/analysis/function-reference)
                    (#:project #:mallet/core/analysis/project)
                    (#:packages #:mallet/core/analysis/package-table)
                    (#:definitions #:mallet/core/analysis/definition)
                    (#:uses #:mallet/core/analysis/symbol-use)
                    (#:lambdas #:mallet/core/analysis/lambda-list)
                    (#:binding #:mallet/core/analysis/binding))
  (:import-from #:mallet/core/rule/match #:make-match)
  (:import-from #:mallet/core/rule/template #:rule-error #:invalid-rule #:map-template)
  (:export #:make-rule #:rule #:rule-name #:rule-match #:rule-message #:rule-help
           #:rule-severity #:rule-dialect #:rule-files #:rule-inside #:rule-not-inside #:rule-at
           #:make-text-rule #:make-package-rule #:make-definition-rule #:make-tree-rule #:run-file-check
           #:rule-name-loaded-p #:disabled-conditional-p
           #:rule-text-check #:rule-token-check-p #:rule-disabled-code-p
           #:rule-code-p #:rule-category #:rule-option #:with-rule-options
           #:with-rule-severity #:with-rule-category #:rule-option-declared-p
           #:rule-project-index #:rule-needs-project-index-p #:exported-symbol-p #:test-package-p
           #:function-reference #:function-reference-name #:function-reference-packages
           #:lambda-list #:lambda-list-matcher #:binding-match #:binding-matcher #:local-function-matcher-p
           #:package-matcher #:definition-matcher
           #:any-of #:any-of-matchers
           #:diagnostic #:make-diagnostic #:diagnostic-rule-name #:diagnostic-severity #:diagnostic-message
           #:diagnostic-location #:diagnostic-reported-line #:diagnostic-help #:diagnostic-start #:diagnostic-end #:diagnostic-edits
           #:edit #:make-edit #:edit-start #:edit-end #:edit-replacement #:edit-template-captures #:edit-package-entry
           #:run-rule #:rule-error #:read-rules
           #:rule-option-error #:rule-option-error-reason #:rule-option-error-option
           #:alternatives #:eligible-file-p #:prepare-matcher #:try-alternative
           #:collected-diagnostics #:diagnostic-before-p
           #:deferred-package-matcher-p #:finish-package-matcher
           #:package-nickname-used-p #:package-import-used-p
           #:package-name-in-code-p
           #:invalid-rule #:alternative-binds-p #:*data-clause-keys* #:clause-arguments-p))
(in-package #:mallet/core/rule/rule)

(defstruct (function-reference (:constructor make-function-reference (packages name spelling)))
  (packages nil :type list :read-only t)
  (name "" :type string :read-only t)
  (spelling "" :type string :read-only t))

(defun function-reference (input)
  (check-type input (or symbol string))
  (let ((pattern (handler-case (pat:pattern input)
                   (pat:pattern-error ()
                     (invalid-rule "Expected a qualified function name, got ~S" input)))))
    (unless (eq :symbol (pat:pattern-kind pattern))
      (invalid-rule "Expected a qualified function name, got ~S" input))
    (make-function-reference
     (pat:pattern-packages pattern)
     (pat:pattern-value pattern)
     (etypecase input
       (string input)
       (symbol (string-downcase
                (concatenate 'string (package-name (symbol-package input)) ":" (symbol-name input))))))))

(defparameter *binding-matcher-kinds*
  '(:unused-local-function :unused-loop-variable :independent-let-star :unused-variable))

(defstruct (binding-matcher (:constructor make-binding-matcher (kind)))
  (kind :unused-local-function :type keyword :read-only t))

(defun binding-match (kind)
  (unless (member kind *binding-matcher-kinds*)
    (invalid-rule "Unknown binding matcher ~S" kind))
  (make-binding-matcher kind))

(defstruct (lambda-list-matcher (:constructor make-lambda-list (keywords include-destructuring-p)))
  (keywords nil :type list :read-only t)
  (include-destructuring-p nil :type boolean :read-only t))

(defun lambda-list (keywords &optional context)
  "Match lambda lists containing all KEYWORDS. Pass :INCLUDING-DESTRUCTURING
to include DESTRUCTURING-BIND lambda lists."
  (unless (and (consp keywords) (proper-list-p keywords)
               (every (lambda (name) (and (stringp name) (uiop:string-prefix-p "&" name)))
                      keywords)
               (member context '(nil :including-destructuring)))
    (invalid-rule "Expected lambda-list keyword names and optional :INCLUDING-DESTRUCTURING"))
  (make-lambda-list (mapcar #'string-upcase keywords) (not (null context))))

(defstruct (package-matcher (:constructor make-package-matcher (check symbol-uses)))
  (check nil :type (or null function) :read-only t)
  (symbol-uses nil :type boolean :read-only t))

(defstruct (definition-matcher (:constructor make-definition-matcher (check project-index-option)))
  (check nil :type (or null function) :read-only t)
  (project-index-option nil :type (or null keyword) :read-only t))

(deftype rule-matcher ()
  '(or pat:pattern function-reference lambda-list-matcher binding-matcher package-matcher definition-matcher))

(defstruct (any-of (:constructor make-any-of (matchers)))
  (matchers nil :type list :read-only t))

(defun any-of (&rest matchers)
  (unless (and matchers (every (lambda (matcher) (typep matcher 'rule-matcher)) matchers))
    (invalid-rule "Expected one or more rule matchers"))
  (make-any-of matchers))

(deftype rule-severity ()
  '(member :error :warning :info))

(deftype rule-category ()
  '(member :correctness :suspicious :cleanliness :style :practice :format :metrics))

(defstruct (rule (:constructor %construct-rule)
                 (:copier %copy-rule))
  (name "" :type string :read-only t)
  (match nil :type (or null rule-matcher any-of) :read-only t)
  (message "" :type string :read-only t)
  (help nil :type (or string null) :read-only t)
  (base-severity :info :type rule-severity :read-only t)
  (severity-override nil :type list)
  (category nil :type (or null rule-category))
  (options nil :type list :read-only t)
  (option-values nil :type list)
  (dialect '(:common-lisp) :type list :read-only t)
  (files nil :type list :read-only t)
  (lisp-only nil :type boolean :read-only t)
  (inside nil :type (or null pat:pattern) :read-only t)
  (not-inside nil :type (or null pat:pattern) :read-only t)
  (at nil :type (or null string) :read-only t)
  (fix nil :type (or null fix:fix-template) :read-only t)
  (when nil :type (or null function) :read-only t)
  (tree-check nil :type (or null function) :read-only t)
  (token-check-p nil :type boolean :read-only t)
  (disabled-code-p nil :type boolean :read-only t)
  (text-check nil :type (or null function) :read-only t)
  (project-index nil :type boolean :read-only t))

(defvar *loaded-rule-names* (make-hash-table :test #'equalp))

(defun rule-name-loaded-p (name)
  "True when a rule called NAME has been constructed, enabled or not."
  (values (gethash name *loaded-rule-names*)))

(defun %make-rule (&rest arguments)
  (let ((rule (apply #'%construct-rule arguments)))
    (setf (gethash (rule-name rule) *loaded-rule-names*) t)
    rule))

(defun proper-list-p (value)
  (handler-case (integerp (list-length value))
    (type-error () nil)))

(defun option-type-p (type)
  (or (member type '(integer real boolean :names))
      (and (consp type) (proper-list-p type)
           (case (first type)
             (integer (and (= 2 (length type)) (integerp (second type))))
             (member (and (rest type) (every #'keywordp (rest type))))
             ;; A function that returns what is wrong with a value, or NIL.
             (:check (and (= 2 (length type)) (symbolp (second type))))))))

(defun copy-option-value (value)
  (typecase value
    (cons (mapcar (lambda (name) (if (stringp name) (copy-seq name) name)) value))
    (string (copy-seq value))
    (otherwise value)))

(define-condition rule-option-error (rule-error)
  ((reason :initarg :reason :reader rule-option-error-reason)
   (option :initarg :option :reader rule-option-error-option)))

(defun invalid-rule-option (reason option control &rest arguments)
  (error 'rule-option-error :reason reason :option option
         :detail (apply #'format nil control arguments)))

(defun checked-option-value (rule-name option-name type value)
  (when (and (consp type) (eq :check (first type)))
    (let ((problem (funcall (second type) value)))
      (when problem
        (invalid-rule-option :invalid-option-value option-name
                             "Rule ~A option ~S: ~A" rule-name option-name problem))
      (return-from checked-option-value (copy-option-value value))))
  (unless (case type
            (:names
             (and (proper-list-p value)
                  (every (lambda (name) (typep name '(or string symbol character))) value)))
            (list (proper-list-p value))
            (otherwise (typep value type)))
    (let ((*print-circle* t))
      (invalid-rule-option :invalid-option-value option-name
                           "Rule ~A option ~S expects ~S, got ~S" rule-name option-name type value)))
  (copy-option-value value))

(defun declared-options (rule-name options)
  (loop with seen = nil
        for declaration in options
        collect
        (destructuring-bind (name type default) declaration
          (unless (and (keywordp name) (option-type-p type) (not (member name seen)))
            (invalid-rule "Invalid declaration for rule ~A option ~S" rule-name name))
          (push name seen)
          (list name (if (consp type) (copy-list type) type)
                (checked-option-value rule-name name type default)))))

(defun option-declaration (rule name &optional (errorp t))
  (or (assoc name (rule-options rule))
      (assoc name '((:file-types list nil) (:description string "")))
      (when errorp
        (invalid-rule-option :unknown-option name "Rule ~A has no option ~S" (rule-name rule) name))))

(defun rule-option-declared-p (rule name)
  (check-type rule rule)
  (not (null (option-declaration rule name nil))))

(defun option-value (rule declaration)
  (let ((override (assoc (first declaration) (rule-option-values rule))))
    (if override (cdr override) (third declaration))))

(defun rule-option (rule name)
  "Return the current value of declared option NAME."
  (check-type rule rule)
  (copy-option-value (option-value rule (option-declaration rule name))))

(defun rule-severity (rule)
  (let ((override (rule-severity-override rule)))
    (if override
        (first override)
        (rule-base-severity rule))))

(defun with-rule-severity (rule severity)
  "Return a copy with the explicit severity, including legacy nonstandard values."
  (check-type rule rule)
  (let ((copy (%copy-rule rule)))
    (setf (rule-severity-override copy) (list severity))
    copy))

(defun with-rule-category (rule category)
  (check-type category (or null rule-category))
  (let ((copy (%copy-rule rule)))
    (setf (rule-category copy) category)
    copy))

(defun with-rule-options (rule &rest overrides)
  "Return a rule with the given option name/value pairs applied."
  (check-type rule rule)
  (let ((values (rule-option-values rule)))
    (loop for (name . arguments) on overrides by #'cddr
          for declaration = (option-declaration rule name)
          do (unless arguments
               (invalid-rule-option :missing-option-value name
                                    "Rule ~A option ~S needs a value" (rule-name rule) name))
             (let ((value (checked-option-value (rule-name rule) name
                                                (second declaration) (first arguments))))
               (setf values (acons name value (remove name values :key #'car)))))
    (let ((copy (%copy-rule rule)))
      (setf (rule-option-values copy) values)
      copy)))

(defun make-text-rule (name severity check &key options)
  "Construct a format rule whose CHECK takes the rule and source and returns diagnostics."
  (check-type name string)
  (check-type severity rule-severity)
  (check-type check function)
  (unless (proper-list-p options)
    (invalid-rule "Rule ~A needs a list of option declarations" name))
  (%make-rule :name name :base-severity severity :category :format
              :options (declared-options name options)
              :text-check check))

(defun make-package-rule (name severity category check &key options symbol-uses)
  "Construct a rule whose CHECK takes the rule and a top-level package entry.
With SYMBOL-USES, CHECK also receives the file's symbol-use table after traversal."
  (check-type name string)
  (check-type severity rule-severity)
  (check-type category rule-category)
  (check-type check function)
  (unless (proper-list-p options)
    (invalid-rule "Rule ~A needs a list of option declarations" name))
  (%make-rule :name name :base-severity severity :category category
              :options (declared-options name options)
              :match (make-package-matcher check (not (null symbol-uses)))))

(defun make-definition-rule (name severity category check &key options project-index-option)
  "Construct a rule whose CHECK takes the rule, a definition and the project index.
Supply PROJECT-INDEX-OPTION to request project facts when that boolean option is true."
  (check-type name string)
  (check-type severity rule-severity)
  (check-type category rule-category)
  (check-type check function)
  (check-type project-index-option (or null keyword))
  (unless (proper-list-p options)
    (invalid-rule "Rule ~A needs a list of option declarations" name))
  (let ((declarations (declared-options name options)))
    (when (and project-index-option
               (not (eq 'boolean (second (assoc project-index-option declarations)))))
      (invalid-rule "Rule ~A needs a boolean project-index option ~S" name project-index-option))
    (%make-rule :name name :base-severity severity :category category
                :options declarations
                :match (make-definition-matcher check project-index-option))))

(defun rule-needs-project-index-p (rule)
  (or (rule-project-index rule)
      (let ((match (rule-match rule)))
        (when (definition-matcher-p match)
          (let ((option (definition-matcher-project-index-option match)))
            (and option (rule-option rule option)))))))

(defun make-tree-rule (name severity category files check &key options project-index token-check-p disabled-code-p
                                                    lisp-only)
  "Construct a rule whose CHECK takes the rule, syntax tree and path.
With PROJECT-INDEX, CHECK also takes the project index as a fourth argument.
OPTIONS declares the rule options and their defaults.  DISABLED-CODE-P keeps
the reports under a reader conditional that no set of features includes."
  (check-type name string)
  (check-type severity rule-severity)
  (check-type category rule-category)
  (check-type files list)
  (check-type check function)
  (check-type project-index boolean)
  (check-type token-check-p boolean)
  (check-type disabled-code-p boolean)
  (%make-rule :name name :base-severity severity :category category
              :project-index project-index :files files :lisp-only lisp-only :tree-check check
              :token-check-p token-check-p :disabled-code-p disabled-code-p
              :options (declared-options name options)))

(defun run-file-check (rule tree source path &optional project-index)
  (cond
    ((and (rule-tree-check rule) (rule-project-index rule))
     (funcall (rule-tree-check rule) rule tree path project-index))
    ((rule-tree-check rule) (funcall (rule-tree-check rule) rule tree path))
    ((rule-text-check rule) (funcall (rule-text-check rule) rule source))))

(defun disabled-conditional-p (node)
  "Return true when NODE is a reader conditional that no set of features includes,
such as #+nil, #+(or) and #-(and)."
  (when (eq :feature (node:node-kind node))
    (let* ((operand (second (node:node-children node)))
           (condition (when operand (node:node-feature-condition operand)))
           (guard (if (node:node-feature-condition node) (third condition) condition)))
      (and (consp guard) (not (feature:condition-possible-p guard))))))

(defun rule-code-p (rule)
  (not (null (or (rule-when rule)
                 (rule-tree-check rule)
                 (package-matcher-p (rule-match rule))
                 (definition-matcher-p (rule-match rule))))))

(defstruct diagnostic
  (rule-name "" :type string :read-only t)
  (severity :info :type (member :error :warning :info) :read-only t)
  (message "" :type string :read-only t)
  (help nil :type (or string null) :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (edits nil :type list :read-only t)
  (reported-line nil :type (or null (integer 0)) :read-only t))

(defun diagnostic-location (diagnostic source)
  (let ((reported-line (diagnostic-reported-line diagnostic)))
    (if reported-line
        (values reported-line 0)
        (source:offset-line-column source (diagnostic-start diagnostic)))))

(defstruct edit
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (replacement "" :type string :read-only t)
  (package-entry nil :type list :read-only t)
  (template-captures nil :type (or null vector) :read-only t))

(defun pattern-binds-p (pattern name test)
  (let ((parts (pat:pattern-parts pattern))
        (tail (pat:pattern-tail pattern)))
    (case (pat:pattern-kind pattern)
      (:capture (funcall test name (pat:pattern-value pattern)))
      ((:not :none) nil)
      (:or (every (lambda (part) (pattern-binds-p part name test)) parts))
      (otherwise (or (and tail (pattern-binds-p tail name test))
                     (some (lambda (part) (pattern-binds-p part name test)) parts))))))

(defun alternatives (match)
  (etypecase match
    (null nil)
    (any-of (any-of-matchers match))
    (rule-matcher (list match))))

(defun alternative-binds-p (alternative name test &optional template-p)
  (etypecase alternative
    (pat:pattern (pattern-binds-p alternative name test))
    (binding-matcher
     (or (funcall test name "?BINDING")
         (and template-p
              (case (binding-matcher-kind alternative)
                (:unused-local-function (funcall test name "?FUNCTION"))
                ((:unused-loop-variable :unused-variable) (funcall test name "?VARIABLE"))))))
    ((or package-matcher definition-matcher) nil)
    (lambda-list-matcher
     (or (funcall test name "?LAMBDA-LIST")
         (and template-p (funcall test name "?CONTEXT"))))
    (function-reference (or (funcall test name "?REFERENCE")
                            (and template-p
                                 (or (funcall test name "?VIA")
                                     (funcall test name "?LISTED")))))))

(defun require-capture (match name &key template-p)
  (unless (every (lambda (alternative) (alternative-binds-p alternative name #'string-equal template-p))
                 (alternatives match))
    (invalid-rule "A match alternative does not bind ~A" name)))

(defun make-rule (&key name match message help severity (dialect '(:common-lisp))
                       files inside not-inside at fix when category options project-index)
  "Construct a rule. Each OPTIONS entry is (name type default).
Types are INTEGER, (INTEGER lower-bound), REAL, BOOLEAN, (MEMBER keyword ...),
and :NAMES for a list of string designators. A BOOLEAN entry may add
:SEVERITY severity to replace the effective :INFO severity when true.
Set PROJECT-INDEX to T to query project facts from WHEN."
  (check-type name string)
  (check-type match (or rule-matcher any-of))
  (check-type message string)
  (check-type help (or null string))
  (check-type severity rule-severity)
  (check-type category (or null rule-category))
  (unless (proper-list-p options)
    (invalid-rule "Rule ~A needs a list of option declarations" name))
  (check-type dialect list)
  (check-type files list)
  (check-type inside (or null pat:pattern))
  (check-type not-inside (or null pat:pattern))
  (check-type at (or string symbol))
  (check-type fix (or null fix:fix-template))
  (check-type when (or null function))
  (check-type project-index boolean)
  (let ((at (when at (string at))))
    (flet ((check-template-capture (name) (require-capture match name :template-p t))
           (skip-text (string start end) (declare (ignore string start end))))
      (map-template message #'skip-text #'check-template-capture)
      (when help (map-template help #'skip-text #'check-template-capture))
      (when at (require-capture match at))
      (when fix
        (dolist (part (fix:fix-template-parts fix))
          (when (typep part 'fix:template-capture)
            (require-capture match (fix:template-capture-name part))))))
    (%make-rule :name name :match match :message message :help help :base-severity severity
                :category category :options (declared-options name options)
                :dialect dialect :files files :inside inside :not-inside not-inside :at at :fix fix :when when
                :project-index project-index)))

(defun captured-node (value)
  (if (listp value) (first value) value))

(defun capture-text (value source)
  (cond
    ((null value) "")
    ((stringp value) value)
    ((listp value)
     (subseq source (node:node-start (first value)) (node:node-end (first (last value)))))
    (t (node:node-text value))))

(defun render-template (template captures source via listed)
  (when template
    (with-output-to-string (stream)
      (map-template template
                    (lambda (string start end) (write-string string stream :start start :end end))
                    (lambda (name)
                      (let ((binding (assoc name captures :test #'string-equal)))
                        (cond
                          (binding (write-string (capture-text (cdr binding) source) stream))
                          ((and listed (string-equal name "?LISTED"))
                           (write-string listed stream))
                          ((and via (string-equal name "?VIA"))
                           (write-string " via " stream)
                           (write-string (string-downcase via) stream)))))))))

(defun capture-spans (value start)
  (let* ((nodes (if (listp value) value (list value)))
         (origin (node:node-start (first nodes))))
    (loop with previous = origin
          for node in nodes
          for from = (node:node-start node)
          for to = (node:node-end node)
          when (< previous from)
            collect (list (+ start (- previous origin)) (+ start (- from origin)) previous)
          collect (list (+ start (- from origin)) (+ start (- to origin)) from)
          do (setf previous to))))

(defun render-fix (fix captures source)
  (let ((spans nil))
    (values
     (with-output-to-string (stream)
       (dolist (part (fix:fix-template-parts fix))
         (etypecase part
           (string (write-string part stream))
           (fix:template-capture
            (let ((value (cdr (assoc (fix:template-capture-name part) captures
                                     :test #'string-equal))))
              (when value
                (when (fix:template-capture-splice-p part)
                  (write-char #\Space stream))
                (setf spans (nreconc (capture-spans value (file-position stream)) spans))
                (write-string (capture-text value source) stream)))))))
     (coerce (nreverse spans) 'vector))))

(defun template-edit (start end fix captures source)
  (multiple-value-bind (replacement spans) (render-fix fix captures source)
    (make-edit :start start :end end :replacement replacement :template-captures spans)))

(defun within-node-p (node container)
  (loop for current = node then (node:node-parent current)
        while current
        thereis (eq current container)))

(defun matching-ancestor-p (pattern node resolver analysis dialects)
  (loop for ancestor = (node:node-parent node) then (node:node-parent ancestor)
        while ancestor
        for match = (matcher:match pattern ancestor resolver analysis dialects)
        for binding = (when match (assoc "?inside" (matcher:match-captures match) :test #'string-equal))
        thereis (and match (or (null binding)
                               ;; A capture that varies with the features holds nothing.
                               (and (not (eq :varying (matcher:match-held-conditional match)))
                                    (within-node-p node (cdr binding)))))))

(defun clear-ancestors-p (pattern node resolver analysis dialects)
  (loop for ancestor = (node:node-parent node) then (node:node-parent ancestor)
        while ancestor
        always (eq :no (matcher:match-status pattern ancestor resolver analysis dialects))))

(defun eligible-node-p (rule node resolver analysis)
  (let ((inside (rule-inside rule))
        (not-inside (rule-not-inside rule))
        (dialects (rule-dialect rule)))
    (and (or (null inside) (matching-ancestor-p inside node resolver analysis dialects))
         (or (null not-inside) (clear-ancestors-p not-inside node resolver analysis dialects)))))

(defun glob-matches-p (glob name)
  (let ((pattern 0)
        (start nil)
        (retry 0))
    (loop with index = 0
          while (< index (length name))
          for char = (when (< pattern (length glob)) (char glob pattern))
          do (cond
               ((eql char #\*) (setf start (incf pattern) retry index))
               ((or (eql char #\?) (eql char (char name index)))
                (incf pattern)
                (incf index))
               (start (setf pattern start index (incf retry)))
               (t (return-from glob-matches-p nil))))
    (every (lambda (char) (char= char #\*)) (subseq glob pattern))))

(defun eligible-file-type-p (rule path)
  (let ((file-types (assoc :file-types (rule-option-values rule))))
    (or (not (or file-types (rule-lisp-only rule) (rule-text-check rule)
                 (typep (rule-match rule) '(or package-matcher definition-matcher))))
        (let ((type (or (pathname-type (uiop:parse-native-namestring path)) "lisp")))
          (if file-types
              (multiple-value-bind (keyword present)
                  (find-symbol (string-upcase type) :keyword)
                (and present (member keyword (cdr file-types))))
              (string-equal type "lisp"))))))

(defun eligible-file-p (rule path)
  (let ((files (rule-files rule))
        (name (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
    (and (eligible-file-type-p rule path)
         (or (null files)
             (if (rule-tree-check rule)
                 (some (lambda (glob) (glob-matches-p (string-downcase glob) (string-downcase name)))
                       files)
                 (some (lambda (glob) (glob-matches-p glob name)) files))))))

(defun reference-key (matcher)
  (cons (function-reference-name matcher)
        (delete-duplicates (sort (copy-list (function-reference-packages matcher)) #'string<)
                           :test #'equal)))

(defun reference-table (matcher tree resolver analysis)
  (let ((references (make-hash-table :test #'eq)))
    (loop for entry in (reference:find-function-references
                        tree resolver analysis (function-reference-packages matcher)
                        (function-reference-name matcher))
          do (setf (gethash (first entry) references) (rest entry)))
    references))

(defun prepare-matcher (alternative tree resolver analysis cache)
  (etypecase alternative
    (binding-matcher
     (or (gethash :binding cache)
         (setf (gethash :binding cache) (binding:build-table tree resolver analysis))))
    (lambda-list-matcher
     (or (gethash :lambda-list cache)
         (setf (gethash :lambda-list cache) (lambdas:build-table tree resolver analysis))))
    (definition-matcher
     (or (gethash :definition-table cache)
         (setf (gethash :definition-table cache) (definitions:build-table tree))))
    (package-matcher
     (or (gethash :package-table cache)
         (setf (gethash :package-table cache) (packages:build-table tree))))
    (pat:pattern alternative)
    (function-reference
     (let ((key (reference-key alternative)))
       (or (gethash key cache)
           (setf (gethash key cache) (reference-table alternative tree resolver analysis)))))))

(defun match-lambda-list (matcher table node dialects)
  (let ((entry (gethash node table)))
    (when (and entry (member :common-lisp dialects)
               (or (lambda-list-matcher-include-destructuring-p matcher)
                   (not (string= "destructuring-bind" (lambdas:entry-context entry))))
               (subsetp (lambda-list-matcher-keywords matcher) (lambdas:entry-symbols entry)
                        :test #'string-equal))
      (values node (make-match (list (cons "?LAMBDA-LIST" node)
                                     (cons "?CONTEXT" (lambdas:entry-context entry))))))))

(defun local-function-matcher-p (matcher)
  (and (binding-matcher-p matcher)
       (eq :unused-local-function (binding-matcher-kind matcher))))

(defun match-binding (matcher table node dialects)
  (let ((entry (gethash node table))
        (kind (binding-matcher-kind matcher)))
    (when (and entry (member :common-lisp dialects)
               (ecase kind
                 (:unused-local-function (binding:unused-local-function-p entry))
                 (:unused-loop-variable (binding:unused-loop-variable-p entry))
                 (:unused-variable (binding:unused-variable-p entry))
                 (:independent-let-star (eq kind (binding:binding-kind entry)))))
      (let ((name (case kind
                    (:unused-local-function "?FUNCTION")
                    ((:unused-loop-variable :unused-variable) "?VARIABLE"))))
        (values (or (binding:binding-report-node entry) node)
                (make-match (cons (cons "?BINDING" node)
                                  (when name
                                    (list (cons name (if (equal name "?VARIABLE")
                                                         (binding:written-variable-name node)
                                                         (binding:written-name node))))))))))))

(defun match-at-node (alternative prepared node resolver analysis dialects)
  (etypecase alternative
    (pat:pattern
     (let ((match (matcher:match prepared node resolver analysis dialects)))
       (when match (values node match))))
    (binding-matcher (match-binding alternative prepared node dialects))
    (lambda-list-matcher (match-lambda-list alternative prepared node dialects))
    (function-reference
     (destructuring-bind (&optional diagnostic via) (gethash node prepared)
       (when diagnostic
         (values diagnostic (make-match (list (cons "?REFERENCE" node))) via))))))

(defun diagnostic-before-p (left right)
  (cond
    ((/= (diagnostic-start left) (diagnostic-start right))
     (< (diagnostic-start left) (diagnostic-start right)))
    ((/= (diagnostic-end left) (diagnostic-end right))
     (< (diagnostic-end left) (diagnostic-end right)))
    ((string/= (diagnostic-rule-name left) (diagnostic-rule-name right))
     (string< (diagnostic-rule-name left) (diagnostic-rule-name right)))
    (t (string< (diagnostic-message left) (diagnostic-message right)))))

(defun template-reads-captures-p (template)
  (when template
    (map-template template
                  (lambda (string start end) (declare (ignore string start end)))
                  (lambda (name)
                    (declare (ignore name))
                    (return-from template-reads-captures-p t)))
    nil))

(defun reads-captures-p (rule)
  (or (rule-code-p rule)
      (rule-at rule)
      (template-reads-captures-p (rule-message rule))
      (template-reads-captures-p (rule-help rule))))

(defun record-match (diagnostics rule target captures priority source via listed binding-p
                     held-conditional)
  (let* ((at (rule-at rule))
         (point (if at (captured-node (cdr (assoc at captures :test #'string-equal))) target))
         ;; A guarded form is reported from its reader conditional, a name at itself.
         (start (node:node-start (if (eq :list (node:node-kind point))
                                     (shape:outermost-conditional point)
                                     point)))
         (end (node:node-end point))
         (message (when binding-p
                    (render-template (rule-message rule) captures source via listed)))
         (key (if binding-p (list start end message) (cons start end)))
         (previous (gethash key diagnostics)))
    (when (or (null previous) (< priority (car previous)))
      (setf (gethash key diagnostics)
            (cons priority (make-diagnostic
                            :rule-name (rule-name rule) :severity (rule-severity rule)
                            :message (or message (render-template (rule-message rule) captures source via listed))
                            :help (render-template (rule-help rule) captures source via listed)
                            :start start :end end
                            ;; A rewrite could drop code that a reader conditional guards.
                            :edits (when (and (rule-fix rule) (not held-conditional))
                                     (list (template-edit (node:node-start point) end (rule-fix rule)
                                                          captures source)))))))))

(defun exported-symbol-p (match package-name symbol-name)
  "Return true when the project index records SYMBOL-NAME as an export of PACKAGE-NAME."
  (check-type match matcher:match)
  (project:exported-symbol-p (matcher:match-project-index match) package-name symbol-name))

(defun test-package-p (context package-name)
  "Look up PACKAGE-NAME in the project index of a match or file check."
  (let ((index (if (typep context 'matcher:match)
                   (matcher:match-project-index context)
                   context)))
    (project:test-package-p index package-name)))

(defun predicate-accepts-p (rule match project-index)
  (cond
    ((not (rule-code-p rule)) t)
    (t
     (when (rule-project-index rule)
       (setf (matcher:match-project-index match) project-index))
     (funcall (rule-when rule) match))))

(defun deferred-package-matcher-p (alternative)
  (and (package-matcher-p alternative) (package-matcher-symbol-uses alternative)))

(defun package-nickname-used-p (entry uses nickname &optional (raw-name nickname) symbol-designator-p)
  (uses:nickname-used-p uses entry nickname raw-name symbol-designator-p))

(defun package-import-used-p (entry uses name &optional (raw-name name))
  (uses:name-used-p uses name (packages:package-entry-code-start entry) raw-name))

(defun package-name-in-code-p (uses names own-nodes)
  (uses:name-in-code-p uses names own-nodes))

(defun record-findings (findings diagnostics priority)
  (dolist (finding findings)
    (let ((span (cons (diagnostic-start finding) (diagnostic-end finding))))
      (setf (gethash span diagnostics) (cons priority finding)))))

(defun finish-package-matcher (alternative prepared rule uses diagnostics priority)
  (maphash (lambda (node entry)
             (declare (ignore node))
             (when (packages:package-entry-code-start entry)
               (record-findings (funcall (package-matcher-check alternative) rule entry uses)
                                diagnostics priority)))
           prepared))

(defun try-alternative (alternative prepared rule node resolver analysis diagnostics priority source
                         project-index)
  (when (definition-matcher-p alternative)
    (let ((entry (gethash node prepared)))
      (when entry
        (record-findings (funcall (definition-matcher-check alternative) rule entry project-index)
                         diagnostics priority))
      (return-from try-alternative (not (null entry)))))
  (when (package-matcher-p alternative)
    (let ((entry (gethash node prepared)))
      (when (and entry (not (deferred-package-matcher-p alternative)))
        (record-findings (funcall (package-matcher-check alternative) rule entry)
                         diagnostics priority)
        (return-from try-alternative t)))
    (return-from try-alternative nil))
  (multiple-value-bind (target match via)
      (match-at-node alternative prepared node resolver analysis (rule-dialect rule))
    (when target
      (when (and (eligible-node-p rule node resolver analysis)
                 ;; The captures of one set of features say nothing about the others.
                 (not (and (eq :varying (matcher:match-held-conditional match))
                           (reads-captures-p rule)))
                 (predicate-accepts-p rule match project-index))
        (record-match diagnostics rule target (matcher:match-captures match) priority source via
                      (when (function-reference-p alternative)
                        (function-reference-spelling alternative))
                      (binding-matcher-p alternative)
                      (matcher:match-held-conditional match)))
      t)))

(defun collected-diagnostics (table)
  (loop for entry being the hash-values of table collect (cdr entry)))

(defun run-rule (rule tree resolver analysis path &key project-index)
  (check-type rule rule)
  (check-type tree node:node)
  (check-type analysis hash-table)
  (check-type path (or string pathname))
  (when (eligible-file-p rule (if (pathnamep path) (namestring path) path))
    (unless (rule-match rule)
      (return-from run-rule (run-file-check rule tree (node:node-text tree) path project-index)))
    (let* ((diagnostics (make-hash-table :test #'equal))
           (source (node:node-text tree))
           (alternatives (alternatives (rule-match rule)))
           (cache (make-hash-table :test #'equal))
           (prepared (mapcar (lambda (alternative)
                               (prepare-matcher alternative tree resolver analysis cache))
                             alternatives)))
      (flet ((check-node (node &optional interpolated-p)
               (loop for alternative in alternatives
                     for prepared-matcher in prepared
                     for priority from 0
                     thereis (and (or (not interpolated-p) (local-function-matcher-p alternative))
                                  (try-alternative alternative prepared-matcher rule node resolver analysis
                                                   diagnostics priority source project-index)))))
        (let ((uses (uses:walk-nodes tree #'check-node
                                     :visit-interpolation (when (some #'local-function-matcher-p alternatives)
                                                            (lambda (node) (check-node node t)))
                                     :resolver resolver
                                     :collect-symbol-uses (some #'deferred-package-matcher-p
                                                                alternatives))))
          (mapc #'check-node (node:tree-comments tree))
          (loop for alternative in alternatives
                for prepared-matcher in prepared
                for priority from 0
                when (deferred-package-matcher-p alternative)
                  do (finish-package-matcher alternative prepared-matcher rule uses
                                             diagnostics priority))))
      (sort (collected-diagnostics diagnostics) #'diagnostic-before-p))))

(defun data-keyword (node choices)
  (when (and node (eq :symbol (node:node-kind node))
             (eq :keyword (node:node-marker node)))
    (find (node:node-name node) choices :key #'symbol-name :test #'string=)))

(defun data-value (node kind)
  (unless (eq kind (node:node-kind node))
    (invalid-rule "Expected ~A, got ~A" kind (node:node-text node)))
  (if (eq kind :string) (node:node-value node) (node:node-name node)))

(defun data-capture (node)
  (let ((name (data-value node :symbol)))
    (unless (and (< 1 (length name)) (char= (char name 0) #\?)
                 (not (eq :uninterned (node:node-marker node))))
      (invalid-rule "Expected a capture name, got ~A" (node:node-text node)))
    name))

(defun data-choice (node choices)
  (or (data-keyword node choices)
      (invalid-rule "Unexpected keyword ~A" (node:node-text node))))

(defun data-pattern (node)
  (pat:pattern (node:node-text node)))

(defun data-reference (node)
  (function-reference
   (case (node:node-kind node)
     (:symbol (node:node-text node))
     (:string (node:node-value node))
     (otherwise (invalid-rule "Expected a function name, got ~A" (node:node-text node))))))

(defparameter *data-clause-keys*
  '(:match :function-reference :lambda-list :binding :message :help :severity :category
    :options :dialect :files :inside :not-inside :at :fix))

(defun clause-arguments-p (key arguments)
  (or (member key '(:dialect :files :options))
      (and arguments
           (case key
             ((:match :function-reference) t)
             (:lambda-list (null (cddr arguments)))
             (otherwise (null (rest arguments)))))))

(defun data-clause-key (clause)
  (let ((key (when (eq :list (node:node-kind clause))
               (data-keyword (first (node:node-children clause)) *data-clause-keys*))))
    (or key (invalid-rule "Unknown rule clause ~A" (node:node-text clause)))))

;; mallet:suppress :runtime-intern -- Rule definitions create symbols from names in the rule source.
(defun data-option-symbol (node)
  (let ((name (node:node-name node)))
    (case (node:node-marker node)
      (:keyword (intern name :keyword))
      (:none
       (cond
         ((string= name "NIL") nil)
         ((find name '(t integer real boolean member) :key #'symbol-name :test #'string=))
         (t (make-symbol name))))
      (t (make-symbol name)))))

(defun data-option-literal (node comment-ends)
  (case (node:node-kind node)
    ((:string :number :character) (node:node-value node))
    (:symbol (data-option-symbol node))
    (:list
     (let ((children (node:node-children node)))
       (when (pat:dotted-list-dot children comment-ends)
         (invalid-rule "Expected a proper option list, got ~A" (node:node-text node)))
       (mapcar (lambda (child) (data-option-literal child comment-ends)) children)))
    (t (invalid-rule "Expected an option literal, got ~A" (node:node-text node)))))

(defun data-clause-value (key clause comment-ends)
  (let ((arguments (rest (node:node-children clause))))
    (unless (clause-arguments-p key arguments)
      (invalid-rule "Wrong number of arguments in ~A" (node:node-text clause)))
    (case key
      (:binding (list (binding-match (data-choice (first arguments) *binding-matcher-kinds*))))
      (:match (mapcar #'data-pattern arguments))
      (:function-reference (mapcar #'data-reference arguments))
      (:lambda-list
       (let ((keywords (data-option-literal (first arguments) comment-ends)))
         (list (lambda-list keywords
                            (when (second arguments)
                              (data-choice (second arguments) '(:including-destructuring)))))))
      ((:message :help) (data-value (first arguments) :string))
      (:category (data-choice (first arguments)
                              '(:correctness :suspicious :cleanliness :style :practice :format :metrics)))
      (:options (mapcar (lambda (argument) (data-option-literal argument comment-ends)) arguments))
      (:severity (data-choice (first arguments) '(:error :warning :info)))
      (:dialect (mapcar (lambda (argument) (data-choice argument '(:common-lisp :coalton))) arguments))
      (:files (mapcar (lambda (argument) (data-value argument :string)) arguments))
      ((:inside :not-inside) (data-pattern (first arguments)))
      (:at (data-capture (first arguments)))
      (:fix (fix:data-template (first arguments) comment-ends)))))

(defun data-rule-options (clauses comment-ends)
  (let ((options nil))
    (dolist (clause clauses)
      (let ((key (data-clause-key clause)))
        (when (get-properties options (list key))
          (invalid-rule "Repeated rule clause ~A" key))
        (setf (getf options key) (data-clause-value key clause comment-ends))))
    options))

(defun data-rule (form comment-ends)
  (destructuring-bind (&optional head name &rest clauses) (node:node-children form)
    (unless (and (eq :list (node:node-kind form)) head name
                 (eq :symbol (node:node-kind head)) (eq :none (node:node-marker head))
                 (equal "DEFINE-RULE" (node:node-name head)))
      (invalid-rule "Expected a define-rule form, got ~A" (node:node-text form)))
    (let* ((options (data-rule-options clauses comment-ends))
           (matchers (append (getf options :match) (getf options :function-reference)
                             (getf options :lambda-list) (getf options :binding))))
      (unless (and matchers (getf options :message) (getf options :severity))
        (invalid-rule "Expected matchers, a message and a severity in ~A" (node:node-text form)))
      (remf options :function-reference)
      (remf options :lambda-list)
      (remf options :binding)
      (setf (getf options :match) (apply #'any-of matchers))
      (apply #'make-rule :name (string-downcase (data-value name :symbol)) options))))

(defun read-rules (text)
  (check-type text string)
  (multiple-value-bind (tree problems) (reader:read-source text)
    ;; Code dropped after an unknown # character does not reject rule text.
    (setf problems (remove :dropped-code problems :key #'reader:read-problem-kind))
    (when problems
      (invalid-rule "Unreadable rule text at offset ~D" (reader:read-problem-start (first problems))))
    (let ((comment-ends (pat:tree-comment-ends tree)))
      (mapcar (lambda (form) (data-rule form comment-ends)) (node:node-children tree)))))
