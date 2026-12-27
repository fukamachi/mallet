(defpackage #:mallet/core/app/config
  (:use #:cl)
  (:local-nicknames (#:glob #:trivial-glob)
                    (#:platform #:mallet/core/source/platform)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:registry #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:config-error #:config-error-reason #:config-error-item #:load-config
           #:find-project-root #:find-config-file #:canonical-rule-keyword #:validate-rule-options
           #:get-rules-for-file #:get-syntax-for-file #:syntax-settings
           #:file-ignored-p #:resolve-config #:parse-config))
(in-package #:mallet/core/app/config)

(define-condition config-error (simple-error)
  ((reason :initarg :reason :reader config-error-reason)
   (item :initarg :item :reader config-error-item)))

(defstruct path-override
  patterns
  rules
  severities
  syntax)

(defstruct config
  directory
  rules
  overrides
  ignore
  syntax)

(defun invalid-config (reason item control &rest arguments)
  (error 'config-error :reason reason :item item
         :format-control control :format-arguments arguments))

(defun validate-patterns (patterns directive)
  (unless (listp patterns)
    (invalid-config :invalid-pattern-list patterns "~S expects a list of string glob patterns, but got: ~S"
                    directive patterns))
  (dolist (pattern patterns patterns)
    (unless (stringp pattern)
      (invalid-config :invalid-pattern pattern "~S expects string glob patterns, but got: ~S" directive pattern))))

(defun category-severities (directives)
  (loop with overrides = nil
        for directive in directives
        when (and (consp directive) (eq (first directive) :set-severity))
          do (destructuring-bind (&optional category severity &rest extra) (rest directive)
               (declare (ignore extra))
               (unless (typep severity 'rule:rule-severity)
                 (invalid-config :invalid-severity severity ":set-severity expects :error, :warning or :info, but got: ~S"
                                 severity))
               (unless (typep category 'rule:rule-category)
                 (invalid-config :invalid-category category ":set-severity expects a valid category, but got: ~S" category))
               (push (cons category severity) overrides))
        finally (return overrides)))

(defun find-rule-variants (name)
  "The rules that NAME, as written in a config file or on the command line, names."
  (when (and (keywordp name) (string= name (string-upcase name)))
    (registry:find-built-in-rules name)))

(defun resolve-rule (name)
  (let* ((rules (find-rule-variants name))
         (canonical (when rules (rule:rule-name (first rules)))))
    (when (and canonical (not (string-equal name canonical)))
      (warn "Rule name ~S is deprecated; use :~A instead." name (string-upcase canonical)))
    (values canonical rules)))

;; mallet:suppress :runtime-intern -- The CLI and config file express rule names as keywords.
(defun canonical-rule-keyword (name)
  (let ((canonical (resolve-rule name)))
    (when canonical (intern (string-upcase canonical) :keyword))))

(defun enable-spec (directive)
  (multiple-value-bind (name variants) (resolve-rule (second directive))
    (list name variants (cddr directive) (second directive))))

(defun configure-rule (rule options)
  (let ((seen nil)
        (overrides nil)
        (severity nil)
        (category nil)
        (allow-other-keys (loop for (name value) on options by #'cddr
                                when (eq name :allow-other-keys) return value)))
    (loop for (name . arguments) on options by #'cddr
          do (unless arguments
               (invalid-config :missing-option-value name "Rule ~A option ~S needs a value" (rule:rule-name rule) name))
             (when (and (eq name :severity) (not (typep (first arguments) 'rule:rule-severity)))
               (invalid-config :invalid-severity (first arguments)
                               "Rule ~A :severity expects :error, :warning or :info, but got: ~S"
                               (rule:rule-name rule) (first arguments)))
             (unless (member name seen)
               (push name seen)
               (cond
                 ((eq name :severity)
                  (setf severity (first arguments)))
                 ((eq name :category)
                  (setf category (first arguments)))
                 ((member name '(:enabled :allow-other-keys)) nil)
                 ((or (not allow-other-keys) (rule:rule-option-declared-p rule name))
                  (push name overrides)
                  (push (first arguments) overrides)))))
    (let ((configured (apply #'rule:with-rule-options rule (nreverse overrides))))
      (when (member :category seen)
        (setf configured (rule:with-rule-category configured category)))
      (when (member :severity seen)
        (setf configured (rule:with-rule-severity configured severity)))
      configured)))

(defun validate-rule-options (name options)
  (dolist (variant (registry:find-built-in-rules name))
    (configure-rule variant options)))

(defun unknown-rule (name)
  (invalid-config :unknown-rule name "Unknown rule name: ~A" name))

(defun instantiate-rules (specs)
  (loop for spec in specs
        for variants = (second spec)
        for options = (third spec)
        unless variants do (unknown-rule (fourth spec))
        append (mapcar (lambda (rule) (configure-rule rule options)) variants)))

(defun category-severity (rule severities)
  "RULE with the severity SEVERITIES gives its category, if any."
  (let ((category (assoc (rule:rule-category rule) severities)))
    (if category
        (rule:with-rule-severity rule (cdr category))
        rule)))

(defun apply-severities (rules severities explicit-names)
  "Apply the :set-severity SEVERITIES of a level to RULES, except to EXPLICIT-NAMES."
  (mapcar (lambda (rule)
            (if (member (rule:rule-name rule) explicit-names :test #'equal)
                rule
                (category-severity rule severities)))
          rules))

(defun explicit-severity-names (specs)
  (loop for spec in specs
        when (getf (third spec) :severity) collect (first spec)))

(defun rules-named (name rules)
  (remove-if-not (lambda (rule) (equal name (rule:rule-name rule))) rules))

(defun enabled-rules (spec previous severities)
  "The rules that SPEC enables over PREVIOUS, the rules of its name from earlier levels.
A previous rule keeps each option and the severity that SPEC does not state.
SEVERITIES applies to a rule that no earlier level configured."
  (cond
    (previous (mapcar (lambda (rule) (configure-rule rule (third spec))) previous))
    ((getf (third spec) :severity) (instantiate-rules (list spec)))
    (t (mapcar (lambda (rule) (category-severity rule severities))
               (instantiate-rules (list spec))))))

(defun overlay-rules (base-rules base-disabled specs disabled &optional severities)
  "Apply the enables SPECS and disables DISABLED of one level over earlier levels.
A disabled rule stays among the rules, so that a later level keeps its settings."
  (let ((names (mapcar #'first specs))
        (explicit (loop for spec in specs
                        for previous = (rules-named (first spec) base-rules)
                        for rules = (enabled-rules spec previous severities)
                        ;; Earlier rules that now agree would report everything twice.
                        append (if previous (remove-duplicates rules :test #'equalp) rules))))
    (values (append (remove-if (lambda (rule) (member (rule:rule-name rule) names :test #'equal))
                               base-rules)
                    explicit)
            (union disabled (set-difference base-disabled names :test #'equal) :test #'equal))))

(defun rule-directives (forms)
  (loop for form in forms
        when (consp form)
          if (eq (first form) :enable) collect (enable-spec form) into specs
          else if (eq (first form) :disable) collect (resolve-rule (second form)) into disabled
        finally (return (values specs disabled))))

(defun check-disable (directive)
  (destructuring-bind (&optional (name nil name-p) &rest extra) (rest directive)
    (unless name-p
      (invalid-config :missing-rule-name :disable
                      "(:disable) names no rule; write (:disable :rule-name) or remove it."))
    (when extra
      (let ((known (loop for argument in (rest directive)
                         for rules = (find-rule-variants argument)
                         when rules collect (rule:rule-name (first rules)))))
        (invalid-config :extra-arguments directive
                        ":disable takes one rule name and nothing else, but got: ~S~%~
                         Write ~:[one (:disable :rule-name) for each rule~;~:*~{(:disable :~A)~^ ~}~]."
                        directive known)))
    (unless (find-rule-variants name)
      (let* ((spelled (when (typep name '(or string symbol))
                        (first (registry:find-built-in-rules (string-downcase name)))))
             (hint (cond
                     (spelled (format nil "Write (:disable :~A)." (rule:rule-name spelled)))
                     ((and (typep name '(or string symbol)) (string-equal name "all"))
                      "To start from no rules, write (:extends :none) instead.")
                     (t "Write a name that 'mallet --list-rules' shows, or remove the directive."))))
        (invalid-config :unknown-rule name "Unknown rule name in :disable: ~S~%~A" name hint)))))

(defun check-reader-syntax (directive)
  (let ((ids (reader:bundled-syntax-ids))
        (arguments (rest directive)))
    (unless (and (consp arguments) (null (rest arguments)) (member (first arguments) ids))
      (invalid-config :invalid-reader-syntax directive
                      ":reader-syntax takes one ID, ~{~(~S~)~^ or ~}, but got: ~S" ids directive))))

(defun reader-syntax-ids (directives)
  "The IDs that the :reader-syntax directives among DIRECTIVES name."
  (remove-duplicates (loop for directive in directives
                           when (eq (first directive) :reader-syntax) collect (second directive))))

(defun check-directive (directive context)
  "Signal unless DIRECTIVE has an effect in CONTEXT, one of :CONFIG, :FOR-PATHS or :PRESET."
  (unless (consp directive)
    (invalid-config :malformed-directive directive
                    "Expected a directive as a list, but got: ~S~%~
                     Write it as a list, such as (:disable :rule-name), or remove it."
                    directive))
  (let ((head (first directive)))
    (unless (member head (ecase context
                           (:config '(:enable :disable :ignore :for-paths :set-severity :extends :reader-syntax))
                           (:for-paths '(:enable :disable :set-severity :reader-syntax))
                           (:preset '(:extends :enable :disable))))
      (ecase context
        (:config
         (invalid-config :unknown-directive head "Unknown config directive: ~S" head))
        (:for-paths
         (if (member head '(:ignore :extends))
             (invalid-config :misplaced-directive head
                             "~S does nothing inside :for-paths; move (~(~S~) ...) to :mallet-config, ~
                              outside :for-paths."
                             head head)
             (invalid-config :unknown-directive head
                             ":for-paths takes :enable, :disable or :set-severity, and also ~
                              :reader-syntax, but got: ~S"
                             head)))
        (:preset
         (when (eq head :reader-syntax)
           (invalid-config :misplaced-directive head
                           ":reader-syntax does nothing inside a :mallet-preset; write it at top ~
                            level of :mallet-config or inside :for-paths."))
         (invalid-config :misplaced-directive head
                         "A :mallet-preset takes :extends, :enable or :disable, but got: ~S~%~
                          Move it to :mallet-config, or remove it."
                         head))))
    (case head
      (:disable (check-disable directive))
      (:reader-syntax (check-reader-syntax directive))
      (:for-paths (dolist (nested (cddr directive))
                    (check-directive nested :for-paths))))))

(defun check-conflicts (directives)
  "Signal when the DIRECTIVES of one level both enable and disable a rule,
or enable :package-entry twice."
  (flet ((names (head)
           (loop for directive in directives
                 when (and (consp directive) (eq (first directive) head))
                   collect (let ((rules (find-rule-variants (second directive))))
                             (when rules (rule:rule-name (first rules)))))))
    (let ((name (find-if #'identity (intersection (names :enable) (names :disable) :test #'equal))))
      (when name
        (invalid-config :conflicting-directives name
                        "Rule ~A is both enabled and disabled at the same level; remove one of the two."
                        name)))
    ;; Each :packages is the whole list, so a second one would silently replace the first.
    (when (< 1 (count "package-entry" (names :enable) :test #'equal))
      (invalid-config :duplicate-directive "package-entry"
                      "Rule package-entry is enabled twice at the same level; write one ~
                       (:enable :package-entry :packages (...)) with every line in it."))))

(defun check-preset (definition)
  "Check every directive of a preset, whether or not the run uses it."
  (flet ((fail (reason item condition)
           (invalid-config reason item "~A~%Correct or remove that directive in (:mallet-preset ~S ...)."
                           (princ-to-string condition) (car definition))))
    (handler-case
        (progn
          (dolist (directive (cdr definition))
            (check-directive directive :preset)
            (when (eq (first directive) :enable)
              (dolist (rule (or (find-rule-variants (second directive))
                                (unknown-rule (second directive))))
                (configure-rule rule (cddr directive)))))
          (check-conflicts (cdr definition)))
      (config-error (condition)
        (fail (config-error-reason condition) (config-error-item condition) condition))
      (rule:rule-option-error (condition)
        (fail (rule:rule-option-error-reason condition) (rule:rule-option-error-option condition)
              condition)))))

(defun resolve-preset (name presets &optional chain)
  (unless (keywordp name)
    (invalid-config :invalid-preset name "Expected a preset name keyword, got ~S" name))
  (when (member name chain)
    (invalid-config :circular-preset name "Circular preset reference: ~S"
                    (reverse (cons name chain))))
  (let ((definition (assoc name presets)))
    (cond
      (definition
       (when (registry:built-in-preset-p name)
         (format *error-output*
                 "; Using project-defined ~A preset (shadowing built-in)~%"
                 (string-downcase (symbol-name name))))
       (let ((parent (second (find :extends (reverse (cdr definition))
                                   :key (lambda (form) (when (consp form) (first form)))))))
         (multiple-value-bind (base disabled)
             (cond
               ((null parent) (values nil nil))
               ((and (eq parent name) (registry:built-in-preset-p name))
                (registry:preset-rules name))
               (t (resolve-preset parent presets (cons name chain))))
           (multiple-value-bind (specs local-disabled) (rule-directives (cdr definition))
             (overlay-rules base disabled specs local-disabled)))))
      ((registry:built-in-preset-p name) (registry:preset-rules name))
      (t (invalid-config :unknown-preset name "Unknown preset: ~A~%Available presets: ~{~A~^, ~}"
                         (string-downcase name)
                         (mapcar #'string-downcase
                                 (append (reverse (mapcar #'car presets))
                                         (registry:built-in-preset-names))))))))

(defun check-parents (form presets)
  "Resolve what every preset and FORM extend, so that a run rejects a broken parent
whether or not it selects it."
  (let ((*error-output* (make-broadcast-stream)))
    (loop for (name . directives) in (reverse presets)
          do (loop for (head parent) in directives
                   when (and (eq head :extends)
                             (not (and (eq parent name) (registry:built-in-preset-p name))))
                     do (resolve-preset parent presets (list name))))
    (loop for (head name) in (rest form)
          when (eq head :extends)
            do (resolve-preset name presets))))

(defun merged-spec (name specs)
  "One spec that states every option of the SPECS of NAME, the first of each counting."
  (let ((own (remove name specs :key #'first :test-not #'equal)))
    (destructuring-bind (name variants options written) (first own)
      (declare (ignore options))
      (list name variants (loop for spec in own append (third spec)) written))))

(defun apply-cli-rules (rules disabled severities enable-rules disable-rules &key only-enabled)
  "Apply the command-line rules to RULES. With ONLY-ENABLED, no other rule remains."
  (let* ((specs (mapcar (lambda (entry) (enable-spec (cons :enable entry))) enable-rules))
         (disabled (append disabled (mapcar #'resolve-rule disable-rules)))
         (replaced nil)
         (rules (if only-enabled
                    (remove-if-not (lambda (rule) (assoc (rule:rule-name rule) specs :test #'equal))
                                   rules)
                    rules)))
    (append
     (loop for rule in rules
           for name = (rule:rule-name rule)
           for spec = (assoc name specs :test #'equal)
           if spec
             unless (member name replaced :test #'equal)
               append (prog1 (remove-duplicates
                              (enabled-rules (merged-spec name specs) (rules-named name rules)
                                             severities)
                              :test #'equalp)
                        (push name replaced))
             end
           else unless (member name disabled :test #'equal) collect rule)
     (loop for spec in specs
           unless (member (first spec) replaced :test #'equal)
             append (enabled-rules spec nil severities)))))

(defun parse-path-override (directive rules disabled severities none-p)
  "The override DIRECTIVE, one level over RULES and DISABLED from :mallet-config."
  (let ((patterns (validate-patterns (second directive) :for-paths))
        (local-severities (category-severities (cddr directive))))
    (multiple-value-bind (specs local-disabled) (rule-directives (cddr directive))
      (when none-p
        (setf specs (remove-duplicates specs :key #'first :test #'equal)))
      (let ((all-severities (append local-severities severities)))
        (multiple-value-bind (rules disabled)
            (overlay-rules rules disabled specs local-disabled all-severities)
          (values (make-path-override
                   :patterns patterns
                   :rules (apply-severities rules local-severities (explicit-severity-names specs))
                   :severities all-severities
                   :syntax (reader-syntax-ids (cddr directive)))
                  disabled))))))

(defun config-directives (form)
  "The directives of the :mallet-config FORM, which starts from :default unless it says."
  (let ((directives (rest form)))
    (if (find :extends directives :key (lambda (directive) (when (consp directive) (first directive))))
        directives
        (cons '(:extends :default) directives))))

(defun resolve-start (name presets implicit-p)
  "Resolve the preset a :mallet-config starts from."
  (handler-case (resolve-preset name presets)
    (config-error (condition)
      (if implicit-p
          (invalid-config (config-error-reason condition) (config-error-item condition)
                          "~A~%This :mallet-config has no :extends, so it starts from the project's ~
                           :default preset. Fix that preset, or write (:extends :none)."
                          (princ-to-string condition))
          (error condition)))))

(defun parse-config (form directory presets preset-override enable-rules disable-rules)
  (dolist (directive (rest form))
    (check-directive directive :config))
  (mapc #'check-preset (reverse presets))
  (check-conflicts (rest form))
  (dolist (directive (rest form))
    (when (eq (first directive) :for-paths)
      (check-conflicts (cddr directive))))
  (let ((severities (category-severities (rest form)))
        ;; Under --none only the command line enables rules; the config gives them settings.
        (none-p (eq preset-override :none))
        (specs nil)
        (disabled nil)
        (base-rules nil)
        (base-disabled nil)
        (ignore nil)
        (path-directives nil))
    (dolist (directive (config-directives form))
      (case (first directive)
        (:enable
         (let ((spec (enable-spec directive)))
           (instantiate-rules (list spec))
           (when none-p
             (setf specs (remove (first spec) specs :key #'first :test #'equal)))
           (push spec specs)))
        (:disable (push (resolve-rule (second directive)) disabled))
        (:ignore (setf ignore (validate-patterns (rest directive) :ignore)))
        (:for-paths (push directive path-directives))
        (:extends
         (unless none-p
           (multiple-value-setq (base-rules base-disabled)
             (resolve-start (or preset-override (second directive)) presets
                            (and (not preset-override)
                                 (not (member directive (rest form))))))))))
    (check-parents form presets)
    (multiple-value-bind (rules disabled)
        (overlay-rules base-rules base-disabled specs disabled)
      (let ((rules (apply-severities rules severities (explicit-severity-names specs))))
        (flet ((command-line (rules disabled severities)
                 (apply-cli-rules rules disabled severities enable-rules disable-rules
                                  :only-enabled none-p)))
          ;; A :for-paths applies over all of :mallet-config, wherever it is written.
          (make-config
           :directory directory
           :ignore ignore
           :syntax (reader-syntax-ids (rest form))
           :overrides (loop for directive in (reverse path-directives)
                            collect (multiple-value-bind (override path-disabled)
                                        (parse-path-override directive rules disabled severities
                                                             none-p)
                                      (setf (path-override-rules override)
                                            (command-line (path-override-rules override)
                                                          path-disabled
                                                          (path-override-severities override)))
                                      (setf (path-override-syntax override)
                                            (union (reader-syntax-ids (rest form))
                                                   (path-override-syntax override)))
                                      override))
           :rules (command-line rules disabled severities)))))))

(defun resolve-config (&key (directory (uiop:getcwd)) preset-override enable-rules disable-rules)
  "Resolve built-in and command-line settings without a config file."
  (check-type directory pathname)
  (parse-config nil directory nil preset-override enable-rules disable-rules))

(defun read-config-form (stream)
  (let ((*read-eval* nil)
        (*readtable* (copy-readtable nil))
        (eof (gensym))
        (config-form nil)
        (presets nil))
    (loop for form = (read stream nil eof)
          for head = (if (consp form) (first form) form)
          until (eq form eof)
          do (case (and (consp form) head)
               (:mallet-config
                (when config-form
                  (invalid-config :duplicate-form :mallet-config "Multiple :mallet-config forms found; at most one is allowed."))
                (setf config-form form))
               (:mallet-preset
                (let ((name (second form)))
                  (unless (keywordp name)
                    (invalid-config :invalid-preset name "Expected a preset name keyword, got ~S" name))
                  (when (assoc name presets)
                    (invalid-config :duplicate-preset name "Duplicate preset name: ~S" name))
                  (push (cons name (cddr form)) presets)))
               (otherwise
                (let ((item (if (consp head) :malformed-form head)))
                  (invalid-config :unknown-form item "Unknown config form: ~S" item)))))
    (values config-form presets)))

(defun report-config-failure (path condition)
  (multiple-value-bind (reason cause item)
      (typecase condition
        (config-error (values (config-error-reason condition) (princ-to-string condition)
                              (config-error-item condition)))
        (rule:rule-option-error
         (values (rule:rule-option-error-reason condition) (princ-to-string condition)
                 (rule:rule-option-error-option condition)))
        (end-of-file (values :end-of-file "Unexpected end of file while reading config"))
        (reader-error (values :reader-error "Reader error while reading config"))
        (stream-error (values :stream-error "Unable to read config file"))
        (type-error (values :type-error "Invalid value in config file"))
        (rule:rule-error (values :rule-error (princ-to-string condition)))
        (otherwise (values :simple-error (princ-to-string condition))))
    (invalid-config reason item "Failed to parse config file: ~A~%Cause: ~A" path cause)))

(defun load-config (path &key preset-override enable-rules disable-rules)
  "Read a .mallet.lisp file and resolve its rule settings."
  (let ((path (etypecase path
                (pathname path)
                (string (uiop:parse-native-namestring path)))))
    (unless (probe-file path)
      (invalid-config :file-not-found path "Config file not found: ~A" path))
    (handler-case
        (multiple-value-bind (form presets)
            (platform:call-with-text-file #'read-config-form path)
          (parse-config form (uiop:merge-pathnames*
                              (uiop:pathname-directory-pathname path)
                              (uiop:getcwd))
                        presets preset-override enable-rules disable-rules))
      ((or end-of-file reader-error stream-error type-error program-error arithmetic-error
           cell-error parse-error package-error rule:rule-error simple-error)
          (condition)
        (report-config-failure path condition)))))

(defun config-match-path (config file)
  (let* ((directory (config-directory config))
         (path (namestring file))
         (root (find-if (lambda (root) (uiop:string-prefix-p root path))
                        (remove nil (list (namestring directory)
                                          (let ((true (uiop:probe-file* directory :truename t)))
                                            (when true (namestring true))))))))
    (cond
      ((or (null root) (equal root "/")) path)
      (t (concatenate 'string "/" (subseq path (length root)))))))

(defun matches-patterns-p (patterns path)
  (some (lambda (pattern) (glob:glob-path-match pattern path)) patterns))

(defun file-override (config file)
  "The first :for-paths of CONFIG that matches FILE, or NIL."
  (let ((path (config-match-path config file)))
    (find-if (lambda (override)
               (matches-patterns-p (path-override-patterns override) path))
             (config-overrides config))))

(defun get-syntax-for-file (config file)
  "The IDs of the reader syntaxes that CONFIG puts in force from the start of FILE."
  (check-type config config)
  (check-type file pathname)
  (let ((override (file-override config file)))
    (if override (path-override-syntax override) (config-syntax config))))

(defun syntax-settings (config)
  "What GET-SYNTAX-FOR-FILE depends on in CONFIG: configs for which this is EQUAL
read every file alike."
  (check-type config config)
  (when (or (config-syntax config)
            (some #'path-override-syntax (config-overrides config)))
    (list* (config-directory config) (config-syntax config)
           (loop for override in (config-overrides config)
                 collect (cons (path-override-patterns override) (path-override-syntax override))))))

(defun get-rules-for-file (config file)
  (check-type config config)
  (check-type file pathname)
  (let ((override (file-override config file)))
    (copy-list (if override (path-override-rules override) (config-rules config)))))

(defun file-ignored-p (config file)
  (check-type config config)
  (check-type file pathname)
  (matches-patterns-p (config-ignore config) (config-match-path config file)))

(defun project-root-p (directory)
  (or (some (lambda (name) (uiop:directory-exists-p (merge-pathnames name directory)))
            '(".bzr" ".git" ".hg" ".qlot"))
      (some (lambda (name) (uiop:file-exists-p (merge-pathnames name directory)))
            '("qlfile" ".mallet.lisp"))))

(defun find-project-root (directory)
  (check-type directory pathname)
  (loop for current = (probe-file (uiop:ensure-directory-pathname directory))
          then (uiop:pathname-parent-directory-pathname current)
        while current
        when (project-root-p current) return current
        until (or (equal current (user-homedir-pathname))
                  (equal current (uiop:pathname-parent-directory-pathname current)))))

(defun find-config-file (first-file)
  (check-type first-file (or null pathname))
  (let ((root (when first-file
                (find-project-root (uiop:pathname-directory-pathname first-file)))))
    (when root (uiop:file-exists-p (merge-pathnames ".mallet.lisp" root)))))
