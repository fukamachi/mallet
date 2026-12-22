(defpackage #:mallet/core/app/config
  (:use #:cl)
  (:local-nicknames (#:glob #:trivial-glob)
                    (#:registry #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:config-error #:config-error-reason #:config-error-item #:load-config
           #:find-project-root #:find-config-file #:canonical-rule-keyword #:validate-rule-options
           #:get-rules-for-file #:file-ignored-p #:resolve-config #:parse-config))
(in-package #:mallet/core/app/config)

(define-condition config-error (simple-error)
  ((reason :initarg :reason :reader config-error-reason)
   (item :initarg :item :reader config-error-item)))

(defstruct path-override
  patterns
  rules)

(defstruct config
  directory
  rules
  overrides
  ignore)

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
                 (invalid-config :invalid-severity severity ":set-severity expects :error, :warning, or :info, but got: ~S"
                                 severity))
               (unless (typep category 'rule:rule-category)
                 (invalid-config :invalid-category category ":set-severity expects a valid category, but got: ~S" category))
               (push (cons category severity) overrides))
        finally (return overrides)))

(defun resolve-rule (name)
  (when (and (keywordp name) (string= name (string-upcase name)))
    (let* ((rules (registry:find-built-in-rules name))
           (canonical (when rules (rule:rule-name (first rules)))))
      (when (and canonical (not (string-equal name canonical)))
        (warn "Rule name ~S is deprecated; use :~A instead." name (string-upcase canonical)))
      (values canonical rules))))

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
        (setf configured (rule:with-rule-severity configured severity :adjust-for-options t)))
      configured)))

(defun validate-rule-options (name options)
  (when (loop for (key value) on options by #'cddr
              thereis (and (eq key :severity) (not (typep value 'rule:rule-severity))))
    (invalid-config :invalid-severity :severity "Expected :error, :warning, or :info for :severity"))
  (dolist (variant (registry:find-built-in-rules name))
    (configure-rule variant options)))

(defun instantiate-rules (specs)
  (loop for spec in specs
        for variants = (second spec)
        for options = (third spec)
        unless variants do (invalid-config :unknown-rule (fourth spec) "Unknown rule name: ~A" (fourth spec))
        append (mapcar (lambda (rule) (configure-rule rule options)) variants)))

(defun select-rules (rules disabled severities explicit-names)
  (loop for rule in rules
        for name = (rule:rule-name rule)
        for category = (assoc (rule:rule-category rule) severities)
        unless (member name disabled :test #'equal)
          collect (if (and category (not (member name explicit-names :test #'equal)))
                      (rule:with-rule-severity rule (cdr category))
                      rule)))

(defun explicit-severity-names (specs)
  (loop for spec in specs
        when (getf (third spec) :severity) collect (first spec)))

(defun overlay-rules (base-rules base-disabled specs disabled &key append-explicit)
  (let* ((names (mapcar #'first specs))
         (explicit (instantiate-rules specs))
         (inherited (remove-if (lambda (rule) (member (rule:rule-name rule) names :test #'equal))
                               base-rules)))
    (values (if append-explicit
                (append inherited explicit)
                (append explicit inherited))
            (union disabled (set-difference base-disabled names :test #'equal) :test #'equal))))

(defun rule-directives (forms)
  (loop for form in forms
        when (consp form)
          if (eq (first form) :enable) collect (enable-spec form) into specs
          else if (eq (first form) :disable) collect (resolve-rule (second form)) into disabled
        finally (return (values specs disabled))))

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
             (overlay-rules base disabled specs local-disabled :append-explicit t)))))
      ((registry:built-in-preset-p name) (registry:preset-rules name))
      (t (invalid-config :unknown-preset name "Unknown preset: ~A~%Available presets: ~{~A~^, ~}"
                         (string-downcase name)
                         (mapcar #'string-downcase
                                 (append (reverse (mapcar #'car presets))
                                         (registry:built-in-preset-names))))))))

(defun cli-rule-variants (spec previous severities)
  (loop for rule in (instantiate-rules (list spec))
        for category = (assoc (rule:rule-category rule) severities)
        for matching = (remove-if-not
                        (lambda (configured)
                          (and (eq (rule:rule-match configured) (rule:rule-match rule))
                               (eq (rule:rule-text-check configured) (rule:rule-text-check rule))))
                        previous)
        append (cond
                 ((getf (third spec) :severity) (list rule))
                 (matching
                  (loop for severity in (remove-duplicates (mapcar #'rule:rule-severity matching))
                        collect (rule:with-rule-severity rule severity)))
                 (category (list (rule:with-rule-severity rule (cdr category))))
                 (t (list rule)))))

(defun apply-cli-rules (rules disabled severities enable-rules disable-rules)
  (let ((specs (mapcar (lambda (entry) (enable-spec (cons :enable entry))) enable-rules))
        (disabled (append disabled (mapcar #'resolve-rule disable-rules)))
        (replaced nil))
    (append
     (loop for rule in rules
           for name = (rule:rule-name rule)
           for spec = (assoc name specs :test #'equal)
           if spec
             unless (member name replaced :test #'equal)
               append (prog1
                          (cli-rule-variants
                           spec
                           (remove-if-not (lambda (candidate) (equal name (rule:rule-name candidate)))
                                          rules)
                           severities)
                        (push name replaced))
             end
           else unless (member name disabled :test #'equal) collect rule)
     (loop for spec in specs
           unless (member (first spec) replaced :test #'equal)
             append (cli-rule-variants spec nil severities)))))

(defun parse-path-override (directive rules disabled severities)
  (let ((patterns (validate-patterns (second directive) :for-paths)))
    (multiple-value-bind (specs local-disabled) (rule-directives (cddr directive))
      (multiple-value-bind (rules disabled)
          (overlay-rules rules disabled specs local-disabled :append-explicit t)
        (make-path-override :patterns patterns
                            :rules (select-rules rules disabled severities
                                                 (explicit-severity-names specs)))))))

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
  (let ((severities (category-severities (rest form)))
        (specs nil)
        (disabled nil)
        (base-rules nil)
        (base-disabled nil)
        (ignore nil)
        (overrides nil))
    (dolist (directive (config-directives form))
      (when (consp directive)
        (case (first directive)
          (:enable
           (let ((spec (enable-spec directive)))
             (instantiate-rules (list spec))
             (push spec specs)))
          (:disable (push (resolve-rule (second directive)) disabled))
          (:ignore (setf ignore (validate-patterns (rest directive) :ignore)))
          (:for-paths
           (multiple-value-bind (rules disabled)
               (overlay-rules base-rules base-disabled (reverse specs) disabled)
             (push (parse-path-override directive rules disabled severities) overrides)))
          (:set-severity nil)
          (:extends
           (multiple-value-setq (base-rules base-disabled)
             (resolve-start (or preset-override (second directive)) presets
                            (and (not preset-override)
                                 (not (member directive (rest form)))))))
          (otherwise (invalid-config :unknown-directive (first directive) "Unknown config directive: ~S" (first directive))))))
    (dolist (override overrides)
      (setf (path-override-rules override)
            (apply-cli-rules (path-override-rules override) nil severities enable-rules disable-rules)))
    (multiple-value-bind (rules disabled)
        (overlay-rules base-rules base-disabled specs disabled :append-explicit t)
      (make-config :directory directory :ignore ignore :overrides (nreverse overrides)
                   :rules (apply-cli-rules
                           (select-rules rules nil severities (explicit-severity-names specs))
                           disabled severities enable-rules disable-rules)))))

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
        (with-open-file (stream path)
          (multiple-value-bind (form presets) (read-config-form stream)
            (parse-config form (uiop:pathname-directory-pathname path)
                          presets preset-override enable-rules disable-rules)))
      ((or end-of-file reader-error stream-error type-error rule:rule-error simple-error) (condition)
        (report-config-failure path condition)))))

(defun config-match-path (config file)
  (let ((root (namestring (config-directory config)))
        (path (namestring file)))
    (cond
      ((equal root "/") path)
      ((uiop:string-prefix-p root path)
       (concatenate 'string "/" (subseq path (length root))))
      (t path))))

(defun matches-patterns-p (patterns path)
  (some (lambda (pattern) (glob:glob-path-match pattern path)) patterns))

(defun get-rules-for-file (config file)
  (check-type config config)
  (check-type file pathname)
  (let* ((path (config-match-path config file))
         (override (find-if (lambda (override)
                              (matches-patterns-p (path-override-patterns override) path))
                            (config-overrides config))))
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
