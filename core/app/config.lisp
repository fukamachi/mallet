(defpackage #:mallet/core/app/config
  (:use #:cl)
  (:local-nicknames (#:glob #:trivial-glob)
                    (#:registry #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:config-error #:config-error-reason #:config-error-item #:load-config #:discover-config
           #:get-rules-for-file #:file-ignored-p))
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

(defun enable-spec (directive)
  (multiple-value-bind (name variants) (resolve-rule (second directive))
    (list name variants (cddr directive) (second directive))))

(defun configure-rule (rule options)
  (let ((seen nil)
        (overrides nil)
        (severity nil)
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
                 ((member name '(:enabled :allow-other-keys)) nil)
                 ((or (not allow-other-keys) (rule:rule-option-declared-p rule name))
                  (push name overrides)
                  (push (first arguments) overrides)))))
    (let ((configured (apply #'rule:with-rule-options rule (nreverse overrides))))
      (if (member :severity seen)
          (rule:with-rule-severity configured severity :adjust-for-options t)
          configured))))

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

(defun unsupported-extends (directive)
  (invalid-config :unsupported-extends (second directive) ":extends is not supported yet (~S)" (second directive)))

(defun parse-path-override (directive specs disabled severities)
  (let ((patterns (validate-patterns (second directive) :for-paths))
        (base-rules (instantiate-rules (reverse specs)))
        (local-specs nil)
        (local-disabled nil))
    (dolist (form (cddr directive))
      (when (consp form)
        (case (first form)
          (:enable (push (enable-spec form) local-specs))
          (:disable (push (resolve-rule (second form)) local-disabled))
          (:extends (unsupported-extends form)))))
    (let* ((local-specs (nreverse local-specs))
           (names (mapcar #'first local-specs))
           (rules (append (remove-if (lambda (rule) (member (rule:rule-name rule) names :test #'equal))
                                     base-rules)
                          (instantiate-rules local-specs)))
           (disabled (append local-disabled (set-difference disabled names :test #'equal))))
      (make-path-override :patterns patterns
                          :rules (select-rules rules disabled severities
                                               (explicit-severity-names local-specs))))))

(defun parse-config (form directory)
  (let ((severities (category-severities (rest form)))
        (specs nil)
        (disabled nil)
        (ignore nil)
        (overrides nil))
    (dolist (directive (rest form))
      (when (consp directive)
        (case (first directive)
          (:enable (push (enable-spec directive) specs))
          (:disable (push (resolve-rule (second directive)) disabled))
          (:ignore (setf ignore (validate-patterns (rest directive) :ignore)))
          (:for-paths (push (parse-path-override directive specs disabled severities) overrides))
          (:set-severity nil)
          (:extends (unsupported-extends directive))
          (otherwise (invalid-config :unknown-directive (first directive) "Unknown config directive: ~S" (first directive))))))
    (make-config :directory directory :ignore ignore :overrides (nreverse overrides)
                 :rules (select-rules (instantiate-rules specs) disabled severities
                                      (explicit-severity-names specs)))))

(defun read-config-form (stream)
  (let ((*read-eval* nil)
        (*readtable* (copy-readtable nil))
        (eof (gensym))
        (config-form nil))
    (loop for form = (read stream nil eof)
          for head = (if (consp form) (first form) form)
          until (eq form eof)
          do (case (and (consp form) head)
               (:mallet-config
                (when config-form
                  (invalid-config :duplicate-form :mallet-config "Multiple :mallet-config forms found; at most one is allowed."))
                (setf config-form form))
               (:mallet-preset (invalid-config :unsupported-preset :mallet-preset ":mallet-preset is not supported yet"))
               (otherwise
                (let ((item (if (consp head) :malformed-form head)))
                  (invalid-config :unknown-form item "Unknown config form: ~S" item)))))
    (or config-form (invalid-config :missing-config-form nil "A file without a :mallet-config form is not supported yet"))))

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

(defun load-config (path)
  "Read a .mallet.lisp file and resolve its rule settings."
  (let ((path (etypecase path
                (pathname path)
                (string (uiop:parse-native-namestring path)))))
    (unless (probe-file path)
      (invalid-config :file-not-found path "Config file not found: ~A" path))
    (handler-case
        (with-open-file (stream path)
          (parse-config (read-config-form stream) (uiop:pathname-directory-pathname path)))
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

(defun discover-config (first-file)
  "Load the config discovered from FIRST-FILE, or return NIL."
  (check-type first-file (or null pathname))
  (when first-file
    (loop for directory = (probe-file (uiop:pathname-directory-pathname first-file))
            then (uiop:pathname-parent-directory-pathname directory)
          while directory
          when (project-root-p directory)
            return (let ((path (uiop:file-exists-p (merge-pathnames ".mallet.lisp" directory))))
                     (when path (load-config path)))
          until (or (equal directory (user-homedir-pathname))
                    (equal directory (uiop:pathname-parent-directory-pathname directory))))))
