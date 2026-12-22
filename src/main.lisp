(defpackage #:mallet/core/app/command-options
  (:use #:cl)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:errors #:mallet/core/app/errors)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:parse-args #:print-help))
(in-package #:mallet/core/app/command-options)

(defparameter *version*
  #.(asdf:component-version (asdf:find-system :mallet))
  "Mallet version string, embedded at compile time from mallet.asd.")

(defun parse-decimal (string)
  "STRING such as \"0.3\" or \".3\" as a double float, or NIL when it is not a decimal."
  (let ((point (position #\. string)))
    (when point
      (let ((digits (remove #\. string :count 1)))
        (when (and (< point (length digits)) (every #'digit-char-p digits))
          (let ((value (/ (parse-integer digits) (expt 10 (- (length digits) point)))))
            (when (<= value most-positive-double-float)
              (coerce value 'double-float))))))))

;; mallet:suppress :runtime-intern -- Option and rule names from arguments are represented as keywords.
(defun parse-option-value (val-str)
  "Parse an option value as a Boolean, integer, decimal, keyword, or string."
  (check-type val-str string)
  (cond
    ((member val-str '("t" "true") :test #'string-equal) t)
    ((member val-str '("nil" "false") :test #'string-equal) nil)
    ((parse-decimal val-str))
    ;; Try parsing as integer
    ((and (plusp (length val-str))
          (every #'digit-char-p val-str))
     (parse-integer val-str))
    ;; Try parsing as keyword (for variant=modified)
    ((and (plusp (length val-str))
          (alpha-char-p (char val-str 0)))
     (intern (string-upcase val-str) :keyword))
    ;; Otherwise keep as string
    (t val-str)))

;; mallet:suppress :runtime-intern -- Option and rule names from arguments are represented as keywords.
(defun parse-rule-options (options-str)
  "Parse 'max=15,variant=modified' into plist (:max 15 :variant :modified)."
  (check-type options-str string)
  (let ((pairs (uiop:split-string options-str :separator ","))
        (result '()))
    (dolist (pair pairs)
      (let ((eq-pos (position #\= pair)))
        (unless eq-pos
          (error 'errors:invalid-rule-option :value pair))
        (let* ((key-str (subseq pair 0 eq-pos))
               (val-str (subseq pair (1+ eq-pos)))
               (key (intern (string-upcase key-str) :keyword))
               (val (parse-option-value val-str)))
          (setf result (list* val key result)))))
    (nreverse result)))

;; mallet:suppress :runtime-intern -- Option and rule names from arguments are represented as keywords.
(defun parse-rule-name (name-str)
  "Parse rule name string to keyword. Validates it exists.
Resolves deprecated rule name aliases to their canonical names."
  (check-type name-str string)
  (let* ((normalized-name (if (and (plusp (length name-str))
                                   (char= #\: (char name-str 0)))
                              (subseq name-str 1)
                              name-str))
         (keyword (intern (string-upcase normalized-name) :keyword)))
    (or (config:canonical-rule-keyword keyword)
        (error 'errors:unknown-rule :value name-str))))

(defun validate-cli-rule-options (rule-name options spec)
  (handler-case
      (config:validate-rule-options rule-name options)
    ((or rule:rule-error type-error) (condition)
      (error 'errors:invalid-option-value :option "--enable" :value spec
             :expected (format nil "valid options for ~A (~A)"
                               (string-downcase rule-name) condition)))))

(defun parse-rule-spec (spec)
  "Parse rule spec like 'cyclomatic-complexity' or ':cyclomatic-complexity:max=15,variant=modified'.
Returns (rule-name . options-plist)."
  (check-type spec string)
  (let ((colon-pos (position #\: spec
                             :start (if (and (plusp (length spec))
                                             (char= #\: (char spec 0)))
                                        1
                                        0))))
    (if colon-pos
        ;; Has options: split and parse
        (let* ((rule-name (parse-rule-name (subseq spec 0 colon-pos)))
               (options-str (subseq spec (1+ colon-pos)))
               (options (parse-rule-options options-str)))
          (validate-cli-rule-options rule-name options spec)
          (cons rule-name options))
        ;; No options: just rule name
        (cons (parse-rule-name spec) '()))))

(defun handle-format-option (args)
  "Handle --format option. Returns (values format remaining-args)."
  (let ((fmt (pop args)))
    (unless fmt
      (error 'errors:missing-option-value :option "--format"))
    (values
     (cond
       ((string= fmt "text") :text)
       ((string= fmt "json") :json)
       ((string= fmt "line") :line)
       (t (error 'errors:invalid-format
                 :option "--format"
                 :value fmt
                 :expected "text, json, or line")))
     args)))

(defun handle-config-option (args)
  "Handle --config option. Returns (values config-path remaining-args)."
  (let ((path (pop args)))
    (unless path
      (error 'errors:missing-option-value :option "--config"))
    (values path args)))

;; mallet:suppress :runtime-intern -- Option and rule names from arguments are represented as keywords.
(defun handle-preset-option (args)
  "Handle --preset option. Returns (values preset remaining-args)."
  (let ((preset-name (pop args)))
    (unless preset-name
      (error 'errors:missing-option-value :option "--preset"))
    (values (intern (string-upcase preset-name) :keyword) args)))

(defun handle-enable-option (args)
  "Handle --enable option. Returns (values rule-spec remaining-args)."
  (let ((spec (pop args)))
    (unless spec
      (error 'errors:missing-option-value :option "--enable"))
    (values (parse-rule-spec spec) args)))

(defun handle-disable-option (args)
  "Handle --disable option. Returns (values rule-name remaining-args)."
  (let ((rule-name-str (pop args)))
    (unless rule-name-str
      (error 'errors:missing-option-value :option "--disable"))
    (values (parse-rule-name rule-name-str) args)))

(defun handle-fail-on-option (args)
  "Handle --fail-on option. Returns (values fail-on-keyword remaining-args)."
  (let ((level-str (pop args)))
    (unless level-str
      (error 'errors:missing-option-value :option "--fail-on"))
    (values
     (cond
       ((string= level-str "error") :error)
       ((string= level-str "warning") :warning)
       ((string= level-str "info") :info)
       (t (error 'errors:invalid-option-value
                 :option "--fail-on"
                 :value level-str
                 :expected "error, warning, or info")))
     args)))

(defun signal-mutually-exclusive-options (first-option second-option)
  "Signal a CLI error for mutually exclusive options."
  (check-type first-option string)
  (check-type second-option string)
  (error 'errors:invalid-option-value
         :option first-option
         :value second-option
         :expected (format nil "~A and ~A are mutually exclusive; choose one."
                           first-option
                           second-option)))

(defun signal-option-conflict-if-needed (seen-option seen-key option key exclusive-keys)
  "Signal when OPTION conflicts with SEEN-OPTION within EXCLUSIVE-KEYS."
  (check-type option string)
  (when (and seen-option
             (not (eq seen-key key))
             (member seen-key exclusive-keys)
             (member key exclusive-keys))
    (signal-mutually-exclusive-options seen-option option)))

(defun signal-rule-conflict-if-needed (enable-rules disable-rules)
  "Signal when the command line both enables and disables a rule."
  (let ((name (find-if (lambda (name) (assoc name enable-rules)) disable-rules)))
    (when name
      (error 'errors:invalid-option-value
             :option "--disable"
             :value (string-downcase name)
             :expected (format nil "--enable and --disable both name ~(~A~); remove one of the two."
                               name)))))

(defun signal-fix-format-conflict-if-needed (fix-option format)
  "Signal when FIX-OPTION is combined with a non-text output FORMAT."
  (when (and fix-option (not (eq format :text)))
    (error 'errors:invalid-option-value
           :option "--format"
           :value fix-option
           :expected (format nil "~A cannot be combined with --format ~A; use --format text."
                             fix-option
                             (string-downcase (symbol-name format))))))

(defun parse-args (args)
  "Parse command-line ARGS into options and files.
Returns (values format config-path preset debug no-color fix-mode cli-rules fail-on init-mode force files list-rules-mode verbose).
Signals specific error conditions for invalid input."
  (let ((format :text)
        (config-path nil)
        (preset nil)
        (debug nil)
        (no-color nil)
        (fix-mode nil)
        (fail-on :warning)
        (init-mode nil)
        (force nil)
        (list-rules-mode nil)
        (verbose nil)
        (preset-option nil)
        (fix-option nil)
        (fix-option-key nil)
        (enable-rules '())
        (disable-rules '())
        (files '()))
    (flet ((choose-preset (option choice)
             (when (and preset-option (not (eq preset choice)))
               (signal-mutually-exclusive-options preset-option option))
             (setf preset-option option
                   preset choice)))
     (loop while args do
      (let ((arg (pop args)))
        (cond
          ((string= arg "--format")
           (multiple-value-setq (format args)
             (handle-format-option args)))
          ((string= arg "--config")
           (multiple-value-setq (config-path args)
             (handle-config-option args)))
          ((string= arg "--preset")
           (let (name)
             (multiple-value-setq (name args)
               (handle-preset-option args))
             (choose-preset (format nil "--preset ~(~A~)" name) name)))
          ((or (string= arg "--all") (string= arg "-a"))
           (choose-preset arg :all))
          ((string= arg "--none")
           (choose-preset arg :none))
          ((string= arg "--debug")
           (setf debug t))
          ((string= arg "--verbose")
           (setf verbose t))
          ((string= arg "--no-color")
           (setf no-color t))
          ((string= arg "--fix")
           (signal-option-conflict-if-needed fix-option fix-option-key
                                            arg :fix '(:fix :fix-dry-run))
           (setf fix-option arg)
           (setf fix-option-key :fix)
           (setf fix-mode :fix))
          ((string= arg "--fix-dry-run")
           (signal-option-conflict-if-needed fix-option fix-option-key
                                            arg :fix-dry-run '(:fix :fix-dry-run))
           (setf fix-option arg)
           (setf fix-option-key :fix-dry-run)
           (setf fix-mode :fix-dry-run))
          ((string= arg "--fail-on")
           (multiple-value-setq (fail-on args)
             (handle-fail-on-option args)))
          ((string= arg "--strict")
           (choose-preset arg :strict))
          ((string= arg "--init")
           (setf init-mode t))
          ((string= arg "--force")
           (setf force t))
          ((string= arg "--list-rules")
           (setf list-rules-mode t))
          ((string= arg "--enable")
           (let (rule-spec)
             (multiple-value-setq (rule-spec args)
               (handle-enable-option args))
             (push rule-spec enable-rules)))
          ((string= arg "--disable")
           (let (rule-name)
             (multiple-value-setq (rule-name args)
               (handle-disable-option args))
             (push rule-name disable-rules)))
          ((string= arg "--help")
           (print-help)
           (uiop:quit 0))
          ((string= arg "--version")
           (format t "Mallet version ~A~%" *version*)
           (uiop:quit 0))
          ((string= arg "--")
           (setf files (append (reverse args) files))
           (setf args nil))
          ((and (plusp (length arg)) (char= (char arg 0) #\-))
           (error 'errors:unknown-option :option arg))
          (t
           (push arg files))))))
    (let ((cli-rules (list :enable-rules (nreverse enable-rules)
                           :disable-rules (nreverse disable-rules))))
      (signal-fix-format-conflict-if-needed fix-option format)
      (signal-rule-conflict-if-needed (getf cli-rules :enable-rules)
                                      (getf cli-rules :disable-rules))
      (values format config-path preset debug no-color fix-mode cli-rules fail-on
              init-mode force (nreverse files) list-rules-mode verbose))))


(defun print-help ()
  "Print CLI usage information."
  (format t "~
Mallet - A sensible Common Lisp linter that catches mistakes, not style

Usage: mallet [options] <file>...

Options:
  --format <format>   Output format (text, line, or json; default: text)
  --config <path>     Path to config file (default: auto-discover .mallet.lisp)
  --preset <name>     Use preset: built-in (default, strict, all, none) or user-defined from .mallet.lisp
  --all, -a           Alias for --preset all
  --none              Alias for --preset none: run only the rules --enable names
                      Only one of --preset, --all, --strict and --none may be chosen

  --enable <rule>     Enable specific rule (e.g., --enable cyclomatic-complexity)
  --enable <rule:opts> Enable rule with options (e.g., --enable line-length:max=120)
  --disable <rule>    Disable specific rule (e.g., --disable trailing-whitespace)

  --fail-on <level>   Exit 1 if any violation meets or exceeds level (error, warning, info; default: warning)
                      Only --fail-on sets this threshold; no preset changes it
  --strict            Alias for --preset strict

  --fix               Auto-fix violations and write files
  --fix-dry-run       Show what would be fixed without writing files
  --no-color          Disable ANSI color codes in output
  --verbose           List on stderr the code Mallet could not read and so did not check
  --debug             Enable debug mode with detailed diagnostics
  --list-rules        List all available rule names, one per line
  --help              Show this help message
  --version           Show version information

  --init <dir>...     Generate a .mallet.lisp suppression config for gradual adoption
  --force             Overwrite existing .mallet.lisp when used with --init

Output Formats:
  text                Human-readable grouped by file (default)
  line                One violation per line (file:line:col: severity: message)
  json                Machine-readable JSON format

Presets:
  default             Only universally-accepted rules (quiet, recommended)
  strict              Default rules plus additional best-practice rules
  all                 Every rule that needs no configuration (useful for exploration)
  none                No rules enabled (explicitly enable specific rules)
  <name>              User-defined preset from .mallet.lisp (e.g., --preset strict)

Severity Levels (for --fail-on):
  error               Objectively wrong code
  warning             Likely bugs or dangerous patterns (exit 1 by default)
  info                Style preferences, metrics, and formatting suggestions

Examples:
  mallet src
  mallet src/main.lisp
  mallet -a src/*.lisp
  mallet --format line src/*.lisp     # GCC/GNU format for editor integration
  mallet --format json src/*.lisp
  mallet --config .mallet.lisp src/
  mallet --fix src/                   # Auto-fix violations
  mallet --fix-dry-run src/           # Preview fixes without changing files

  # Fail on warnings and above (the default)
  mallet --fail-on warning src/

  # Use strict preset (more rules than default)
  mallet --strict src/

  # Enable specific rule with custom options
  mallet --enable cyclomatic-complexity:max=15 src/

  # Override multiple rules
  mallet --enable cyclomatic-complexity:max=10 --enable function-length:max=30 src/

  # Start with no rules and explicitly enable specific ones
  mallet --none --enable unused-variables --enable trailing-whitespace src/
"))
