(defpackage #:mallet/legacy
  (:use #:cl
        #:mallet/violation
        #:mallet/parser
        #:mallet/rules)
  (:local-nicknames
   (#:engine #:mallet/engine)
   (#:config #:mallet/config)
   (#:formatter #:mallet/formatter)
   (#:fixer #:mallet/fixer)
   (#:init #:mallet/init)
   (#:errors #:mallet/errors)
   (#:utils #:mallet/utils))
  (:import-from #:mallet/utils #:*debug-mode*)
  (:export #:main
           #:lint-file
           #:lint-files
           ;; Debug mode
           #:*debug-mode*
           ;; Public API for library use
           #:make-rule
           ;; Configuration
           #:load-config
           #:make-config
           ;; Core classes (for extensibility)
           #:rule
           #:rule-name
           #:rule-description
           #:rule-severity
           #:rule-category
           #:rule-type
           #:rule-enabled-p
           #:config
           ;; Re-exported from mallet/violation
           #:violation
           #:violation-rule
           #:violation-file
           #:violation-line
           #:violation-column
           #:violation-severity
           #:violation-message
           #:violation-category
           #:violation-fix
           ;; Re-exported from mallet/parser
           #:token
           #:token-type
           #:token-value
           #:token-line
           #:token-column
           #:token-file
           #:token-raw
           #:tokenize
           #:form
           #:form-expr
           #:form-line
           #:form-column
           #:form-end-line
           #:form-end-column
           #:form-file
           #:form-source
           #:parse-forms
           #:analyze-text
           ;; CLI helpers (exported for testing)
           #:should-fail-p
           #:expand-file-args
           #:parse-args
           #:print-list-rules))
(in-package #:mallet/legacy)

(defparameter *version*
  #.(asdf:component-version (asdf:find-system :mallet))
  "Mallet version string, embedded at compile time from mallet.asd.")

;;; Public library API

(defun lint-file (file &key config)
  "Lint FILE and return (values violations ignored-p).

FILE must be a pathname naming an existing source file. CONFIG must be a
mallet/config:config object, or NIL to discover a .mallet.lisp file relative
to FILE and fall back to the built-in default config when none is found.

The primary value is a list of violation objects. The second value is true
when FILE is ignored by the effective config; in that case violations is NIL."
  (check-type file pathname)
  (when config
    (check-type config config:config))
  (engine:lint-file file :config config))

(defun lint-files (files &key config)
  "Lint FILES and return an alist of (file . violations) entries.

FILES must be a list of pathnames. CONFIG must be a mallet/config:config
object, or NIL to let each file discover a .mallet.lisp file relative to that
file and fall back to the built-in default config when none is found.

Ignored files are omitted from the returned alist. Each included cdr is the
list of violation objects returned for that file."
  (check-type files list)
  (dolist (file files)
    (check-type file pathname))
  (when config
    (check-type config config:config))
  (engine:lint-files files :config config))

(defun make-config (&key rules disabled-rules path-rules ignore root-dir set-severity-overrides)
  "Return a config object built from explicit rule settings.

RULES is a list of rule instances. DISABLED-RULES is a list of rule keyword
names. PATH-RULES is a list of path-specific override objects. IGNORE is a
list of glob patterns. ROOT-DIR is a pathname used to resolve config-relative
paths, or NIL for built-in/in-memory configs. SET-SEVERITY-OVERRIDES is an
alist of (category . severity) overrides. NIL list arguments mean no entries."
  (check-type rules list)
  (check-type disabled-rules list)
  (check-type path-rules list)
  (check-type ignore list)
  (check-type root-dir (or null pathname))
  (check-type set-severity-overrides list)
  (config:make-config
   :rules rules
   :disabled-rules disabled-rules
   :path-rules path-rules
   :ignore ignore
   :root-dir root-dir
   :set-severity-overrides set-severity-overrides))

(defun load-config (path &key preset-override)
  "Load and return a config object from PATH.

PATH must be a string or pathname naming a Mallet config file. PRESET-OVERRIDE
is a preset keyword that replaces the config file's :extends choice when
provided; NIL leaves the file's own preset selection in effect.

Signals a Mallet config condition when PATH does not exist or cannot be parsed.
The returned config has its root directory set to the directory containing
PATH."
  (check-type path (or string pathname))
  (check-type preset-override (or null keyword))
  (config:load-config path :preset-override preset-override))

;;; CLI Implementation

;;; CLI parsing helpers for rule options

;; mallet:suppress :runtime-intern -- Option and rule names from arguments are represented as keywords.
(defun parse-option-value (val-str)
  "Parse an option value as a Boolean, integer, keyword, or string."
  (check-type val-str string)
  (cond
    ((string-equal val-str "t") t)
    ((string-equal val-str "nil") nil)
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
         (raw-keyword (intern (string-upcase normalized-name) :keyword))
         (keyword (utils:resolve-rule-alias raw-keyword)))
    ;; Validate rule exists (check against make-rule)
    (handler-case
        (progn
          (make-rule keyword)
          keyword)
      (error ()
        (error 'errors:unknown-rule :value name-str)))))

(defun rule-slot-type-mismatch (rule)
  "Return mismatched slot value/type for RULE, if any."
  #-sbcl
  (declare (ignore rule))
  #+sbcl
  (let ((class (class-of rule)))
    (sb-mop:finalize-inheritance class)
    (dolist (slot (sb-mop:class-slots class))
      (let ((slot-name (sb-mop:slot-definition-name slot))
            (slot-type (sb-mop:slot-definition-type slot)))
        (when (and (not (eq slot-type t))
                   (slot-boundp rule slot-name)
                   (not (typep (slot-value rule slot-name) slot-type)))
          (return (values (slot-value rule slot-name) slot-type t))))))
  #-sbcl
  nil)

(defun validate-cli-rule-options (rule-name options spec)
  "Validate CLI OPTIONS by constructing RULE-NAME as a usage-level error."
  (check-type rule-name keyword)
  (check-type options list)
  (check-type spec string)
  (handler-case
      (let ((rule (apply #'make-rule rule-name options)))
        (multiple-value-bind (value expected-type mismatch-p)
            (rule-slot-type-mismatch rule)
          (when mismatch-p
            (error 'errors:invalid-option-value
                   :option "--enable"
                   :value spec
                   :expected (format nil "valid options for ~A (value ~S is not of type ~S)"
                                     (string-downcase (symbol-name rule-name))
                                     value
                                     expected-type)))))
    (errors:cli-error (e)
      (error e))
    (error (e)
      (error 'errors:invalid-option-value
             :option "--enable"
             :value spec
             :expected (format nil "valid options for ~A (~A)"
                               (string-downcase (symbol-name rule-name))
                               e)))))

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

(defun apply-all-preset-defaults (fail-on fail-on-option-seen)
  "Return FAIL-ON adjusted for --all unless --fail-on was explicit."
  (if fail-on-option-seen
      fail-on
      :info))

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
Returns (values format config-path preset debug no-color fix-mode cli-rules fail-on init-mode force files list-rules-mode fail-on-option-seen).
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
        (preset-option nil)
        (preset-option-key nil)
        (fail-on-option-seen nil)
        (fix-option nil)
        (fix-option-key nil)
        (enable-rules '())
        (disable-rules '())
        (files '()))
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
           (multiple-value-setq (preset args)
             (handle-preset-option args))
           (signal-option-conflict-if-needed preset-option preset-option-key
                                            arg preset '(:all :none))
           (when (member preset '(:all :none))
             (setf preset-option-key preset)
             (setf preset-option arg)))
          ((or (string= arg "--all") (string= arg "-a"))
           (signal-option-conflict-if-needed preset-option preset-option-key
                                            arg :all '(:all :none))
           (setf preset-option arg)
           (setf preset-option-key :all)
           (setf preset :all))
          ((string= arg "--none")
           (signal-option-conflict-if-needed preset-option preset-option-key
                                            arg :none '(:all :none))
           (setf preset-option arg)
           (setf preset-option-key :none)
           (setf preset :none))
          ((string= arg "--debug")
           (setf debug t))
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
             (handle-fail-on-option args))
           (setf fail-on-option-seen t))
          ((string= arg "--strict")
           (setf preset :strict))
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
          ((and (> (length arg) 0) (char= (char arg 0) #\-))
           (error 'errors:unknown-option :option arg))
          (t
           (push arg files)))))
    (let ((cli-rules (list :enable-rules (nreverse enable-rules)
                           :disable-rules (nreverse disable-rules))))
      (signal-fix-format-conflict-if-needed fix-option format)
      (values format config-path preset debug no-color fix-mode cli-rules fail-on
              init-mode force (nreverse files) list-rules-mode fail-on-option-seen))))


(defun print-help ()
  "Print CLI usage information."
  (format t "~
Mallet - A sensible Common Lisp linter that catches mistakes, not style

Usage: mallet [options] <file>...

Options:
  --format <format>   Output format (text, line, or json; default: text)
  --config <path>     Path to config file (default: auto-discover .mallet.lisp)
  --preset <name>     Use preset: built-in (default, strict, all, none) or user-defined from .mallet.lisp
  --all, -a           Alias for --preset all; fails on info unless --fail-on is set
  --none              Alias for --preset none

  --enable <rule>     Enable specific rule (e.g., --enable cyclomatic-complexity)
  --enable <rule:opts> Enable rule with options (e.g., --enable line-length:max=120)
  --disable <rule>    Disable specific rule (e.g., --disable trailing-whitespace)

  --fail-on <level>   Exit 1 if any violation meets or exceeds level (error, warning, info; default: warning)
  --strict            Alias for --preset strict

  --fix               Auto-fix violations and write files
  --fix-dry-run       Show what would be fixed without writing files
  --no-color          Disable ANSI color codes in output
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
  all                 All rules enabled (useful for exploration)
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

(defun print-list-rules ()
  "Print all available rule names, one per line, to *standard-output*."
  (dolist (rule-name *all-rule-names*)
    (format t "~A~%" (string-downcase (symbol-name rule-name)))))

(defun expand-file-args (file-args)
  "Expand FILE-ARGS into a list of Lisp source file pathnames.
Handles wildcards and directories, excluding common non-source directories."
  (let ((files '())
        (source-patterns '("*.lisp" "*.asd"))
        ;; NOTE: A parallel list exists as *EXCLUDED-DIRS* in
        ;; src/rules/forms/package-exports.lisp. Keep both in sync.
        (excluded-dirs '(".qlot" ".bundle-libs" ".git" ".svn" ".hg" "node_modules" "_build" ".claude" ".cache" ".zig-cache")))
    (labels ((collect-source-files (dir)
               "Recursively collect supported source files under DIR, skipping excluded subdirectories."
               (let ((result '()))
                 (dolist (pattern source-patterns)
                   (dolist (f (uiop:directory-files dir pattern))
                     (push f result)))
                 ;; Recurse into subdirectories, skipping excluded ones
                 (dolist (subdir (uiop:subdirectories dir))
                   (let ((dirname (car (last (pathname-directory subdir)))))
                     (unless (member dirname excluded-dirs :test #'string=)
                       (setf result (nconc result (collect-source-files subdir))))))
                 result)))
      (dolist (arg file-args)
        (let ((path (uiop:parse-native-namestring arg)))
          (cond
            ;; Directory - recursively find source files, excluding common directories
            ((uiop:directory-exists-p path)
             (let ((dir-path (uiop:ensure-directory-pathname (truename path))))
               (setf files (nconc files (collect-source-files dir-path)))))
            ;; Wildcard pattern - expand using directory
            ((or (find #\* arg) (find #\? arg))
             (setf files (nconc files (directory path))))
            ;; Regular file - use probe-file result to get absolute path
            ((probe-file path)
             (push (probe-file path) files))
            (t
             (error 'errors:file-not-found :path arg))))))
    (sort-pathnames files)))

(defun sort-pathnames (pathnames)
  "Return PATHNAMES sorted by namestring."
  (sort (copy-list pathnames) #'string< :key #'namestring))

(defun load-configuration (config-path preset start-directory)
  "Load configuration from file or use built-in preset.
START-DIRECTORY is used for config discovery when config-path is not specified.
If START-DIRECTORY is nil, only explicit config-path or built-in preset is used.
Returns the final config with CLI preset override applied."
  (let ((config:*default-preset* (or preset :default)))
    (or (and config-path
             (config:load-config config-path :preset-override preset))
        ;; When --none is specified without an explicit --config, skip auto-discovery.
        ;; The user wants a clean slate; discovered config files with explicit (:enable ...)
        ;; entries would add rules that contradict the --none intent.
        (and (not (eq preset :none))
             start-directory
             (let ((discovered (config:find-config-file start-directory)))
               (when discovered
                 (config:load-config discovered :preset-override preset))))
        (if (or (null preset)
                (member preset config:*built-in-preset-names*))
            (config:get-built-in-config (or preset :default))
            (error 'errors:invalid-preset
                   :option "--preset"
                   :value (string-downcase (symbol-name preset))
                   :expected (format nil "Not a built-in preset and no .mallet.lisp was found.~%~
                                         Define preset :~A in .mallet.lisp or use a built-in preset: ~{~A~^, ~}"
                                     (string-downcase (symbol-name preset))
                                     (mapcar (lambda (n) (string-downcase (symbol-name n)))
                                             config:*built-in-preset-names*)))))))

(defun has-cli-rules-p (cli-rules)
  "Check if cli-rules has any actual overrides."
  (or (getf cli-rules :enable-rules)
      (getf cli-rules :disable-rules)))

(defun track-violation-severity (violations)
  "Check violations for errors, warnings, and any violations.
Returns (values has-errors-p has-warnings-p has-any-p).
Note: :info-severity violations are NOT counted in has-warnings-p; they are
only counted in has-any-p (used when fail-on is :info)."
  (values
   (some (lambda (v) (eq (violation-severity v) :error)) violations)
   (some (lambda (v) (eq (violation-severity v) :warning)) violations)
   (not (null violations))))

(defun accumulate-severity-counts (severity-counts violations)
  "Add VIOLATIONS severities to SEVERITY-COUNTS plist and return it."
  (dolist (violation violations severity-counts)
    (let ((severity (violation-severity violation)))
      (setf (getf severity-counts severity 0)
            (1+ (getf severity-counts severity 0))))))

(defun should-fail-p (fail-on has-errors has-warnings has-any-violations)
  "Return T if the process should exit 1 given FAIL-ON threshold and violation presence.
FAIL-ON is one of :error, :warning, :info.
Severity ordering: error > warning > info."
  (ecase fail-on
    (:error has-errors)
    (:warning (or has-errors has-warnings))
    (:info has-any-violations)))

(defun process-fix-mode (all-violations fix-mode format)
  "Apply fixes to violations and output results.
Returns (values has-errors-p has-warnings-p has-any-p write-error-p)."
  (multiple-value-bind (fixed-count fixed-violations unfixed-violations write-error-p)
      (fixer:apply-fixes all-violations :dry-run (eq fix-mode :fix-dry-run))

    ;; Output results (only text format supported for --fix for now)
    (when (eq format :text)
      ;; Group violations by file for output
      (let ((by-file (make-hash-table :test 'equal)))
        (dolist (v (append fixed-violations unfixed-violations))
          (push v (gethash (violation-file v) by-file)))

        ;; Output each file's violations in deterministic pathname order.
        (dolist (file (sort-pathnames
                       (loop for key being the hash-keys of by-file collect key)))
          (formatter:format-text-file
           file
           (fixer:sort-violations-for-output (gethash file by-file))
           :fixed-violations fixed-violations)))

      ;; Print fix summary
      (cond
        ((zerop fixed-count)
         (format t "~%No auto-fixable violations found.~%"))
        ((eq fix-mode :fix-dry-run)
         (format t "~%Would fix ~D violation~:P (dry run - no files changed).~%"
                 fixed-count))
        (t
         (format t "~%Fixed ~D violation~:P.~%" fixed-count)))

      (when (< 0 (length unfixed-violations))
        (format t "~D violation~:P cannot be auto-fixed.~%"
                (length unfixed-violations))))

    ;; Return updated exit code tracking based on unfixed violations
    (multiple-value-bind (has-errors-p has-warnings-p has-any-p)
        (track-violation-severity unfixed-violations)
      (values has-errors-p has-warnings-p has-any-p write-error-p))))

(defun collect-init-ignored-flags (config-path cli-rules fix-mode)
  "Return CLI flags that do not affect --init mode."
  (let ((ignored-flags '()))
    (when config-path
      (push "--config" ignored-flags))
    (when (has-cli-rules-p cli-rules)
      (when (getf cli-rules :enable-rules)
        (push "--enable" ignored-flags))
      (when (getf cli-rules :disable-rules)
        (push "--disable" ignored-flags)))
    (when fix-mode
      (push "--fix" ignored-flags))
    (nreverse ignored-flags)))

(defun warn-init-ignored-flags (config-path cli-rules fix-mode)
  "Warn about CLI flags that do not affect --init mode."
  (let ((ignored-flags (collect-init-ignored-flags config-path cli-rules fix-mode)))
    (when ignored-flags
      (format *error-output*
              "Warning: ~{~A~^, ~} ~:[has~;have~] no effect in --init mode.~%"
              ignored-flags
              (< 1 (length ignored-flags))))))

(defun run-init-mode (config-path cli-rules fix-mode file-args preset force)
  "Run --init mode and exit."
  (warn-init-ignored-flags config-path cli-rules fix-mode)
  (let ((files (expand-file-args file-args))
        (effective-preset (or preset :default)))
    (init:run-init file-args files
                   :preset effective-preset
                   :force force))
  (uiop:quit 0))

(defun merge-severity-counts (severity-counts file-counts)
  "Merge FILE-COUNTS into SEVERITY-COUNTS and return SEVERITY-COUNTS."
  (loop for (severity count) on file-counts by #'cddr
        do (setf (getf severity-counts severity 0)
                 (+ (getf severity-counts severity 0) count)))
  severity-counts)

(defun format-normal-file (format file violations severity-counts first-file-with-violations)
  "Format one file in non-fix mode and return updated count and JSON state."
  (ecase format
    (:text
     (setf severity-counts
           (merge-severity-counts
            severity-counts
            (formatter:format-text-file file violations))))
    (:line
     (setf severity-counts
           (merge-severity-counts
            severity-counts
            (formatter:format-line-file file violations))))
    (:json
     (setf severity-counts
           (accumulate-severity-counts severity-counts violations))
     (when (formatter:format-json-file file violations first-file-with-violations)
       (setf first-file-with-violations nil))))
  (values severity-counts first-file-with-violations))

(defun update-violation-flags (violations has-errors has-warnings has-any-violations)
  "Return updated exit-code tracking flags after VIOLATIONS."
  (multiple-value-bind (errors warnings any)
      (track-violation-severity violations)
    (values (or has-errors errors)
            (or has-warnings warnings)
            (or has-any-violations any))))

(defun print-normal-summary (format severity-counts)
  "Print the closing output for non-fix mode."
  (ecase format
    (:text
     (formatter:format-text-summary severity-counts))
    (:line
     (formatter:format-text-summary severity-counts :stream *error-output*))
    (:json
     (formatter:format-json-end)
     (formatter:format-text-summary severity-counts :stream *error-output*))))

(defun exit-for-lint-result (fail-on runtime-io-error-p has-errors has-warnings has-any-violations)
  "Exit with the status implied by lint results."
  (cond
    (runtime-io-error-p
     (uiop:quit 2))
    ((should-fail-p fail-on has-errors has-warnings has-any-violations)
     (uiop:quit 1))
    (t
     (uiop:quit 0))))

(defun run-lint-mode (format config-path preset cli-rules fail-on fail-on-option-seen fix-mode file-args)
  "Run normal linting or fix mode and exit."
  (when (null file-args)
    (print-help)
    (uiop:quit 0))

  (let* ((files (expand-file-args file-args))
         ;; Discover config from first file's directory
         (start-directory (when files
                            (uiop:pathname-directory-pathname (first files))))
         (base-config (load-configuration config-path preset start-directory))
         ;; Apply CLI overrides if any
         (config (if (has-cli-rules-p cli-rules)
                     (config:apply-cli-overrides base-config cli-rules)
                     base-config))
         (severity-counts '())
         (has-errors nil)
         (has-warnings nil)
         (has-any-violations nil)
         (runtime-io-error-p nil)
         (first-file-with-violations t)
         (all-violations '())
         (effective-fail-on (if (eq preset :all)
                                (apply-all-preset-defaults fail-on fail-on-option-seen)
                                fail-on)))
    (when (eq format :json)
      (formatter:format-json-start))

    (dolist (file files)
      (multiple-value-bind (violations ignored-p)
          (engine:lint-file file :config config)
        (unless ignored-p
          (if fix-mode
              (setf all-violations (nconc all-violations violations))
              (multiple-value-setq (severity-counts first-file-with-violations)
                (format-normal-file format file violations severity-counts
                                    first-file-with-violations)))

          (when violations
            (multiple-value-setq (has-errors has-warnings has-any-violations)
              (update-violation-flags violations has-errors has-warnings
                                      has-any-violations))))))

    (when fix-mode
      (multiple-value-setq (has-errors has-warnings has-any-violations runtime-io-error-p)
        (process-fix-mode all-violations fix-mode format)))

    (unless fix-mode
      (print-normal-summary format severity-counts))

    (exit-for-lint-result effective-fail-on runtime-io-error-p has-errors
                          has-warnings has-any-violations)))

(defun main ()
  "Main entry point for the Mallet CLI.
Lints files specified in ARGS and exits with appropriate status code."
  (let* ((args (uiop:command-line-arguments))
         (args (if (equal (first args) "--")
                   (rest args)
                   args)))
    (handler-case
        (handler-bind
            ;; Handle CLI errors with nice messages, no stacktrace
            ((errors:cli-error
              (lambda (e)
                (format *error-output* "Error: ~A~%" e)
                (uiop:quit 3)))
             ;; Handle unexpected errors with stacktrace
             (error
              (lambda (e)
                (format *error-output* "Fatal error: ~A~%" e)
                (when *debug-mode*
                  (uiop:print-condition-backtrace e))
                (uiop:quit 2))))

          (multiple-value-bind (format config-path preset debug no-color fix-mode cli-rules fail-on
                               init-mode force file-args list-rules-mode fail-on-option-seen)
              (parse-args args)

            ;; Enable debug mode if requested
            (setf *debug-mode* debug)

            ;; Disable colors if requested
            (when no-color
              (setf formatter:*no-color* t))

            ;; Handle --list-rules mode
            (when list-rules-mode
              (print-list-rules)
              (uiop:quit 0))

            ;; Handle --init mode
            (when init-mode
              (run-init-mode config-path cli-rules fix-mode file-args preset force))

            (run-lint-mode format config-path preset cli-rules fail-on
                           fail-on-option-seen fix-mode file-args)))
      ;; Catch explicit exit to ensure we don't suppress intentional quits
      (#+sbcl sb-sys:interactive-interrupt
        #-sbcl error ()
        (format *error-output* "~&Interrupted.~%")
        (uiop:quit 130)))))
