(defpackage #:mallet/core/app/errors
  (:use #:cl)
  (:export #:mallet-error
           #:mallet-simple-error
           #:cli-error
           #:unknown-option
           #:unknown-option-option
           #:missing-option-value
           #:missing-option-value-option
           #:invalid-option-value
           #:invalid-option-value-option
           #:invalid-option-value-value
           #:invalid-option-value-expected
           #:file-not-found
           #:file-not-found-path
           #:file-already-exists
           #:file-already-exists-path
           #:no-files-specified
           #:invalid-format
           #:invalid-preset
           #:config-not-found
           #:config-not-found-path
           #:config-parse-failed
           #:config-parse-failed-path
           #:config-parse-failed-cause
           ;; New CLI rule option errors
           #:unknown-rule
           #:unknown-rule-value
           #:invalid-rule-option
           #:invalid-rule-option-value
           ;; Preset-specific error conditions
           #:circular-preset-reference
           #:circular-preset-reference-chain
           #:unknown-preset
           #:unknown-preset-name
           #:unknown-preset-available-names
           #:duplicate-preset-name
           #:duplicate-preset-name-name
           #:multiple-config-forms
           #:unknown-config-form
           #:unknown-config-form-form
           #:unknown-config-directive
           #:unknown-config-directive-directive))
(in-package #:mallet/core/app/errors)

;;; Base error conditions

(define-condition mallet-error (error)
  ()
  (:documentation "Base error condition for all Mallet errors."))

(define-condition mallet-simple-error (mallet-error simple-error)
  ()
  (:documentation "Simple error with format control and args."))

;;; CLI-specific error conditions

(define-condition cli-error (mallet-error)
  ()
  (:documentation "Base condition for CLI-related errors."))

(define-condition unknown-option (cli-error)
  ((option :initarg :option
           :reader unknown-option-option))
  (:report (lambda (condition stream)
             (format stream "Unknown option: ~A~%~
                            Run 'mallet --help' to see available options."
                     (unknown-option-option condition))))
  (:documentation "Signaled when an unknown command-line option is encountered."))

(define-condition missing-option-value (cli-error)
  ((option :initarg :option
           :reader missing-option-value-option))
  (:report (lambda (condition stream)
             (format stream "Missing value for option: ~A"
                     (missing-option-value-option condition))))
  (:documentation "Signaled when a command-line option requires a value but none is provided."))

(define-condition invalid-option-value (cli-error)
  ((option :initarg :option
           :reader invalid-option-value-option)
   (value :initarg :value
          :reader invalid-option-value-value)
   (expected :initarg :expected
             :reader invalid-option-value-expected))
  (:report (lambda (condition stream)
             (format stream "Invalid value '~A' for option ~A~%~
                            Expected: ~A"
                     (invalid-option-value-value condition)
                     (invalid-option-value-option condition)
                     (invalid-option-value-expected condition))))
  (:documentation "Signaled when a command-line option has an invalid value."))

(define-condition file-not-found (cli-error)
  ((path :initarg :path
         :reader file-not-found-path))
  (:report (lambda (condition stream)
             (format stream "File not found: ~A"
                     (file-not-found-path condition))))
  (:documentation "Signaled when a specified file does not exist."))

(define-condition file-already-exists (cli-error)
  ((path :initarg :path
         :reader file-already-exists-path))
  (:report (lambda (condition stream)
             (format stream "File already exists: ~A~%~
                            Use --force to overwrite."
                     (file-already-exists-path condition))))
  (:documentation "Signaled when a target file already exists and --force was not given."))

(define-condition no-files-specified (cli-error)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "No files specified~%~
                            Run 'mallet --help' for usage information.")))
  (:documentation "Signaled when no files are specified for linting."))

(define-condition invalid-format (invalid-option-value)
  ()
  (:report (lambda (condition stream)
             (format stream "Invalid format: ~A~%~
                            Expected: ~A"
                     (invalid-option-value-value condition)
                     (invalid-option-value-expected condition))))
  (:documentation "Signaled when an invalid output format is specified."))

(define-condition invalid-preset (invalid-option-value)
  ()
  (:documentation "Signaled when an invalid preset is specified."))

(define-condition config-not-found (cli-error)
  ((path :initarg :path
         :reader config-not-found-path))
  (:report (lambda (condition stream)
             (format stream "Config file not found: ~A"
                     (config-not-found-path condition))))
  (:documentation "Signaled when a specified config file does not exist."))

(define-condition config-parse-failed (cli-error)
  ((path :initarg :path
         :reader config-parse-failed-path)
   (cause :initarg :cause
          :initform nil
          :reader config-parse-failed-cause))
  (:report (lambda (condition stream)
             (format stream "Failed to parse config file: ~A"
                     (config-parse-failed-path condition))
             (when (config-parse-failed-cause condition)
               (format stream "~%Cause: ~A"
                       (config-parse-failed-cause condition)))))
  (:documentation "Signaled when a config file cannot be parsed."))

;;; CLI rule option error conditions

(define-condition unknown-rule (cli-error)
  ((value :initarg :value
          :reader unknown-rule-value))
  (:report (lambda (condition stream)
             (format stream "Unknown rule: ~A~%~
                            Run 'mallet --list-rules' to see available rules."
                     (unknown-rule-value condition))))
  (:documentation "Signaled when an unknown rule name is specified."))

(define-condition invalid-rule-option (cli-error)
  ((value :initarg :value
          :reader invalid-rule-option-value))
  (:report (lambda (condition stream)
             (format stream "Invalid rule option syntax: ~A~%~
                            Expected format: key=value (e.g., max=15)"
                     (invalid-rule-option-value condition))))
  (:documentation "Signaled when a rule option has invalid syntax."))

;;; Preset-specific error conditions

(define-condition circular-preset-reference (cli-error)
  ((chain :initarg :chain
          :reader circular-preset-reference-chain))
  (:report (lambda (condition stream)
             (format stream "Circular preset reference detected: ~{~A~^ -> ~}"
                     (mapcar (lambda (s) (string-downcase (symbol-name s)))
                             (circular-preset-reference-chain condition)))))
  (:documentation "Signaled when preset definitions form a circular reference chain."))

(define-condition unknown-preset (cli-error)
  ((name :initarg :name
         :reader unknown-preset-name)
   (available-names :initarg :available-names
                    :reader unknown-preset-available-names))
  (:report (lambda (condition stream)
             (format stream "Unknown preset: ~A"
                     (string-downcase (symbol-name (unknown-preset-name condition))))
             (let ((available (unknown-preset-available-names condition)))
               (when available
                 (format stream "~%Available presets: ~{~A~^, ~}"
                         (mapcar (lambda (n) (string-downcase (symbol-name n)))
                                 available))))))
  (:documentation "Signaled when a referenced preset name is not defined."))

(define-condition duplicate-preset-name (cli-error)
  ((name :initarg :name
         :reader duplicate-preset-name-name))
  (:report (lambda (condition stream)
             (format stream "Duplicate preset name: ~A"
                     (string-downcase (symbol-name (duplicate-preset-name-name condition))))))
  (:documentation "Signaled when two preset definitions share the same name."))

(define-condition multiple-config-forms (cli-error)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "Multiple :mallet-config forms found; at most one is allowed.")))
  (:documentation "Signaled when a config file contains more than one :mallet-config form."))

(define-condition unknown-config-form (cli-error)
  ((form :initarg :form
         :reader unknown-config-form-form))
  (:report (lambda (condition stream)
             (let* ((form (unknown-config-form-form condition))
                    (head (if (consp form) (first form) form)))
               (format stream "Unknown config form: ~S"
                       (if (consp head)
                           :malformed-form
                           head)))))
  (:documentation "Signaled when an unrecognized keyword appears at the config top level."))

(define-condition unknown-config-directive (cli-error)
  ((directive :initarg :directive
              :reader unknown-config-directive-directive))
  (:report (lambda (condition stream)
             (format stream "Unknown config directive: ~S"
                     (unknown-config-directive-directive condition))))
  (:documentation "Signaled when an unrecognized directive appears inside :mallet-config."))
