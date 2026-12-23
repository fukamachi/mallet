(defpackage #:mallet/core/app/errors
  (:use #:cl)
  (:export #:mallet-error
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
           #:invalid-format
           #:invalid-preset
           ;; New CLI rule option errors
           #:unknown-rule
           #:unknown-rule-value
           #:invalid-rule-option
           #:invalid-rule-option-value
           ;; Preset-specific error conditions
           #:unknown-preset
           #:unknown-preset-name
           #:unknown-preset-available-names))
(in-package #:mallet/core/app/errors)

;;; Base error conditions

(define-condition mallet-error (error)
  ()
  (:documentation "Base error condition for all Mallet errors."))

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
