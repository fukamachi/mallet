(defpackage #:mallet/core/app/violation
  (:use #:cl)
  (:export #:violation #:violation-rule #:violation-file #:violation-line
           #:violation-column #:violation-severity #:violation-message
           #:violation-category #:violation-fix))
(in-package #:mallet/core/app/violation)

(defclass violation ()
  ((rule
    :initarg :rule
    :reader violation-rule
    :type keyword
    :documentation "Rule that was violated (keyword)")
   (file
    :initarg :file
    :reader violation-file
    :type pathname
    :documentation "File containing violation")
   (line
    :initarg :line
    :reader violation-line
    :type (integer 1)
    :documentation "Line number where violation occurs")
   (column
    :initarg :column
    :reader violation-column
    :type (integer 0)
    :documentation "Column number (1-based)")
   (end-line
    :initarg :end-line
    :initform nil
    :reader violation-end-line
    :type (or null (integer 1))
    :documentation "End line number where form ends (optional, for form-level violations)")
   (end-column
    :initarg :end-column
    :initform nil
    :reader violation-end-column
    :type (or null (integer 0))
    :documentation "End column number where form ends (optional, for form-level violations)")
   (severity
    :initarg :severity
    :reader violation-severity
    :type (member :error :warning :info)
    :documentation "Severity level of the violation")
   (category
    :initarg :category
    :initform nil
    :accessor violation-category
    :type (or null keyword)
    :documentation "Rule category (e.g. :style, :correctness), populated from rule after checking")
   (message
    :initarg :message
    :reader violation-message
    :type string
    :documentation "Human-readable description of the violation")
   (fix
    :initarg :fix
    :initform nil
    :accessor violation-fix
    :documentation "Fix metadata (if auto-fixable)"))
  (:documentation
   "Represents a linting violation found in source code."))
