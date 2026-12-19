(defpackage #:mallet/core/rules/package
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*package-rules*))
(in-package #:mallet/core/rules/package)

(defun finding (rule node message &optional (end (rule:node-end node)))
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start (rule:node-start node) :end end))

(defun exempt-package-p (name allowed)
  (or (member name '("CL" "COMMON-LISP" "COALTON" "COALTON-PRELUDE") :test #'string-equal)
      (rule:test-framework-p name)
      (member name allowed :test #'string-equal)))

(defun check-use-clause (rule arguments allowed)
  (loop with first-location = nil
        for argument in arguments
        for name = (rule:package-operand-name argument)
        unless (exempt-package-p name allowed)
          do (unless first-location
               (setf first-location (rule:package-operand-location argument)))
          and collect name into names
        finally (return (when first-location
                          (finding rule first-location
                                   (format nil "Avoid :use of ~{~A~^, ~}; prefer :import-from or :local-nicknames"
                                           names)
                                   (1+ (rule:node-start first-location)))))))

(defun no-package-use (rule entry)
  (when (rule:package-entry-definition-p entry)
    (let ((allowed (rule:rule-option rule :allow)))
      (loop for arguments in (rule:package-clauses entry ":USE")
            for finding = (check-use-clause rule arguments allowed)
            when finding collect finding))))

(defun missing-package-docstring (rule entry)
  (let ((name (rule:package-entry-name entry)))
    (when (and name (not (rule:package-entry-documented-p entry)))
      (list (finding rule (rule:package-entry-form entry)
                     (format nil "~A ~A is missing a docstring"
                             (rule:package-entry-operator-name entry) name))))))

(defun one-package-per-file (rule entry)
  (when (and (eq :switch (rule:package-entry-kind entry))
             (not (rule:package-entry-preceded-by-definition-p entry)))
    (list (finding rule (rule:package-entry-form entry)
                   "File uses in-package without a defpackage in the same file; each file should define its own package"))))

(defparameter *package-rules*
  (list (rule:make-package-rule "no-package-use" :warning :practice #'no-package-use
                                :options '((:allow :names nil)))
        (rule:make-package-rule "missing-package-docstring" :info :style #'missing-package-docstring)
        (rule:make-package-rule "one-package-per-file" :info :style #'one-package-per-file)))
