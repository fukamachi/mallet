(defpackage #:mallet/core/rules/preset
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules #:rule-name #:canonical-rule-name)
  (:export #:built-in-rules #:load-built-in-rules #:find-built-in-rules))
(in-package #:mallet/core/rules/preset)

(defvar *built-in-rules* nil)

(defparameter *stale-suppression-rule*
  (mallet/rule:make-tree-rule "stale-suppression" :warning :cleanliness nil (constantly nil)))

(defun load-built-in-rules (paths)
  (setf *built-in-rules*
        (loop for path in paths
              append (read-rules (uiop:read-file-string path :external-format :utf-8)))))

(defun built-in-rules ()
  (copy-list *built-in-rules*))

(defun find-built-in-rules (name)
  "Return all variants of NAME and whether NAME was a deprecated alias."
  (check-type name (or string symbol))
  (multiple-value-bind (canonical alias-p) (canonical-rule-name name)
    (values (loop for rule in (append *built-in-rules*
                                   mallet/core/rules/asdf:*asdf-rules*
                                   mallet/core/rules/text:*text-rules*
                                   mallet/core/rules/token:*token-rules*
                                   mallet/core/rules/package:*package-rules*
                                   mallet/core/rules/docstring:*docstring-rules*
                                   mallet/core/rules/metrics:*metric-rules*
                                   mallet/core/rules/naming:*naming-rules*
                                   mallet/core/rules/coalton:*coalton-rules*
                                   mallet/core/rules/error-usage:*error-rules*
                                   (list mallet/core/rules/interned-package-symbol:*interned-package-symbol-rule*
                                         *stale-suppression-rule*))
                  when (string-equal canonical (rule-name rule))
                    collect rule)
            alias-p)))
