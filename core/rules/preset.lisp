(defpackage #:mallet/core/rules/preset
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules #:rule-name)
  (:export #:built-in-rules #:load-built-in-rules #:find-built-in-rules))
(in-package #:mallet/core/rules/preset)

(defvar *built-in-rules* nil)

(defun load-built-in-rules (paths)
  (setf *built-in-rules*
        (loop for path in paths
              append (read-rules (uiop:read-file-string path :external-format :utf-8)))))

(defun built-in-rules ()
  (copy-list *built-in-rules*))

(defun find-built-in-rules (name)
  "Return all variants of NAME and whether NAME was a deprecated alias."
  (check-type name (or string symbol))
  (let* ((alias (assoc name '((:eval-usage . :no-eval)
                             (:ignore-errors-usage . :no-ignore-errors)
                             (:if-without-else . :missing-else))
                       :test #'string-equal))
         (canonical (if alias (cdr alias) name)))
    (values (loop for rule in *built-in-rules*
                  when (string-equal canonical (rule-name rule))
                    collect rule)
            (not (null alias)))))
