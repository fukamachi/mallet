(defpackage #:mallet/core/rules/preset
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:built-in-rules #:load-built-in-rules))
(in-package #:mallet/core/rules/preset)

(defvar *built-in-rules* nil)

(defun load-built-in-rules (paths)
  (setf *built-in-rules*
        (loop for path in paths
              append (read-rules (uiop:read-file-string path :external-format :utf-8)))))

(defun built-in-rules ()
  (copy-list *built-in-rules*))
