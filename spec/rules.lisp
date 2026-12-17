(defpackage #:mallet/spec/rules
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases #:source-marks)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:rule-spec #:mallet/spec/rule)
                    (#:preset #:mallet/core/rules/preset)))
(in-package #:mallet/spec/rules)

(defun check-built-in-source (source path rules)
  (let ((expected (mapcar #'rule-spec::expected-diagnostic (source-marks source)))
        (actual (loop for diagnostic in (lint:lint source path rules)
                      collect (rule-spec::diagnostic-mark diagnostic source))))
    (ok (equal expected actual) (format nil "Expected ~S, observed ~S" expected actual))))

(defun check-built-in-cases (rules)
  (let ((directory (merge-pathnames "spec/rules/" (asdf:system-source-directory "mallet/spec"))))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules))))

(deftest built-in-rule-cases
  (check-built-in-cases (preset:built-in-rules)))
