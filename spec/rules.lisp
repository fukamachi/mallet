(defpackage #:mallet/spec/rules
  (:use #:cl #:rove)
  (:import-from #:mallet/core/rule/rule #:rule-name)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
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

(deftest built-in-rule-names
  (call-timed "built-in-rule-names"
    (lambda ()
      (ok (equal (sort (remove-duplicates (mapcar #'rule-name (preset:built-in-rules))
                                          :test #'string=)
                       #'string<)
                 '("asdf-operate-in-perform" "missing-else" "missing-otherwise" "no-eval"
                   "no-ignore-errors" "progn-in-conditional" "redundant-progn"
                   "runtime-intern" "runtime-unintern" "wrong-otherwise"))))))

(deftest built-in-rule-cases
  (check-built-in-cases (preset:built-in-rules)))

(deftest runtime-intern-excludes-unintern
  (call-timed "runtime-intern-excludes-unintern"
    (lambda ()
      (let ((rules (remove "runtime-intern" (preset:built-in-rules)
                           :key #'rule-name :test-not #'string=)))
        (check-built-in-source
         "(defun remove-symbols (s p args)
            (unintern s)
            (cl:unintern s p)
            (funcall #'cl:unintern s p)
            (apply #'cl:unintern args))"
         "runtime-intern-only" rules)))))
