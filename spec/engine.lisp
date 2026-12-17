(defpackage #:mallet/spec/engine
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases #:source-marks)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule)
                    (#:rule-spec #:mallet/spec/rule)))
(in-package #:mallet/spec/engine)

(defun diagnostic-key (record)
  (destructuring-bind (start end name severity message help edits) record
    (declare (ignore severity help edits))
    (list start end name message)))

(defun record-before-p (left right)
  (loop for a in (diagnostic-key left)
        for b in (diagnostic-key right)
        unless (equal a b)
          return (if (numberp a) (< a b) (string< a b))))

(defun records (diagnostics)
  (mapcar #'rule-spec::diagnostic-record diagnostics))

(defun tree-size (tree)
  (1+ (reduce #'+ (node:node-children tree) :key #'tree-size)))

(defun check-engine-source (source path rules &key check-marks)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree (if (uiop:string-suffix-p path ".asd")
                                                 "ASDF-USER" "CL-USER")))
         (analysis (region:analyze-regions tree resolver (if (uiop:string-suffix-p path ".ct")
                                                           :coalton :common-lisp)))
         (size (tree-size tree))
         (single-records nil))
    (when check-marks
      (ok (= size (nth-value 1 (lint:lint source path nil))) "Visits with no rules"))
    (dolist (rule rules)
      (testing (rule:rule-name rule)
        (multiple-value-bind (actual count) (lint:lint source path (list rule))
          (let ((expected (rule:run-rule rule tree resolver analysis path)))
            (ok (equal (records actual) (records expected)) "Single rule agrees with run-rule")
            (push (records actual) single-records))
          (when check-marks
            (ok (= size count) "Visits with one rule")))))
    (multiple-value-bind (actual count) (lint:lint source path rules)
      (ok (equal (records actual)
                 (stable-sort (apply #'append (nreverse single-records)) #'record-before-p))
          (format nil "Merged diagnostics for ~{~A~^, ~}" (mapcar #'rule:rule-name rules)))
      (when check-marks
        (ok (= size count) "Visits with all rules")
        (ok (equalp actual (lint:lint source path rules)) "Repeat run agrees")
        (let ((expected (mapcar #'rule-spec::expected-diagnostic (source-marks source)))
              (marks (mapcar (lambda (diagnostic) (rule-spec::diagnostic-mark diagnostic source))
                             actual)))
          (ok (equal marks expected) (format nil "Expected ~S, observed ~S" expected marks)))))))

(deftest engine-cases
  (dolist (layer '("engine" "rule"))
    (let ((directory (merge-pathnames (format nil "spec/~A/" layer)
                                     (asdf:system-source-directory "mallet/spec"))))
      (do-file-cases (file directory (merge-pathnames "*.rules" directory))
        (check-engine-source
         (uiop:read-file-string (make-pathname :type "source" :defaults file))
         (pathname-name file)
         (rule:read-rules (uiop:read-file-string file))
         :check-marks (string= layer "engine"))))))
