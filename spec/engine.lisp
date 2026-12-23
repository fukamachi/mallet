(defpackage #:mallet/spec/engine
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases #:source-marks)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:preset #:mallet/core/rules/preset)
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

(defun form-reading-rules ()
  "A rule set that makes LINT read the forms and, without directives, reports nothing."
  (preset:find-built-in-rules "stale-suppression"))

(deftest unmatched-close-diagnostic
  (let* ((source (format nil "(list 1)~%  )~%(list 2)"))
         (diagnostics (lint:lint source "extra-close.lisp" (form-reading-rules))))
    (ok (equal (mapcar #'rule:diagnostic-rule-name diagnostics) '("parse-error")))
    (ok (equal (mapcar #'rule:diagnostic-severity diagnostics) '(:error)))
    (ok (equal (mapcar #'rule:diagnostic-start diagnostics) '(11)))))

(defun check-engine-source (source path rules &key check-marks)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree (if (uiop:string-suffix-p path ".asd")
                                                 "ASDF-USER" "CL-USER")))
         (analysis (region:analyze-regions tree resolver (if (uiop:string-suffix-p path ".ct")
                                                           :coalton :common-lisp)))
         (size (tree-size tree))
         (single-records nil))
    (when check-marks
      (ok (= size (nth-value 1 (lint:lint source path (form-reading-rules))))
          "Visits with no rule that matches nodes"))
    (dolist (rule rules)
      (testing (rule:rule-name rule)
        (let ((actual (lint:lint source path (list rule))))
          (let ((expected (rule:run-rule rule tree resolver analysis path)))
            (ok (equal (records actual) (records expected)) "Single rule agrees with run-rule")
            (push (records actual) single-records))
          (when check-marks
            (ok (= size (nth-value 1 (lint:lint source path (cons rule (form-reading-rules)))))
                "Visits with one rule")))))
    (multiple-value-bind (actual count) (lint:lint source path rules)
      (ok (equal (records actual)
                 (stable-sort (apply #'append (nreverse single-records)) #'record-before-p))
          (format nil "Merged diagnostics for ~{~A~^, ~}" (mapcar #'rule:rule-name rules)))
      (when check-marks
        (ok (= size count) "Visits with all rules")
        (let ((expected (mapcar #'rule-spec::expected-diagnostic (source-marks source)))
              (marks (mapcar (lambda (diagnostic) (rule-spec::diagnostic-mark diagnostic source))
                             actual)))
          (ok (equal marks expected) (format nil "Expected ~S, observed ~S" expected marks))))
      actual)))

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

(defun decode-replacement (text)
  (with-output-to-string (stream)
    (loop for start = 0 then (+ newline 2)
          for newline = (search "\\n" text :start2 start)
          do (write-string text stream :start start :end newline)
          while newline
          do (terpri stream))))

(defun expected-fix-marks (source)
  (let ((expected nil))
    (dolist (mark (source-marks source))
      (destructuring-bind (label start end) mark
        (cond
          ((uiop:string-prefix-p "edit:" label)
           (ok expected "An edit mark follows its diagnostic")
           (when expected
             (push (list start end (decode-replacement (subseq label (min 6 (length label)))))
                   (seventh (first expected)))))
          (t (push (append (rule-spec::expected-diagnostic mark) (list nil)) expected)))))
    (dolist (record expected)
      (setf (seventh record) (nreverse (seventh record))))
    (nreverse expected)))

(defun check-fix-marks (source diagnostics)
  (let ((expected (expected-fix-marks source))
        (actual (mapcar (lambda (diagnostic)
                          (rule-spec::diagnostic-mark diagnostic source :allow-edits t))
                        diagnostics)))
    (ok (equal expected actual) (format nil "Expected ~S, observed ~S" expected actual))))

(deftest fix-cases
  (let ((directory (merge-pathnames "spec/fix/" (asdf:system-source-directory "mallet/spec"))))
    (dolist (type '("rules" "code-rules"))
      (do-file-cases (file directory (make-pathname :name :wild :type type :defaults directory))
        (let ((source (uiop:read-file-string (make-pathname :type "source" :defaults file)))
              (path (namestring file))
              (rules (if (string= type "rules")
                         (rule:read-rules (uiop:read-file-string file))
                         (rule-spec::evaluate-rule-file file))))
          (check-fix-marks source (check-engine-source source path rules)))))
    (do-file-cases (file directory (merge-pathnames "*.code" directory))
      (ok (handler-case (progn (rule-spec::evaluate-rule-file file) nil)
            (rule:rule-error () t))))))

(deftest listed-reference-spelling
  (let ((source "(funcall #'cl:intern name)")
         (rules (handler-case
                    (rule:read-rules
                     "(define-rule first-spelling
                        (:function-reference common-lisp:intern CL:INTERN)
                        (:severity :info)
                        (:message \"?listed?via\")
                        (:help \"?listed comes from ?reference\"))
                      (define-rule second-spelling
                        (:function-reference CL:INTERN)
                        (:severity :info)
                        (:message \"?listed?via\"))")
                  (rule:rule-error () nil))))
    (ok rules "Function references bind ?listed in messages and help")
    (when rules
      (let ((diagnostics (check-engine-source source "listed.lisp" rules)))
        (ok (equal (mapcar #'rule:diagnostic-message diagnostics)
                   '("common-lisp:intern via funcall" "CL:INTERN via funcall")))
        (ok (string= (rule:diagnostic-help (first diagnostics))
                     "common-lisp:intern comes from #'cl:intern"))))))

(deftest listed-package-family
  (let ((rules (rule:read-rules
                "(define-rule first-family
                   (:function-reference asdf/interface:operate asdf:operate)
                   (:message \"?listed\") (:severity :info))
                 (define-rule second-family
                   (:function-reference asdf:operate)
                   (:message \"?listed\") (:severity :info))")))
    (ok (equal (mapcar #'rule:diagnostic-message
                       (check-engine-source "(asdf:operate op system)" "family.lisp" rules))
               '("asdf/interface:operate" "asdf:operate")))))

(deftest listed-pattern-and-symbol
  (let ((rule (symbol-value
               (mallet/rule:define-rule example-listed
                 (:match (cl:identity ?listed))
                 (:function-reference cl:intern)
                 (:message "?listed")
                 (:severity :info)))))
    (ok (equal (mapcar #'rule:diagnostic-message
                       (check-engine-source "(identity name) (intern name)" "mixed.lisp" (list rule)))
               '("name" "common-lisp:intern"))))
  (ok (handler-case
          (progn
            (rule:read-rules
             "(define-rule missing-listed
                (:match (cl:identity _))
                (:function-reference cl:intern)
                (:message \"?listed\")
                (:severity :info))")
            nil)
        (rule:rule-error () t))))

(deftest enable-inside-a-form-reaches-form-and-text-rules
  (let* ((source (format nil "; mallet:disable unused-variables trailing-whitespace~%~
                              (defun f (x)~%  ~
                              ; mallet:enable unused-variables trailing-whitespace~%  ~
                              1)~%(defun g (y)   ~%  2)~%"))
         (rules (mapcan #'mallet/core/rules/preset:find-built-in-rules
                        '("unused-variables" "trailing-whitespace")))
         (names (mapcar #'rule:diagnostic-rule-name (lint:lint source "enable.lisp" rules))))
    (ok (find "unused-variables" names :test #'string=))
    (ok (find "trailing-whitespace" names :test #'string=))))
