;; Tests for the :defpackage-interned-symbol rule (formerly :interned-package-symbol).
;; The file and package retain the old name to avoid an mallet.asd rename.
(defpackage #:mallet/tests/rules/interned-package-symbol
  (:use #:cl #:rove)
  (:local-nicknames
   (#:rules #:mallet/rules)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/rules/interned-package-symbol)

(defmacro with-test-file ((tmpfile-var code) &body body)
  "Helper macro to create temporary file with CODE and clean up after."
  `(mallet/tests/config:with-fixture-file (:stream stream :pathname ,tmpfile-var
                                           :type "lisp" :keep t)
     (write-string ,code stream)
     (finish-output stream)
     ,@body))

(defun collect-violations (code)
  (with-test-file (tmpfile code)
    (multiple-value-bind (forms parse-errors)
        (parser:parse-forms (uiop:read-file-string tmpfile) tmpfile)
      (ok (null parse-errors) "Code should parse cleanly")
      (let ((rule (make-instance 'rules:interned-package-symbol-rule)))
        (loop for form in forms
              append (rules:check-form rule form tmpfile))))))

(defun some-violation-message-contains-p (violations fragment)
  (some (lambda (v)
          (search fragment (violation:violation-message v)))
        violations))

(deftest interned-package-symbol-valid
  (testing "Uninterned symbols and strings are allowed"
    (let ((violations
            (collect-violations "(defpackage #:clean-pkg
                                   (:use #:cl)
                                   (:local-nicknames
                                    (#:a #:alexandria))
                                   (:import-from #:alexandria
                                    #:if-let)
                                   (:export #:foo #:bar)
                                   (:nicknames \"CLEAN-PKG\"))
                                 (in-package #:clean-pkg)")))
      (ok (null violations))))

  (testing "String package designators are accepted"
    (let ((violations
            (collect-violations "(defpackage \"STR-PKG\"
                                   (:use \"CL\")
                                   (:export \"START\"))
                                 (in-package \"STR-PKG\")")))
      (ok (null violations)))))

(deftest interned-package-symbol-keyword-violations
  (testing "Keywords in defpackage and in-package are flagged"
    (let ((violations
            (collect-violations "(defpackage :keyword-pkg
                                    (:use :cl)
                                    (:local-nicknames
                                     (:a :alexandria))
                                    (:export :foo :bar))
                                  (in-package :keyword-pkg)")))
      (ok (<= 1 (length violations)))
      (ok (every (lambda (v)
                   (eq (violation:violation-rule v) :defpackage-interned-symbol))
                 violations))
      (ok (some-violation-message-contains-p violations "keyword"))
      (ok (some-violation-message-contains-p violations "defpackage"))
      (ok (some-violation-message-contains-p violations ":keyword-pkg")))))

(deftest interned-package-symbol-bare-violations
  (testing "Bare symbols are flagged via source text"
    (let ((violations
            (collect-violations "(defpackage bare-pkg
                                    (:use cl)
                                    (:export foo))
                                  (in-package bare-pkg)")))
      (ok (<= 1 (length violations)))
      (ok (every (lambda (v)
                   (eq (violation:violation-rule v) :defpackage-interned-symbol))
                 violations))
      (ok (some-violation-message-contains-p violations "bare-pkg")))))

(deftest interned-package-symbol-qualified-violations
  (testing "Qualified symbols are flagged"
    (let ((violations
            (collect-violations "(defpackage #:qualified-pkg
                                    (:use cl-user:helpers)
                                    (:import-from cl-user:helpers
                                     cl-user:do-it)
                                    (:export #:ok))
                                  (in-package #:qualified-pkg)")))
      (ok (<= 1 (length violations)))
      (ok (every (lambda (v)
                   (search "qualified" (violation:violation-message v)))
                 violations))
      (ok (some-violation-message-contains-p violations "cl-user:helpers")))))

(deftest interned-package-symbol-uiop-clauses
  (testing "UIOP-specific clauses are checked"
    (let ((violations
            (collect-violations "(uiop:define-package #:uiop-pkg
                                    (:mix :cl)
                                    (:reexport :cl)
                                    (:use-reexport :cl)
                                    (:unintern :old)
                                    (:recycle :cl))
                                  (in-package #:uiop-pkg)")))
      (ok (<= 1 (length violations)))
      (ok (every (lambda (v)
                   (eq (violation:violation-rule v) :defpackage-interned-symbol))
                 violations))
      (ok (some-violation-message-contains-p violations ":old")))))

(deftest interned-package-symbol-severity
  (testing "Rule has :info severity"
    (let ((rule (make-instance 'rules:interned-package-symbol-rule)))
      (ok (eq (rules:rule-severity rule) :info)))))

;; mallet:disable no-eval
(deftest extract-symbol-source-at-interpreted
  (let* ((name 'mallet/rules/forms/package::extract-symbol-source-at)
         (compiled (fdefinition name))
         (*package* (symbol-package name))
         (*read-eval* nil)
         (definition
           (with-open-file (input (asdf:system-relative-pathname
                                   :mallet "src/rules/forms/package.lisp"))
             (loop for form = (read input nil nil)
                   while form
                   when (and (consp form)
                             (eq (first form) 'defun)
                             (eq (second form) name))
                     return form))))
    (unwind-protect
         (progn
           (let ((sb-ext:*evaluator-mode* :interpret))
             (eval definition))
           (let ((extract (fdefinition name)))
             (ok (not (compiled-function-p extract)))
             (dolist (case '((":foo)" 1 0 ":foo")
                             ("(:use #:cl)" 1 6 "#:cl")
                             ("cl:car " 1 0 "cl:car")
                             ("\"a b\")" 1 0 "\"a b\"")
                             ("|A B|)" 1 0 "|A B|")
                             ("a\\ b)" 1 0 "a\\ b")
                             ("foo" 1 0 "foo")))
               (destructuring-bind (source line column expected) case
                 (let ((actual (funcall extract source line column)))
                   (ok (equal actual expected)
                       (format nil "Interpreted ~S at ~D,~D returned ~S, expected ~S"
                               source line column actual expected)))))))
      (setf (fdefinition name) compiled))))
;; mallet:enable no-eval

(deftest extract-symbol-source-at-compiled
  (dolist (case '((":foo)" 1 0 ":foo")
                  ("(:use #:cl)" 1 6 "#:cl")
                  ("x~%:y)~%~%:z" 2 0 ":y")
                  ("x~%:y)~%~%:z" 4 0 ":z")
                  ("x~%:y~%z" 2 0 ":y")
                  ("x~%\"ab~%z" 2 0 "\"ab")
                  ("x~%|ab~%z" 2 0 "|ab")
                  ("(:export~%  :foo~%  :bar)" 2 2 ":foo")
                  ("x~%:y)~%~%:z" 3 0 nil)
                  ("x~%" 2 0 nil)
                  ("a" 0 0 nil)
                  ("a" 2 0 nil)
                  ("(a)" 1 0 nil)
                  ("a)" 1 2 nil)))
    (destructuring-bind (source-format line column expected) case
      (let ((source (format nil source-format)))
        (ok (equal (mallet/rules/forms/package::extract-symbol-source-at source line column)
                   expected)
            (format nil "Compiled input ~S at ~D,~D" source line column))))))

(deftest extract-symbol-source-at-allocation
  (let* ((source (with-output-to-string (output)
                   (write-string ":a" output)
                   (dotimes (index 99999)
                     (terpri output)
                     (write-char #\b output))))
         (before (sb-ext:get-bytes-consed))
         (matches (loop repeat 100
                        count (equal (mallet/rules/forms/package::extract-symbol-source-at
                                      source 1 0)
                                     ":a")))
         (bytes (- (sb-ext:get-bytes-consed) before)))
    (ok (= matches 100))
    (ok (< bytes 10000000) (format nil "100 calls allocated ~D bytes" bytes))))
