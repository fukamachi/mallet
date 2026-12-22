;; Tests for text-formatting rules: :trailing-whitespace, :no-tabs,
;; :missing-final-newline (formerly :final-newline), and :consecutive-blank-lines.
(defpackage #:mallet/tests/rules/text-formatting
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:registry #:mallet/core/rules/preset)
   (#:lint #:mallet/core/engine/lint)
   (#:rule #:mallet/core/rule/rule)
   (#:source #:mallet/core/source/text)
   (#:violation #:mallet/core/app/violation)))
(in-package #:mallet/tests/rules/text-formatting)

(defun check-text (name text file)
  (let ((source (source:make-source text)))
    (loop for diagnostic in (lint:lint text (namestring file) (registry:find-built-in-rules name))
          when (string= name (rule:diagnostic-rule-name diagnostic))
            collect (mallet/core/app/cli::convert-diagnostic
                     diagnostic file source (make-hash-table :test #'equal)))))

;;; Trailing whitespace tests

(deftest trailing-whitespace-rule
  (testing "Valid: no trailing whitespace"
    (let* ((text "(defun foo ()
  (+ 1 2))")
           (rule "trailing-whitespace")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Valid: empty lines"
    (let* ((text "(defun foo ()

  (+ 1 2))")
           (rule "trailing-whitespace")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Invalid: trailing spaces"
    (let* ((text (format nil "(defun foo ()  ~%  (+ 1 2))"))
           (rule "trailing-whitespace")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (= 1 (violation:violation-line (first violations))))
      (ok (search "trailing whitespace"
                  (violation:violation-message (first violations))
                  :test #'char-equal))))

  (testing "Invalid: trailing tab"
    (let* ((text (format nil "(defun foo ()~C~%  (+ 1 2))" #\Tab))
           (rule "trailing-whitespace")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (= 1 (violation:violation-line (first violations))))))

  (testing "Invalid: multiple lines with trailing whitespace"
    (let* ((text (format nil "(defun foo ()  ~%  (+ 1 2)  ~%  (+ 3 4))"))
           (rule "trailing-whitespace")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 2 (length violations)))
      (ok (= 1 (violation:violation-line (first violations))))
      (ok (= 2 (violation:violation-line (second violations)))))))

;;; No tabs tests

(deftest no-tabs-rule
  (testing "Valid: only spaces"
    (let* ((text "(defun foo ()
  (+ 1 2))")
           (rule "no-tabs")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Invalid: tab in indentation"
    (let* ((text (format nil "(defun foo ()~%~C(+ 1 2))" #\Tab))
           (rule "no-tabs")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (= 2 (violation:violation-line (first violations))))
      ;; Tab is at position 0 (start of line)
      (ok (= 0 (violation:violation-column (first violations))))
      (ok (search "tab character"
                  (violation:violation-message (first violations))
                  :test #'char-equal))))

  (testing "Invalid: tab in middle of line"
    (let* ((text (format nil "(defun foo~C()~%  (+ 1 2))" #\Tab))
           (rule "no-tabs")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (= 1 (violation:violation-line (first violations))))
      ;; Tab is at position 10 (after "(defun foo")
      (ok (= 10 (violation:violation-column (first violations))))))

  (testing "Invalid: multiple tabs"
    (let* ((text (format nil "(defun foo ()~%~C(+ 1 2)~%~C(+ 3 4))" #\Tab #\Tab))
           (rule "no-tabs")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 2 (length violations)))))

  (testing "Reports tabs in string literals"
    (let* ((text (format nil "(defun foo ()~%  \"hello~Cworld\"))" #\Tab))
           (rule "no-tabs")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations))))))

;;; Final newline tests

(deftest final-newline-rule
  (testing "Valid: file ends with newline"
    (let* ((text "(defun foo ()
  (+ 1 2))
")
           (rule "missing-final-newline")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Invalid: file does not end with newline"
    (let* ((text "(defun foo ()
  (+ 1 2))")
           (rule "missing-final-newline")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (search "newline"
                  (violation:violation-message (first violations))
                  :test #'char-equal))))

  (testing "Valid: empty file"
    (let* ((text "")
           (rule "missing-final-newline")
           (violations (check-text rule text #p"test.lisp")))
      ;; Empty file is ok
      (ok (zerop (length violations)))))

  (testing "Valid: single newline at end"
    (let* ((text "
")
           (rule "missing-final-newline")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations))))))

;;; Severity tests

(deftest text-rule-severities
  (testing "trailing-whitespace rule has :warning severity"
    (let ((rule "trailing-whitespace"))
      (ok (eq :warning (violation:violation-severity
                        (first (check-text rule
                                                 (format nil "foo  ~%bar")
                                                 #p"test.lisp")))))))

  (testing "no-tabs rule has :warning severity"
    (let ((rule "no-tabs"))
      (ok (eq :warning (violation:violation-severity
                        (first (check-text rule
                                                 (format nil "~Cfoo" #\Tab)
                                                 #p"test.lisp")))))))

  (testing "missing-final-newline rule has :warning severity"
    (let ((rule "missing-final-newline"))
      (ok (eq :warning (violation:violation-severity
                        (first (check-text rule "foo" #p"test.lisp")))))))

  (testing "closing-paren-on-own-line rule has :warning severity"
    (let ((rule "closing-paren-on-own-line"))
      (ok (eq :warning (violation:violation-severity
                        (first (check-text rule
                                                 (format nil "(defun foo ()~%  (+ 1 2)~%  )")
                                                 #p"test.lisp"))))))))

;;; Consecutive blank lines tests

(deftest consecutive-blank-lines-rule
  (testing "Valid: no blank lines"
    (let* ((text "(defun foo ()
  (+ 1 2))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Valid: one blank line"
    (let* ((text "(defun foo ()
  (+ 1 2))

(defun bar ()
  (+ 3 4))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Valid: two blank lines (at limit)"
    (let* ((text "(defun foo ()
  (+ 1 2))


(defun bar ()
  (+ 3 4))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (zerop (length violations)))))

  (testing "Invalid: three consecutive blank lines"
    (let* ((text "(defun foo ()
  (+ 1 2))



(defun bar ()
  (+ 3 4))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))
      (ok (search "consecutive blank lines"
                  (violation:violation-message (first violations))
                  :test #'char-equal))))

  (testing "Invalid: four consecutive blank lines"
    (let* ((text "(defun foo ()
  (+ 1 2))




(defun bar ()
  (+ 3 4))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 1 (length violations)))))

  (testing "Invalid: multiple violations"
    (let* ((text "(defun foo ()
  (+ 1 2))



(defun bar ()
  (+ 3 4))




(defun baz ()
  (+ 5 6))")
           (rule "consecutive-blank-lines")
           (violations (check-text rule text #p"test.lisp")))
      (ok (= 2 (length violations))))))
