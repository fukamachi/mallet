(defpackage #:mallet/spec/expected-diff
  (:use #:cl #:rove)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:preset #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text))
  (:export #:check-fixture-differences))
(in-package #:mallet/spec/expected-diff)

(defun fields (line)
  (remove "" (uiop:split-string line :separator '(#\Space #\Tab)) :test #'string=))

(defun data-lines (file)
  (loop for raw in (uiop:read-file-lines file)
        for line = (string-trim '(#\Space #\Tab #\Return) raw)
        when (and (plusp (length line)) (char/= (char line 0) #\#))
          collect line))

(defun read-difference-classes (file)
  (loop for line in (data-lines file)
        for colon = (position #\: line)
        collect (cons (subseq line 0 colon)
                      (string-left-trim '(#\Space #\Tab) (subseq line (1+ colon))))))

(defun report-differences (differences entries classes stream)
  (let ((remaining differences)
        (passed t))
    (dolist (entry entries)
      (let* ((fields (fields entry))
             (class (assoc (car (last fields)) classes :test #'equal))
             (difference (format nil "~{~A~^ ~}" (butlast fields))))
        (cond
          ((null class)
           (format stream "~&Unknown class: ~A~%" entry)
           (setf passed nil))
          ((string= (first (last fields 2)) "message"))
          ((member difference remaining :test #'equal)
           (setf remaining (remove difference remaining :test #'equal :count 1))
           (format stream "~&Accepted: ~A — ~A~%" entry (cdr class)))
          (t
           (format stream "~&Stale entry: ~A~%" entry)
           (setf passed nil)))))
    (dolist (difference remaining)
      (format stream "~&Unaccepted difference: ~A~%" difference))
    (and passed (null remaining))))

(defun expected-diagnostics (file rule-names)
  (let ((omitted 0))
    (values (loop for line in (data-lines file)
                  for fields = (fields line)
                  when (member (second fields) rule-names :test #'string=)
                    collect fields
                  else do (incf omitted))
            omitted)))

(defun fixture-diagnostics (file name rules)
  (let* ((text (uiop:read-file-string file))
         (source (source:make-source text)))
    (loop for diagnostic in (lint:lint text name rules)
          collect (multiple-value-bind (line column)
                      (rule:diagnostic-location diagnostic source)
                    (list (format nil "~D:~D" line (1+ column))
                          (rule:diagnostic-rule-name diagnostic)
                          (string-downcase (rule:diagnostic-severity diagnostic)))))))

(defun diagnostic-differences (name expected actual)
  (let ((remaining actual)
        (old-only nil))
    (dolist (diagnostic expected)
      (if (member diagnostic remaining :test #'equal)
          (setf remaining (remove diagnostic remaining :test #'equal :count 1))
          (push diagnostic old-only)))
    (append (loop for diagnostic in (nreverse old-only)
                  collect (format nil "~A ~{~A~^ ~} old" name diagnostic))
            (loop for diagnostic in remaining
                  collect (format nil "~A ~{~A~^ ~} new" name diagnostic)))))

(defun fixture-differences (directory rules stream)
  (let ((rule-names (mapcar #'rule:rule-name rules))
        (compared 0)
        (omitted 0)
        (files (sort (append (directory (merge-pathnames "*.lisp" directory))
                             (directory (merge-pathnames "*.asd" directory)))
                     #'string< :key #'file-namestring)))
    (let ((differences
            (loop for file in files
                  for name = (file-namestring file)
                  for expected-file = (make-pathname :type "expected" :defaults file)
                  if (probe-file expected-file)
                    nconc (multiple-value-bind (expected excluded)
                              (expected-diagnostics expected-file rule-names)
                            (incf compared)
                            (incf omitted excluded)
                            (diagnostic-differences name expected
                                                    (fixture-diagnostics file name rules)))
                  else do (format stream "~&No .expected file: ~A~%" name))))
      (format stream "~&Fixture files compared: ~D~%Out-of-scope .expected lines: ~D~%"
              compared omitted)
      differences)))

(defun old-default-rules (rules)
  "Report every definition from the docstring rules, as the old engine did by default."
  (loop for rule in rules
        collect (if (rule:rule-option-declared-p rule :exported-only)
                    (rule:with-rule-options rule :exported-only nil)
                    rule)))

(defun check-fixture-differences (differences kind)
  (let* ((root (asdf:system-source-directory "mallet/spec"))
         (entries (data-lines (merge-pathnames "spec/expected-differences" root)))
         (classes (read-difference-classes (merge-pathnames "spec/difference-classes" root)))
         (fix-class "old-fixer-damages-source"))
    (flet ((fix-entry-p (entry)
             (string= (first (last (fields entry) 2)) "fix")))
      (report-differences
       differences
       (ecase kind
         (:fix (remove-if-not #'fix-entry-p entries))
         (:diagnostic (remove-if #'fix-entry-p entries)))
       (ecase kind
         (:fix (remove-if-not (lambda (class) (equal (car class) fix-class)) classes))
         (:diagnostic (remove fix-class classes :key #'car :test #'equal)))
       *standard-output*))))

(deftest expected-fixture-differences
  (uiop:symbol-call :mallet/spec/file-cases :call-timed "expected-fixture-differences"
    (lambda ()
      (let* ((directory (asdf:system-relative-pathname "mallet/spec" "tests/fixtures/violations/"))
             (differences (fixture-differences directory (old-default-rules (preset:built-in-rules))
                                               *standard-output*)))
        (ok (check-fixture-differences differences :diagnostic))))))

(deftest rejected-differences
  (uiop:symbol-call :mallet/spec/file-cases :call-timed "rejected-differences"
    (lambda ()
      (let ((difference "example.lisp 2:0 missing-else warning new")
            (entry "example.lisp 2:0 missing-else warning new known")
            (unknown "example.lisp 2:0 missing-else warning new absent")
            (classes '(("known" . "The new core reports this diagnostic."))))
        (testing "Unaccepted difference"
          (let ((output (make-string-output-stream)))
            (ok (not (report-differences (list difference) nil classes output)))
            (ok (search difference (get-output-stream-string output)))))
        (testing "Stale entry"
          (let ((output (make-string-output-stream)))
            (ok (not (report-differences nil (list entry) classes output)))
            (ok (search entry (get-output-stream-string output)))))
        (testing "Unknown class"
          (let ((output (make-string-output-stream)))
            (ok (not (report-differences (list difference) (list unknown) classes output)))
            (ok (search unknown (get-output-stream-string output)))))
        (testing "Message differences are checked by the corpus tool"
          (ok (report-differences nil '("example file.lisp 2:0 missing-else warning message known")
                                  classes (make-string-output-stream))))
        (testing "Repeated entry for a single difference"
          (let ((output (make-string-output-stream)))
            (ok (not (report-differences (list difference) (list entry entry) classes output)))
            (ok (search (concatenate 'string "Stale entry: " entry)
                        (get-output-stream-string output)))))))))
