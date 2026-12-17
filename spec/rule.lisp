(defpackage #:mallet/spec/rule
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases #:source-marks)
  (:local-nicknames (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:pat #:mallet/core/rule/pattern)
                    (#:rule #:mallet/core/rule/rule)))
(in-package #:mallet/spec/rule)

(defun expected-diagnostic (mark)
  (destructuring-bind (label start end) mark
    (let* ((space (position #\Space label))
           (colon (position #\: label :start space))
           (help (search " | " label :start2 colon)))
      (list start end (subseq label 0 space) (subseq label (1+ space) colon)
            (subseq label (+ colon 2) help) (when help (subseq label (+ help 3)))))))

(defun diagnostic-mark (diagnostic source)
  (let* ((start (rule:diagnostic-start diagnostic))
         (end (rule:diagnostic-end diagnostic))
         (line-end (position #\Newline source :start start :end end)))
    (ok (null (rule:diagnostic-edits diagnostic)))
    (list start (or line-end end) (rule:diagnostic-rule-name diagnostic)
          (string-downcase (rule:diagnostic-severity diagnostic))
          (rule:diagnostic-message diagnostic) (rule:diagnostic-help diagnostic))))

(defun check-rule-source (source rules path)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree "CL-USER"))
         (analysis (region:analyze-regions tree resolver :common-lisp))
         (expected (mapcar #'expected-diagnostic (source-marks source)))
         (actual (loop for rule in rules
                       append (loop for diagnostic in (rule:run-rule rule tree resolver analysis path)
                                    collect (diagnostic-mark diagnostic source)))))
    (dolist (mark expected)
      (ok (member mark actual :test #'equal) (format nil "Expected ~S" mark)))
    (dolist (mark actual)
      (ok (member mark expected :test #'equal) (format nil "Observed ~S" mark)))
    (ok (= (length actual) (length expected)))))

(defun rule-directory ()
  (merge-pathnames "spec/rule/" (asdf:system-source-directory "mallet/spec")))

(deftest rule-cases
  (let ((directory (rule-directory)))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (let ((packages (list-all-packages))
            (rules (rule:read-rules (uiop:read-file-string (make-pathname :type "rules" :defaults file))))
            (probe "MALLET-RULE-INTERN-PROBE"))
        (ok (null (find-symbol probe "CL-USER")))
        (ok (null (find-symbol probe "KEYWORD")))
        (ok (null (set-exclusive-or packages (list-all-packages))))
        (check-rule-source (uiop:read-file-string file) rules (pathname-name file))))))

(deftest invalid-rules
  (with-open-file (stream (merge-pathnames "invalid-rules" (rule-directory)))
    (loop for text = (read-line stream nil)
          for line from 1
          while text
          do (ok (handler-case (progn (rule:read-rules text) nil)
                   (pat:pattern-error () t)
                   (rule:rule-error () t))
                 (format nil "invalid-rules line ~D ~A" line text)))))
