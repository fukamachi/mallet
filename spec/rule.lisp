(defpackage #:mallet/spec/rule
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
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

(defun diagnostic-edit-records (diagnostic)
  (mapcar (lambda (edit)
            (list (rule:edit-start edit) (rule:edit-end edit) (rule:edit-replacement edit)))
          (rule:diagnostic-edits diagnostic)))

(defun diagnostic-mark (diagnostic source &key allow-edits)
  (let* ((start (rule:diagnostic-start diagnostic))
         (end (rule:diagnostic-end diagnostic))
         (line-end (position #\Newline source :start start :end end))
         (mark (list start (or line-end end) (rule:diagnostic-rule-name diagnostic)
                     (string-downcase (rule:diagnostic-severity diagnostic))
                     (rule:diagnostic-message diagnostic) (rule:diagnostic-help diagnostic))))
    (cond
      (allow-edits (append mark (list (diagnostic-edit-records diagnostic))))
      (t
       (ok (null (rule:diagnostic-edits diagnostic)))
       mark))))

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
    (do-file-cases (file directory (merge-pathnames "*.rules" directory))
      (let ((packages (list-all-packages))
            (rules (rule:read-rules (uiop:read-file-string file)))
            (probe "MALLET-RULE-INTERN-PROBE"))
        (ok (null (find-symbol probe "CL-USER")))
        (ok (null (find-symbol probe "KEYWORD")))
        (ok (null (set-exclusive-or packages (list-all-packages))))
        (check-rule-source (uiop:read-file-string (make-pathname :type "source" :defaults file))
                           rules (pathname-name file))))))

(deftest invalid-rules
  (call-timed "invalid-rules"
    (lambda ()
      (with-open-file (stream (merge-pathnames "invalid-rules" (rule-directory)))
        (loop for text = (read-line stream nil)
              for line from 1
              while text
              do (ok (handler-case (progn (rule:read-rules text) nil)
                       (pat:pattern-error () t)
                       (rule:rule-error () t))
                     (format nil "invalid-rules line ~D ~A" line text)))))))

(defun evaluate-rule-file (file &key check-expansion)
  (let ((*package* (make-package (symbol-name (gensym "RULE-SPEC-"))
                                 :use '("CL" "MALLET/RULE")))
        (*read-eval* nil))
    (unwind-protect
         (with-open-file (stream file)
           (loop for form = (read stream nil stream)
                 until (eq form stream)
                 collect (let ((expansion (macroexpand-1 form)))
                           (when check-expansion
                             (destructuring-bind (operator name constructor) expansion
                               (ok (eq operator 'defparameter))
                               (ok (eq name (second form)))
                               (ok (equal (subseq constructor 0 3)
                                          (list 'rule:make-rule :name
                                                (string-downcase (symbol-name name)))))))
                           (symbol-value (funcall (compile nil `(lambda () ,expansion)))))))
      (delete-package *package*))))

(defun diagnostic-record (diagnostic)
  (list (rule:diagnostic-start diagnostic) (rule:diagnostic-end diagnostic)
        (rule:diagnostic-rule-name diagnostic) (rule:diagnostic-severity diagnostic)
        (rule:diagnostic-message diagnostic) (rule:diagnostic-help diagnostic)
        (diagnostic-edit-records diagnostic)))

(defun file-diagnostics (file rules)
  (let* ((source (uiop:read-file-string (make-pathname :type "source" :defaults file)))
         (tree (reader:read-source source))
         (resolver (resolve:make-resolver tree "CL-USER"))
         (analysis (region:analyze-regions tree resolver :common-lisp)))
    (loop for rule in rules
          collect (mapcar #'diagnostic-record
                          (rule:run-rule rule tree resolver analysis (pathname-name file))))))

(deftest rule-spellings
  (let ((directory (rule-directory))
        (eligible 0))
    (do-file-cases (file directory (merge-pathnames "*.rules" directory))
      (let* ((text (uiop:read-file-string file))
             (data (rule:read-rules text)))
        (when (uiop:string-prefix-p ";; Only packages present in the spec image." text)
          (incf eligible)
          (let ((code (evaluate-rule-file file :check-expansion t)))
            (ok (equal (file-diagnostics file data) (file-diagnostics file code)))))
        (ok (notany #'rule:rule-code-p data))))
    (ok (plusp eligible))))

(deftest code-rule-cases
  (let ((directory (rule-directory)))
    (do-file-cases (file directory (merge-pathnames "*.code-rules" directory))
      (let ((rules (evaluate-rule-file file)))
        (ok rules)
        (ok (every #'rule:rule-code-p rules))
        (check-rule-source (uiop:read-file-string (make-pathname :type "source" :defaults file))
                           rules (pathname-name file))))))
