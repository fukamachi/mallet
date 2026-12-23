(defpackage #:mallet/spec/rule
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
  (:local-nicknames (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:pat #:mallet/core/rule/pattern)
                    (#:rule #:mallet/core/rule/rule)))
(in-package #:mallet/spec/rule)

(defun expected-diagnostic (mark &key (compare-message t) message-optional)
  (destructuring-bind (label start end) mark
    (let* ((space (position #\Space label))
           (colon (when compare-message (position #\: label :start space)))
           (location (list start end (subseq label 0 space) (subseq label (1+ space) colon))))
      (if (and compare-message (or colon (not message-optional)))
          (let ((help (search " | " label :start2 colon)))
            (append location
                    (list (subseq label (+ colon 2) help) (when help (subseq label (+ help 3))))))
          location))))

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

(defun evaluate-rule-file (file)
  (let ((*package* (make-package (symbol-name (gensym "RULE-SPEC-"))
                                 :use '("CL" "MALLET/RULE")))
        (*read-eval* nil))
    (unwind-protect
         (with-open-file (stream file)
           (loop for form = (read stream nil stream)
                 until (eq form stream)
                 collect (let ((expansion (macroexpand-1 form)))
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
          (let ((code (evaluate-rule-file file)))
            (ok (equal (file-diagnostics file data) (file-diagnostics file code)))))))
    (ok (plusp eligible))))

(deftest code-rule-cases
  (let ((directory (rule-directory)))
    (do-file-cases (file directory (merge-pathnames "*.code-rules" directory))
      (let ((rules (evaluate-rule-file file)))
        (ok rules)
        (ok (every #'rule:rule-code-p rules))
        (check-rule-source (uiop:read-file-string (make-pathname :type "source" :defaults file))
                           rules (pathname-name file))))))

(defun option-error-p (action rule-name option-name)
  (handler-case (progn (funcall action) nil)
    (rule:rule-error (condition)
      (let ((message (princ-to-string condition)))
        (and (search rule-name message :test #'char-equal)
             (search (string option-name) message :test #'char-equal))))))

(mallet/rule:define-rule option-code
  (:match _) (:message "x") (:severity :info)
  (:category :metrics) (:options (:max (integer 1) 80)))

(deftest declared-rule-options
  (dolist (instance
            (list (mallet/rule:make-rule :name "option-make" :message "x" :severity :info
                                       :category :metrics :options '((:max (integer 1) 80))
                                       :match (pat:pattern '_))
                  option-code
                  (first (rule:read-rules
                          "(define-rule option-data (:match _) (:message \"x\") (:severity :info)
                             (:category :metrics) (:options (:max (integer 1) 80)))"))))
    (ok (eq :metrics (mallet/rule:rule-category instance)))
    (ok (eql 80 (mallet/rule:rule-option instance :max)))
    (let ((configured (mallet/rule:with-rule-options instance :max 120)))
      (ok (eql 120 (mallet/rule:rule-option configured :max)))
      (ok (eql 80 (mallet/rule:rule-option instance :max))))
    (dolist (pair '((:max "120") (:max 0) (:unknown 120)))
      (ok (option-error-p (lambda () (apply #'mallet/rule:with-rule-options instance pair))
                          (rule:rule-name instance) (first pair))))))

(deftest option-types-and-severity
  (let ((instance
          (first (rule:read-rules
                  "(define-rule option-types (:match (cl:values)) (:message \"x\") (:severity :info)
                     (:options (:max real 0.5d0)
                               (:variant (member :modified :classic) :modified)
                               (:allow :names (cl \"ROVE\" #\\X))
                               (:exported-only boolean nil)))"))))
    (ok (null (mallet/rule:rule-category instance)))
    (ok (eql 0.5d0 (mallet/rule:rule-option instance :max)))
    (ok (eq :modified (mallet/rule:rule-option instance :variant)))
    (ok (equal '("CL" "ROVE" "X") (mapcar #'string (mallet/rule:rule-option instance :allow))))
    (let* ((names (list :cl (copy-seq "ROVE") #\X))
           (configured (mallet/rule:with-rule-options instance :allow names :exported-only t
                                                      :variant :classic :max 1/3)))
      (setf (char (second names) 0) #\Z)
      (setf (first (mallet/rule:rule-option configured :allow)) :changed)
      (ok (equal '(:cl "ROVE" #\X) (mallet/rule:rule-option configured :allow)))
      (ok (eq :classic (mallet/rule:rule-option configured :variant)))
      (ok (eql 1/3 (mallet/rule:rule-option configured :max)))
      (check-rule-source " (values)
;^^^^^^^^ option-types info: x" (list configured) "options.lisp")
      (ok (eq :info (mallet/rule:rule-severity configured))))
    (dolist (pair '((:variant :other) (:allow (1)) (:allow ("CL" . "ROVE"))
                    (:exported-only :yes) (:max "0.5")))
      (ok (option-error-p (lambda () (apply #'mallet/rule:with-rule-options instance pair))
                          (rule:rule-name instance) (first pair))))))

(mallet/rule:define-rule conditional-probe
  ;; mallet:suppress redundant-progn -- The pattern describes the form this rule flags.
  (:match (cl:progn ?x))
  (:when (mallet/rule:node-kind ?x))
  (:message "m")
  (:severity :info))

(deftest matches-over-a-reader-conditional
  (flet ((findings (rule source)
           (loop for diagnostic in (mallet/core/engine/lint:lint source "conditional.lisp"
                                              (rule:read-rules (format nil "(define-rule probe ~A (:severity :info))" rule)))
                 collect (list (rule:diagnostic-message diagnostic)
                               (length (rule:diagnostic-edits diagnostic))))))
    (let ((pair "(progn #+a (x) #-a (y))")
          (one-form "(progn #+(or) (y) (x))"))
      ;; A fix would drop the guarded text, so the report carries none.
      (ok (equal '(("m" 0))
                 (findings "(:match (cl:progn ?x)) (:fix ?x) (:message \"m\")" pair)))
      (ok (equal '(("m" 0))
                 (findings "(:match (cl:progn ?x)) (:fix ?x) (:message \"m\")" one-form)))
      (ok (equal '(("m" 1))
                 (findings "(:match (cl:progn ?x)) (:fix ?x) (:message \"m\")" "(progn (x))")))
      ;; A capture that varies with the features says nothing to a message or a predicate.
      (ok (null (findings "(:match (cl:progn ?x)) (:message \"?x\")" pair)))
      (ok (equal '(("(x)" 0)) (findings "(:match (cl:progn ?x)) (:message \"?x\")" one-form)))
      (ok (null (mallet/core/engine/lint:lint pair "conditional.lisp" (list conditional-probe))))
      (ok (= 1 (length (mallet/core/engine/lint:lint one-form "conditional.lisp"
                                                     (list conditional-probe))))))))

(deftest many-reader-conditionals-in-one-list
  ;; Guards that overlap one another must not multiply the work.
  (call-timed "many-reader-conditionals-in-one-list"
    (lambda ()
      (let ((source (format nil "(progn ~{#+(or ~A) (x) ~}(y))"
                            (loop for i below 40
                                  collect (nth (mod i 4) '("a b" "c d" "a c" "b d")))))
            (rules (rule:read-rules
                    "(define-rule probe (:match (cl:progn ?x)) (:message \"m\") (:severity :info))")))
        (ok (null (mallet/core/engine/lint:lint source "conditional.lisp" rules)))))))
