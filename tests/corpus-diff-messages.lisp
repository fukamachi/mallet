(defpackage #:mallet/tests/corpus-diff-messages
  (:use #:cl)
  (:local-nicknames (#:diff #:mallet/tools/corpus-diff)
                    (#:lint #:mallet/core/engine/lint)
                    (#:rule #:mallet/core/rule/rule)))
(in-package #:mallet/tests/corpus-diff-messages)

(defun write-lines (file &rest lines)
  (with-open-file (out file :direction :output :if-exists :supersede)
    (dolist (line lines)
      (write-line line out))))

;; mallet:suppress :error-without-custom-condition -- A failed test setup should abort with its context.
(defun run-comparison (directory expected-status rules &rest expected-output)
  (let* ((status nil)
         (output (with-output-to-string (*standard-output*)
                   (setf status (diff:main (append '("list" "." "accepted") rules) directory)))))
    (unless (and (= status expected-status)
                 (every (lambda (text) (search text output)) expected-output))
      (error "Expected status ~D and output containing ~S, got status ~D:~%~A"
             expected-status expected-output status output))))

(defun check-message-differences (directory)
  (let ((source (merge-pathnames "example.lisp" directory))
        (accepted (merge-pathnames "accepted" directory))
        (entry "example.lisp 1:0 no-eval warning message eval-variable-designator"))
    (write-lines source "(eval x)")
    (write-lines (merge-pathnames "list" directory) (namestring source))
    (write-lines accepted)
    (run-comparison directory 0 '("no-eval") "message differences 0")
    (let ((original (symbol-function 'lint:lint)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lint:lint)
                   (lambda (&rest arguments)
                     (multiple-value-bind (diagnostics count suppressions)
                         (apply original arguments)
                       (destructuring-bind (finding) diagnostics
                         (values
                          (list (rule:make-diagnostic
                                 :rule-name (rule:diagnostic-rule-name finding)
                                 :severity (rule:diagnostic-severity finding)
                                 :start (rule:diagnostic-start finding)
                                 :end (rule:diagnostic-end finding)
                                 :help (rule:diagnostic-help finding)
                                 :edits (rule:diagnostic-edits finding)
                                 :message "Injected new-engine message"))
                          count suppressions)))))
             (run-comparison directory 1 '("no-eval") "example.lisp 1:0 no-eval warning old "
                             "new \"Injected new-engine message\"" "message differences 1")
             (write-lines accepted entry)
             (run-comparison directory 0 '("no-eval") entry "message differences 1"))
        (setf (symbol-function 'lint:lint) original)))
    (run-comparison directory 1 '("no-eval") (concatenate 'string "stale " entry) "message differences 0")
    (write-lines source "(")
    (run-comparison directory 0 '("no-eval") "skipped example.lisp" "message differences 0")))

(defun check-source-comparison (directory source status rules &rest entries)
  (let ((file (merge-pathnames "example.lisp" directory)))
    (apply #'write-lines file source)
    (write-lines (merge-pathnames "list" directory) (namestring file))
    (apply #'write-lines (merge-pathnames "accepted" directory) entries)
    (apply #'run-comparison directory status rules
           (when (zerop status) entries))))

(defun comparison-diagnostic (finding)
  (apply #'diff:diagnostic finding))

;; mallet:suppress :error-without-custom-condition -- A failed test setup should abort with its context.
(defun check-diagnostic-comparison (directory source old new expected-status entries)
  (let ((file (merge-pathnames "example.lisp" directory))
        (list-file (merge-pathnames "list" directory))
        (accepted (merge-pathnames "accepted" directory))
        (rules (remove-duplicates (mapcar #'third (append old new)) :test #'equal))
        (status nil))
    (apply #'write-lines file source)
    (write-lines list-file (namestring file))
    (apply #'write-lines accepted entries)
    (flet ((old-engine (file config)
             (declare (ignore file config))
             (mapcar #'comparison-diagnostic old))
           (new-engine (text path rules)
             (declare (ignore text path rules))
             (mapcar #'comparison-diagnostic new)))
      (let ((output
              (with-output-to-string (*standard-output*)
                (setf status (diff:compare-corpus list-file directory accepted directory rules nil
                                                 :old-engine #'old-engine :new-engine #'new-engine)))))
        (unless (= status expected-status)
          (error "Expected status ~D for ~S with old ~S and new ~S, got status ~D:~%~A"
                 expected-status entries old new status output))))))

(defun check-old-only-classes (directory)
  (loop for (class source column rule)
          in '(("data-keyword-case" "(list (:case 1))" 6 "missing-otherwise")
               ("variable-named-case" "(lambda (case) case)" 8 "missing-otherwise")
               ("binding-named-unintern" "(let ((x nil) (unintern nil)) (list x unintern))"
                14 "runtime-unintern"))
        for finding = (list 1 column rule "warning" "Old diagnostic")
        for different-message = (list 1 column rule "warning" "New diagnostic")
        for entry-prefix = (format nil "example.lisp 1:~D ~A warning" column rule)
        do (check-source-comparison directory (list source) 0 (list rule)
                                    (format nil "~A old ~A" entry-prefix class))
           (check-diagnostic-comparison directory (list source) nil (list finding) 1
                                        (list (format nil "~A new ~A" entry-prefix class)))
           (check-diagnostic-comparison directory (list source) (list finding)
                                        (list different-message) 1
                                        (list (format nil "~A message ~A" entry-prefix class)))))

(defun check-location-class (directory)
  (let* ((source '("(locally" "  (defun f (&key &allow-other-keys))" "  (defun g (&key &allow-other-keys)))"
                   "(defun h (&key &allow-other-keys))"))
         (single-source '("(locally" "  (defun f (&key &allow-other-keys)))"))
         (rule "no-allow-other-keys")
         (old (list 1 0 rule "warning" "Diagnostic"))
         (new (list 2 11 rule "warning" "Diagnostic"))
         (second-new (list 3 11 rule "warning" "Diagnostic")))
    (flet ((entry (finding side)
             (destructuring-bind (line column rule severity message) finding
               (declare (ignore message))
               (format nil "example.lisp ~D:~D ~A ~A ~A lambda-list-location"
                       line column rule severity side))))
      (check-source-comparison directory single-source 0 (list rule)
                               (entry old "old") (entry new "new"))
      (loop for (old-finding new-finding)
              in (list (list old (list 2 11 rule "warning" "Different message"))
                       (list old (list 2 11 rule "error" "Diagnostic"))
                       (list old (list 2 11 "mixed-optional-and-key" "warning" "Diagnostic"))
                       (list old (list 4 9 rule "warning" "Diagnostic"))
                       (list (list 2 2 rule "warning" "Diagnostic") new)
                       (list (list 1 0 "no-eval" "warning" "Diagnostic")
                             (list 2 11 "no-eval" "warning" "Diagnostic")))
            do (check-diagnostic-comparison directory source (list old-finding)
                                            (list new-finding) 1
                                            (list (entry old-finding "old")
                                                  (entry new-finding "new"))))
      (check-source-comparison directory single-source 1 (list rule) (entry old "old"))
      (check-diagnostic-comparison directory source (list old) nil 1 (list (entry old "old")))
      (check-diagnostic-comparison directory source nil (list new) 1 (list (entry new "new")))
      (check-source-comparison directory source 0 (list rule)
                               (entry old "old") (entry old "old")
                               (entry new "new") (entry second-new "new")))))

(defun check-colon-error-exception (directory)
  (let ((rule "error-without-custom-condition"))
    (check-diagnostic-comparison directory
                                 '("(error \"plain message\" \"another: argument\")"
                                   "(error \"colon: message\")")
                                 nil
                                 (list (list 1 0 rule "warning" "Plain message")
                                       (list 2 0 rule "warning" "Colon message"))
                                 1 nil)))

(defun check-nested-block-comment-class (directory)
  (let ((file (asdf:system-relative-pathname
               "mallet/core-corpus-diff" "spec/rules/metrics/nested-block-comment.source"))
        (rule "comment-ratio")
        (entry "example.lisp 1:0 comment-ratio info new nested-block-comment"))
    (check-source-comparison directory (uiop:read-file-lines file) 0 (list rule) entry)
    (check-diagnostic-comparison directory '("(list \"#| #| |# |#\")" "#| flat |# #| flat |#")
                                 nil (list (list 1 0 rule "info" "New diagnostic"))
                                 1 (list entry))))

(let ((directory (uiop:parse-native-namestring (uiop:getenv "MALLET_CORPUS_TEST_DIR"))))
  (check-message-differences directory)
  (check-old-only-classes directory)
  (check-location-class directory)
  (check-colon-error-exception directory)
  (check-nested-block-comment-class directory))
