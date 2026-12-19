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

(defun run-comparison (directory expected-status &rest expected-output)
  (let* ((status nil)
         (output (with-output-to-string (*standard-output*)
                   (setf status (diff:main '("list" "." "accepted" "no-eval") directory)))))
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
    (run-comparison directory 0 "message differences 0")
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
             (run-comparison directory 1 "example.lisp 1:0 no-eval warning old "
                             "new \"Injected new-engine message\"" "message differences 1")
             (write-lines accepted entry)
             (run-comparison directory 0 entry "message differences 1"))
        (setf (symbol-function 'lint:lint) original)))
    (run-comparison directory 1 (concatenate 'string "stale " entry) "message differences 0")
    (write-lines source "(")
    (run-comparison directory 0 "skipped example.lisp" "message differences 0")))

(check-message-differences (uiop:parse-native-namestring (uiop:getenv "MALLET_CORPUS_TEST_DIR")))
