(defpackage #:mallet/tools/corpus-diff
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:preset #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text))
  (:export #:main))
(in-package #:mallet/tools/corpus-diff)

(defun data-lines (file)
  (loop for raw in (uiop:read-file-lines file :external-format :utf-8)
        for line = (string-trim '(#\Space #\Tab #\Return) raw)
        when (and (plusp (length line)) (char/= (char line 0) #\#))
          collect line))

(defun accepted-fields (entry)
  (let ((end (length entry))
        (separators '(#\Space #\Tab)))
    (flet ((separator-p (char) (member char separators)))
      (let ((fields (loop repeat 5
                          for start = (position-if #'separator-p entry :end end :from-end t)
                          while start
                          collect (subseq entry (1+ start) end)
                          do (setf end (1+ (or (position-if-not #'separator-p entry
                                                               :end start :from-end t)
                                               -1))))))
        (when (and (= (length fields) 5) (plusp end))
          (let ((ordered (nreverse fields)))
            (values (cons (subseq entry 0 end) (format nil "~{~A~^ ~}" (butlast ordered)))
                    (car (last ordered))
                    (second ordered))))))))

(defun read-accepted (file rule-names)
  (let* ((root (asdf:system-source-directory "mallet/core-corpus-diff"))
         (classes (loop for line in (data-lines (merge-pathnames "spec/difference-classes" root))
                        collect (subseq line 0 (position #\: line))))
         (accepted (make-hash-table :test #'equal))
         (valid t))
    (dolist (entry (data-lines file))
      (multiple-value-bind (difference class name) (accepted-fields entry)
        (cond
          ((not (member class classes :test #'equal))
           (format t "unknown class ~A~%" entry)
           (setf valid nil))
          ((member name rule-names :test #'equal)
           (push class (gethash difference accepted))))))
    (values accepted valid)))

(defun diagnostic (line column name severity message)
  (cons (format nil "~D:~D ~A ~A" line column name (string-downcase severity))
        message))

(define-condition old-lint-failure (error)
  ((message :initarg :message :reader old-lint-failure-message))
  (:report (lambda (condition stream)
             (write-string (old-lint-failure-message condition) stream))))

(define-condition old-parse-failure (old-lint-failure) ())

(defun old-diagnostics (file config)
  (let* ((mallet/engine:*apply-suppressions*
           (null (mallet/suppression:parse-comment-directives
                  (uiop:read-file-string file :external-format :utf-8))))
         (mallet/parser:*report-recovered-parse-errors*
           (not (every (lambda (rule) (eq :text (mallet/rules:rule-type rule)))
                       (mallet/config:config-rules config))))
         (violations (mallet:lint-file file :config config))
         (failure (find-if (lambda (violation)
                             (member (mallet:violation-rule violation)
                                     '(:parse-error :file-read-error)))
                           violations)))
    (when failure
      (error (if (eq (mallet:violation-rule failure) :parse-error)
                 'old-parse-failure
                 'old-lint-failure)
             :message (mallet:violation-message failure)))
    (loop for violation in violations
          collect (diagnostic (mallet:violation-line violation)
                              (mallet:violation-column violation)
                              (string-downcase (mallet:violation-rule violation))
                              (mallet:violation-severity violation)
                              (mallet:violation-message violation)))))

(defun new-diagnostics (text path rules)
  (let ((source (source:make-source text)))
    (loop for finding in (lint:lint text path rules)
          collect (multiple-value-bind (line column)
                      (rule:diagnostic-location finding source)
                    (diagnostic line column (rule:diagnostic-rule-name finding)
                                (rule:diagnostic-severity finding)
                                (rule:diagnostic-message finding))))))

(defstruct totals
  (files 0)
  (lines 0)
  (old 0)
  (new 0)
  (classes (make-hash-table :test #'equal))
  (messages nil)
  (passed t))

(defun run-engine (side path totals thunk)
  (handler-case (values (funcall thunk) t)
    (old-parse-failure (condition)
      (format t "skipped ~A~%  ~A~%" path condition)
      (values nil :skipped))
    (error (condition)
      (format t "~A-error ~A ~A~%" side path condition)
      (setf (totals-passed totals) nil)
      (values nil nil))))

(defun report-difference (path key side accepted totals)
  (let* ((difference (cons path (format nil "~A ~A" key side)))
         (class (pop (gethash difference accepted))))
    (unless class
      (setf (totals-passed totals) nil))
    (incf (gethash (or class "unclassified") (totals-classes totals) 0))
    (format t "~A ~A ~A~%" path (cdr difference) (or class "unclassified"))))

(defun compare-diagnostics (path old new accepted totals)
  (let* ((remaining new)
         (unmatched
           (loop for finding in old
                 if (member finding remaining :test #'equal)
                   do (setf remaining (remove finding remaining :test #'equal :count 1))
                 else collect finding)))
    (dolist (finding unmatched)
      (let ((match (assoc (car finding) remaining :test #'equal)))
        (cond
          (match
           (setf remaining (remove match remaining :test #'eq :count 1))
           (report-difference path (car finding) "message" accepted totals)
           (push (format nil "~A ~A old ~S new ~S"
                         path (car finding) (cdr finding) (cdr match))
                 (totals-messages totals)))
          (t (report-difference path (car finding) "old" accepted totals)))))
    (dolist (finding remaining)
      (report-difference path (car finding) "new" accepted totals))))

(defun compare-file (file path rules config accepted totals)
  (multiple-value-bind (old old-ok)
      (run-engine "old" path totals (lambda () (old-diagnostics file config)))
    (when (eq old-ok :skipped)
      (return-from compare-file :skipped))
    (incf (totals-files totals))
    (multiple-value-bind (new new-ok)
        (run-engine "new" path totals
                    (lambda ()
                      (let ((text (uiop:read-file-string file :external-format :utf-8)))
                        (incf (totals-lines totals) (count #\Newline text))
                        (new-diagnostics text path rules))))
      (incf (totals-old totals) (length old))
      (incf (totals-new totals) (length new))
      (when (and old-ok new-ok)
        (compare-diagnostics path old new accepted totals)))))

(defun report-summary (totals)
  (when (totals-messages totals)
    (format t "Messages that differ:~%~{  ~A~%~}" (reverse (totals-messages totals))))
  (format t "Summary:~%files ~D~%lines ~D~%old diagnostics ~D~%new diagnostics ~D~%message differences ~D~%differences by class:~%"
          (totals-files totals) (totals-lines totals) (totals-old totals)
          (totals-new totals) (length (totals-messages totals)))
  (let ((classes (totals-classes totals)))
    (dolist (class (sort (alexandria:hash-table-keys classes) #'string<))
      (format t "  ~A ~D~%" class (gethash class classes)))))

(defun resolve-path (path directory &key directory-p)
  (uiop:ensure-pathname path :defaults directory :ensure-absolute t
                       :ensure-directory directory-p :dot-dot :back))

(defun report-stale (accepted skipped totals)
  (let ((entries (loop for (path . diagnostic) being the hash-keys of accepted
                       using (hash-value classes)
                       unless (gethash path skipped)
                         append (loop for class in classes
                                      collect (format nil "~A ~A ~A" path diagnostic class)))))
    (dolist (entry (sort entries #'string<))
      (format t "stale ~A~%" entry)
      (setf (totals-passed totals) nil))))

(defun compare-corpus (list-file root accepted-file directory rule-names rules)
  (let ((config (mallet:make-config
                 :rules (loop for name in rule-names
                              collect (mallet:make-rule
                                       (intern (string-upcase name) :keyword))))))
    (multiple-value-bind (accepted valid) (read-accepted accepted-file rule-names)
      (let ((totals (make-totals :passed valid))
            (skipped (make-hash-table :test #'equal)))
        (dolist (line (uiop:read-file-lines list-file :external-format :utf-8))
          (let* ((file (resolve-path (string-right-trim '(#\Return) line) directory))
                 (path (uiop:native-namestring (uiop:enough-pathname file root))))
            (cond
              ((uiop:file-exists-p file)
               (when (eq (compare-file file path rules config accepted totals) :skipped)
                 (setf (gethash path skipped) t)))
              (t
               (format t "missing ~A~%" path)
               (setf (totals-passed totals) nil)))))
        (report-stale accepted skipped totals)
        (report-summary totals)
        (if (totals-passed totals) 0 1)))))

(defun main (arguments directory)
  (check-type arguments list)
  (check-type directory pathname)
  (unless (<= 4 (length arguments))
    (format *error-output* "Usage: core-corpus-diff.sh LIST ROOT ACCEPTED RULE [RULE ...]~%")
    (return-from main 1))
  (destructuring-bind (list-file root accepted &rest names) arguments
    (let* ((rule-names (remove-duplicates names :test #'string= :from-end t))
           (rules (loop for name in rule-names
                        for matches = (remove name (preset:find-built-in-rules name)
                                              :key #'rule:rule-name :test-not #'string=)
                        unless matches
                          do (format *error-output* "Unknown rule name: ~A~%" name)
                             (return-from main 1)
                        append matches)))
      (handler-case
          (compare-corpus (resolve-path list-file directory)
                          (resolve-path root directory :directory-p t)
                          (resolve-path accepted directory)
                          directory rule-names rules)
        ((or file-error stream-error) (condition)
          (format *error-output* "~A~%" condition)
          1)))))
