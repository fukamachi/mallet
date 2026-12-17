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
            (values (format nil "~A ~{~A~^ ~}" (subseq entry 0 end) (butlast ordered))
                    (car (last ordered)))))))))

(defun read-accepted (file)
  (let* ((root (asdf:system-source-directory "mallet/core-corpus-diff"))
         (classes (loop for line in (data-lines (merge-pathnames "spec/difference-classes" root))
                        collect (subseq line 0 (position #\: line))))
         (accepted (make-hash-table :test #'equal))
         (valid t))
    (dolist (entry (data-lines file))
      (multiple-value-bind (difference class) (accepted-fields entry)
        (cond
          ((member class classes :test #'equal)
           (push class (gethash difference accepted)))
          (t
           (format t "unknown class ~A~%" entry)
           (setf valid nil)))))
    (values accepted valid)))

(defun diagnostic (line column name severity message)
  (cons (format nil "~D:~D ~A ~A" line column name (string-downcase severity))
        message))

(define-condition old-lint-failure (error)
  ((message :initarg :message :reader old-lint-failure-message))
  (:report (lambda (condition stream)
             (write-string (old-lint-failure-message condition) stream))))

(defun old-diagnostics (file config)
  (let* ((violations (mallet:lint-file file :config config))
         (failure (find-if (lambda (violation)
                             (member (mallet:violation-rule violation)
                                     '(:parse-error :file-read-error)))
                           violations)))
    (when failure
      (error 'old-lint-failure :message (mallet:violation-message failure)))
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
                      (source:offset-line-column source (rule:diagnostic-start finding))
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
    (error (condition)
      (format t "~A-error ~A ~A~%" side path condition)
      (setf (totals-passed totals) nil)
      (values nil nil))))

(defun report-difference (path key side accepted totals)
  (let* ((difference (format nil "~A ~A ~A" path key side))
         (class (pop (gethash difference accepted))))
    (unless class
      (setf (totals-passed totals) nil))
    (incf (gethash (or class "unclassified") (totals-classes totals) 0))
    (format t "~A ~A~%" difference (or class "unclassified"))))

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
           (push (format nil "~A ~A old ~S new ~S"
                         path (car finding) (cdr finding) (cdr match))
                 (totals-messages totals)))
          (t (report-difference path (car finding) "old" accepted totals)))))
    (dolist (finding remaining)
      (report-difference path (car finding) "new" accepted totals))))

(defun compare-file (file path rules config accepted totals)
  (incf (totals-files totals))
  (multiple-value-bind (old old-ok)
      (run-engine "old" path totals (lambda () (old-diagnostics file config)))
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

(defun compare-corpus (list-file root accepted-file directory)
  (let* ((rules (preset:built-in-rules))
         (config (mallet:make-config
                  :rules (mapcar #'mallet:make-rule
                                 '(:no-eval :runtime-intern :runtime-unintern :no-ignore-errors
                                   :asdf-operate-in-perform :missing-else :progn-in-conditional
                                   :redundant-progn :missing-otherwise :wrong-otherwise)))))
    (multiple-value-bind (accepted valid) (read-accepted accepted-file)
      (let ((totals (make-totals :passed valid)))
        (dolist (line (uiop:read-file-lines list-file :external-format :utf-8))
          (let* ((file (resolve-path (string-right-trim '(#\Return) line) directory))
                 (path (uiop:native-namestring (uiop:enough-pathname file root))))
            (cond
              ((uiop:file-exists-p file)
               (compare-file file path rules config accepted totals))
              (t
               (format t "missing ~A~%" path)
               (setf (totals-passed totals) nil)))))
        (dolist (difference (sort (alexandria:hash-table-keys accepted) #'string<))
          (dolist (class (gethash difference accepted))
            (format t "stale ~A ~A~%" difference class)
            (setf (totals-passed totals) nil)))
        (report-summary totals)
        (if (totals-passed totals) 0 1)))))

(defun main (arguments directory)
  (check-type arguments list)
  (check-type directory pathname)
  (unless (= (length arguments) 3)
    (format *error-output* "Usage: core-corpus-diff.sh LIST ROOT ACCEPTED~%")
    (return-from main 1))
  (destructuring-bind (list-file root accepted) arguments
    (handler-case
        (compare-corpus (resolve-path list-file directory)
                        (resolve-path root directory :directory-p t)
                        (resolve-path accepted directory)
                        directory)
      ((or file-error stream-error) (condition)
        (format *error-output* "~A~%" condition)
        1))))
