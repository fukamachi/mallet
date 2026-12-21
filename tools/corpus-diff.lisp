(defpackage #:mallet/tools/corpus-diff
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:preset #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:walk #:mallet/core/rules/form-walk)
                    (#:errors #:mallet/core/rules/error-usage))
  (:export #:main #:compare-corpus #:diagnostic))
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
                    (second ordered)
                    (fourth ordered))))))))

(defun valid-class-entry-p (class name side)
  (cond
    ((member class '("data-keyword-case" "variable-named-case") :test #'equal)
     (and (equal side "old") (equal name "missing-otherwise")))
    ((equal class "binding-named-unintern")
     (and (equal side "old") (equal name "runtime-unintern")))
    ((equal class "nested-block-comment")
     (member name '("comment-ratio" "function-length") :test #'equal))
    ((equal class "old-fixer-damages-source") nil)
    ((equal class "lambda-list-location")
     (and (member side '("old" "new") :test #'equal)
          (member name '("mixed-optional-and-key" "no-allow-other-keys") :test #'equal)))
    (t t)))

(defun read-accepted (file rule-names)
  (let* ((root (asdf:system-source-directory "mallet/core-corpus-diff"))
         (classes (loop for line in (data-lines (merge-pathnames "spec/difference-classes" root))
                        collect (subseq line 0 (position #\: line))))
         (accepted (make-hash-table :test #'equal))
         (valid t))
    (dolist (entry (data-lines file))
      (unless (equal (rest (remove "" (uiop:split-string entry :separator '(#\Space #\Tab))
                                   :test #'string=))
                     '("fix" "old-fixer-damages-source"))
        (multiple-value-bind (difference class name side) (accepted-fields entry)
          (cond
            ((not (member class classes :test #'equal))
             (format t "unknown class ~A~%" entry)
             (setf valid nil))
            ((member name rule-names :test #'equal)
             (cond
               ((valid-class-entry-p class name side)
                (push class (gethash difference accepted)))
               (t
                (format t "invalid class entry ~A~%" entry)
                (setf valid nil))))))))
    (values accepted valid)))

(defun diagnostic (line column name severity message)
  (check-type line integer)
  (check-type column integer)
  (check-type name string)
  (check-type severity (or string symbol))
  (check-type message string)
  (cons (format nil "~D:~D ~A ~A" line column name (string-downcase severity))
        message))

(define-condition old-lint-failure (error)
  ((message :initarg :message :reader old-lint-failure-message))
  (:report (lambda (condition stream)
             (write-string (old-lint-failure-message condition) stream))))

(define-condition old-parse-failure (old-lint-failure) ())

(defun old-diagnostics (file config)
  (let* ((mallet/parser:*report-recovered-parse-errors*
           (not (every (lambda (rule) (eq :text (mallet/rules:rule-type rule)))
                       (mallet/config:config-rules config))))
         (violations (mallet/legacy:lint-file file :config config))
         (failure (find-if (lambda (violation)
                             (member (mallet/violation:violation-rule violation)
                                     '(:parse-error :file-read-error)))
                           violations)))
    (when failure
      (error (if (eq (mallet/violation:violation-rule failure) :parse-error)
                 'old-parse-failure
                 'old-lint-failure)
             :message (mallet/violation:violation-message failure)))
    (loop for violation in violations
          collect (diagnostic (mallet/violation:violation-line violation)
                              (mallet/violation:violation-column violation)
                              (string-downcase (mallet/violation:violation-rule violation))
                              (mallet/violation:violation-severity violation)
                              (mallet/violation:violation-message violation)))))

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
  (colon-error-strings 0)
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

(defun difference-key (path key side)
  (cons path (format nil "~A ~A" key side)))

(defun report-difference (path key side accepted totals
                          &key required-class nested-block-comment-p)
  (let* ((difference (difference-key path key side))
         (classes (gethash difference accepted))
         (class (or required-class
                    (find-if (lambda (class)
                               (cond
                                 ((equal class "old-fixer-damages-source") nil)
    ((equal class "lambda-list-location") nil)
                                 ((equal class "nested-block-comment")
                                  (funcall nested-block-comment-p))
                                 (t t)))
                             classes))))
    (when class
      (setf (gethash difference accepted) (remove class classes :test #'equal :count 1)))
    (unless class
      (setf (totals-passed totals) nil))
    (incf (gethash (or class "unclassified") (totals-classes totals) 0))
    (format t "~A ~A ~A~%" path (cdr difference) (or class "unclassified"))))

(defun location-key (source offset)
  (multiple-value-bind (line column) (source:offset-line-column source offset)
    (format nil "~D:~D" line column)))

(defun location-before-offset-p (key source offset)
  (let* ((colon (position #\: key))
         (line (parse-integer key :end colon))
         (column (parse-integer key :start (1+ colon) :end (position #\Space key))))
    (multiple-value-bind (end-line end-column) (source:offset-line-column source offset)
      (or (< line end-line) (and (= line end-line) (< column end-column))))))

(defun location-partner (path old new accepted tree source)
  (let* ((key (car old))
         (space (position #\Space key))
         (start (subseq key 0 space))
         (form (find start (node:node-children tree) :test #'equal
                     :key (lambda (node) (location-key source (node:node-start node))))))
    (when form
      (find-if (lambda (finding)
                 (let* ((new-key (car finding))
                        (new-space (position #\Space new-key)))
                   (and (equal (cdr old) (cdr finding))
                        (string= key new-key :start1 space :start2 new-space)
                        (not (string= start new-key :end2 new-space))
                        (not (location-before-offset-p new-key source (node:node-start form)))
                        (location-before-offset-p new-key source (node:node-end form))
                        (member "lambda-list-location"
                                (gethash (difference-key path new-key "new") accepted)
                                :test #'equal))))
               new))))

(defun colon-error-string-locations (tree source)
  (let ((locations (make-hash-table :test #'equal)))
    (labels ((visit (node)
               (when (eq :list (node:node-kind node))
                 (destructuring-bind (&optional head argument &rest extra) (walk:form-elements node)
                   (declare (ignore extra))
                   (when (and (errors:cl-error-call-p head) argument
                              (eq :string (node:node-kind argument))
                              (find #\: (node:node-value argument)))
                     (setf (gethash (location-key source (node:node-start (walk:form-location node)))
                                    locations)
                           t))))
               (mapc #'visit (node:node-children node))))
      (visit tree))
    locations))

(defun compare-diagnostics (path old new text accepted totals)
  (let* ((remaining new)
         (unmatched
           (loop for finding in old
                 if (member finding remaining :test #'equal)
                   do (setf remaining (remove finding remaining :test #'equal :count 1))
                 else collect finding))
         (tree nil)
         (nested-block-comment-p
           (lambda ()
             (unless tree
               (setf tree (reader:read-source text)))
             (some #'node:nested-block-comment-p (node:tree-comments tree))))
         (old-only
           (loop for finding in unmatched
                 for match = (assoc (car finding) remaining :test #'equal)
                 if match
                   do (setf remaining (remove match remaining :test #'eq :count 1))
                      (report-difference path (car finding) "message" accepted totals
                                         :nested-block-comment-p nested-block-comment-p)
                      (push (format nil "~A ~A old ~S new ~S"
                                    path (car finding) (cdr finding) (cdr match))
                            (totals-messages totals))
                 else collect finding))
         (source nil)
         (colon-errors nil))
    (labels ((load-tree ()
               (unless source
                 (setf tree (or tree (reader:read-source text))
                       source (source:make-source text))))
             (colon-error-string-p (key)
               (let ((space (position #\Space key)))
                 (when (string= key "error-without-custom-condition"
                                :start1 (1+ space) :end1 (position #\Space key :from-end t))
                   (unless colon-errors
                     (load-tree)
                     (setf colon-errors (colon-error-string-locations tree source)))
                   (gethash (subseq key 0 space) colon-errors)))))
      (dolist (finding old-only)
        (let ((partner
                (when (member "lambda-list-location"
                              (gethash (difference-key path (car finding) "old") accepted)
                              :test #'equal)
                  (load-tree)
                  (location-partner path finding remaining accepted tree source))))
          (cond
            (partner
             (setf remaining (remove partner remaining :test #'eq :count 1))
             (report-difference path (car finding) "old" accepted totals
                                :required-class "lambda-list-location")
             (report-difference path (car partner) "new" accepted totals
                                :required-class "lambda-list-location"))
            (t
             (report-difference path (car finding) "old" accepted totals
                                :nested-block-comment-p nested-block-comment-p)))))
      (dolist (finding remaining)
        (cond
          ((colon-error-string-p (car finding)) (incf (totals-colon-error-strings totals)))
          (t (report-difference path (car finding) "new" accepted totals
                                :nested-block-comment-p nested-block-comment-p)))))))

(defun compare-file (file path rules config accepted totals old-engine new-engine)
  (multiple-value-bind (old old-ok)
      (run-engine "old" path totals (lambda () (funcall old-engine file config)))
    (when (eq old-ok :skipped)
      (return-from compare-file :skipped))
    (incf (totals-files totals))
    (let ((text nil))
      (multiple-value-bind (new new-ok)
          (run-engine "new" path totals
                      (lambda ()
                        (setf text (uiop:read-file-string file :external-format :utf-8))
                        (incf (totals-lines totals) (count #\Newline text))
                        (funcall new-engine text path rules)))
        (incf (totals-old totals) (length old))
        (incf (totals-new totals) (length new))
        (when (and old-ok new-ok)
          (compare-diagnostics path old new text accepted totals))))))

(defun report-summary (totals)
  (when (totals-messages totals)
    (format t "Messages that differ:~%~{  ~A~%~}" (reverse (totals-messages totals))))
  (format t "Summary:~%files ~D~%lines ~D~%old diagnostics ~D~%new diagnostics ~D~%message differences ~D~%Accepted error calls with colon in string literal ~D~%differences by class:~%"
          (totals-files totals) (totals-lines totals) (totals-old totals)
          (totals-new totals) (length (totals-messages totals)) (totals-colon-error-strings totals))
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

;; mallet:suppress :runtime-intern -- The legacy registry takes rule names as keywords.
(defun compare-corpus (list-file root accepted-file directory rule-names rules
                       &key (old-engine #'old-diagnostics) (new-engine #'new-diagnostics))
  (check-type list-file pathname)
  (check-type root pathname)
  (check-type accepted-file pathname)
  (check-type directory pathname)
  (check-type rule-names list)
  (check-type rules list)
  (check-type old-engine function)
  (check-type new-engine function)
  (let ((config (mallet/legacy:make-config
                 :rules (loop for name in rule-names
                              collect (mallet/legacy:make-rule
                                       (intern (string-upcase name) :keyword))))))
    (multiple-value-bind (accepted valid) (read-accepted accepted-file rule-names)
      (let ((totals (make-totals :passed valid))
            (skipped (make-hash-table :test #'equal)))
        (dolist (line (uiop:read-file-lines list-file :external-format :utf-8))
          (let* ((file (resolve-path (string-right-trim '(#\Return) line) directory))
                 (path (uiop:native-namestring (uiop:enough-pathname file root))))
            (cond
              ((uiop:file-exists-p file)
               (when (eq (compare-file file path rules config accepted totals old-engine new-engine)
                         :skipped)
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
