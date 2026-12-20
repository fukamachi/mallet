(defpackage #:mallet/core/app/cli
  (:use #:cl)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:dev-lint #:mallet/core/app/dev-lint)
                    (#:errors #:mallet/errors)
                    (#:formatter #:mallet/formatter)
                    (#:legacy-config #:mallet/config)
                    (#:legacy-rule #:mallet/rules)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text)
                    (#:violation #:mallet/violation))
  (:import-from #:mallet #:apply-all-preset-defaults #:expand-file-args #:format-normal-file
                #:load-configuration #:parse-args #:print-help #:print-normal-summary #:should-fail-p)
  (:import-from #:mallet/engine #:make-file-read-error-violation #:read-lisp-file-string)
  (:import-from #:mallet/core/app/config #:parse-config #:read-config-form)
  (:export #:main))
(in-package #:mallet/core/app/cli)

(defvar *debug-mode* nil)

(defun remove-category-options (form)
  (if (consp form)
      (case (first form)
        (:enable
         (list* :enable (second form)
                (loop for (key value) on (cddr form) by #'cddr
                      unless (eq key :category) append (list key value))))
        ((:mallet-config :mallet-preset :for-paths)
         (let ((header-size (if (eq (first form) :mallet-config) 1 2)))
           (append (subseq form 0 header-size)
                   (mapcar #'remove-category-options (nthcdr header-size form)))))
        (otherwise form))
      form))

(defun load-compatible-config (path options)
  (handler-case (apply #'config:load-config path options)
    (config:config-error (condition)
      (unless (and (eq (config:config-error-reason condition) :unknown-option)
                   (eq (config:config-error-item condition) :category))
        (error condition))
      (let ((pathname (pathname path)))
        (with-open-file (stream pathname)
          (multiple-value-bind (form presets) (read-config-form stream)
            (parse-config (remove-category-options form)
                          (uiop:pathname-directory-pathname pathname)
                          (mapcar (lambda (preset)
                                    (cdr (remove-category-options (cons :mallet-preset preset))))
                                  presets)
                          (getf options :preset-override)
                          (getf options :enable-rules)
                          (getf options :disable-rules))))))))

(defun resolve-configuration (path preset cli-rules first-file)
  (let ((config-path
          (or path (when (and first-file (not (eq preset :none)))
                     (mallet/config:find-config-file (uiop:pathname-directory-pathname first-file)))))
        (options (list :preset-override preset
                       :enable-rules (getf cli-rules :enable-rules)
                       :disable-rules (getf cli-rules :disable-rules))))
    (cond
      (config-path
       (let ((legacy (load-configuration config-path preset nil)))
         (values (load-compatible-config config-path options)
                 (if (or (getf cli-rules :enable-rules) (getf cli-rules :disable-rules))
                     (legacy-config:apply-cli-overrides legacy cli-rules)
                     legacy))))
      (t
       (load-configuration nil preset nil)
       (apply #'config:resolve-config options)))))

(defun rule-keyword (name)
  (intern (string-upcase name) :keyword))

(defun cli-rule-metadata (definition legacy-rules category-overrides)
  (let ((severity (rule:rule-severity definition))
        (category (rule:rule-category definition))
        (legacy (find (rule-keyword (rule:rule-name definition)) legacy-rules
                      :key #'legacy-rule:rule-name)))
    (cond
      ((and legacy
            (or (not (eq category (legacy-rule:rule-category legacy)))
                (not (typep (legacy-rule:rule-severity legacy) 'rule:rule-severity))
                category-overrides))
       (cons (legacy-rule:rule-severity legacy) (legacy-rule:rule-category legacy)))
      (t (cons severity category)))))

(defun file-lint-rules (file config legacy)
  (let ((legacy-rules (when legacy (legacy-config:get-rules-for-file legacy file)))
        (overrides (when legacy (legacy-config:config-set-severity-overrides legacy)))
        (metadata (make-hash-table :test #'equal)))
    (values
     (loop for definition in (config:get-rules-for-file config file)
           for name = (rule:rule-name definition)
           for attributes = (cli-rule-metadata definition legacy-rules overrides)
           for severity = (car attributes)
           do (setf (gethash name metadata) attributes)
           collect (cond
                     ((not (typep severity 'rule:rule-severity))
                      (rule:with-rule-severity definition :info))
                     ((eq severity (rule:rule-severity definition)) definition)
                     (t (rule:with-rule-severity definition severity))))
     metadata)))

(defun convert-diagnostic (diagnostic file text metadata)
  (let* ((name (rule:diagnostic-rule-name diagnostic))
         (attributes (gethash name metadata)))
    (multiple-value-bind (line column)
        (rule:diagnostic-location diagnostic text)
      (make-instance 'violation:violation
                     :rule (rule-keyword name)
                     :file file :line line :column column
                     :severity (if (and attributes (not (typep (car attributes) 'rule:rule-severity)))
                                   (car attributes)
                                   (rule:diagnostic-severity diagnostic))
                     :category (cdr attributes)
                     :message (rule:diagnostic-message diagnostic)))))

(defun depth-diagnostics (problems file text)
  (loop for problem in problems
        when (eq (reader:read-problem-kind problem) :depth-limit)
          collect (multiple-value-bind (line column)
                      (source:offset-line-column text (reader:read-problem-start problem))
                    (make-instance 'violation:violation
                                   :rule :parse-error :file file :line line :column column
                                   :severity :error :message "Expression too deeply nested"))))

(defun lint-file (file config legacy indexes)
  (multiple-value-bind (contents failure) (read-lisp-file-string file)
    (if failure
        (list (make-file-read-error-violation file failure))
        (multiple-value-bind (rules metadata) (file-lint-rules file config legacy)
          (let ((path (uiop:native-namestring file))
                (text (source:make-source contents)))
            (multiple-value-bind (diagnostics count suppressions problems)
                (dev-lint:lint-project-source contents path file rules indexes)
              (declare (ignore count suppressions))
              (nconc (depth-diagnostics problems file text)
                     (mapcar (lambda (diagnostic) (convert-diagnostic diagnostic file text metadata))
                             diagnostics))))))))

(defun run-lint (format config-path preset cli-rules fail-on explicit-threshold files)
  (unless files
    (print-help)
    (return-from run-lint 0))
  (let ((paths (expand-file-args files)))
    (multiple-value-bind (config legacy) (resolve-configuration config-path preset cli-rules (first paths))
      (run-lint-files paths format config legacy
                      (if (eq preset :all)
                          (apply-all-preset-defaults fail-on explicit-threshold)
                          fail-on)))))

(defun run-lint-files (paths format config legacy threshold)
  (let ((indexes (make-hash-table :test #'equal))
        (counts nil)
        (first-file t))
    (when (eq format :json)
      (formatter:format-json-start))
    (dolist (file paths)
      (unless (config:file-ignored-p config file)
        (multiple-value-setq (counts first-file)
          (format-normal-file format file (lint-file file config legacy indexes) counts first-file))))
    (print-normal-summary format counts)
    (if (should-fail-p threshold (getf counts :error) (getf counts :warning) counts)
        1
        0)))

(defun unavailable-option (fix-mode init-p force-p list-p)
  (cond
    (fix-mode (format nil "--~(~A~)" fix-mode))
    (init-p "--init")
    (force-p "--force")
    (list-p "--list-rules")))

(defun run-command (arguments)
  (multiple-value-bind (format config-path preset debug no-color fix-mode cli-rules fail-on init-p
                        force-p files list-p explicit-threshold)
      (parse-args arguments)
    (setf *debug-mode* debug
          formatter:*no-color* no-color)
    (let ((unavailable (unavailable-option fix-mode init-p force-p list-p)))
      (when unavailable
        (format *error-output* "Error: ~A is not available yet~%" unavailable)
        (return-from run-command 3)))
    (run-lint format config-path preset cli-rules fail-on explicit-threshold files)))

(defun main ()
  (let ((*debug-mode* nil)
        (formatter:*no-color* nil))
    (uiop:quit
     (handler-case (run-command (rest (uiop:command-line-arguments)))
       ((or errors:cli-error config:config-error rule:rule-error) (condition)
         (format *error-output* "Error: ~A~%" condition)
         3)
       (sb-sys:interactive-interrupt ()
         (format *error-output* "~&Interrupted.~%")
         130)
       (error (condition)
         (format *error-output* "Fatal error: ~A~%" condition)
         (when *debug-mode*
           (uiop:print-condition-backtrace condition))
         2)))))
