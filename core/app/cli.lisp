(defpackage #:mallet/core/app/cli
  (:use #:cl)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:dev-lint #:mallet/core/app/dev-lint)
                    (#:errors #:mallet/errors)
                    (#:formatter #:mallet/formatter)
                    (#:fix-files #:mallet/core/app/fix-files)
                    (#:fix-plan #:mallet/core/app/fix-plan)
                    (#:legacy-config #:mallet/config)
                    (#:legacy-rule #:mallet/rules)
                    (#:project #:mallet/core/app/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text)
                    (#:violation #:mallet/violation))
  (:import-from #:mallet #:apply-all-preset-defaults #:expand-file-args #:format-normal-file
                #:load-configuration #:parse-args #:print-help #:print-list-rules #:print-normal-summary
                #:should-fail-p #:sort-pathnames #:track-violation-severity #:warn-init-ignored-flags)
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

(defun fix-path (path)
  (let* ((absolute (merge-pathnames path (uiop:getcwd)))
         (directory (uiop:pathname-directory-pathname absolute))
         (canonical (or (uiop:directory-exists-p directory) directory)))
    (make-pathname :directory (pathname-directory canonical) :defaults absolute)))

(defun expand-fix-paths (arguments)
  (remove-duplicates
   (mapcar #'fix-path
           (sort-pathnames
            (loop for argument in arguments
                  for path = (uiop:parse-native-namestring argument)
                  append (cond
                           ((uiop:directory-exists-p path) (expand-file-args (list argument)))
                           ((or (find #\* argument) (find #\? argument)) (uiop:directory* path))
                           (t
                            (unless (uiop:probe-file* path :truename nil)
                              (error 'errors:file-not-found :path argument))
                            (list path))))))
   :test #'equal :from-end t))

(defstruct fix-input
  path text tree problems failure rules writer-rules metadata diagnostics)

(defun read-fix-text (path)
  (handler-case
      (let ((mode (sb-posix:stat-mode (sb-posix:lstat path))))
        (cond
          ((not (sb-posix:s-isreg mode))
           (values nil "Source path is not a regular file"))
          ((zerop (logand mode #o444))
           (values nil "Source file has no read permission"))
          (t (uiop:read-file-string path :external-format :utf-8))))
    ((or file-error stream-error sb-posix:syscall-error sb-int:stream-decoding-error) (condition)
      (values nil condition))))

(defun prepare-fix-input (path config legacy indexes)
  (multiple-value-bind (rules metadata) (file-lint-rules path config legacy)
    (multiple-value-bind (text failure) (read-fix-text path)
      (multiple-value-bind (tree problems) (when text (reader:read-source text))
        (make-fix-input :path path :text text :tree tree :problems problems :failure failure
                        :rules rules :writer-rules rules :metadata metadata
                        :diagnostics (when text
                                       (dev-lint:lint-project-source text (uiop:native-namestring path)
                                                                     path rules indexes)))))))

(defun preview-fix (input indexes run-trees project-trees)
  (let* ((path (fix-input-path input))
         (name (uiop:native-namestring path))
         (rules (fix-input-rules input))
         (original (fix-input-text input))
         (seen (make-hash-table :test #'equal)))
    (loop for text = original then next
          for diagnostics = (fix-input-diagnostics input)
            then (dev-lint:lint-project-source text name path rules indexes)
          for problems = (if (eq text original)
                             (fix-input-problems input)
                             (nth-value 1 (reader:read-source text)))
          for next = (unless problems
                       (fix-plan:apply-fixes
                        text (if (eq rules (fix-input-writer-rules input))
                                 diagnostics
                                 (remove-if (lambda (diagnostic)
                                              (some #'rule:edit-package-entry
                                                    (rule:diagnostic-edits diagnostic)))
                                            diagnostics))
                        :run-trees run-trees :project-trees project-trees))
          do (cond
               (problems (return (values :read-error (fix-input-diagnostics input) problems original)))
               ((string= text next)
                (return (values (if (eq text original) :unchanged :fixed) diagnostics nil text)))
               ((gethash next seen)
                (return (values :unstable (fix-input-diagnostics input)
                                "Fixes repeat a previous source state" original))))
             (setf (gethash text seen) t))))

(defun fix-project-root (path)
  (project:project-root path '("qlfile" ".git" ".mallet.lisp")))

(defun preview-project-trees (path paths projects)
  (let ((root (fix-project-root path)))
    (multiple-value-bind (trees present-p) (gethash root projects)
      (if present-p
          trees
          (setf (gethash root projects)
                (loop for path in (project:project-source-files root)
                      for file = (fix-path path)
                      unless (gethash file paths)
                        collect (let ((text (read-fix-text file)))
                                  (when text (reader:read-source text)))))))))

(defun deferred-package-rule-p (rule)
  (rule:deferred-package-matcher-p (rule:rule-match rule)))

(defun protect-package-fixes (inputs)
  (let ((project-paths (make-hash-table :test #'equal)))
    (dolist (input inputs)
      (let* ((rules (fix-input-rules input))
             (other-inputs (when (and (eq rules (fix-input-writer-rules input))
                                      (some #'deferred-package-rule-p rules))
                             (remove-if (lambda (other)
                                          (and (not (fix-input-failure other))
                                               (equalp rules (fix-input-rules other))))
                                        inputs))))
        (when other-inputs
          (let* ((root (fix-project-root (fix-input-path input)))
                 (seen (or (gethash root project-paths)
                           (setf (gethash root project-paths)
                                 (mapcar #'fix-path (project:project-source-files root))))))
            (unless (every (lambda (other)
                             (member (fix-input-path other) seen :test #'equal))
                           other-inputs)
              (dolist (sibling inputs)
                (when (equalp rules (fix-input-rules sibling))
                  (setf (fix-input-writer-rules sibling)
                        (remove-if #'deferred-package-rule-p (fix-input-rules sibling))))))))))))

(defun apply-cli-fixes (inputs)
  (let ((groups nil)
        (results (make-hash-table :test #'equal)))
    (dolist (input inputs)
      (unless (fix-input-failure input)
        (let* ((rules (fix-input-writer-rules input))
               (group (assoc rules groups :test #'equalp)))
          (if group
              (push (fix-input-path input) (cdr group))
              (push (list rules (fix-input-path input)) groups)))))
    (dolist (group (nreverse groups))
      (dolist (result (fix-files:fix-files (nreverse (cdr group)) (car group)))
        (setf (gethash (fix-files:fix-result-path result) results) result)))
    results))

(defun diagnostic-key (diagnostic)
  (cons (rule:diagnostic-rule-name diagnostic) (rule:diagnostic-message diagnostic)))

(defun summarize-file-fixes (input remaining text)
  (let ((path (fix-input-path input))
        (metadata (fix-input-metadata input))
        (original (source:make-source (fix-input-text input)))
        (updated (source:make-source text))
        (by-finding (make-hash-table :test #'equal))
        (retained (make-hash-table :test #'eq))
        (fixed nil)
        (unfixed nil))
    (dolist (diagnostic (reverse remaining))
      (push diagnostic (gethash (diagnostic-key diagnostic) by-finding)))
    (dolist (diagnostic (fix-input-diagnostics input))
      (let* ((key (diagnostic-key diagnostic))
             (survivor (pop (gethash key by-finding))))
        (cond
          (survivor
           (setf (gethash survivor retained) t)
           (push (convert-diagnostic diagnostic path original metadata) unfixed))
          ((rule:diagnostic-edits diagnostic)
           (push (convert-diagnostic diagnostic path original metadata) fixed)))))
    (dolist (diagnostic remaining)
      (unless (gethash diagnostic retained)
        (push (convert-diagnostic diagnostic path updated metadata) unfixed)))
    (values (nreverse fixed) (nreverse unfixed))))

(defun report-fix-result (input status remaining detail text)
  (let ((path (fix-input-path input))
        (metadata (fix-input-metadata input))
        (original (fix-input-text input)))
    (when (member status '(:read-error :write-error :unstable))
      (format *error-output* "Error: Could not ~A ~A: ~A.~%"
              (case status (:read-error "read") (:write-error "write") (otherwise "fix"))
              (namestring path)
              (if (consp detail) "Source has reader problems" detail)))
    (when (and (eq status :read-error) (not (consp detail)))
      (let ((violation (make-file-read-error-violation path detail)))
        (formatter:format-text-file path (list violation))
        (return-from report-fix-result (values 0 (list violation)))))
    (multiple-value-bind (fixed unfixed)
        (if (eq status :fixed)
            (summarize-file-fixes input remaining text)
            (let ((source (source:make-source original)))
              (values nil (mapcar (lambda (diagnostic)
                                    (convert-diagnostic diagnostic path source metadata))
                                  remaining))))
      (formatter:format-text-file path
                                 (mallet/fixer:sort-violations-for-output (append fixed unfixed))
                                 :fixed-violations fixed)
      (values (length fixed) unfixed))))

(defun print-fix-summary (fixed unfixed dry-run)
  (cond
    ((zerop fixed)
     (format t "~%No auto-fixable violations found.~%"))
    (dry-run
     (format t "~%Would fix ~D violation~:P (dry run - no files changed).~%" fixed))
    (t
     (format t "~%Fixed ~D violation~:P.~%" fixed)))
  (when unfixed
    (format t "~D violation~:P cannot be auto-fixed.~%" (length unfixed))))

(defun written-fix-result (result input indexes)
  (let* ((status (fix-files:fix-result-status result))
         (path (fix-input-path input))
         (text (when (eq status :fixed)
                 (uiop:read-file-string path :external-format :utf-8)))
         (diagnostics
           (cond
             ((eq (fix-input-rules input) (fix-input-writer-rules input))
              (fix-files:fix-result-diagnostics result))
             (text (dev-lint:lint-project-source text (uiop:native-namestring path) path
                                                 (fix-input-rules input) indexes))
             (t (fix-input-diagnostics input)))))
    (values status diagnostics (fix-files:fix-result-detail result) text)))

(defun run-fix-files (paths config legacy threshold dry-run)
  (let* ((indexes (make-hash-table :test #'equal))
         (projects (make-hash-table :test #'equal))
         (paths-set (make-hash-table :test #'equal))
         (inputs (loop for path in paths
                       unless (config:file-ignored-p config path)
                         collect (prepare-fix-input path config legacy indexes)))
         (results (unless dry-run
                    (protect-package-fixes inputs)
                    (apply-cli-fixes inputs)))
         (fixed 0)
         (unfixed nil)
         (write-failed nil))
    (when dry-run (protect-package-fixes inputs))
    (dolist (input inputs)
      (setf (gethash (fix-input-path input) paths-set) t))
    (dolist (input inputs)
      (let* ((path (fix-input-path input))
             (result (when results (gethash path results))))
        (multiple-value-bind (status diagnostics detail text)
            (cond
              (result (written-fix-result result input indexes))
              ((fix-input-failure input)
               (values :read-error nil (fix-input-failure input)))
              (t
               (preview-fix input indexes
                            (loop for other in inputs
                                  unless (eq other input)
                                    collect (unless (fix-input-problems other) (fix-input-tree other)))
                            (lambda () (preview-project-trees path paths-set projects)))))
          (when (member status '(:write-error :unstable)) (setf write-failed t))
          (multiple-value-bind (count findings)
              (report-fix-result input status diagnostics detail text)
            (incf fixed count)
            (setf unfixed (nconc unfixed findings))))))
    (print-fix-summary fixed unfixed dry-run)
    (multiple-value-bind (errors warnings any) (track-violation-severity unfixed)
      (cond
        (write-failed 2)
        ((should-fail-p threshold errors warnings any) 1)
        (t 0)))))

(defun collect-init-violations (files preset)
  (unless (member preset legacy-config:*built-in-preset-names*)
    (legacy-config:get-built-in-config preset))
  (let ((config (config:resolve-config :preset-override preset))
        (indexes (make-hash-table :test #'equal)))
    (loop for file in files
          append (lint-file file config nil indexes))))

(defun run-command (arguments)
  (multiple-value-bind (format config-path preset debug no-color fix-mode cli-rules fail-on init-p
                        force-p files list-p explicit-threshold)
      (parse-args arguments)
    (setf *debug-mode* debug
          formatter:*no-color* no-color)
    (cond
      (list-p (print-list-rules) 0)
      (init-p
       (warn-init-ignored-flags config-path cli-rules fix-mode)
       (mallet/init:run-init files (expand-file-args files)
                             :preset (or preset :default) :force force-p
                             :collect-violations #'collect-init-violations)
       0)
      ((null files) (print-help) 0)
      (t
       (let ((paths (if fix-mode (expand-fix-paths files) (expand-file-args files)))
             (threshold (if (eq preset :all)
                            (apply-all-preset-defaults fail-on explicit-threshold)
                            fail-on)))
         (multiple-value-bind (config legacy)
             (resolve-configuration config-path preset cli-rules (first paths))
           (if fix-mode
               (run-fix-files paths config legacy threshold (eq fix-mode :fix-dry-run))
               (run-lint-files paths format config legacy threshold))))))))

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
