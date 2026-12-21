(defpackage #:mallet/core/app/cli
  (:use #:cl)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:dev-lint #:mallet/core/app/dev-lint)
                    (#:errors #:mallet/errors)
                    (#:formatter #:mallet/formatter)
                    (#:fix-files #:mallet/core/app/fix-files)
                    (#:legacy-config #:mallet/config)
                    (#:legacy-rule #:mallet/rules)
                    (#:node #:mallet/core/syntax/node)
                    (#:project #:mallet/core/app/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text)
                    (#:violation #:mallet/violation))
  (:import-from #:mallet/legacy #:apply-all-preset-defaults #:expand-file-args #:format-normal-file
                #:load-configuration #:parse-args #:print-help #:print-list-rules #:print-normal-summary
                #:should-fail-p #:sort-pathnames #:track-violation-severity #:warn-init-ignored-flags)
  (:import-from #:mallet/engine #:make-file-read-error-violation #:read-lisp-file-string)
  (:import-from #:mallet/core/app/config #:parse-config #:read-config-form)
  (:import-from #:mallet/utils #:*debug-mode*)
  (:export #:main #:*debug-mode* #:resolve-configuration #:lint-file))
(in-package #:mallet/core/app/cli)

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
       (let ((base (load-configuration nil preset nil)))
         (values (apply #'config:resolve-config options) nil base))))))

;; mallet:suppress :runtime-intern -- Diagnostic rule names are returned as keywords by the public API.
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
                     :message (rule:diagnostic-message diagnostic)
                     :fix (first (rule:diagnostic-edits diagnostic))))))

(defun depth-diagnostics (problems file text)
  (loop for problem in problems
        when (eq (reader:read-problem-kind problem) :depth-limit)
          collect (multiple-value-bind (line column)
                      (source:offset-line-column text (reader:read-problem-start problem))
                    (make-instance 'violation:violation
                                   :rule :parse-error :file file :line line :column column
                                   :severity :error :message "Expression too deeply nested"))))

(defun order-diagnostics (diagnostics tree file legacy)
  (let* ((order (make-hash-table :test #'equal))
         (rules (legacy-config:get-rules-for-file legacy file))
         (stride (1+ (length rules))))
    (loop for rule in rules
          for rank from 0
          for name = (string-downcase (symbol-name (legacy-rule:rule-name rule)))
          do (setf (gethash name order)
                   (+ rank (case (legacy-rule:rule-type rule)
                             (:text 0)
                             (:token stride)
                             (otherwise (* 2 stride))))))
    ;; Legacy form rules run in configuration order within each top-level form.
    (let ((ranked
            (loop with forms = (node:node-children tree)
                  with form-order = 0
                  for diagnostic in diagnostics
                  for name = (rule:diagnostic-rule-name diagnostic)
                  for offset = (rule:diagnostic-start diagnostic)
                  for rank = (gethash name order (1- (* 3 stride)))
                  when (<= (* 2 stride) rank)
                    do (loop while (and (rest forms)
                                        (<= (node:node-start (second forms)) offset))
                             do (pop forms)
                                (incf form-order stride))
                       (incf rank form-order)
                  collect (cons rank diagnostic))))
      (mapcar #'cdr (stable-sort ranked #'< :key #'car)))))

(defun ordering-with-cli-rules (base cli-rules)
  (legacy-config:apply-cli-overrides
   base (list :disable-rules (getf cli-rules :disable-rules)
              :enable-rules (loop for (name) in (getf cli-rules :enable-rules)
                                  when (member name legacy-rule:*all-rule-names*)
                                    collect (list name)))))

(defun lint-file (file config legacy indexes ordering)
  (multiple-value-bind (contents failure) (read-lisp-file-string file)
    (if failure
        (list (make-file-read-error-violation file failure))
        (let ((source-file (merge-pathnames (merge-pathnames file) (uiop:getcwd))))
          (multiple-value-bind (rules metadata) (file-lint-rules source-file config legacy)
            (let ((path (uiop:native-namestring source-file))
                  (text (source:make-source contents)))
              (multiple-value-bind (diagnostics count suppressions problems tree)
                  (dev-lint:lint-project-source contents path source-file rules indexes)
                (declare (ignore count suppressions))
                (nconc (depth-diagnostics problems file text)
                       (mapcar (lambda (diagnostic) (convert-diagnostic diagnostic file text metadata))
                               (if ordering
                                   (order-diagnostics diagnostics tree source-file ordering)
                                   diagnostics))))))))))

(defun run-lint-files (paths format config legacy threshold ordering)
  (let ((indexes (make-hash-table :test #'equal))
        (counts nil)
        (first-file t))
    (when (eq format :json)
      (formatter:format-json-start))
    (dolist (file paths)
      (unless (config:file-ignored-p config file)
        (multiple-value-setq (counts first-file)
          (format-normal-file format file (lint-file file config legacy indexes ordering)
                              counts first-file))))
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
  path text failure rules writer-rules metadata diagnostics)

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
      (make-fix-input :path path :text text :failure failure
                      :rules rules :writer-rules rules :metadata metadata
                      :diagnostics (when text
                                     (dev-lint:lint-project-source text (uiop:native-namestring path)
                                                                   path rules indexes))))))

(defun fix-project-root (path)
  (project:project-root path '("qlfile" ".git" ".mallet.lisp")))

(defun deferred-package-rule-p (rule)
  (rule:deferred-package-matcher-p (rule:rule-match rule)))

(defun protect-package-fixes (inputs)
  (let ((by-path (make-hash-table :test #'equal))
        (by-rules (make-hash-table :test #'equalp))
        (good-by-rules (make-hash-table :test #'equalp))
        (project-counts (make-hash-table :test #'equal))
        (total (length inputs)))
    (dolist (input inputs)
      (let ((rules (fix-input-rules input)))
        (push input (gethash (fix-input-path input) by-path))
        (push input (gethash rules by-rules))
        (unless (fix-input-failure input)
          (incf (gethash rules good-by-rules 0)))))
    (flet ((counts-for-project (root)
             (or (gethash root project-counts)
                 (let ((seen (make-hash-table :test #'equal))
                       (counts (make-hash-table :test #'equalp))
                       (covered 0))
                   (dolist (path (project:project-source-files root))
                     (let ((path (fix-path path)))
                       (unless (gethash path seen)
                         (setf (gethash path seen) t)
                         (dolist (input (gethash path by-path))
                           (incf covered)
                           (unless (fix-input-failure input)
                             (incf (gethash (fix-input-rules input) counts 0)))))))
                   (setf (gethash root project-counts) (cons covered counts))))))
      (maphash
       (lambda (rules siblings)
         (let ((outside-group (- total (gethash rules good-by-rules 0))))
           (when (and (plusp outside-group)
                      (some #'deferred-package-rule-p rules)
                      (some (lambda (input)
                              (destructuring-bind (covered . counts)
                                  (counts-for-project (fix-project-root (fix-input-path input)))
                                (< (- covered (gethash rules counts 0)) outside-group)))
                            siblings))
             (dolist (input siblings)
               (setf (fix-input-writer-rules input)
                     (remove-if #'deferred-package-rule-p (fix-input-rules input)))))))
       by-rules))))

(defun apply-cli-fixes (inputs dry-run)
  (let ((groups nil)
        (by-rules (make-hash-table :test #'equalp))
        (results (make-hash-table :test #'equal))
        (preview-texts (when dry-run (make-hash-table :test #'equal))))
    (dolist (input inputs)
      (unless (fix-input-failure input)
        (let* ((rules (fix-input-writer-rules input))
               (group (or (gethash rules by-rules)
                          (let ((group (list rules)))
                            (push group groups)
                            (setf (gethash rules by-rules) group)))))
          (push (fix-input-path input) (cdr group)))))
    (dolist (group groups)
      (setf (cdr group) (nreverse (cdr group))))
    (dolist (result (fix-files:fix-file-groups (nreverse groups) :preview-texts preview-texts))
      (setf (gethash (fix-files:fix-result-path result) results) result))
    results))

(defun diagnostic-key (diagnostic)
  (cons (rule:diagnostic-rule-name diagnostic) (rule:diagnostic-message diagnostic)))

(defstruct offset-range
  first last (shift 0) left right)

(defun make-offset-tree (offsets start end)
  (cond
    ((= start end) nil)
    ((= (1+ start) end)
     (let ((offset (aref offsets start)))
       (make-offset-range :first offset :last offset)))
    (t
     (let ((middle (floor (+ start end) 2)))
       (make-offset-range :first (aref offsets start) :last (aref offsets (1- end))
                          :left (make-offset-tree offsets start middle)
                          :right (make-offset-tree offsets middle end))))))

(defun edit-offset-tree (range start end delta)
  (when range
    (let* ((shift (offset-range-shift range))
           (start (- start shift))
           (end (- end shift))
           (first (offset-range-first range))
           (last (offset-range-last range)))
      (cond
        ((< last start) range)
        ((<= end first)
         (incf (offset-range-shift range) delta)
         range)
        ((and (<= start first) (< last end)) nil)
        (t
         (let* ((left (edit-offset-tree (offset-range-left range) start end delta))
                (right (edit-offset-tree (offset-range-right range) start end delta))
                (first-range (or left right))
                (last-range (or right left)))
           (setf (offset-range-left range) left
                 (offset-range-right range) right
                 (offset-range-first range) (+ (offset-range-first first-range)
                                               (offset-range-shift first-range))
                 (offset-range-last range) (+ (offset-range-last last-range)
                                              (offset-range-shift last-range)))
           range))))))

(defun record-surviving-offsets (range shift offsets)
  (when range
    (let ((left (offset-range-left range))
          (right (offset-range-right range))
          (shift (+ shift (offset-range-shift range))))
      (cond
        ((or left right)
         (record-surviving-offsets left shift offsets)
         (record-surviving-offsets right shift offsets))
        (t
         (let ((original (offset-range-first range)))
           (setf (gethash original offsets) (+ original shift))))))))

(defun fix-offsets (diagnostics edit-rounds)
  (let* ((original (sort (map 'vector #'rule:diagnostic-start diagnostics) #'<))
         (tree (make-offset-tree original 0 (length original)))
         (offsets (make-hash-table :test #'eql)))
    (dolist (edits edit-rounds)
      (loop with round-shift = 0
            for (start end length) in edits
            for delta = (- length (- end start))
            do (setf tree (edit-offset-tree tree (+ start round-shift) (+ end round-shift) delta))
               (incf round-shift delta)))
    (record-surviving-offsets tree 0 offsets)
    offsets))

(defun match-retained-diagnostics (original remaining edit-rounds)
  (let ((at-offset (make-hash-table :test #'equal))
        (by-finding (make-hash-table :test #'equal))
        (retained (make-hash-table :test #'eq))
        (matched (make-hash-table :test #'eq))
        (rewritten nil)
        (offsets (fix-offsets original edit-rounds)))
    (dolist (diagnostic (reverse remaining))
      (push diagnostic (gethash (cons (rule:diagnostic-start diagnostic)
                                     (diagnostic-key diagnostic))
                                at-offset)))
    ;; Match findings on surviving text before considering rewritten spans.
    (dolist (diagnostic original)
      (let ((offset (gethash (rule:diagnostic-start diagnostic) offsets)))
        (cond
          (offset
           (let ((survivor (pop (gethash (cons offset (diagnostic-key diagnostic)) at-offset))))
             (when survivor
               (setf (gethash diagnostic matched) t
                     (gethash survivor retained) t))))
          (t (push diagnostic rewritten)))))
    (dolist (diagnostic (reverse remaining))
      (unless (gethash diagnostic retained)
        (push diagnostic (gethash (diagnostic-key diagnostic) by-finding))))
    (dolist (diagnostic (nreverse rewritten))
      (let ((survivor (pop (gethash (diagnostic-key diagnostic) by-finding))))
        (when survivor
          (setf (gethash diagnostic matched) t
                (gethash survivor retained) t))))
    (values matched retained)))

(defun summarize-file-fixes (input remaining text edit-rounds)
  (let ((path (fix-input-path input))
        (metadata (fix-input-metadata input))
        (original (source:make-source (fix-input-text input)))
        (updated (source:make-source text))
        (fixed nil)
        (unfixed nil))
    (multiple-value-bind (matched retained)
        (match-retained-diagnostics (fix-input-diagnostics input) remaining edit-rounds)
      (dolist (diagnostic (fix-input-diagnostics input))
        (cond
          ((gethash diagnostic matched)
           (push (convert-diagnostic diagnostic path original metadata) unfixed))
          ((rule:diagnostic-edits diagnostic)
           (push (convert-diagnostic diagnostic path original metadata) fixed))))
      (dolist (diagnostic remaining)
        (unless (gethash diagnostic retained)
          (push (convert-diagnostic diagnostic path updated metadata) unfixed))))
    (values (nreverse fixed) (nreverse unfixed))))

(defun report-fix-result (input status remaining detail text edit-rounds)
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
            (summarize-file-fixes input remaining text edit-rounds)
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

(defun cli-fix-result (result input indexes)
  (let* ((status (fix-files:fix-result-status result))
         (path (fix-input-path input))
         (text (fix-files:fix-result-text result))
         (diagnostics
           (cond
             ((eq (fix-input-rules input) (fix-input-writer-rules input))
              (fix-files:fix-result-diagnostics result))
             (text (dev-lint:lint-project-source text (uiop:native-namestring path) path
                                                 (fix-input-rules input) indexes))
             (t (fix-input-diagnostics input)))))
    (values status diagnostics (fix-files:fix-result-detail result) text
            (fix-files:fix-result-edit-rounds result))))

(defun run-fix-files (paths config legacy threshold dry-run)
  (let* ((indexes (make-hash-table :test #'equal))
         (inputs (loop for path in paths
                       unless (config:file-ignored-p config path)
                         collect (prepare-fix-input path config legacy indexes)))
         (results (progn
                    (protect-package-fixes inputs)
                    (apply-cli-fixes inputs dry-run)))
         (fixed 0)
         (unfixed nil)
         (write-failed nil))
    (dolist (input inputs)
      (let ((result (gethash (fix-input-path input) results)))
        (multiple-value-bind (status diagnostics detail text edit-rounds)
            (if result
                (cli-fix-result result input indexes)
                (values :read-error nil (fix-input-failure input)))
          (when (member status '(:write-error :unstable)) (setf write-failed t))
          (multiple-value-bind (count findings)
              (report-fix-result input status diagnostics detail text edit-rounds)
            (incf fixed count)
            (setf unfixed (nconc unfixed findings))))))
    (print-fix-summary fixed unfixed dry-run)
    (multiple-value-bind (errors warnings any) (track-violation-severity unfixed)
      (cond
        (write-failed 2)
        ((should-fail-p threshold errors warnings any) 1)
        (t 0)))))

(defun collect-init-violations (files preset)
  (let ((ordering (legacy-config:get-built-in-config preset))
         (config (config:resolve-config :preset-override preset))
        (indexes (make-hash-table :test #'equal)))
    (loop for file in files
          append (lint-file file config nil indexes ordering))))

(defun run-command (arguments)
  (multiple-value-bind (format config-path preset debug no-color fix-mode cli-rules fail-on init-p
                        force-p files list-p explicit-threshold)
      (parse-args arguments)
    (setf *debug-mode* (or debug *debug-mode*)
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
         (multiple-value-bind (config legacy base)
             (resolve-configuration config-path preset cli-rules (first paths))
           (if fix-mode
               (run-fix-files paths config legacy threshold (eq fix-mode :fix-dry-run))
               (run-lint-files paths format config legacy threshold
                               (or legacy
                                   (ordering-with-cli-rules base cli-rules))))))))))

(defun main ()
  "Lint the command-line arguments and exit with the resulting status."
  (let ((arguments (uiop:command-line-arguments))
        (*debug-mode* *debug-mode*)
        (formatter:*no-color* nil))
    (when (and (not (eq uiop:*image-dumped-p* :executable))
               (equal (first arguments) "--"))
      (pop arguments))
    (uiop:quit
     (handler-case (run-command arguments)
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
