(defpackage #:mallet/core/app/cli
  (:use #:cl)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:dev-lint #:mallet/core/app/dev-lint)
                    (#:errors #:mallet/core/app/errors)
                    (#:init #:mallet/core/app/init)
                    (#:formatter #:mallet/core/app/formatter)
                    (#:glob #:mallet/core/app/glob)
                    (#:fix-files #:mallet/core/app/fix-files)
                    (#:platform #:mallet/core/source/platform)
                    (#:project #:mallet/core/app/project)
                    (#:registry #:mallet/core/rules/preset)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:source #:mallet/core/source/text)
                    (#:violation #:mallet/core/app/violation))
  (:import-from #:mallet/core/app/command-options #:parse-args #:print-help)
  (:import-from #:mallet/core/app/violation #:violation-severity)
  (:export #:main #:*debug-mode* #:resolve-configuration #:lint-file #:expand-file-args #:should-fail-p))
(in-package #:mallet/core/app/cli)

(defvar *debug-mode* nil)

(defun source-file-name-p (path)
  (some (lambda (type)
          (and (uiop:string-suffix-p path type)
               (not (uiop:string-suffix-p path (concatenate 'string "/" type)))
               (string/= path type)))
        '(".lisp" ".asd")))

(defun glob-matches (argument)
  "The directories and Lisp source files that the glob ARGUMENT matches, as strings.
The second value lists every match. Signals when nothing matches."
  (let ((matches (glob:expand-glob argument)))
    (unless matches
      (error 'errors:file-not-found :path argument))
    (values (remove-if-not (lambda (path)
                             (or (uiop:directory-exists-p (uiop:parse-native-namestring path))
                                 (source-file-name-p path)))
                           matches)
            matches)))

(defun expand-file-args (file-args)
  "Expand FILE-ARGS into a list of Lisp source file pathnames.
Handles wildcards and directories, excluding common non-source directories."
  (let ((files '())
        (source-types '("lisp" "asd")))
    (labels ((directory-identity (dir)
               (handler-case
                   (platform:status-identity
                    (platform:file-status (uiop:native-namestring dir)))
                 (platform:system-error () nil)))
             (directory-ancestors (dir)
               (loop for parent = (uiop:pathname-parent-directory-pathname dir)
                       then (uiop:pathname-parent-directory-pathname parent)
                     until (or (null parent) (equal parent dir))
                     collect (directory-identity parent)
                     until (equal parent (uiop:pathname-parent-directory-pathname parent))))
             (collect-source-files (dir ancestors)
               "Recursively collect supported source files under DIR, skipping excluded subdirectories
and the symbolic links back to one of ANCESTORS."
               (let ((result '())
                     (identity (directory-identity dir)))
                 (when (and identity (member identity ancestors :test #'equal))
                   (return-from collect-source-files '()))
                 (dolist (type source-types)
                   (dolist (f (platform:directory-files dir type))
                     (push f result)))
                 (dolist (subdir (platform:subdirectories dir))
                   (unless (project:excluded-directory-p subdir)
                     (setf result (nconc result (collect-source-files
                                                 subdir (cons identity ancestors))))))
                 result)))
      (labels ((collect-argument (arg)
                 (let ((path (uiop:parse-native-namestring arg)))
                   (cond
                     ;; Directory - recursively find source files, excluding common directories
                     ((uiop:directory-exists-p path)
                      (let ((dir-path (uiop:ensure-directory-pathname (truename path))))
                        (setf files (nconc files (collect-source-files dir-path (directory-ancestors dir-path))))))
                     ;; Regular file - use the absolute path
                     ((platform:existing-file path)
                      (push (platform:existing-file path) files))
                     (t
                      (error 'errors:file-not-found :path arg))))))
        (dolist (arg file-args)
          (if (glob:glob-argument-p arg)
              ;; A file matched by a directory match and by name is linted once.
              (let ((before files))
                (setf files '())
                (mapc #'collect-argument (glob-matches arg))
                (setf files (nconc before (remove-duplicates files :test #'equal))))
              (collect-argument arg)))))
    (sort-pathnames files)))

(defun sort-pathnames (pathnames)
  "Return PATHNAMES sorted by namestring."
  (sort (copy-list pathnames) #'string< :key #'namestring))

(defun has-cli-rules-p (cli-rules)
  "Check if cli-rules has any actual overrides."
  (or (getf cli-rules :enable-rules)
      (getf cli-rules :disable-rules)))

(defun track-violation-severity (violations)
  "Check violations for errors, warnings, and any violations.
Returns (values has-errors-p has-warnings-p has-any-p).
Note: :info-severity violations are NOT counted in has-warnings-p; they are
only counted in has-any-p (used when fail-on is :info)."
  (values
   (some (lambda (v) (eq (violation-severity v) :error)) violations)
   (some (lambda (v) (eq (violation-severity v) :warning)) violations)
   (not (null violations))))

(defun accumulate-severity-counts (severity-counts violations)
  "Add VIOLATIONS severities to SEVERITY-COUNTS plist and return it."
  (dolist (violation violations severity-counts)
    (let ((severity (violation-severity violation)))
      (setf (getf severity-counts severity 0)
            (1+ (getf severity-counts severity 0))))))

(defun should-fail-p (fail-on has-errors has-warnings has-any-violations)
  "Return T if the process should exit 1 given FAIL-ON threshold and violation presence.
FAIL-ON is one of :error, :warning, :info.
Severity ordering: error > warning > info."
  (ecase fail-on
    (:error has-errors)
    (:warning (or has-errors has-warnings))
    (:info has-any-violations)))

(defun collect-init-ignored-flags (config-path cli-rules fix-mode)
  "Return CLI flags that do not affect --init mode."
  (let ((ignored-flags '()))
    (when config-path
      (push "--config" ignored-flags))
    (when (has-cli-rules-p cli-rules)
      (when (getf cli-rules :enable-rules)
        (push "--enable" ignored-flags))
      (when (getf cli-rules :disable-rules)
        (push "--disable" ignored-flags)))
    (when fix-mode
      (push "--fix" ignored-flags))
    (nreverse ignored-flags)))

(defun warn-init-ignored-flags (config-path cli-rules fix-mode)
  "Warn about CLI flags that do not affect --init mode."
  (let ((ignored-flags (collect-init-ignored-flags config-path cli-rules fix-mode)))
    (when ignored-flags
      (format *error-output*
              "Warning: ~{~A~^, ~} ~:[has~;have~] no effect in --init mode.~%"
              ignored-flags
              (< 1 (length ignored-flags))))))

(defun merge-severity-counts (severity-counts file-counts)
  "Merge FILE-COUNTS into SEVERITY-COUNTS and return SEVERITY-COUNTS."
  (loop for (severity count) on file-counts by #'cddr
        do (setf (getf severity-counts severity 0)
                 (+ (getf severity-counts severity 0) count)))
  severity-counts)

(defun format-normal-file (format file violations severity-counts first-file-with-violations)
  "Format one file in non-fix mode and return updated count and JSON state."
  (ecase format
    (:text
     (setf severity-counts
           (merge-severity-counts
            severity-counts
            (formatter:format-text-file file violations))))
    (:line
     (setf severity-counts
           (merge-severity-counts
            severity-counts
            (formatter:format-line-file file violations))))
    (:json
     (setf severity-counts
           (accumulate-severity-counts severity-counts violations))
     (when (formatter:format-json-file file violations first-file-with-violations)
       (setf first-file-with-violations nil))))
  (values severity-counts first-file-with-violations))

(defun print-normal-summary (format severity-counts)
  "Print the closing output for non-fix mode."
  (ecase format
    (:text
     (formatter:format-text-summary severity-counts))
    (:line
     (formatter:format-text-summary severity-counts :stream *error-output*))
    (:json
     (formatter:format-json-end)
     (formatter:format-text-summary severity-counts :stream *error-output*))))

(defun sort-violations-for-output (violations)
  "Return VIOLATIONS sorted by pathname, line, and column."
  (stable-sort (copy-list violations)
        (lambda (left right)
          (let ((left-file (namestring (violation:violation-file left)))
                (right-file (namestring (violation:violation-file right))))
            (cond
              ((string< left-file right-file) t)
              ((string< right-file left-file) nil)
              ((< (violation:violation-line left)
                  (violation:violation-line right)) t)
              ((< (violation:violation-line right)
                  (violation:violation-line left)) nil)
              (t
               (< (violation:violation-column left)
                  (violation:violation-column right))))))))

(defun make-file-read-error-violation (file condition)
  "Return a per-file violation for unreadable or undecodable FILE."
  (declare (ignore condition))
  (make-instance 'violation:violation
                 :rule :file-read-error
                 :file file
                 :line 1
                 :column 1
                 :severity :error
                 :message (format nil "Unable to read or decode file: ~A"
                                  (namestring file))
                 :fix nil))

(defun regular-file-p (file)
  "Return (values regular-p error-condition) for FILE without opening it."
  (handler-case
      (values (platform:status-regular-p (platform:file-status file)) nil)
    (error (condition)
      (values nil condition))))

(defun read-lisp-file-string (file)
  "Read regular FILE as text, returning (values text read-error)."
  (multiple-value-bind (regular-p stat-error)
      (regular-file-p file)
    (cond
      (stat-error
       (values nil stat-error))
      ((not regular-p)
       (values nil :non-regular-file))
      (t
       (handler-case
           (values (platform:read-file-text file) nil)
         (error (condition)
           (values nil condition)))))))

(defparameter *list-rule-names*
  '(;; Text rules
    :line-length
    :trailing-whitespace
    :no-tabs
    :missing-final-newline
    :consecutive-blank-lines
    :closing-paren-on-own-line

    ;; Token rules
    :bare-float-literal
    :double-colon-access

    ;; Form rules
    :missing-else
    :progn-in-conditional
    :redundant-progn
    :missing-otherwise
    :wrong-otherwise
    :needless-let*
    :unused-variables
    :unused-loop-variables
    :unused-local-functions
    :defpackage-interned-symbol
    :unused-local-nicknames
    :unused-imported-symbols
    :no-package-use
    :one-package-per-file
    :special-variable-naming
    :constant-naming
    :mixed-optional-and-key
    :no-allow-other-keys
    :asdf-component-strings
    :asdf-redundant-package-prefix
    :asdf-operate-in-perform
    :asdf-secondary-system-name
    :asdf-if-feature-keyword
    :asdf-reader-conditional

    ;; Safety rules
    :no-eval
    :runtime-intern
    :runtime-unintern
    :no-ignore-errors
    :error-without-custom-condition
    :missing-docstring
    :missing-package-docstring
    :missing-variable-docstring
    :missing-struct-docstring

    ;; Coalton rules
    :coalton-missing-declare
    :coalton-missing-to-boolean

    ;; Package rules
    :package-entry

    ;; Suppression rules
    :stale-suppression

    ;; Metric rules
    :function-length
    :cyclomatic-complexity
    :comment-ratio))

(defun print-list-rules ()
  (dolist (name *list-rule-names*)
    (format t "~A~%" (string-downcase name))))

(defun resolve-configuration (path preset cli-rules first-file)
  (let ((config-path (or path (config:find-config-file first-file)))
        (options (list :preset-override preset
                       :enable-rules (getf cli-rules :enable-rules)
                       :disable-rules (getf cli-rules :disable-rules))))
    (cond
      (config-path (apply #'config:load-config config-path options))
      ((or (null preset) (registry:built-in-preset-p preset))
       (apply #'config:resolve-config options))
      (t
       (error 'errors:invalid-preset :option "--preset" :value (string-downcase preset)
              :expected (format nil "Not a built-in preset and no .mallet.lisp was found.~%~
                                    Define preset :~A in .mallet.lisp or use a built-in preset: ~{~A~^, ~}"
                                (string-downcase preset)
                                (mapcar #'string-downcase (registry:built-in-preset-names))))))))

;; mallet:suppress :runtime-intern -- Diagnostic rule names are returned as keywords by the public API.
(defun rule-keyword (name)
  (intern (string-upcase name) :keyword))

(defun file-lint-rules (file config)
  (let ((metadata (make-hash-table :test #'equal)))
    (values
     (loop for definition in (config:get-rules-for-file config file)
           for name = (rule:rule-name definition)
           for severity = (rule:rule-severity definition)
           do (setf (gethash name metadata) (cons severity (rule:rule-category definition)))
           collect (if (typep severity 'rule:rule-severity)
                       definition
                       (rule:with-rule-severity definition :info)))
     metadata)))

(defun convert-diagnostic (diagnostic file text metadata)
  (let* ((name (rule:diagnostic-rule-name diagnostic))
         (attributes (gethash name metadata)))
    (multiple-value-bind (line column)
        (rule:diagnostic-location diagnostic text)
      (make-instance 'violation:violation
                     :rule (rule-keyword name)
                     :file file :line line :column (1+ column)
                     :severity (if (and attributes (not (typep (car attributes) 'rule:rule-severity)))
                                   (car attributes)
                                   (rule:diagnostic-severity diagnostic))
                     :category (cdr attributes)
                     :message (rule:diagnostic-message diagnostic)
                     :fix (first (rule:diagnostic-edits diagnostic))))))

(defun report-unread-code (file problems unchecked text)
  "Write to stderr each place in TEXT that was left unchecked: what the reader
could not read, and the forms at UNCHECKED."
  (let ((source (source:make-source text)))
    (dolist (start (sort (remove-duplicates
                          (append (loop for problem in problems
                                        when (eq :unread (reader:read-problem-effect problem))
                                          collect (reader:read-problem-start problem))
                                  unchecked))
                         #'<))
      (multiple-value-bind (line column) (source:offset-line-column source start)
        (format *error-output* "~&~A:~D:~D: Mallet did not check this code~%"
                (namestring file) line (1+ column))))))

(defun config-syntax (config)
  "A function giving the reader syntaxes that CONFIG puts in force for a file."
  (lambda (file)
    (config:get-syntax-for-file config (merge-pathnames file (uiop:getcwd)))))

(defun lint-file (file config indexes)
  "Return FILE's violations, its reader problems, its contents and where the
forms start that a guarded package form leaves unchecked."
  (multiple-value-bind (contents failure) (read-lisp-file-string file)
    (if failure
        (list (make-file-read-error-violation file failure))
        (let ((source-file (merge-pathnames (merge-pathnames file) (uiop:getcwd))))
          (multiple-value-bind (rules metadata) (file-lint-rules source-file config)
            (let ((path (uiop:native-namestring source-file))
                  (text (source:make-source contents)))
              (multiple-value-bind (diagnostics count suppressions problems tree unchecked)
                  (dev-lint:lint-project-source contents path source-file rules indexes
                                                (config-syntax config))
                (declare (ignore count suppressions tree))
                (values (sort-violations-for-output
                         (mapcar (lambda (diagnostic)
                                   (convert-diagnostic diagnostic file text metadata))
                                 diagnostics))
                        problems
                        contents
                        unchecked))))))))

(defun run-lint-files (paths format config threshold verbose)
  (let ((indexes (make-hash-table :test #'equal))
        (counts nil)
        (first-file t))
    (when (eq format :json)
      (formatter:format-json-start))
    (dolist (file paths)
      (unless (config:file-ignored-p config file)
        (multiple-value-bind (violations problems text unchecked)
            (lint-file file config indexes)
          (multiple-value-setq (counts first-file)
            (format-normal-file format file violations counts first-file))
          (when (and verbose text)
            (report-unread-code file problems unchecked text)))))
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
  (labels ((expand (argument)
             (let ((path (uiop:parse-native-namestring argument)))
               (cond
                 ((uiop:directory-exists-p path) (expand-file-args (list argument)))
                 ((glob:glob-argument-p argument) (mapcan #'expand (glob-matches argument)))
                 (t
                  (unless (uiop:probe-file* path :truename nil)
                    (error 'errors:file-not-found :path argument))
                  (list path))))))
    (remove-duplicates
     (mapcar #'fix-path (sort-pathnames (mapcan #'expand arguments)))
     :test #'equal :from-end t)))

(defun init-path-arguments (arguments)
  "ARGUMENTS with each glob replaced by what it matches, to place the written config."
  (loop for argument in arguments
        if (glob:glob-argument-p argument)
          append (multiple-value-bind (sources matches) (glob-matches argument)
                   (or sources matches))
        else
          collect argument))

(defstruct fix-input
  path text failure rules writer-rules metadata diagnostics problems)

(defun read-fix-text (path)
  (handler-case
      (let ((status (platform:file-status path :follow-links-p nil)))
        (cond
          ((not (platform:status-regular-p status))
           (values nil "Source path is not a regular file"))
          ((not (platform:status-readable-p status))
           (values nil "Source file has no read permission"))
          (t (platform:read-file-text path))))
    ((or file-error stream-error platform:system-error) (condition)
      (values nil condition))))

(defun prepare-fix-input (path config indexes)
  (multiple-value-bind (rules metadata) (file-lint-rules path config)
    (multiple-value-bind (text failure) (read-fix-text path)
      (multiple-value-bind (diagnostics count suppressions problems)
          (when text
            (dev-lint:lint-project-source text (uiop:native-namestring path) path rules indexes
                                          (config-syntax config)))
        (declare (ignore count suppressions))
        (make-fix-input :path path :text text :failure failure
                        :rules rules :writer-rules rules :metadata metadata
                        :diagnostics diagnostics :problems problems)))))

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

(defun apply-cli-fixes (inputs dry-run syntax-for)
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
    (dolist (result (fix-files:fix-file-groups (nreverse groups) :preview-texts preview-texts
                                                                  :syntax-for syntax-for))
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

(defun unread-only-p (status detail)
  "True when a file was left unfixed only because some of its code was not read."
  (and (eq status :read-error)
       (consp detail)
       (every (lambda (problem) (eq :unread (reader:read-problem-effect problem))) detail)))

(defun report-fix-result (input status remaining detail text edit-rounds)
  (let ((path (fix-input-path input))
        (metadata (fix-input-metadata input))
        (original (fix-input-text input)))
    (when (and (member status '(:read-error :write-error :unstable))
               (not (unread-only-p status detail)))
      (format *error-output* "Error: Could not ~A ~A: ~A.~%"
              (case status (:read-error "read") (:write-error "write") (otherwise "fix"))
              (namestring path)
              (if (consp detail) "Source has reader problems" detail)))
    (when (and (unread-only-p status detail) (some #'rule:diagnostic-edits remaining))
      (format *error-output* "~&~A: not fixed, because Mallet could not read all of it ~
                              (--verbose shows where).~%"
              (namestring path)))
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
                                 (sort-violations-for-output (append fixed unfixed))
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

(defun cli-fix-result (result input indexes syntax-for)
  (let* ((status (fix-files:fix-result-status result))
         (path (fix-input-path input))
         (text (fix-files:fix-result-text result))
         (diagnostics
           (cond
             ((eq (fix-input-rules input) (fix-input-writer-rules input))
              (fix-files:fix-result-diagnostics result))
             (text (dev-lint:lint-project-source text (uiop:native-namestring path) path
                                                 (fix-input-rules input) indexes
                                                 syntax-for))
             (t (fix-input-diagnostics input)))))
    (values status diagnostics (fix-files:fix-result-detail result) text
            (fix-files:fix-result-edit-rounds result))))

(defun run-fix-files (paths config threshold dry-run verbose)
  (let* ((indexes (make-hash-table :test #'equal))
         (inputs (loop for path in paths
                       unless (config:file-ignored-p config path)
                         collect (prepare-fix-input path config indexes)))
         (results (progn
                    (protect-package-fixes inputs)
                    (apply-cli-fixes inputs dry-run (config-syntax config))))
         (fixed 0)
         (unfixed nil)
         (write-failed nil))
    (dolist (input inputs)
      (let ((result (gethash (fix-input-path input) results)))
        (multiple-value-bind (status diagnostics detail text edit-rounds)
            (if result
                (cli-fix-result result input indexes (config-syntax config))
                (values :read-error nil (fix-input-failure input)))
          (when (member status '(:write-error :unstable)) (setf write-failed t))
          (multiple-value-bind (count findings)
              (report-fix-result input status diagnostics detail text edit-rounds)
            (incf fixed count)
            (setf unfixed (nconc unfixed findings))))
        (when (and verbose (fix-input-text input))
          (let ((path (fix-input-path input))
                (text (fix-input-text input))
                (syntax-for (config-syntax config)))
            (multiple-value-bind (diagnostics count suppressions problems tree unchecked)
                (dev-lint:lint-project-source text (uiop:native-namestring path) path
                                              (fix-input-rules input) indexes syntax-for)
              (declare (ignore diagnostics count suppressions problems))
              ;; Lint reads nothing for text rules alone, but --fix did read the file.
              (report-unread-code path
                                  (if tree
                                      (fix-input-problems input)
                                      (nth-value 1 (reader:read-source
                                                    text :syntax (funcall syntax-for path))))
                                  unchecked text))))))
    (print-fix-summary fixed unfixed dry-run)
    (multiple-value-bind (errors warnings any) (track-violation-severity unfixed)
      (cond
        (write-failed 2)
        ((should-fail-p threshold errors warnings any) 1)
        (t 0)))))

(defun collect-init-violations (files preset)
  (let ((config (config:resolve-config :preset-override preset))
        (indexes (make-hash-table :test #'equal)))
    (loop for file in files
          append (lint-file file config indexes))))

(defun run-command (arguments)
  (multiple-value-bind (format config-path preset debug no-color fix-mode cli-rules fail-on init-p
                        force-p files list-p verbose)
      (parse-args arguments)
    (setf *debug-mode* (or debug *debug-mode*)
          formatter:*no-color* no-color
          project:*reported-limit-roots* (make-hash-table :test #'equal))
    ;; Before any path is expanded or config read.
    (unless list-p
      (when init-p (platform:require-write-support "--init"))
      (when fix-mode (platform:require-write-support (format nil "--~(~A~)" fix-mode))))
    (cond
      (list-p (print-list-rules) 0)
      (init-p
       (warn-init-ignored-flags config-path cli-rules fix-mode)
       (init:run-init (init-path-arguments files) (expand-file-args files)
                             :preset (or preset :default) :force force-p
                             :collect-violations #'collect-init-violations))
      ((null files) (print-help) 0)
      (t
       (let ((paths (if fix-mode (expand-fix-paths files) (expand-file-args files))))
         (let ((config (resolve-configuration config-path preset cli-rules (first paths))))
           (if fix-mode
               (run-fix-files paths config fail-on (eq fix-mode :fix-dry-run) verbose)
               (run-lint-files paths format config fail-on verbose))))))))

(defun main ()
  "Lint the command-line arguments and exit with the resulting status."
  (let ((arguments (uiop:command-line-arguments))
        (*debug-mode* *debug-mode*)
        (formatter:*no-color* nil)
        (project:*reported-limit-roots* nil))
    (when (and (not (eq uiop:*image-dumped-p* :executable))
               (equal (first arguments) "--"))
      (pop arguments))
    (uiop:quit
     (handler-case (run-command arguments)
       (config:config-error (condition)
         (format *error-output* "Error: ~A~%" condition)
         3)
       ((or errors:cli-error rule:rule-error platform:unsupported-lisp) (condition)
         (format *error-output* "Error: ~A~%" condition)
         3)
       (platform:interrupt ()
         (format *error-output* "~&Interrupted.~%")
         130)
       (error (condition)
         (format *error-output* "Fatal error: ~A~%" condition)
         (when *debug-mode*
           (uiop:print-condition-backtrace condition))
         2)))))
