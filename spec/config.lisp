(defpackage #:mallet/spec/config
  (:use #:cl #:rove)
  (:local-nicknames (#:config #:mallet/core/app/config)
                    (#:rule #:mallet/rule)))
(in-package #:mallet/spec/config)

(defun call-with-config (text function)
  (uiop:with-temporary-file (:stream stream :pathname path :direction :output)
    (write-string text stream)
    (finish-output stream)
    (funcall function path)))

(defun rule-settings (config path)
  (sort (mapcar (lambda (rule)
                  (list (rule:rule-name rule) (rule:rule-severity rule)))
                (config:get-rules-for-file config path))
        #'string< :key #'prin1-to-string))

(deftest explicit-config-rules
  (call-with-config
   "(:mallet-config
     (:extends :none)
     (:enable :missing-else :severity :error)
     (:enable :no-eval :severity :info))"
   (lambda (path)
     (ok (equal '(("missing-else" :error) ("no-eval" :info))
                (rule-settings (config:load-config path) path)))))
  (dolist (severity '(":legacy" "nil"))
    (call-with-config
     (format nil "(:mallet-config (:extends :none) (:enable :no-eval :severity ~A))" severity)
     (lambda (path)
       (ok (eq :invalid-severity
               (handler-case (progn (config:load-config path) nil)
                 (config:config-error (condition) (config:config-error-reason condition))))
           severity)))))

(deftest path-config-precedence
  (call-with-config
   "(:mallet-config
     (:extends :none)
     (:enable :missing-else :severity :error)
     (:enable :missing-else)
     (:disable :no-eval)
     (:for-paths (\"/src/special.lisp\") (:enable :no-eval :severity :info))
     (:for-paths (\"/src/\") (:enable :progn-in-conditional))
     (:set-severity :style :warning)
     (:set-severity :style :info)
     (:set-severity :suspicious :error)
     (:ignore \"**/*-generated.lisp\")
     (:ignore \"/vendor/\"))"
   (lambda (path)
     (let ((config (config:load-config path)))
       (flet ((settings (file) (rule-settings config (merge-pathnames file path))))
         (ok (equal '(("missing-else" :error) ("missing-else" :warning))
                    (settings "other.lisp")))
         (ok (equal '(("missing-else" :error) ("missing-else" :warning) ("no-eval" :info))
                    (settings "src/special.lisp")))
         (let ((other (settings "src/other.lisp"))
               (progn-setting '("progn-in-conditional" :info)))
           (ok (member progn-setting other :test #'equal))
           (ok (equal '(("missing-else" :error) ("missing-else" :warning))
                      (remove progn-setting other :test #'equal)))))
       (ok (config:file-ignored-p config (merge-pathnames "vendor/nested/a.lisp" path)))
       (ok (not (config:file-ignored-p config (merge-pathnames "src/a-generated.lisp" path))))))))

(defun message-names-item-p (message item)
  (let* ((whitespace '(#\Space #\Tab #\Newline #\Return))
         (wrappers (append whitespace (coerce "()[]{}<>\"'`" 'list)))
         (trailing-punctuation (append wrappers '(#\. #\, #\; #\! #\?))))
    (loop with depth = 0
          with start = 0
          for end from 0 to (length message)
          for character = (when (< end (length message)) (char message end))
          when (and (zerop depth) (or (null character) (find character whitespace)))
            do (when (string-equal item
                                   (string-left-trim wrappers
                                                     (string-right-trim trailing-punctuation
                                                                        (subseq message start end))))
                 (return t))
               (setf start (1+ end))
          do (cond
               ((find character "([{<") (incf depth))
               ((and (plusp depth) (find character ")]}>")) (decf depth))))))

(deftest config-errors-name-offending-items
  (dolist (case '(("(:mallet-config (:preset :default))" :unknown-directive :preset ":PRESET")
                  ("(:mallet-config (:bad-directive))" :unknown-directive :bad-directive ":BAD-DIRECTIVE")
                  ("(:mallet-config (" :end-of-file nil nil)
                  ("(:mallet-config #.(error \"x\"))" :reader-error nil nil)
                  ("(:other-config)" :unknown-form :other-config ":OTHER-CONFIG")
                  ("(:mallet-config) (:mallet-config)" :duplicate-form :mallet-config ":mallet-config")
                  ("(:mallet-config (:ignore 17))" :invalid-pattern 17 "17")
                  ("(:mallet-config (:for-paths 17))" :invalid-pattern-list 17 "17")
                  ("(:mallet-config (:for-paths (17)))" :invalid-pattern 17 "17")
                  ("(:mallet-config (:set-severity :style :loud))" :invalid-severity :loud ":LOUD")
                  ("(:mallet-config (:set-severity :invented :info))" :invalid-category :invented ":INVENTED")
                  ("(:mallet-config (:enable :unknown-rule))" :unknown-rule :unknown-rule "UNKNOWN-RULE")
                  ("(:mallet-config (:enable :|no-eval|))" :unknown-rule :|no-eval| "no-eval")
                  ("(:mallet-config (:enable :|eval-usage|))" :unknown-rule :|eval-usage| "eval-usage")
                  ("(:mallet-config (:enable :line-length :allow-other-keys nil :unknown-option t))"
                   :unknown-option :unknown-option ":UNKNOWN-OPTION")
                  ("(:mallet-config (:enable :no-eval :unknown-option t))"
                   :unknown-option :unknown-option ":UNKNOWN-OPTION")
                  ("(:mallet-config (:enable :line-length :max :bad))" :invalid-option-value :max ":MAX")
                  ("(:mallet-config (:enable :no-eval :severity))" :missing-option-value :severity ":SEVERITY")))
    (destructuring-bind (source reason item rendered-item) case
      (call-with-config
       source
       (lambda (path)
         (handler-case
             (progn (config:load-config path) (ok nil source))
           (config:config-error (condition)
             (let* ((message (princ-to-string condition))
                    (path-text (namestring path))
                    (path-start (search path-text message)))
               (ok (eq reason (config:config-error-reason condition)) source)
               (ok (eql item (config:config-error-item condition)) source)
               (ok path-start source)
               (when rendered-item
                 (ok (and path-start
                          (message-names-item-p
                           (concatenate 'string (subseq message 0 path-start) "/"
                                        (subseq message (+ path-start (length path-text))))
                           rendered-item))
                     source))))))))))

(deftest configured-rule-options
  (call-with-config
   "(:mallet-config (:extends :none) (:enable :line-length :severity :warning :max 7 :max 9)
     (:for-paths (\"/check.lisp\") (:enable :line-length :max 50)))"
   (lambda (path)
     (let* ((config (config:load-config path))
            (rules (config:get-rules-for-file config path))
            (path-rules (config:get-rules-for-file config (merge-pathnames "check.lisp" path))))
       (ok (equal '(7) (mapcar (lambda (rule) (rule:rule-option rule :max)) rules)))
       (ok (equal '(50) (mapcar (lambda (rule) (rule:rule-option rule :max)) path-rules)))
       (ok (equal '(:warning) (mapcar #'rule:rule-severity rules)))
       (ok (equal '(:warning) (mapcar #'rule:rule-severity path-rules)))))))

(deftest configured-docstring-severity
  (call-with-config
   "(:mallet-config
     (:extends :none)
     (:enable :missing-docstring :severity :info :exported-only t)
     (:enable :missing-variable-docstring :severity :error :exported-only t)
     (:enable :missing-struct-docstring :exported-only t)
     (:set-severity :style :info))"
   (lambda (path)
     (ok (equal '(("missing-docstring" :info)
                  ("missing-struct-docstring" :info)
                  ("missing-variable-docstring" :error))
                (rule-settings (config:load-config path) path))))))

(deftest configured-docstring-warning
  (call-with-config
   "(:mallet-config
     (:extends :none)
     (:enable :missing-docstring :severity :warning)
     (:enable :missing-variable-docstring :severity :warning :exported-only t)
     (:enable :missing-struct-docstring :severity :warning :exported-only nil))"
   (lambda (path)
     (ok (equal '(("missing-docstring" :warning)
                  ("missing-struct-docstring" :warning)
                  ("missing-variable-docstring" :warning))
                (rule-settings (config:load-config path) path))))))

(deftest config-disable-rule-names
  (call-with-config
   "(:mallet-config (:extends :none) (:enable :no-eval)
      (:for-paths (\"/check.lisp\") (:disable :eval-usage)))"
   (lambda (path)
     (let ((warnings nil))
       (handler-bind ((warning (lambda (condition)
                                 (push (princ-to-string condition) warnings)
                                 (muffle-warning condition))))
         (let ((config (config:load-config path)))
           (ok (equal '(("no-eval" :warning)) (rule-settings config path)))
           (ok (null (rule-settings config (merge-pathnames "check.lisp" path))))))
       (ok (= 1 (length warnings))))))
  (dolist (name '(":|no-eval|" ":|eval-usage|" ":unknown-rule"))
    (call-with-config
     (format nil "(:mallet-config (:disable ~A))" name)
     (lambda (path)
       (ok (eq :unknown-rule
               (handler-case (progn (config:load-config path) nil)
                 (config:config-error (condition) (config:config-error-reason condition))))
           name)))))

(deftest legacy-config-initargs
  (dolist (source '("(:mallet-config (:extends :none) (:enable :no-eval :enabled t))"
                    "(:mallet-config (:extends :none) (:enable :no-eval :enabled nil))"))
    (call-with-config
     source
     (lambda (path)
       (ok (equal '(("no-eval" :warning)) (rule-settings (config:load-config path) path)))))))

(deftest rule-max-option
  (dolist (case '((:line-length ":max 0" 0)
                  (:consecutive-blank-lines ":max 0" 0)
                  (:line-length ":allow-other-keys t" 100)
                  (:line-length ":unknown-option t :allow-other-keys t :max 7 :allow-other-keys nil" 7)
                  (:line-length ":allow-other-keys nil :max 7" 7)))
    (destructuring-bind (name options expected) case
      (call-with-config
       (format nil "(:mallet-config (:extends :none) (:enable ~S ~A))" name options)
       (lambda (path)
         (ok (equal (list expected)
                    (mapcar (lambda (rule) (rule:rule-option rule :max))
                            (config:get-rules-for-file (config:load-config path) path)))
             options))))))

(deftest config-discovery
  (call-with-config
   ""
   (lambda (temporary-file)
     (let* ((root (merge-pathnames (format nil "~A-project/" (pathname-name temporary-file))
                                   (uiop:pathname-directory-pathname temporary-file)))
            (file (merge-pathnames "src/main.lisp" root))
            (config-path (merge-pathnames ".mallet.lisp" root))
            (root-marker (merge-pathnames "qlfile" root))
            (nested-marker (merge-pathnames "src/qlfile" root)))
       (unwind-protect
            (progn
              (ensure-directories-exist file)
              (with-open-file (out root-marker :direction :output)
                (terpri out))
              (ok (null (config:find-config-file file)))
              (with-open-file (out config-path :direction :output)
                (write-string "(:mallet-config (:enable :no-eval))" out))
              (ok (equal config-path (config:find-config-file file)))
              (with-open-file (out nested-marker :direction :output)
                (terpri out))
              (ok (null (config:find-config-file file))))
         (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(defun preset-option-names (name)
  (cond
    ((member name '("line-length" "consecutive-blank-lines" "function-length") :test #'equal)
     '(:max))
    ((equal name "cyclomatic-complexity") '(:max :variant))
    ((equal name "comment-ratio") '(:max :min-lines :include-docstrings))
    ((equal name "no-package-use") '(:allow))
    ((equal name "double-colon-access") '(:include-tests))
    ((member name '("missing-docstring" "missing-variable-docstring" "missing-struct-docstring")
             :test #'equal)
     '(:exported-only))))

(defun core-preset-settings (configuration path)
  (sort (remove-duplicates
         (loop for rule in (config:get-rules-for-file configuration path)
               for name = (rule:rule-name rule)
               collect (list name (rule:rule-severity rule)
                             (mapcar (lambda (option) (rule:rule-option rule option))
                                     (preset-option-names name))))
         :test #'equal)
        #'string< :key #'first))

(deftest preset-fixture-settings
  (let ((directory (asdf:system-relative-pathname "mallet/spec" "tests/fixtures/configs/"))
        (baseline (asdf:system-relative-pathname "mallet/spec" "spec/config-settings.expected")))
    (with-open-file (stream baseline)
      (let* ((*read-eval* nil)
             (cases (read stream)))
        (ok (equal (sort (mapcar #'file-namestring (uiop:directory-files directory)) #'string<)
                   (mapcar #'first cases)))
        (dolist (case cases)
          (let ((path (merge-pathnames (first case) directory)))
            (dolist (entry (rest case))
              (destructuring-bind (preset expected) entry
                (ok (equal expected (core-preset-settings
                                     (config:load-config path :preset-override preset) path))
                    (list path preset))))))))))

(deftest user-preset-errors
  (dolist (case '(("(:mallet-preset :a (:extends :b)) (:mallet-preset :b (:extends :a))
                   (:mallet-config (:extends :a))" :circular-preset)
                  ("(:mallet-config (:extends :missing))" :unknown-preset)
                  ("(:mallet-preset :x) (:mallet-preset :x)" :duplicate-preset)))
    (destructuring-bind (source expected) case
      (call-with-config
       source
       (lambda (path)
         (ok (eq expected
                 (handler-case (progn (config:load-config path) nil)
                   (config:config-error (condition) (config:config-error-reason condition))))))))))

(deftest preset-and-cli-precedence
  (call-with-config
   "(:mallet-preset :inherited (:enable :line-length :max 75))
    (:mallet-preset :selected (:enable :line-length :max 85)
                              (:enable :consecutive-blank-lines)
                              (:enable :constant-naming))
    (:mallet-config (:extends :inherited)
                    (:enable :line-length :max 95)
                    (:disable :constant-naming)
                    (:for-paths (\"/check.lisp\") (:enable :line-length :max 115)))"
   (lambda (path)
     (flet ((settings (&rest options)
              (core-preset-settings (apply #'config:load-config path options) path)))
       (ok (equal '(("line-length" :info (95))) (settings)))
       (let ((selected (settings :preset-override :selected)))
         (ok (equal '(("consecutive-blank-lines" :info (2)) ("line-length" :info (95)))
                    selected))
         (ok (equal '("line-length" :info (95)) (assoc "line-length" selected :test #'equal)))
         (ok (assoc "consecutive-blank-lines" selected :test #'equal))
         (ok (null (assoc "constant-naming" selected :test #'equal))))
       (let* ((file (merge-pathnames "check.lisp" path))
              (settings (core-preset-settings (config:load-config path :preset-override :selected)
                                              file)))
         (ok (equal '(("consecutive-blank-lines" :info (2)) ("line-length" :info (115)))
                    settings)))
       (ok (null (assoc "line-length"
                        (settings :preset-override :selected :disable-rules '(:line-length))
                        :test #'equal)))
       (ok (equal '("line-length" :info (105))
                  (assoc "line-length"
                         (settings :preset-override :selected :disable-rules '(:line-length)
                                   :enable-rules '((:line-length :max 105)))
                         :test #'equal)))))))

(deftest implicit-and-explicit-built-in-presets
  (call-with-config
   ""
   (lambda (path)
     (ok (equal (core-preset-settings (config:load-config path) path)
                (core-preset-settings (config:resolve-config :preset-override :default) path)))
     (dolist (preset '(:default :strict :all :none))
       (ok (equal (core-preset-settings (config:load-config path :preset-override preset) path)
                  (core-preset-settings (config:resolve-config :preset-override preset) path)))))))

(deftest preset-selection-before-config-overrides
  (call-with-config
   "(:mallet-preset :default (:extends :default) (:enable :line-length :max 75))
    (:mallet-preset :selected (:extends :default) (:enable :line-length :max 85))
    (:mallet-config (:extends :default))"
   (lambda (path)
     (dolist (case '((nil 75) (:selected 85)))
       (destructuring-bind (preset maximum) case
         (let ((new (core-preset-settings (config:load-config path :preset-override preset) path)))
           (ok (equal (list "line-length" :info (list maximum))
                      (assoc "line-length" new :test #'equal)))))))))

(deftest repeated-cli-enables
  (dolist (case '(("" (("line-length" :info (30)) ("line-length" :info (40))))
                  ("(:enable :line-length :max 10) (:enable :line-length :max 20)"
                   (("line-length" :info (30))))))
    (call-with-config
     (format nil "(:mallet-config (:extends :none) ~A)" (first case))
     (lambda (path)
       (let ((settings (config:load-config path :enable-rules '((:line-length :max 30)
                                                               (:line-length :max 40)))))
         (ok (equal (second case) (core-preset-settings settings path))))))))

(deftest repeated-cli-enables-preserve-severities
  (call-with-config
   "(:mallet-config (:extends :none)
      (:enable :line-length :max 17 :severity :warning)
      (:enable :line-length :max 19 :severity :error))"
   (lambda (path)
     (let ((settings (config:load-config path :enable-rules '((:line-length :max 29)
                                                             (:line-length :max 31)))))
       (ok (equal '(("line-length" :error (29)) ("line-length" :warning (29)))
                  (core-preset-settings settings path)))))))

(deftest unknown-preset-report
  (call-with-config
   "(:mallet-preset :y) (:mallet-preset :x (:extends :absent))
    (:mallet-config (:extends :x))"
   (lambda (path)
     (let ((message (handler-case (config:load-config path)
                      (config:config-error (condition) (princ-to-string condition)))))
       (ok (and (stringp message)
                (uiop:string-suffix-p message
                                      (format nil "Unknown preset: absent~%Available presets: y, x, default, strict, all, none"))))))))

(defun load-text (text &rest options)
  (let ((result nil))
    (call-with-config text
                      (lambda (path)
                        (let ((config (apply #'config:load-config path options)))
                          (setf result
                                (list (rule-settings config (merge-pathnames "other.lisp" path))
                                      (rule-settings config (merge-pathnames "check.lisp" path)))))))
    result))

(deftest config-without-extends-starts-from-default
  (dolist (case '(("" "")
                  ("" "(:disable :no-eval)")
                  ("" "(:for-paths (\"/check.lisp\") (:enable :line-length))")
                  ("(:mallet-preset :default (:enable :constant-naming))"
                   "(:for-paths (\"/check.lisp\") (:disable :no-eval))")))
    (destructuring-bind (presets directives) case
      (flet ((text (extends)
               (format nil "~A (:mallet-config ~A ~A)" presets extends directives)))
        (dolist (options '(() (:preset-override :strict) (:enable-rules ((:line-length :max 7)))))
          (ok (equal (apply #'load-text (text "(:extends :default)") options)
                     (apply #'load-text (text "") options))
              (list case options))))))
  (testing "the project's own :default preset is the start"
    (ok (equal '(("constant-naming") ("constant-naming"))
               (mapcar (lambda (settings) (mapcar #'first settings))
                       (load-text "(:mallet-preset :default (:enable :constant-naming))
                                   (:mallet-config)")))))
  (testing "(:extends :none) and a preset without :extends start empty"
    (ok (equal '(() ()) (load-text "(:mallet-config (:extends :none))")))
    (ok (equal '(() ())
               (load-text "(:mallet-preset :bare) (:mallet-config (:extends :bare))"))))
  (testing "a broken :default preset that is now used says what to write"
    (ok (search "(:extends :none)"
                (handler-case
                    (progn (load-text "(:mallet-preset :default (:extends :absent)) (:mallet-config)")
                           "")
                  (config:config-error (condition) (princ-to-string condition)))))))

(deftest init-without-preset-rules-writes-extends-none
  (ok (search "(:extends :none)"
              (uiop:symbol-call :mallet/core/app/init :generate-init-config-string nil :none))))

(deftest for-paths-set-severity
  (flet ((settings (directives &rest options)
           (apply #'load-text (format nil "(:mallet-config (:extends :none) ~A)" directives)
                  options)))
    (testing "over the severity the rule has otherwise, in those paths only"
      (ok (equal '((("no-eval" :warning)) (("no-eval" :error)))
                 (settings "(:enable :no-eval)
                            (:for-paths (\"/check.lisp\") (:set-severity :suspicious :error))")))
      (ok (equal '((("no-eval" :error)) (("no-eval" :info)))
                 (settings "(:enable :no-eval :severity :error)
                            (:set-severity :suspicious :warning)
                            (:for-paths (\"/check.lisp\") (:set-severity :suspicious :info))"))))
    (testing "the later of two in one :for-paths wins"
      (ok (equal '(("no-eval" :info))
                 (second (settings "(:enable :no-eval)
                                    (:for-paths (\"/check.lisp\")
                                      (:set-severity :suspicious :error)
                                      (:set-severity :suspicious :info))")))))
    (testing "not over a severity an :enable in the same :for-paths states"
      (ok (equal '(() (("no-eval" :error)))
                 (settings "(:for-paths (\"/check.lisp\")
                              (:set-severity :suspicious :info)
                              (:enable :no-eval :severity :error))"))))
    (testing "a rule the command line enables"
      (let ((directives "(:for-paths (\"/check.lisp\") (:set-severity :suspicious :error))"))
        (ok (equal '((("no-eval" :warning)) (("no-eval" :error)))
                   (settings directives :enable-rules '((:no-eval)))))
        (ok (equal '((("no-eval" :info)) (("no-eval" :info)))
                   (settings directives :enable-rules '((:no-eval :severity :info)))))
        (ok (equal '((("no-eval" :warning)) (("no-eval" :error)))
                   (settings "(:for-paths (\"/check.lisp\") (:disable :no-eval)
                                (:set-severity :suspicious :error))"
                             :preset-override :none :enable-rules '((:no-eval)))))))
    (testing "a rule the command line disables stays off"
      (ok (equal '(() ())
                 (settings "(:enable :no-eval)
                            (:for-paths (\"/check.lisp\") (:set-severity :suspicious :error))"
                           :disable-rules '(:no-eval)))))))

(deftest cli-overrides-config-disable
  (flet ((names (directives path &rest options)
           (let ((names nil))
             (call-with-config
              (format nil "(:mallet-config (:extends :default) ~A)" directives)
              (lambda (config-path)
                (let ((config (apply #'config:load-config config-path options)))
                  (setf names (mapcar #'first
                                      (rule-settings
                                       config (merge-pathnames path (uiop:pathname-directory-pathname
                                                                     config-path))))))))
             names)))
    (testing "--enable turns on a rule the config disables"
      (ok (member "unused-variables"
                  (names "(:disable :unused-variables)" "x.lisp"
                         :enable-rules '((:unused-variables)))
                  :test #'string=)))
    (testing "--disable reaches the files of a :for-paths block"
      (dolist (path '("x.lisp" "tests/x.lisp"))
        (ok (not (member "unused-variables"
                         (names "(:for-paths (\"tests\") (:disable :no-eval))" path
                                :disable-rules '(:unused-variables))
                         :test #'string=)))))))

(defun line-length-settings (text &rest options)
  "The (max severity) of each line-length rule for other.lisp and for check.lisp."
  (let ((result nil))
    (call-with-config
     text
     (lambda (path)
       (let ((config (apply #'config:load-config path options)))
         (setf result
               (loop for file in '("other.lisp" "check.lisp")
                     collect (loop for rule in (config:get-rules-for-file
                                                config (merge-pathnames file path))
                                   when (equal "line-length" (rule:rule-name rule))
                                     collect (list (rule:rule-option rule :max)
                                                   (rule:rule-severity rule))))))))
    result))

(deftest re-enabled-rule-keeps-settings
  (let ((presets "(:mallet-preset :a (:enable :line-length :max 5 :severity :error))
                  (:mallet-preset :off (:extends :a) (:disable :line-length))
                  (:mallet-preset :again (:extends :off) (:enable :line-length))"))
    (flet ((settings (directives &rest options)
             (apply #'line-length-settings
                    (format nil "~A (:mallet-config ~A)" presets directives)
                    options)))
      (testing "along the :extends chain and in :mallet-config"
        (dolist (directives '("(:extends :again)"
                              "(:extends :off) (:enable :line-length)"
                              "(:extends :a) (:enable :line-length)"))
          (ok (equal '(((5 :error)) ((5 :error))) (settings directives)) directives)))
      (testing "in :for-paths, after :mallet-config disabled it"
        (ok (equal '(() ((5 :error)))
                   (settings "(:extends :a) (:disable :line-length)
                              (:for-paths (\"/check.lisp\") (:enable :line-length))"))))
      (testing "in :for-paths, after a preset disabled it and :mallet-config did not name it"
        (ok (equal '(() ((5 :error)))
                   (settings "(:extends :off)
                              (:for-paths (\"/check.lisp\") (:enable :line-length))"))))
      (testing "what a later level states replaces that setting only"
        (ok (equal '(((5 :error)) ((9 :error)))
                   (settings "(:extends :a)
                              (:for-paths (\"/check.lisp\") (:enable :line-length :max 9))")))
        (ok (equal '(((5 :error)) ((5 :info)))
                   (settings "(:extends :a)
                              (:for-paths (\"/check.lisp\")
                                (:enable :line-length :severity :info))")))
        (ok (equal '(((5 :info)) ((5 :info)))
                   (settings "(:extends :a) (:set-severity :format :info)
                              (:for-paths (\"/check.lisp\") (:enable :line-length))")))
        (ok (equal '(((5 :error)) ((5 :warning)))
                   (settings "(:extends :a)
                              (:for-paths (\"/check.lisp\") (:set-severity :format :warning))"))))
      (testing ":set-severity of :mallet-config does not undo its :severity in :for-paths"
        (ok (equal '(((7 :error)) ((7 :error)))
                   (settings "(:enable :line-length :max 7 :severity :error)
                              (:set-severity :format :info)
                              (:for-paths (\"/check.lisp\"))"))))
      (testing "on the command line, after the config disabled it"
        (let ((directives "(:extends :a) (:disable :line-length)
                           (:for-paths (\"/check.lisp\") (:enable :line-length :max 9)
                             (:set-severity :format :warning))"))
          (ok (equal '(((5 :error)) ((9 :warning)))
                     (settings directives :enable-rules '((:line-length)))))
          (ok (equal '(((5 :info)) ((9 :info)))
                     (settings directives :enable-rules '((:line-length :severity :info)))))
          (ok (equal '(((3 :error)) ((3 :warning)))
                     (settings directives :enable-rules '((:line-length :max 3)))))))
      (testing "every setting the command line states, in one --enable or several"
        (ok (equal '(((9 :info)) ((9 :info)))
                   (settings "(:extends :a)"
                             :enable-rules '((:line-length :max 9)
                                             (:line-length :severity :info))))))
      (testing "on the command line, after :for-paths disabled it"
        (ok (equal '(((5 :error)) ((5 :error)))
                   (settings "(:extends :a)
                              (:for-paths (\"/check.lisp\") (:disable :line-length))"
                             :enable-rules '((:line-length)))))))))

(deftest for-paths-position
  (let ((others '("(:extends :a)" "(:enable :line-length :max 7)" "(:disable :no-eval)"
                  "(:set-severity :format :warning)" "(:ignore \"skipped.lisp\")")))
    (dolist (for-paths '("(:for-paths (\"/check.lisp\"))"
                         "(:for-paths (\"/check.lisp\") (:enable :line-length))"
                         "(:for-paths (\"/check.lisp\") (:enable :no-eval))"
                         "(:for-paths (\"/check.lisp\") (:disable :line-length))"))
      (dolist (options '(() (:enable-rules ((:line-length)))
                         (:preset-override :none :enable-rules ((:line-length) (:no-eval)))))
        (let ((results
                (loop for position from 0 to (length others)
                      collect (apply #'load-text
                                     (format nil "(:mallet-preset :a (:enable :no-eval))
                                                  (:mallet-config ~{~A ~}~A ~{~A ~})"
                                             (subseq others 0 position) for-paths
                                             (subseq others position))
                                     options))))
          (ok (every (lambda (result) (equal result (first results))) results)
              (list for-paths options)))))))

(defun config-failure (text)
  "The (reason message) of the config error TEXT causes, or NIL."
  (let ((failure nil))
    (call-with-config
     text
     (lambda (path)
       (handler-case (config:load-config path)
         (config:config-error (condition)
           (setf failure (list (config:config-error-reason condition)
                               (princ-to-string condition)))))))
    failure))

(deftest package-entry-config-mistakes
  (flet ((enable (packages)
           (format nil "(:mallet-config (:enable :package-entry :packages ~A))" packages)))
    (dolist (case '(("17" "(\"a/b/*\" :private :entry \"a/b\")")
                    ("(\"a/b/*\")" ":public :reason")
                    ("((\"a/b/*\" :closed))" ":private :entry")
                    ("((a/b :private :entry \"a/b\"))" ":private :entry")
                    ("((\"a/b/*\" :private :entry))" ":private :entry")
                    ("((\"a/b/*\" :private :entry \"a/b\" :other 1))" ":private :entry")
                    ("((\"a/b/*\" :private :entry \"a/b\" :entry \"a/b\"))" ":private :entry")
                    ("((\"a/b\" :private :entry \"a/b\"))" "/*")
                    ("((\"/*\" :public :reason \"r\"))" "/*")
                    ("((\"a/b/*\" :public :reason \"r\") (\"A/B/*\" :public :reason \"r\"))" "once")
                    ("((\"a/b/*\" :private))" ":entry \"a/b\"")
                    ("((\"a/b/*\" :public))" ":reason")
                    ("((\"a/b/*\" :public :reason \"\"))" ":reason")
                    ("((\"a/b/*\" :public :reason why))" ":reason")
                    ("((\"a/b/*\" :public :reason \"r\" :entry \"a/b\"))" "Remove :entry")
                    ("((\"a/b/*\" :private :entry \"a/b\" :reason \"r\"))" "Remove :reason")
                    ("((\"a/b/*\" :private :entry \"a/c\"))" "a/b or a package below it")
                    ("((\"a/b/*\" :private :entry \"a/b/*\"))" "a/b or a package below it")
                    ("((\"a/b/*\" :private :entry \"a/bc\"))" "a/b or a package below it")
                    ("((\"a/b/*\" :private :entry \"a/b/c/d\") (\"a/b/c/*\" :private :entry \"a/b/c\"))"
                     "\"a/b/c\"")))
      (destructuring-bind (packages expected) case
        (let ((failure (config-failure (enable packages))))
          (ok (and (eq :invalid-option-value (first failure)) (search expected (second failure)))
              (format nil "~A: ~S" packages failure)))))
    (dolist (packages '("()"
                        "((\"a/*\" :private :entry \"A\"))"
                        "((\"a/b/*\" :private :entry \"A/B/C\") (\"a/b/c/*\" :private :entry \"a/b/c\"))"
                        "((\"a/b/*\" :private :entry \"a/b/c/d\") (\"a/b/c/*\" :public :reason \"r\"))"))
      (ok (null (config-failure (enable packages))) packages))
    (dolist (text '("(:mallet-config (:enable :package-entry) (:enable :package-entry))"
                    "(:mallet-config (:for-paths (\"t\") (:enable :package-entry) (:enable :package-entry)))"
                    "(:mallet-preset :p (:enable :package-entry) (:enable :package-entry))"))
      (let ((failure (config-failure text)))
        (ok (and (eq :duplicate-directive (first failure))
                 (search "one (:enable :package-entry" (second failure)))
            (format nil "~A: ~S" text failure))))
    (ok (null (config-failure "(:mallet-preset :p (:enable :package-entry))
                               (:mallet-config (:extends :p) (:enable :package-entry)
                                (:for-paths (\"t\") (:enable :package-entry)))")))))

(deftest package-entry-for-paths
  (call-with-config
   "(:mallet-config (:extends :none)
     (:enable :package-entry :packages ((\"a/b/*\" :private :entry \"a/b\")))
     (:for-paths (\"/tests/\") (:disable :package-entry)))"
   (lambda (path)
     (let ((config (config:load-config path)))
       (ok (equal '(("package-entry" :error))
                  (rule-settings config (merge-pathnames "src/a.lisp" path))))
       (ok (null (rule-settings config (merge-pathnames "tests/a.lisp" path))))))))
