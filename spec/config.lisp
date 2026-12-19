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
     (:enable :missing-else :severity :error)
     (:enable :no-eval :severity :legacy)
     (:enable :runtime-intern :severity nil))"
   (lambda (path)
     (ok (equal '(("missing-else" :error) ("no-eval" :legacy) ("runtime-intern" nil))
                (rule-settings (config:load-config path) path))))))

(deftest path-config-precedence
  (call-with-config
   "(:mallet-config
     (:enable :missing-else :severity :error)
     (:enable :missing-else)
     (:disable :no-eval)
     (:for-paths (\"/src/special.lisp\") (:enable :no-eval :severity :info))
     (:for-paths (\"/src/\") (:enable :progn-in-conditional))
     (:enable :no-eval)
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
         (ok (equal '(("missing-else" :info) ("missing-else" :info) ("no-eval" :info))
                    (settings "src/special.lisp")))
         (let ((other (settings "src/other.lisp"))
               (progn-setting '("progn-in-conditional" :info)))
           (ok (member progn-setting other :test #'equal))
           (ok (equal '(("missing-else" :info) ("missing-else" :info))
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
                  ("(:mallet-config (:enable :no-eval :severity))" :missing-option-value :severity ":SEVERITY")
                  ("(:mallet-config (:extends :none))" :unsupported-extends :none ":NONE")
                  ("(:mallet-config (:for-paths () (:extends :none)))" :unsupported-extends :none ":NONE")
                  ("(:mallet-preset :default)" :unsupported-preset :mallet-preset ":mallet-preset")
                  ("" :missing-config-form nil nil)))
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
   "(:mallet-config (:enable :line-length :severity :warning :max 7 :max 9)
     (:for-paths (\"/check.lisp\") (:enable :line-length :max 50)))"
   (lambda (path)
     (let* ((config (config:load-config path))
            (rules (config:get-rules-for-file config path))
            (path-rules (config:get-rules-for-file config (merge-pathnames "check.lisp" path))))
       (ok (equal '(7) (mapcar (lambda (rule) (rule:rule-option rule :max)) rules)))
       (ok (equal '(50) (mapcar (lambda (rule) (rule:rule-option rule :max)) path-rules)))
       (ok (equal '(:warning) (mapcar #'rule:rule-severity rules)))
       (ok (equal '(:info) (mapcar #'rule:rule-severity path-rules)))))))

(deftest configured-docstring-severity
  (call-with-config
   "(:mallet-config
     (:enable :missing-docstring :severity :info :exported-only t)
     (:enable :missing-variable-docstring :severity :error :exported-only t)
     (:enable :missing-struct-docstring :exported-only t)
     (:set-severity :style :info))"
   (lambda (path)
     (ok (equal '(("missing-docstring" :warning)
                  ("missing-struct-docstring" :info)
                  ("missing-variable-docstring" :error))
                (rule-settings (config:load-config path) path))))))

(deftest config-disable-rule-names
  (call-with-config
   "(:mallet-config (:enable :no-eval)
      (:disable :|no-eval|) (:disable :|eval-usage|) (:disable :unknown-rule)
      (:for-paths (\"/check.lisp\") (:disable :eval-usage)))"
   (lambda (path)
     (let ((warnings nil))
       (handler-bind ((warning (lambda (condition)
                                 (push (princ-to-string condition) warnings)
                                 (muffle-warning condition))))
         (let ((config (config:load-config path)))
           (ok (equal '(("no-eval" :warning)) (rule-settings config path)))
           (ok (null (rule-settings config (merge-pathnames "check.lisp" path))))))
       (ok (= 1 (length warnings)))))))

(deftest legacy-config-initargs
  (dolist (source '("(:mallet-config (:enable :no-eval :enabled t))"
                    "(:mallet-config (:enable :no-eval :enabled nil))"))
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
       (format nil "(:mallet-config (:enable ~S ~A))" name options)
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
              (ok (null (config:discover-config file)))
              (with-open-file (out config-path :direction :output)
                (write-string "(:mallet-config (:enable :no-eval))" out))
              (ok (equal '(("no-eval" :warning))
                         (rule-settings (config:discover-config file) file)))
              (with-open-file (out nested-marker :direction :output)
                (terpri out))
              (ok (null (config:discover-config file))))
         (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))
