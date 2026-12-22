(defpackage #:mallet/spec/fix-plan
  (:use #:cl #:rove)
  (:local-nicknames (#:files #:mallet/core/app/fix-files)
                    (#:plan #:mallet/core/app/fix-plan)
                    (#:lint #:mallet/core/engine/lint)
                    (#:rule #:mallet/core/rule/rule)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia))
  (:import-from #:mallet/spec/file-cases #:do-file-cases)
  (:import-from #:mallet/spec/expected-diff #:check-fixture-differences))
(in-package #:mallet/spec/fix-plan)

(defun apply-round (source diagnostics limit &optional lookup run-trees)
  (plan:apply-fixes source diagnostics :line-length limit :shape-lookup lookup :run-trees run-trees))

(deftest template-fix-layout
  (let ((directory (asdf:system-relative-pathname "mallet/spec" "spec/fix-plan/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (flet ((sidecar (type)
               (uiop:read-file-string (make-pathname :type type :defaults file))))
        (destructuring-bind (limit &optional hints other-sources) (read-from-string (sidecar "options"))
          (let* ((rules (rule:read-rules (sidecar "rules")))
                 (source (uiop:read-file-string file))
                 (diagnostics (lint:lint source "fixture.lisp" rules))
                 (lookup (when hints
                           (lambda (name) (cdr (assoc name hints :test #'equal)))))
                 (fixed (apply-round source diagnostics limit lookup (mapcar #'reader:read-source
                                                                             other-sources))))
            (ok diagnostics)
            (ok (string= fixed (sidecar "expected")))))))))

(deftest final-edits-and-rounds
  (let ((source (format nil "  (foo)~%    (bar)~%"))
        (diagnostic (rule:make-diagnostic
                     :edits (list (rule:make-edit :start 2 :end 7 :replacement "(x    y)")
                                  (rule:make-edit :start 12 :end 17 :replacement "")))))
    (ok (string= (apply-round source (list diagnostic) 3)
                 (format nil "  (x    y)~%    ~%"))))
  (let ((source (format nil "foo~C~%" #\Return))
        (diagnostic (rule:make-diagnostic
                     :edits (list (rule:make-edit :start 0 :end 4 :replacement "bar")))))
    (ok (string= (format nil "bar~C~%" #\Return)
                 (plan:apply-fixes source (list diagnostic)))))
  (let* ((rules (rule:read-rules "(define-rule unwrap (:match (cl:progn ?x)) (:message \"unwrap\") (:severity :info) (:fix ?x))"))
         (source "(progn (progn (work)))")
         (first (apply-round source (lint:lint source "fixture.lisp" rules) 100))
         (second (apply-round first (lint:lint first "fixture.lisp" rules) 100)))
    (ok (string= first "(progn (work))"))
    (ok (string= second "(work)"))
    (ok (string= second (apply-round second (lint:lint second "fixture.lisp" rules) 100)))))

(deftest declared-layout
  (let ((shapes::*declared-layouts* (make-hash-table :test #'equal)))
    (dolist (spec (list '(&rest 4) '(&whole 4) '(&lambda) '((4) &body) #'identity
                        '(4 &body 2)))
      (ok (signals (shapes:define-form-shape "ALEXANDRIA" "WHEN-LET" spec :per-body))))
    (shapes:define-form-shape "ALEXANDRIA" "WHEN-LET" '(7 &body) :per-body)
    (shapes:define-form-shape "DEMO" "CHOOSE" 1 :per-clause)
    (let* ((source (format nil "(cl:defmacro alexandria:when-let (&body body) body)~%(progn~%  1)~%"))
           (rules (rule:read-rules "(define-rule probe (:match (cl:progn ?x))
                 (:message \"probe\") (:severity :info)
                 (:fix (progn (alexandria:when-let ;; binding
                                 ready ?x)
                              (demo:choose key (one 1) (two 2)))))"))
           (diagnostics (lint:lint source "fixture.lisp" rules)))
      (ok (string= (apply-round source diagnostics 22)
                   (format nil "(cl:defmacro alexandria:when-let (&body body) body)~%~
                                (progn~%  (alexandria:when-let ;; binding~%         ready~%    1)~%~
                                ~A~%    (one 1)~%    (two 2)))~%" "  (demo:choose key"))))))

(deftest replacement-token-boundaries
  (let ((rules (rule:read-rules "(define-rule unwrap (:match (cl:progn ?x))
                 (:message \"unwrap\") (:severity :info) (:fix ?x))")))
    (dolist (pair '(("(list a(progn b)c)" "(list a b c)")
                    ("(list a(progn b) c)" "(list a b c)")
                    ("(list a (progn b)c)" "(list a b c)")
                    ("(list (progn b))" "(list b)")
                    ("(list a\\)(progn b)c)" "(list a\\) b c)")
                    ("(list a(progn b\\))c)" "(list a b\\) c)")))
      (destructuring-bind (source expected) pair
        (ok (string= expected (plan:apply-fixes source (lint:lint source "fixture.lisp" rules))))))))

(defun write-source (file text)
  (with-open-file (stream file :direction :output :if-exists :supersede
                                :external-format :utf-8)
    (write-string text stream)))

(defmacro with-fix-directory ((directory) &body body)
  `(let ((,directory (truename (uiop:ensure-directory-pathname (uiop:getenv "MALLET_CORPUS_TEST_DIR")))))
     (write-source (merge-pathnames "qlfile" ,directory) "")
     ,@body))

(deftest file-fix-safety
  (with-fix-directory (directory)
    (let ((rules (append (rule:read-rules "(define-rule unwrap (:match (cl:progn ?x))
                                          (:message \"unwrap\") (:severity :info) (:fix ?x))")
                         (mallet/core/rules/preset:preset-rules :all)))
          (file (merge-pathnames "fix-safety.lisp" directory))
          (link (merge-pathnames "fix-link.lisp" directory)))
      (dolist (case (list (list "(progn (progn (work)))" (format nil "(work)~%"))
                          (list (format nil "(progn ; keep~% (work))~%")
                                (format nil "(progn ; keep~% (work))~%"))
                          (list (format nil "(progn #+foo (work))~%")
                                (format nil "(progn #+foo (work))~%"))
                          (list (format nil "(progn (work)) ~C~%" #\Return)
                                (format nil "(work) ~C~%" #\Return))
                          (list (format nil "(progn (work))~C~%" #\Tab)
                                (format nil "(work)~%"))
                          (list "(progn (work \"日本語\"))" (format nil "(work \"日本語\")~%"))
                          (list "(progn (work)" "(progn (work)")))
        (destructuring-bind (input expected) case
          (testing input
            (write-source file input)
            (sb-posix:chmod file #o640)
            (let ((results (files:fix-files (list file file (merge-pathnames "./fix-safety.lisp" directory)) rules)))
              (ok (= 1 (length results))))
            (ok (string= expected (uiop:read-file-string file :external-format :utf-8)))
            (ok (= #o640 (logand #o7777 (sb-posix:stat-mode (sb-posix:stat file)))))
            (files:fix-files (list file) rules)
            (ok (string= expected (uiop:read-file-string file :external-format :utf-8))))))
      (let ((source "(progn (work))"))
        (write-source file source)
        (sb-posix:symlink (namestring file) (namestring link))
        (ok (eq :read-error (files:fix-result-status (first (files:fix-files (list link) rules)))))
        (ok (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat link))))
        (ok (string= source (uiop:read-file-string file)))
        (sb-posix:chmod file #o400)
        (ok (eq :write-error (files:fix-result-status (first (files:fix-files (list file) rules)))))
        (ok (string= source (uiop:read-file-string file)))
        (sb-posix:chmod file 0)
        (unwind-protect
             (ok (eq :read-error (files:fix-result-status (first (files:fix-files (list file) rules)))))
          (sb-posix:chmod file #o600))
        (ok (string= source (uiop:read-file-string file)))))))

(defun source-tokens (source)
  (multiple-value-bind (tree problems) (reader:read-source source)
    (labels ((leaves (node)
               (cond
                 ((node:node-children node) (mapcan #'leaves (node:node-children node)))
                 ((not (eq :root (node:node-kind node))) (list node)))))
      (let ((nodes (sort (append (leaves tree) (copy-list (node:tree-comments tree)))
                         #'< :key #'node:node-start)))
        (values (loop with offset = 0
                      for node in (append nodes (list nil))
                      for start = (if node (node:node-start node) (length source))
                      when (<= offset start)
                        append (loop for i from offset below start
                                     unless (trivia:whitespace-p (char source i))
                                       collect (string (char source i)))
                      when (and node (<= offset start))
                        collect (node:node-text node)
                        and do (setf offset (node:node-end node)))
                problems)))))

(defun source-without-findings (source diagnostics name &optional kept-entries)
  (with-output-to-string (output)
    (loop with offset = 0
          for finding in diagnostics
          when (and (string= name (rule:diagnostic-rule-name finding))
                    (rule:diagnostic-edits finding)
                    (not (some (lambda (edit)
                                 (member (first (rule:edit-package-entry edit)) kept-entries
                                         :test #'equalp))
                               (rule:diagnostic-edits finding))))
            do (write-string source output :start offset :end (rule:diagnostic-start finding))
               (setf offset (rule:diagnostic-end finding))
          finally (write-string source output :start offset))))

(defun retains-source-tokens-p (tokens source)
  (loop with offset = 0
        for token in tokens
        for start = (search token source :start2 offset)
        always start
        do (setf offset (+ start (length token)))))

(defun check-fix-damage-difference (source diagnostics name old new &optional kept-entries)
  (multiple-value-bind (all-removed problems)
      (source-tokens (source-without-findings source diagnostics name))
    (and (null problems)
         (not (retains-source-tokens-p all-removed old))
         (multiple-value-bind (expected expected-problems)
             (source-tokens (source-without-findings source diagnostics name kept-entries))
           (multiple-value-bind (actual actual-problems) (source-tokens new)
             (and (null expected-problems) (null actual-problems) (equal expected actual)))))))

(deftest file-fix-fixtures
  (with-fix-directory (directory)
    (let* ((root (asdf:system-source-directory "mallet/spec"))
           (rules (mallet/core/rules/preset:preset-rules :all))
           (baseline (merge-pathnames "spec/fix-baseline/" root))
           (expected-directory (merge-pathnames "spec/fix-apply/" root))
           (differences nil))
      (dolist (file (append (directory (merge-pathnames "tests/fixtures/fix/*.lisp" root))
                            (loop for type in '("lisp" "asd" "ct")
                                  append (directory (merge-pathnames
                                                     (format nil "tests/fixtures/violations/*.~A" type)
                                                     root)))))
        (let* ((expected-name (make-pathname :name (pathname-name file) :type "expected"))
               (previous-file (merge-pathnames expected-name baseline))
               (expected-file (merge-pathnames expected-name expected-directory))
               (fixture-directory (merge-pathnames (format nil "~A/" (file-namestring file)) directory))
               (new (merge-pathnames (file-namestring file) fixture-directory))
               (source (uiop:read-file-string file))
               (diagnostics (lint:lint source (file-namestring file) rules))
               (fixable-p (some #'rule:diagnostic-edits diagnostics)))
          (when (or (probe-file previous-file) fixable-p)
            (testing (file-namestring file)
              (ok (probe-file previous-file))
              (ensure-directories-exist new)
              (write-source (merge-pathnames "qlfile" fixture-directory) "")
              (write-source new source)
              (files:fix-files (list new) rules)
              (let* ((previous (uiop:read-file-string previous-file))
                     (expected (if (probe-file expected-file)
                                   (uiop:read-file-string expected-file)
                                   previous))
                     (actual (uiop:read-file-string new)))
                (unless (string= actual previous)
                  (let* ((name (pathname-name file))
                         (kept-entries (when (string= name "unused-local-nicknames") '("A")))
                         (classified (check-fix-damage-difference
                                      source diagnostics name previous actual kept-entries)))
                    (ok classified)
                    (when classified
                      (push (format nil "~A fix" (file-namestring file)) differences))))
                (ok (string= actual expected))
                (ok (null (nth-value 1 (reader:read-source actual))))
                (files:fix-files (list new) rules)
                (ok (string= actual (uiop:read-file-string new))))))))
      (ok (check-fixture-differences (nreverse differences) :fix)))))

(defun source-bytes (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun readable-source-p (path)
  (handler-case
      (null (nth-value 1 (reader:read-source (uiop:read-file-string path :external-format :utf-8))))
    (sb-int:stream-decoding-error () nil)))

(deftest violation-fixtures-remain-readable
  (with-fix-directory (directory)
    (let ((fixtures (asdf:system-relative-pathname "mallet/spec" "tests/fixtures/violations/"))
          (rules (mallet/core/rules/preset:preset-rules :all)))
      (dolist (file (directory (merge-pathnames "**/*.*" fixtures)))
        (testing (enough-namestring file fixtures)
          (let ((copy (merge-pathnames (enough-namestring file fixtures)
                                       (merge-pathnames "violation-fixes/" directory)))
                (readable (readable-source-p file)))
            (ensure-directories-exist copy)
            (uiop:copy-file file copy)
            (files:fix-files (list copy) rules)
            (if readable
                (ok (readable-source-p copy))
                (ok (equalp (source-bytes file) (source-bytes copy))))))))))

(deftest file-fix-layout
  (with-fix-directory (directory)
    (let* ((root (asdf:system-relative-pathname "mallet/spec" "spec/fix-plan/"))
           (rules (rule:read-rules (uiop:read-file-string (merge-pathnames "unsafe-comment.rules" root))))
           (safe (merge-pathnames "layout-safe.lisp" directory))
           (mixed (merge-pathnames "layout-mixed.lisp" directory))
           (refused (uiop:read-file-string (merge-pathnames "unsafe-comment.source" root)))
           (prefix (format nil ";; untouched~%~%"))
           (suffix (format nil "~%  (preserve   spacing)~%"))
           (input (format nil "(progn~%  (work))~%"))
           (expected (format nil "(work)~%")))
      (write-source safe (concatenate 'string prefix input suffix))
      (write-source mixed (concatenate 'string refused input suffix))
      (destructuring-bind (safe-result mixed-result) (files:fix-files (list safe mixed) rules)
        (ok (eq :fixed (files:fix-result-status safe-result)))
        (ok (eq :fixed (files:fix-result-status mixed-result)))
        (ok (null (files:fix-result-diagnostics safe-result)))
        (ok (equal '("probe") (mapcar #'rule:diagnostic-rule-name
                                     (files:fix-result-diagnostics mixed-result)))))
      (ok (string= (concatenate 'string prefix expected suffix) (uiop:read-file-string safe)))
      (ok (string= (concatenate 'string refused expected suffix) (uiop:read-file-string mixed))))))

(deftest file-fix-protected-text
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "fix-protected-text.lisp" directory))
          (rules (append (rule:read-rules "(define-rule drop (:match (cl:progn ?x))
                                           (:message \"drop\") (:severity :info) (:fix (work)))")
                         (mallet/core/rules/preset:preset-rules :all)))
          (source (format nil "(progn (list #+foo (item)))~%\"line  ~%~%~%~%tail\"~%")))
      (write-source file source)
      (let ((result (first (files:fix-files (list file) rules))))
        (ok (eq :unchanged (files:fix-result-status result)))
        (ok (find "drop" (files:fix-result-diagnostics result)
                  :key #'rule:diagnostic-rule-name :test #'equal))
        (ok (string= source (uiop:read-file-string file)))))))

(deftest file-fix-crlf-layout
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "fix-crlf-layout.lisp" directory))
          (rules (append (rule:read-rules "(define-rule wrap (:match (cl:progn ?x))
                                           (:message \"wrap\") (:severity :info) (:fix (when t ?x)))")
                         (mallet/core/rules/preset:find-built-in-rules :missing-final-newline)))
          (input (format nil "; header~C~%(progn~C~%  (work))" #\Return #\Return))
          (expected (format nil "; header~C~%(when t~C~%  (work))~C~%"
                            #\Return #\Return #\Return)))
      (write-source file input)
      (ok (eq :fixed (files:fix-result-status (first (files:fix-files (list file) rules)))))
      (ok (string= expected (uiop:read-file-string file)))
      (ok (eq :unchanged (files:fix-result-status (first (files:fix-files (list file) rules))))))))

(define-condition simulated-write-failure (stream-error) ())

(deftest file-fix-mid-write-failure
  (with-fix-directory (directory)
    (let* ((file (merge-pathnames "interrupted-write.lisp" directory))
           (source "(progn (work))")
           (rules (mallet/core/rules/preset:find-built-in-rules :missing-final-newline))
           (writer 'files::write-fixed-text)
           (original (symbol-function writer))
           (partial-write nil))
      (write-source file source)
      (unwind-protect
           (progn
             (setf (symbol-function writer)
                   (lambda (stream text)
                     (write-string text stream :end 5)
                     (finish-output stream)
                     (setf partial-write t)
                     (error 'simulated-write-failure :stream stream)))
             (let ((result (first (files:fix-files (list file) rules))))
               (ok partial-write)
               (ok (eq :write-error (files:fix-result-status result)))
               (ok (files:fix-result-detail result))
               (ok (files:fix-result-diagnostics result))))
        (setf (symbol-function writer) original))
      (ok (string= source (uiop:read-file-string file)))
      (ok (null (directory (merge-pathnames ".mallet-*" directory))))
      (ok (eq :fixed (files:fix-result-status (first (files:fix-files (list file) rules)))))
      (ok (eq :unchanged (files:fix-result-status (first (files:fix-files (list file) rules))))))))

(deftest file-fix-package-write-failure
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "definition.lisp" directory))
          (other (merge-pathnames "other.lisp" directory))
          (input (format nil "(defpackage #:probe (:use #:cl) (:import-from #:sb-ext #:gc))~%~
                               (in-package #:probe)~%(defun marker () nil)"))
          (other-input "(list :other)")
          (rules (mapcan #'mallet/core/rules/preset:find-built-in-rules
                         '(:missing-final-newline :unused-imported-symbols)))
          (writer (symbol-function 'files::write-fixed-text)))
      (write-source (merge-pathnames "qlfile" directory) "")
      (dolist (paths (list (list file) (list file other)))
        (write-source file input)
        (when (member other paths) (write-source other other-input))
        (let ((original (source-bytes file)))
          (unwind-protect
               (progn
                 (setf (symbol-function 'files::write-fixed-text)
                       (lambda (stream text)
                         (funcall writer stream text)
                         (when (and (search "#:probe" text) (not (search "#:gc" text)))
                           (error 'simulated-write-failure :stream stream))))
                 (let ((results (files:fix-files paths rules)))
                   (ok (eq :write-error (files:fix-result-status (first results))))
                   (when (member other paths)
                     (ok (eq :fixed (files:fix-result-status (second results))))
                     (ok (string= (format nil "~A~%" other-input) (uiop:read-file-string other))))))
            (setf (symbol-function 'files::write-fixed-text) writer))
          (ok (equalp original (source-bytes file)))
          (ok (null (directory (merge-pathnames ".mallet-*" directory))))))
      (ok (eq :fixed (files:fix-result-status (first (files:fix-files (list file) rules)))))
      (ok (eq :unchanged (files:fix-result-status (first (files:fix-files (list file) rules))))))))

(deftest file-fix-package-depends-on-successful-write
  (with-fix-directory (directory)
    (let ((definition (merge-pathnames "definition.lisp" directory))
          (consumer (merge-pathnames "consumer.lisp" directory))
          (writer (symbol-function 'files::write-fixed-text))
          (rules (append (rule:read-rules "(define-rule remove-use (:match (cl:identity ?x))
                                              (:message \"remove use\") (:severity :info) (:fix (list)))")
                         (mapcan #'mallet/core/rules/preset:find-built-in-rules
                                 '(:unused-imported-symbols :unused-local-nicknames)))))
      (write-source (merge-pathnames "qlfile" directory) "")
      (dolist (case '(("(:import-from #:sb-ext #:gc)" "gc")
                      ("(:local-nicknames (#:ext #:sb-ext))" "ext:gc")))
        (destructuring-bind (clause reference) case
          (let ((definition-text
                  (format nil "(defpackage #:probe (:use #:cl) ~A)~%~
                               (in-package #:probe)~%(defun marker () nil)~%" clause))
                (consumer-text
                  (format nil "(defpackage #:consumer (:use #:cl) (:import-from #:cl #:room))~%~
                               (in-package #:consumer)~%(in-package #:probe)~%(identity '~A)~%" reference))
                (groups (list (cons (rest rules) (list definition))
                              (cons rules (list consumer)))))
            (write-source definition definition-text)
            (write-source consumer consumer-text)
            (let ((original (source-bytes consumer)))
              (unwind-protect
                   (progn
                     (setf (symbol-function 'files::write-fixed-text)
                           (lambda (stream text)
                             (funcall writer stream text)
                             (when (and (search "#:consumer" text) (not (search "#:room" text)))
                               (error 'simulated-write-failure :stream stream))))
                     (destructuring-bind (def-result use-result)
                         (files:fix-file-groups groups)
                       (ok (eq :unchanged (files:fix-result-status def-result)))
                       (ok (eq :write-error (files:fix-result-status use-result)))))
                (setf (symbol-function 'files::write-fixed-text) writer))
              (ok (equalp original (source-bytes consumer))))
            (ok (string= definition-text (uiop:read-file-string definition)))
            (ok (null (directory (merge-pathnames ".mallet-*" directory))))
            (ok (every (lambda (result) (eq :fixed (files:fix-result-status result)))
                       (files:fix-file-groups groups)))
            (ok (every (lambda (result) (eq :unchanged (files:fix-result-status result)))
                       (files:fix-file-groups groups)))))))))

(deftest file-fix-layout-shapes
  (with-fix-directory (directory)
    (let* ((root (asdf:system-relative-pathname "mallet/spec" "spec/fix-plan/"))
           (use-file (merge-pathnames "macro-usage.lisp" directory))
           (rules (rule:read-rules (uiop:read-file-string (merge-pathnames "macro-layout.rules" root))))
           (options (uiop:read-file-form (merge-pathnames "macro-layout.options" root)))
           (definitions (third options))
           (macro-files (loop for definition in definitions
                              for index from 0
                              for file = (merge-pathnames (format nil "macro-~D.lisp" index) directory)
                              do (write-source file definition)
                              collect file)))
      (write-source use-file (uiop:read-file-string (merge-pathnames "macro-layout.source" root)))
      (let ((results (files:fix-files (cons use-file macro-files) rules :line-length (first options))))
        (ok (eq :fixed (files:fix-result-status (first results))))
        (ok (every (lambda (result) (eq :unchanged (files:fix-result-status result)))
                   (rest results)))
        (ok (equal definitions (mapcar #'uiop:read-file-string macro-files)))
        (ok (string= (uiop:read-file-string (merge-pathnames "macro-layout.expected" root))
                     (uiop:read-file-string use-file)))))))

(deftest file-fix-package-entry-uses
  (with-fix-directory (directory)
    (let* ((project (merge-pathnames "package-use/" directory))
           (file (merge-pathnames "definition.lisp" project))
           (other (merge-pathnames "consumers/use.lisp" project))
           (marker (merge-pathnames "qlfile" project)))
      (ensure-directories-exist other)
      (write-source marker "")
      (dolist (case '(("unused-imported-symbols" "(:import-from #:alexandria #:when-let)" "when-let")
                      ("unused-local-nicknames" "(:local-nicknames (#:a #:alexandria))" "a:when-let")))
        (destructuring-bind (name clause reference) case
          (let ((rules (mallet/core/rules/preset:find-built-in-rules name))
                (definition (format nil "(defpackage #:probe~%  (:use #:cl)~%  ~A)~%~
                                         (in-package #:probe)~%(defun marker () nil)~%" clause))
                (use (format nil "(in-package #:probe)~%(~A ((x nil)) x)~%" reference)))
            (dolist (paths (list (list file other) (list file)))
              (write-source file definition)
              (write-source other use)
              (let ((result (first (files:fix-files paths rules))))
                (ok (eq :unchanged (files:fix-result-status result)))
                (ok (equal (list name) (mapcar #'rule:diagnostic-rule-name
                                              (files:fix-result-diagnostics result))))
                (ok (string= definition (uiop:read-file-string file)))
                (ok (string= use (uiop:read-file-string other)))))
            (let ((input (concatenate 'string definition "; final comment"))
                  (with-newline (append rules (mallet/core/rules/preset:find-built-in-rules
                                               :missing-final-newline))))
              (write-source file input)
              (let ((result (first (files:fix-files (list file) with-newline))))
                (ok (eq :fixed (files:fix-result-status result)))
                (ok (equal (list name) (mapcar #'rule:diagnostic-rule-name
                                              (files:fix-result-diagnostics result))))
                (ok (string= (format nil "~A~%" input) (uiop:read-file-string file)))))
            (delete-file other)
            (dolist (form (append (mapcar (lambda (syntax) (format nil syntax reference))
                                         '("#(~A)" "#2A((~A))" "#S(probe :slot ~A)" "#.'~A"))
                                  (when (string= name "unused-imported-symbols")
                                    (list (format nil "(in-package #:cl-user)~%#(probe::when-let)")))))
              (write-source file definition)
              (write-source other (format nil "(in-package #:probe)~%~A~%" form))
              (let ((result (first (files:fix-files (list file) rules))))
                (ok (eq :unchanged (files:fix-result-status result)) form)
                (ok (equal (list name) (mapcar #'rule:diagnostic-rule-name
                                              (files:fix-result-diagnostics result))))
                (ok (string= definition (uiop:read-file-string file)))))
            (delete-file other)
            (write-source file definition)
            (ok (eq :fixed (files:fix-result-status (first (files:fix-files (list file) rules)))))))))))

(deftest file-fix-package-crlf
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "package-crlf.lisp" directory))
          (rules (mapcan #'mallet/core/rules/preset:find-built-in-rules
                         '(:unused-imported-symbols :unused-local-nicknames)))
          (crlf (format nil "~C~%" #\Return)))
      (dolist (case '(("(:import-from #:sb-ext #:posix-getenv" "    #:gc))" "(gc)"
                       "(:import-from #:sb-ext ")
                      ("(:local-nicknames (#:ext #:sb-ext)" "    (#:a #:alexandria)))" "(a:when-let)"
                       "(:local-nicknames ")))
        (destructuring-bind (before continuation use after) case
          (flet ((source (line)
                   (format nil "~{~A~A~}" (list "(defpackage #:crlf-probe (:use #:cl)" crlf
                                                (concatenate 'string "  " line) crlf
                                                continuation crlf "(in-package #:crlf-probe)" crlf
                                                use crlf))))
            (write-source file (source before))
            (ok (eq :fixed (files:fix-result-status (first (files:fix-files (list file) rules)))))
            (ok (string= (source after) (uiop:read-file-string file)))))))))

(deftest file-fix-invalid-utf8
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "invalid-utf8.lisp" directory))
          (rules (mallet/core/rules/preset:find-built-in-rules :missing-final-newline)))
      (with-open-file (stream file :direction :output :element-type '(unsigned-byte 8))
        (write-byte 255 stream))
      (ok (eq :read-error (files:fix-result-status (first (files:fix-files (list file) rules)))))
      (ok (equalp #(255) (source-bytes file))))))

(deftest file-fix-concurrent-source-change
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "concurrent-change.lisp" directory))
          (rules (mallet/core/rules/preset:find-built-in-rules :missing-final-newline))
          (input "(list :écriture #\\Tab)")
          (later " ; user's later edit"))
      (flet ((append-edit ()
               (with-open-file (stream file :direction :output :if-exists :append)
                 (write-string later stream))))
        (dolist (hook '(files::write-fixed-text files::read-text))
          (let ((original (symbol-function hook))
                (reads 0))
            (write-source file input)
            (unwind-protect
                 (progn
                   (setf (symbol-function hook)
                         (ecase hook
                           (files::write-fixed-text
                            (lambda (stream text)
                              (funcall original stream text)
                              (append-edit)))
                           (files::read-text
                            (lambda (path)
                              (let ((text (funcall original path)))
                                (when (= 2 (incf reads)) (append-edit))
                                text)))))
                   (ok (eq :write-error
                           (files:fix-result-status (first (files:fix-files (list file) rules))))))
              (setf (symbol-function hook) original))
            (ok (string= (concatenate 'string input later) (uiop:read-file-string file)))
            (ok (null (directory (merge-pathnames ".mallet-*" directory))))))))))

(deftest file-fix-temp-mode-mismatch
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "mode-mismatch.lisp" directory))
          (source "(list 1)")
          (rules (mallet/core/rules/preset:find-built-in-rules :missing-final-newline))
          (chmod (symbol-function 'sb-posix:chmod))
          (intervened nil))
      (write-source file source)
      (funcall chmod file #o641)
      (unwind-protect
          (sb-ext:without-package-locks
             (setf (symbol-function 'sb-posix:chmod)
                   (lambda (path mode)
                     (declare (ignore mode))
                     (setf intervened t)
                     (funcall chmod path #o600)))
             (ok (eq :write-error (files:fix-result-status (first (files:fix-files (list file) rules))))))
        (sb-ext:without-package-locks
          (setf (symbol-function 'sb-posix:chmod) chmod)))
      (ok intervened)
      (ok (string= source (uiop:read-file-string file)))
      (ok (= #o641 (logand #o7777 (sb-posix:stat-mode (sb-posix:stat file)))))
      (ok (null (directory (merge-pathnames ".mallet-*" directory)))))))

(deftest file-fix-package-uses-after-other-fixes
  (with-fix-directory (directory)
    (let* ((project (merge-pathnames "package-after-fixes/" directory))
           (definition (merge-pathnames "definition.lisp" project))
           (consumer (merge-pathnames "consumer.input" project))
           (source (format nil "(defpackage #:audit-stale (:use #:cl) (:import-from #:sb-ext #:gc))~%(in-package #:audit-stale)~%(defun anchor () nil)~%"))
           (rules (append
                   (rule:read-rules "(define-rule replace-marker (:match (cl:identity :audit-marker))
                                      (:message \"replace marker\") (:severity :info) (:fix (function gc)))")
                   (mallet/core/rules/preset:find-built-in-rules :unused-imported-symbols))))
      (ensure-directories-exist definition)
      (write-source (merge-pathnames "qlfile" project) "")
      (dolist (paths (list (list definition consumer) (list consumer definition)))
        (write-source definition source)
        (write-source consumer (format nil "(in-package #:audit-stale)~%(identity :audit-marker)~%"))
        (let ((result (find definition (files:fix-files paths rules)
                            :key #'files:fix-result-path :test #'equal)))
          (ok (eq :unchanged (files:fix-result-status result)))
          (ok (equal '("unused-imported-symbols")
                     (mapcar #'rule:diagnostic-rule-name (files:fix-result-diagnostics result)))))
        (ok (string= source (uiop:read-file-string definition)))
        (ok (string= (format nil "(in-package #:audit-stale)~%(function gc)~%")
                     (uiop:read-file-string consumer)))))))

(deftest file-fix-package-project-text
  (with-fix-directory (directory)
    (let* ((project (merge-pathnames "package-project-text/" directory))
           (file (merge-pathnames "definition.lisp" project))
           (import (format nil "(defpackage #:audit-alias (:use #:cl) (:import-from #:sb-ext #:gc))~%(in-package #:audit-alias)~%(defun anchor () nil)~%"))
           (nickname (format nil "(defpackage #:|Audit:odd| (:use #:cl) (:local-nicknames (#:ext #:sb-ext)))~%(in-package #:|Audit:odd|)~%(defun anchor () nil)~%")))
      (ensure-directories-exist file)
      (write-source (merge-pathnames "qlfile" project) "")
      (dolist (case '(("sub/use.lisp" :import "(defpackage #:down (:shadowing-import-from #:audit-alias \"GC\"))")
                      ("sub/use.lisp" :import "(defpackage #:down (:local-nicknames (#:short #:audit-alias))) 'short::gc")
                      ("sub/use.lisp" :nickname "(in-package #:|Audit:odd|) 'ext:gc")
                      (".private/use.lisp" :nickname "'ext:gc")
                      ("use.cl" :nickname "'ext:gc")
                      ("use.lsp" :nickname "#-unlikely #.(quote EXT)")
                      ("use.lsp" :nickname "(list #\\| #\\\\ 'ext:gc)")
                      ("use.asd" :nickname "(list #\\Ext)")
                      ("link.lisp" :nickname "\"Ext:gc\"")
                      ("use.lisp" :import :invalid)
                      ("use.lisp" :import :unreadable)
                      ("use.lisp" :import "; gcc~%#| #| GCD |# gc-old |#~%(list gcd \"gcd\")")))
        (destructuring-bind (relative kind use) case
          (let* ((other (merge-pathnames relative project))
                 (link-p (string= relative "link.lisp"))
                 (payload (if link-p (merge-pathnames "payload.txt" project) other))
                 (safe (and (stringp use) (char= #\; (char use 0))))
                 (name (ecase kind
                         (:import "unused-imported-symbols")
                         (:nickname "unused-local-nicknames")))
                 (source (ecase kind (:import import) (:nickname nickname)))
                 (rules (mallet/core/rules/preset:find-built-in-rules name)))
            (ensure-directories-exist payload)
            (write-source file source)
            (unwind-protect
                 (progn
                   (case use
                     (:invalid
                      (with-open-file (stream payload :direction :output :element-type '(unsigned-byte 8))
                        (write-byte 255 stream)))
                     (:unreadable
                      (write-source payload "")
                      (sb-posix:chmod payload 0))
                     (otherwise (write-source payload (format nil use))))
                   (when link-p (sb-posix:symlink (namestring payload) (namestring other)))
                   (let ((result (first (files:fix-files (list file) rules))))
                     (ok (eq (if safe :fixed :unchanged) (files:fix-result-status result)) relative)
                     (unless safe
                       (ok (equal (list name) (mapcar #'rule:diagnostic-rule-name
                                                     (files:fix-result-diagnostics result))))
                       (ok (string= source (uiop:read-file-string file))))))
              (when link-p (sb-posix:unlink other))
              (delete-file payload))))))))

(deftest file-fix-shared-local-nickname
  (with-fix-directory (directory)
    (let ((definition (merge-pathnames "definition.lisp" directory))
          (consumer (merge-pathnames "consumer.lisp" directory))
          (definition-text (format nil "(defpackage #:first (:local-nicknames (#:ext #:first-library)))~%(in-package #:first)~%(cl:list 1)~%"))
          (consumer-text (format nil "(defpackage #:second (:local-nicknames (#:ext #:second-library)))~%(in-package #:second)~%(ext:run)~%"))
          (rules (mallet/core/rules/preset:find-built-in-rules "unused-local-nicknames")))
      (write-source (merge-pathnames "qlfile" directory) "")
      (write-source definition definition-text)
      (write-source consumer consumer-text)
      (ok (equal '("unused-local-nicknames")
                 (mapcar #'rule:diagnostic-rule-name
                         (lint:lint definition-text (namestring definition) rules))))
      (let ((result (first (files:fix-files (list definition) rules))))
        (ok (eq :unchanged (files:fix-result-status result))))
      (ok (string= definition-text (uiop:read-file-string definition))))))

(deftest file-fix-package-skipped-directories
  (with-fix-directory (directory)
    (let* ((project (merge-pathnames "package-skipped/" directory))
           (file (merge-pathnames "definition.lisp" project))
           (source (format nil "(defpackage #:probe (:use #:cl) (:local-nicknames (#:al #:alexandria)))~%(in-package #:probe)~%(defun marker () nil)~%"))
           (use (format nil "(defun f (al) al)~%"))
           (rules (mallet/core/rules/preset:find-built-in-rules "unused-local-nicknames")))
      (ensure-directories-exist file)
      (write-source (merge-pathnames "qlfile" project) "")
      (loop for (relative text status) in (list (list ".qlot/dists/x/lib.lisp" use :fixed)
                                                (list ".claude/worktrees/b/definition.lisp" source :fixed)
                                                (list ".private/use.lisp" use :unchanged))
            do (let ((other (merge-pathnames relative project)))
                 (ensure-directories-exist other)
                 (write-source file source)
                 (write-source other text)
                 (ok (eq status (files:fix-result-status (first (files:fix-files (list file) rules))))
                     relative)
                 (ok (eq (eq status :unchanged) (string= source (uiop:read-file-string file))))
                 (ok (string= text (uiop:read-file-string other)))
                 (delete-file other))))))

(deftest fix-report-for-diagnostics-out-of-source-order
  (asdf:load-system "mallet/core-cli")
  (let* ((path (merge-pathnames "fixture.lisp" (uiop:getcwd)))
         (source (format nil "(progn~%  (work))~%(eval nil)~%(progn (work))~%(ignore-errors (work))~%"))
         (rules (rule:read-rules
                 "(define-rule unwrap (:match (cl:progn ?x))
                    (:message \"unwrap\") (:severity :info) (:fix ?x))
                  (define-rule report-eval (:match (cl:eval ?x))
                    (:message \"eval\") (:severity :warning))
                  (define-rule report-ignore (:match (cl:ignore-errors ?x))
                    (:message \"ignore\") (:severity :warning))"))
         (diagnostics (lint:lint source (namestring path) rules))
         (input (uiop:symbol-call :mallet/core/app/cli :make-fix-input
                                  :path path :text source :metadata (make-hash-table :test #'equal)
                                  :diagnostics (reverse diagnostics))))
    (multiple-value-bind (updated edits) (plan:apply-fixes source diagnostics)
      (let ((*standard-output* (make-broadcast-stream)))
        (multiple-value-bind (fixed unfixed)
            (uiop:symbol-call :mallet/core/app/cli :report-fix-result
                              input :fixed (lint:lint updated (namestring path) rules)
                              nil updated (list edits))
          (ok (= 2 fixed))
          (ok (equal '((:report-ignore 5) (:report-eval 3))
                     (mapcar (lambda (violation)
                               (list (mallet/core/app/violation:violation-rule violation)
                                     (mallet/core/app/violation:violation-line violation)))
                             unfixed))))))))

(deftest file-fix-shared-import-line
  (with-fix-directory (directory)
    (let ((file (merge-pathnames "import-line/imports.lisp" directory))
          (rules (mallet/core/rules/preset:find-built-in-rules "unused-imported-symbols")))
      (ensure-directories-exist file)
      (write-source (merge-pathnames "qlfile" (uiop:pathname-directory-pathname file)) "")
      (dolist (imports '("#:aa #:cc" "#:aa #:bb #:cc"))
        (testing imports
          (write-source file (format nil "(defpackage #:foo~%  (:use #:cl)~%  ~
                                          (:import-from #:bar ~A))~%(in-package #:foo)~%~
                                          (defun f () (cc))~%"
                                     imports))
          (files:fix-files (list file) rules)
          (let ((fixed (uiop:read-file-string file :external-format :utf-8)))
            (ok (null (nth-value 1 (reader:read-source fixed))))
            (ok (search "(:import-from #:bar #:cc))" fixed))
            (ok (search "(in-package #:foo)" fixed))))))))
