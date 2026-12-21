(defpackage #:mallet/spec/rules
  (:use #:cl #:rove)
  (:import-from #:mallet/core/rule/rule #:rule-name #:diagnostic-message)
  (:import-from #:mallet/core/rules/preset #:*built-in-rules*)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
  (:import-from #:mallet/spec/layer-check #:core-files #:form-operator #:tree-nodes)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:corpus-diff #:mallet/tools/corpus-diff)
                    (#:source #:mallet/core/source/text)
                    (#:suppression #:mallet/core/engine/suppression)
                    (#:rule #:mallet/core/rule/rule)
                    (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:text-format #:mallet/core/app/text-format)
                    (#:rule-spec #:mallet/spec/rule)
                    (#:preset #:mallet/core/rules/preset)
                    (#:lambdas #:mallet/core/analysis/lambda-list)
                    (#:project #:mallet/core/analysis/project)
                    (#:bindings #:mallet/core/analysis/binding)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)))
(in-package #:mallet/spec/rules)

(defun built-in-diagnostic-marks (source path rules &key project-index allow-edits)
  (loop for diagnostic in (lint:lint source path rules :project-index project-index)
        collect (if allow-edits
                    (butlast (rule-spec::diagnostic-mark diagnostic source :allow-edits t))
                    (rule-spec::diagnostic-mark diagnostic source))))

(defun check-built-in-source (source path rules &key (compare-message t) project-index allow-edits)
  (let* ((expected (loop for mark in (source-marks source)
                         collect (rule-spec::expected-diagnostic mark :compare-message compare-message
                                                                       :message-optional t)))
         (marks (built-in-diagnostic-marks source path rules :project-index project-index
                                          :allow-edits allow-edits))
         (actual (loop for mark in marks
                       for remaining = expected then (rest remaining)
                       collect (if (= (length (first remaining)) 4) (subseq mark 0 4) mark))))
    (ok (equal expected actual) (format nil "Expected ~S, observed ~S" expected actual))
    marks))

(defparameter *asdf-rule-metadata*
  '(("asdf-if-feature-keyword" :correctness :warning)
    ("asdf-secondary-system-name" :correctness :warning)
    ("asdf-component-strings" :practice :warning)
    ("asdf-reader-conditional" :practice :info)))

(defparameter *unused-rest-rule-names* '("unused-loop-variables" "needless-let*"))

(defun without-unused-rest-rules (rules)
  (remove-if (lambda (rule) (member (rule-name rule) *unused-rest-rule-names* :test #'equal))
             rules))

(deftest built-in-rule-cases
  (let ((directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/"))
        (rules (preset:built-in-rules))
        (asdf-rules (loop for (name) in *asdf-rule-metadata*
                          append (preset:find-built-in-rules name))))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (let* ((path (pathname-name file))
             (stem (pathname-name (pathname path)))
             (case-rules (cond
                           ((or (assoc stem *asdf-rule-metadata* :test #'equal)
                                (equal stem "asdf-pattern-rules"))
                            asdf-rules)
                           ((member stem '("unused-variables" "unused-local-functions") :test #'equal)
                            (preset:find-built-in-rules stem))
                           ((equal stem "loop-pattern") (without-unused-rest-rules rules))
                           (t rules))))
        (check-built-in-source (uiop:read-file-string file) path case-rules
                               :compare-message (not (member path
                                                             '("define-package-inheritance"
                                                               "form-suppression" "lambda-lists" "loop-pattern"
                                                               "unused-local-functions")
                                                             :test #'string=)))))))

(deftest asdf-pattern-rule-lookup
  (dolist (entry *asdf-rule-metadata*)
    (destructuring-bind (name category severity) entry
      (multiple-value-bind (instances alias-p) (preset:find-built-in-rules name)
        (ok (null alias-p))
        (ok (= 1 (length instances)))
        (dolist (instance instances)
          (ok (eq category (rule:rule-category instance)))
          (ok (eq severity (rule:rule-severity instance))))))))

(defparameter *docstring-rule-names*
  '("missing-docstring" "missing-variable-docstring" "missing-struct-docstring"))

(deftest definition-docstring-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *docstring-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/docstring/"))
        (index (project:make-project-index)))
    (flet ((fixture (name)
             (uiop:read-file-string (merge-pathnames name directory))))
      (project:index-packages index (reader:read-source (fixture "package.lisp.source")))
      (check-built-in-source (fixture "definitions.lisp.source") "definitions.lisp" rules
                             :compare-message nil)
      (check-built-in-source (fixture "exports.lisp.source") "exports.lisp"
                             (mapcar (lambda (rule)
                                       (rule:with-rule-options rule :exported-only t))
                                     rules)
                             :compare-message nil
                             :project-index index))))

(defparameter *package-rule-names*
  '("no-package-use" "missing-package-docstring" "one-package-per-file"))

(deftest package-rule-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *package-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/package/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules
                             :compare-message nil))))

(defparameter *reader-gap-rule-names*
  (append *package-rule-names*
          '("no-eval" "unused-imported-symbols" "unused-local-nicknames")))

(deftest reader-gap-package-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *reader-gap-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/reader-gaps/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules
                             :compare-message nil))))

(deftest reader-gap-skipped-or-parity
  (call-timed "reader-gap-skipped-or-parity"
    (lambda ()
      (let ((rules (mapcan #'preset:find-built-in-rules *reader-gap-rule-names*))
            (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/reader-gaps/")))
        (flet ((diagnostics (file)
                 (built-in-diagnostic-marks
                  (uiop:read-file-string (merge-pathnames file directory)) "example.lisp" rules)))
          (ok (equal (diagnostics "without-conditional.lisp.source")
                     (diagnostics "skipped-or.lisp.source"))))))))

(defparameter *pattern-parity-rules*
  '(("coalton-missing-to-boolean" :correctness :warning)
    ("coalton-missing-declare" :practice :warning)
    ("error-without-custom-condition" :practice :warning "error-with-string-only")
    ("special-variable-naming" :style :info)
    ("constant-naming" :style :info)
    ("defpackage-interned-symbol" :style :info "interned-package-symbol")))

(deftest pattern-parity-cases
  (let ((rules (mapcan #'preset:find-built-in-rules (mapcar #'first *pattern-parity-rules*)))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/pattern-parity/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules))))

(deftest pattern-parity-lookup
  (dolist (entry *pattern-parity-rules*)
    (destructuring-bind (name category severity &optional alias) entry
      (let ((rules (preset:find-built-in-rules name)))
        (ok (= 1 (length rules)) name)
        (dolist (rule rules)
          (ok (eq category (rule:rule-category rule)))
          (ok (eq severity (rule:rule-severity rule))))
        (when alias
          (ok (equal (list rules t)
                     (multiple-value-list (preset:find-built-in-rules alias)))))))))

(defun check-package-rule-parity (directory rules diagnostic-count)
  (let (status
        (errors (make-string-output-stream)))
    (let* ((report (with-output-to-string (*standard-output*)
                     (let ((*error-output* errors))
                       (setf status (corpus-diff:main
                                     (append '("list" "." "accepted") rules)
                                     directory)))))
           (lines (uiop:split-string report :separator '(#\Newline)))
           (stderr (get-output-stream-string errors)))
      (ok (eql 0 status) report)
      (ok (equal "" stderr) stderr)
      (dolist (expected (list (format nil "old diagnostics ~D" diagnostic-count)
                              (format nil "new diagnostics ~D" diagnostic-count)
                              "message differences 0"))
        (ok (member expected lines :test #'string=)
            (format nil "Expected ~S in report:~%~A" expected report))))))

(defun run-package-rule-parity (case-name fixture-directory rules files diagnostic-count)
  (call-timed case-name
    (lambda ()
      (uiop:with-temporary-file (:pathname unique :prefix "mallet-package-parity-")
        (let ((directory (uiop:ensure-directory-pathname
                          (concatenate 'string (namestring unique) "-root")))
              (fixtures (asdf:system-relative-pathname "mallet/spec" fixture-directory)))
          (unwind-protect
               (progn
                 (with-open-file (out (ensure-directories-exist (merge-pathnames "list" directory))
                                      :direction :output)
                   (format out "~{~A~%~}" files))
                 (with-open-file (out (merge-pathnames "accepted" directory) :direction :output))
                 (dolist (file files)
                   (uiop:copy-file (merge-pathnames (concatenate 'string file ".source") fixtures)
                                   (merge-pathnames file directory)))
                 (check-package-rule-parity directory rules diagnostic-count))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))))

(deftest package-rule-parity
  (run-package-rule-parity "package-rule-parity" "spec/rules/package/" *package-rule-names*
                           '("defpackage.lisp" "define-package.lisp") 7))

(deftest reader-gap-engine-parity
  (run-package-rule-parity "reader-gap-engine-parity" "spec/rules/reader-gaps/"
                           *reader-gap-rule-names*
                           '("skipped-token-1.lisp" "skipped-token-2.lisp" "skipped-token-3.lisp"
                             "skipped-list-1.lisp" "skipped-list-2.lisp" "skipped-list-3.lisp")
                           18))

(defparameter *unused-import-rule-names*
  '("unused-local-nicknames" "unused-imported-symbols" "unused-local-functions"))

(deftest unused-import-rule-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *unused-import-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/unused-imports/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (let* ((path (pathname-name file))
             (marks (check-built-in-source (uiop:read-file-string file) path rules
                                           :compare-message nil :allow-edits t)))
        (when (string= "unreadable.lisp" path)
          (let ((nickname (find "unused-local-nicknames" marks :key #'third :test #'string=)))
            (ok (and nickname (search "unused:whole" (fifth nickname))))))))))

(deftest unused-import-rule-parity
  (run-package-rule-parity "unused-import-rule-parity" "spec/rules/unused-imports/"
                           *unused-import-rule-names*
                           '("defpackage.lisp" "define-package.lisp" "interpolation.lisp"
                             "interpolation-delimiters.lisp" "reader-labels.lisp")
                           12))

(deftest suppression-fixtures-over-ported-rules
  (let ((rules (without-unused-rest-rules (preset:built-in-rules))))
    (dolist (case '(("clean/suppress-next-clean.lisp")
                    ("no-violations/declaim-suppress-inner.lisp")
                    ("violations/suppress-next-last-subform.lisp")
                    ("violations/suppress-next.lisp" (16 2 "missing-else" :warning))))
      (destructuring-bind (file &rest expected) case
        (let* ((path (merge-pathnames (concatenate 'string "tests/fixtures/" file)
                                      (asdf:system-source-directory "mallet/spec")))
               (text (uiop:read-file-string path))
               (source (source:make-source text)))
          (testing file
            (ok (equal expected
                       (loop for diagnostic in (lint:lint text file rules)
                             collect (multiple-value-bind (line column)
                                         (source:offset-line-column
                                          source (rule:diagnostic-start diagnostic))
                                       (list line column (rule:diagnostic-rule-name diagnostic)
                                             (rule:diagnostic-severity diagnostic))))))))))))

(deftest function-suppression-records
  (let ((text "(defun named () (cl:terpri))
(declaim (mallet:suppress-function :flag-call named another))
(defun named () (cl:terpri))
(defun another () (cl:terpri))
(defun unrelated () (cl:terpri))
(declaim (mallet:suppress-next :flag-call))")
        (rules (mallet/rule:read-rules
                "(define-rule flag-call (:match (cl:terpri)) (:severity :info) (:message \"flag call\"))")))
    (multiple-value-bind (diagnostics nodes records) (lint:lint text "example.lisp" rules)
      (declare (ignore nodes))
      (let ((source (source:make-source text)))
        (ok (equal '(1 5)
                   (mapcar (lambda (diagnostic)
                             (source:offset-line-column source (rule:diagnostic-start diagnostic)))
                           diagnostics))))
      (ok (= 2 (length records)))
      (dolist (record records)
        (ok (equal '("flag-call") (suppression:suppression-rules record)))
        (ok (string= "(mallet:suppress-" text
                     :start2 (suppression:suppression-start record)
                     :end2 (+ (suppression:suppression-start record) 17)))
        (ok (char= #\) (char text (1- (suppression:suppression-end record)))))
        (ok (eql (eq (suppression:suppression-kind record) :function)
                 (suppression:suppression-used-p record)))))))

(deftest runtime-intern-excludes-unintern
  (call-timed "runtime-intern-excludes-unintern"
    (lambda ()
      (let ((rules (remove "runtime-intern" (preset:built-in-rules)
                           :key #'rule-name :test-not #'string=)))
        (check-built-in-source
         "(defun remove-symbols (s p args)
            (unintern s)
            (cl:unintern s p)
            (funcall #'cl:unintern s p)
            (apply #'cl:unintern args))"
         "runtime-intern-only" rules)))))

(defparameter *text-rule-names*
  '("trailing-whitespace" "no-tabs" "missing-final-newline"
    "line-length" "consecutive-blank-lines"))

(deftest unreadable-text-rule-parity
  (run-package-rule-parity "unreadable-text-rule-parity" "spec/rules/text/"
                           *text-rule-names* '("unreadable.lisp") 4))

(defun text-rules ()
  (loop for name in *text-rule-names*
        append (preset:find-built-in-rules name)))

(defun text-findings (source rules &optional (path "example.lisp"))
  (mapcar (lambda (finding)
            (list (rule:diagnostic-start finding) (rule:diagnostic-rule-name finding)))
          (lint:lint source path rules)))

(deftest text-rule-parity
  (let ((rules (text-rules)))
    (ok (= 5 (length rules)))
    (ok (null (text-findings "" rules)))
    (ok (equal '((1 "missing-final-newline")) (text-findings "x" rules)))
    (ok (equal '((1 "missing-final-newline")) (text-findings "x" rules "example.Lisp")))
    (dolist (entry (list (cons "x" "  0:1 ") (cons (format nil "x~%y") "  1:1 ")))
      (let* ((source (car entry))
             (diagnostics (lint:lint source "example.lisp" rules)))
        (ok (search (cdr entry)
                    (text-format:format-text-file "example.lisp" source diagnostics)))))
    (let ((consecutive (first (preset:find-built-in-rules :consecutive-blank-lines)))
          (line-length (first (preset:find-built-in-rules :line-length))))
      (when (and consecutive line-length)
        (let ((configured (list (rule:with-rule-options consecutive :max 1)
                                (rule:with-rule-options line-length :max 3)
                                (first (preset:find-built-in-rules :trailing-whitespace)))))
          (ok (equal '((0 "line-length"))
                     (text-findings (format nil ";x ~C~%~C~%~C~%" #\Return #\Return #\Return)
                                    configured)))
          (ok (null (text-findings (format nil "x~%~%~%") configured))))))
    (let ((source (format nil "\"x~C ~%~%~%y\"~%#|z~C ~%~%~%w|#~%" #\Tab #\Tab)))
      (ok (equal '((2 "no-tabs") (2 "trailing-whitespace")
                   (6 "consecutive-blank-lines")
                   (13 "no-tabs") (13 "trailing-whitespace")
                   (17 "consecutive-blank-lines"))
                 (text-findings source
                                (mapcar (lambda (rule)
                                          (if (string= (rule-name rule) "consecutive-blank-lines")
                                              (rule:with-rule-options rule :max 1)
                                              rule))
                                        rules)))))))

(deftest text-rules-read-source-once
  (call-timed "text-rules-read-source-once"
    (lambda ()
      (let ((rules (text-rules))
            (read-source (fdefinition 'reader:read-source))
            (calls 0))
        (unwind-protect
             (progn
               (setf (fdefinition 'reader:read-source)
                     (lambda (&rest args)
                       (incf calls)
                       (apply read-source args)))
               (ok (= 2 (length (lint:lint (format nil "x~C~%" #\Tab)
                                           "example.lisp" rules))))
               (ok (= calls 1)))
          (setf (fdefinition 'reader:read-source) read-source))))))

(defparameter *built-in-rule-names*
  '("no-eval" "runtime-intern" "runtime-unintern" "no-ignore-errors"
    "asdf-operate-in-perform" "missing-else" "progn-in-conditional"
    "redundant-progn" "missing-otherwise" "wrong-otherwise"
    "mixed-optional-and-key" "no-allow-other-keys" "unused-local-functions"
    "unused-loop-variables" "needless-let*" "unused-variables"))

(defun built-in-rule-file-stem (name)
  (if (string= name "needless-let*") "needless-let-star" name))

(deftest built-in-rule-files
  (let ((directory (asdf:system-relative-pathname "mallet/core" "core/rules/")))
    (ok (equal (sort (mapcar #'pathname-name
                             (directory (merge-pathnames "*.mallet.lisp" directory)))
                     #'string<)
               (sort (mapcar (lambda (name) (concatenate 'string (built-in-rule-file-stem name) ".mallet"))
                             *built-in-rule-names*)
                     #'string<)))
    (dolist (name *built-in-rule-names*)
      (let ((file (merge-pathnames (concatenate 'string (built-in-rule-file-stem name) ".mallet.lisp") directory)))
        (when (probe-file file)
          (let ((rules (mallet/rule:read-rules (uiop:read-file-string file))))
            (ok rules)
            (ok (every (lambda (rule) (string= (rule-name rule) name)) rules))
            (when (string= name "runtime-intern")
              (ok (= 1 (length rules))))))))))

(deftest lambda-list-table-built-on-demand
  (let* ((builder 'lambdas:build-table)
         (build-table (fdefinition builder))
         (mixed (preset:find-built-in-rules "mixed-optional-and-key"))
         (allow (preset:find-built-in-rules "no-allow-other-keys"))
         (other (preset:find-built-in-rules "missing-else"))
         (source "(defun f (&optional x &key y &allow-other-keys))")
         (builds 0))
    (unwind-protect
         (progn
           (setf (fdefinition builder)
                 (lambda (tree resolver analysis)
                   (incf builds)
                   (funcall build-table tree resolver analysis)))
           (dolist (rules (list other mixed allow (append mixed allow)))
             (setf builds 0)
             (ok (= (if (eq rules other) 0 (length rules))
                    (length (lint:lint source "lambda-list.lisp" rules))))
             (ok (= (if (eq rules other) 0 1) builds))))
      (setf (fdefinition builder) build-table))))

(deftest binding-table-scopes
  (dolist (case '(("(let ((a 1)))" ("A" 0))
                  ("(let* ((a 1) (b a)))" ("A" 1) ("B" 0))
                  ("(let ((a 1) (b 2) (c 3)) #?\"${(list a \"c\")} $[b]\")"
                   ("A" 1) ("B" 0) ("C" 0))
                  ("(let ((a 1)) #?'${a}')" ("A" 1))
                  ("(let ((a 1)) (#+sbcl let #-sbcl let* ((x 'a)) nil))" ("A" 1))
                  ("(let* ((a 1) (#+sbcl b #-sbcl c a) (d a)))" ("A" 2) ("D" 0))
                  ("(lambda (a &optional (#+sbcl b #-sbcl c a)) nil)" ("A" 1))
                  ("(do ((a 1)) (#+sbcl t #-sbcl nil a))" ("A" 1))
                  ("(loop for a in xs for b of-type (#+sbcl integer #-sbcl number a) from 1 collect b)"
                   ("A" 1) ("B" 1))))
    (destructuring-bind (text &rest expected) case
      (let* ((tree (reader:read-source text))
             (resolver (resolve:make-resolver tree "CL-USER"))
             (analysis (region:analyze-regions tree resolver :common-lisp))
             (table (bindings:build-table tree resolver analysis)))
        (ok (equal expected
                   (sort (loop for node being the hash-keys of table using (hash-value binding)
                               collect (list (node:node-name node)
                                             (length (bindings:binding-references binding))))
                         #'string< :key #'first)))))))

(mallet/rule:define-rule unused-function-probe
  (:binding :unused-local-function)
  (:when (string= "ONLY" (mallet/rule:node-name ?binding)))
  (:message "?function")
  (:severity :warning))

(deftest binding-table-built-on-demand
  (let* ((builder 'bindings:build-table)
         (build-table (fdefinition builder))
         (unused (preset:find-built-in-rules "unused-local-functions"))
         (other (preset:find-built-in-rules "missing-else"))
         (source "(flet ((only () 1) (other () 2)) nil)")
         (builds 0))
    (unwind-protect
         (progn
           (setf (fdefinition builder)
                 (lambda (tree resolver analysis)
                   (incf builds)
                   (funcall build-table tree resolver analysis)))
           (ok (null (lint:lint source "binding.lisp" other)))
           (ok (zerop builds))
           (let ((diagnostics (lint:lint source "binding.lisp" (cons unused-function-probe unused))))
             (ok (= 1 builds))
             (ok (equal '(("unused-function-probe" 8 12)
                          ("unused-local-functions" 8 12)
                          ("unused-local-functions" 20 25))
                        (loop for diagnostic in diagnostics
                              collect (list (rule:diagnostic-rule-name diagnostic)
                                            (rule:diagnostic-start diagnostic)
                                            (rule:diagnostic-end diagnostic)))))
             (let ((probe (find "unused-function-probe" diagnostics
                                :key #'rule:diagnostic-rule-name :test #'string=)))
               (ok (and probe (string= "only" (diagnostic-message probe)))))))
      (setf (fdefinition builder) build-table))))

(defun embedded-built-in-rule-p (text)
  (and (find #\( text)
       (loop for node in (tree-nodes (reader:read-source text))
             for name = (second (node:node-children node))
             thereis (and (equal (form-operator node) "DEFINE-RULE")
                          name
                          (member (node:node-name name) *built-in-rule-names*
                                  :test #'string-equal)))))

(defun source-forms (path)
  (let ((*package* (find-package '#:mallet/spec/rules))
        (*read-eval* nil)
        (end (gensym)))
    (with-open-file (stream path :external-format :utf-8)
      (loop for form = (read stream nil end)
            until (eq form end)
            collect form))))

(defun check-verbatim-rule-loader (path)
  (let* ((loader (find-if (lambda (form)
                           (and (consp form) (eq (first form) 'defun)
                                (eq (second form) 'load-built-in-rules)))
                         (source-forms path)))
         (assignment (find-if (lambda (form)
                               (and (consp form) (eq (first form) 'setf)
                                    (eq (second form) '*built-in-rules*)))
                             (cdddr loader))))
    (ok (equal assignment
               '(setf *built-in-rules*
                      (loop for path in paths
                            append (read-rules (uiop:read-file-string path :external-format :utf-8)))))
        "The loader builds the preset directly from file text, without FORMAT")))

(defun check-written-asdf-variants (path)
  (let ((variants
          (loop for form in (source-forms path)
                collect (assoc :inside (cddr form))))
        (expected '((:inside (asdf:defsystem _ _* :perform (:and ?inside (_ _ . _)) . _))
                    (:inside ((:kind :keyword) _ _* :perform (:and ?inside (_ _ . _)) . _)))))
    (ok (and (= (length variants) (length expected))
             (every (lambda (variant) (member variant variants :test #'equal)) expected))
        "Both ASDF :inside variants are written out")))

;; structural-guard: PR #63 asks for rule text editable as Lisp without escaping or format directives.
(deftest built-in-rule-source-structure
  (call-timed "built-in-rule-source-structure"
    (lambda ()
      (let* ((root (asdf:system-source-directory "mallet/core"))
             (core (merge-pathnames "core/" root)))
        (dolist (file (core-files core))
          (when (member (pathname-type file) '("lisp" "asd") :test #'string-equal)
            (testing (enough-namestring file root)
              (let* ((tree (reader:read-source (uiop:read-file-string file)))
                     (nodes (tree-nodes tree)))
                (ok (notany (lambda (node)
                              (and (eq (node:node-kind node) :string)
                                   (embedded-built-in-rule-p (node:node-value node))))
                            nodes)
                    "No Lisp string contains a built-in DEFINE-RULE")
                (when (uiop:string-suffix-p (pathname-name file) ".mallet")
                  (ok (every (lambda (form) (equal (form-operator form) "DEFINE-RULE"))
                             (node:node-children tree))
                      "Rule data consists of literal DEFINE-RULE forms"))))))
        (check-verbatim-rule-loader (merge-pathnames "rules/preset.lisp" core))
        (check-written-asdf-variants
         (merge-pathnames "rules/asdf-operate-in-perform.mallet.lisp" core))))))

(defun preset-component-form ()
  (let ((*package* (find-package '#:asdf-user))
        (*read-eval* nil))
    (with-open-file (stream (asdf:system-source-file "mallet/core"))
      (loop for form = (read stream nil)
            while form
            when (and (eq (first form) 'asdf:defsystem)
                      (equal (second form) "mallet/core"))
              return (find "core/rules" (getf (cddr form) :components)
                           :key #'second :test #'equal)))))

(defun write-preset-test-system (directory component)
  (let ((options (copy-list (cddr component)))
        (definition (merge-pathnames "mallet-preset-spec.asd" directory))
        (root (asdf:system-source-directory "mallet/core")))
    (remf options :depends-on)
    (dolist (child (getf options :components))
      (destructuring-bind (kind name) child
        (let* ((relative (concatenate 'string "core/rules/" name
                                      (if (eq kind :file) ".lisp" "")))
               (destination (merge-pathnames relative directory)))
          (ensure-directories-exist destination)
          (uiop:copy-file (merge-pathnames relative root) destination))))
    (with-open-file (stream definition :direction :output)
      (write `(asdf:defsystem "mallet-preset-spec"
                :depends-on ("mallet/core")
                :components
                (,(list* (first component) (second component) options)))
             :stream stream :readably t))
    definition))

(defun stamp-rule-edit (path)
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ (get-universal-time) 60) 0)
    (declare (ignore second))
    (uiop:run-program
     (list "env" "TZ=UTC" "touch" "-t"
           (format nil "~4,'0D~2,'0D~2,'0D~2,'0D~2,'0D" year month day hour minute)
           (namestring path)))))

(defun eval-diagnostic-messages ()
  (mapcar #'diagnostic-message
          (lint:lint "(eval form)" "example.lisp" (preset:built-in-rules))))

(defun check-preset-reload (component)
  (let* ((directory (uiop:ensure-directory-pathname
                     (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t))))
         (file (merge-pathnames "core/rules/no-eval.mallet.lisp" directory))
         (cwd (uiop:getcwd))
         (*built-in-rules* nil))
    (unwind-protect
         (progn
           (asdf:load-asd (write-preset-test-system directory component))
           (asdf:load-system "mallet-preset-spec")
           (ok (equal (eval-diagnostic-messages)
                      '("Avoid using cl:eval at runtime for safety")))
           (let ((original (uiop:read-file-string file)))
             (with-open-file (stream file :direction :output :if-exists :supersede)
               (let ((start (search "Avoid using" original)))
                 (write-string original stream :end start)
                 (write-string "Avoid calling" stream)
                 (write-string original stream :start (+ start (length "Avoid using")))))
             (stamp-rule-edit file))
           (asdf:load-system "mallet-preset-spec")
           (dolist (path (directory (merge-pathnames "core/rules/*.mallet.lisp" directory)))
             (delete-file path))
           (uiop:chdir directory)
           (ok (equal (sort (remove-duplicates (mapcar #'rule-name (preset:built-in-rules))
                                               :test #'equal)
                            #'string<)
                      (sort (copy-list *built-in-rule-names*) #'string<)))
           (ok (equal (eval-diagnostic-messages)
                      '("Avoid calling cl:eval at runtime for safety"))))
      (uiop:chdir cwd)
      (asdf:clear-system "mallet-preset-spec")
      (uiop:delete-directory-tree directory :validate t))))

(deftest built-in-rule-reload
  (let ((component (preset-component-form)))
    (ok component)
    (when component (check-preset-reload component))))

(deftest built-in-rule-lookup
  (dolist (entry '(("no-eval" :suspicious :warning :eval-usage)
                   ("runtime-intern" :suspicious :warning)
                   ("runtime-unintern" :suspicious :warning)
                   ("no-ignore-errors" :practice :warning :ignore-errors-usage)
                   ("asdf-operate-in-perform" :suspicious :warning)
                   ("missing-else" :style :warning :if-without-else)
                   ("progn-in-conditional" :style :info)
                   ("redundant-progn" :style :warning)
                   ("missing-otherwise" :style :warning)
                   ("wrong-otherwise" :correctness :error)
                   ("trailing-whitespace" :format :warning)
                   ("no-tabs" :format :warning)
                   ("missing-final-newline" :format :warning)
                   ("line-length" :format :info)
                   ("consecutive-blank-lines" :format :info)
                   ("mixed-optional-and-key" :correctness :error)
                   ("no-allow-other-keys" :practice :warning)
                   ("unused-local-functions" :cleanliness :warning)
                   ("unused-loop-variables" :cleanliness :info)
                   ("needless-let*" :style :warning)
                   ("unused-variables" :cleanliness :warning)))
    (destructuring-bind (name category severity &optional alias) entry
      (multiple-value-bind (instances alias-p) (preset:find-built-in-rules name)
        (let ((expected (if (member name *text-rule-names* :test #'string=)
                            (and (= 1 (length instances))
                                 (string= name (rule-name (first instances)))
                                 instances)
                            (remove name (preset:built-in-rules) :key #'rule-name :test-not #'string=))))
          (ok (and expected (equal expected instances)) name)
          (ok (null alias-p))
          (dolist (instance instances)
            (ok (eq category (mallet/rule:rule-category instance)))
            (ok (eq severity (mallet/rule:rule-severity instance))))
          (when alias
            (handler-bind ((warning (lambda (condition)
                                     (ok nil (princ-to-string condition))
                                     (muffle-warning condition))))
              (ok (equal (list expected t)
                         (multiple-value-list (preset:find-built-in-rules alias))))))))))
  (ok (equal '(nil nil) (multiple-value-list (preset:find-built-in-rules :no-such-rule)))))

;; mallet:suppress :runtime-intern -- The legacy registry takes rule names as keywords.
(defun check-rule-parity (name file options)
  (let* ((rules (preset:find-built-in-rules name))
         (config (mallet/legacy:make-config
                  :rules (list (apply #'mallet/legacy:make-rule
                                      (intern (string-upcase name) :keyword) options))))
         (expected (corpus-diff::old-diagnostics file config))
         (actual (corpus-diff::new-diagnostics
                  (uiop:read-file-string file :external-format :utf-8)
                  (file-namestring file)
                  (mapcar (lambda (rule)
                            (apply #'rule:with-rule-options rule options))
                          rules))))
    (ok (= 1 (length rules)) name)
    (setf expected (stable-sort expected #'string< :key #'car)
          actual (stable-sort actual #'string< :key #'car))
    (ok (equal expected actual)
        (format nil "~A ~S on ~A: expected ~S, observed ~S"
                name options (file-namestring file) expected actual))))

(deftest metric-rule-parity
  (dolist (entry '(("function-length" "function-length")
                   ("function-length" "function-length-coalton")
                   ("cyclomatic-complexity" "cyclomatic-complexity")
                   ("cyclomatic-complexity" "coalton-cyclomatic-complexity")
                   ("comment-ratio" "comment-ratio")))
    (destructuring-bind (name fixture) entry
      (check-rule-parity name
                           (asdf:system-relative-pathname
                            "mallet/spec" (format nil "tests/fixtures/violations/~A.lisp" fixture))
                           nil)))
  (let ((source (asdf:system-relative-pathname "mallet/spec" "spec/rules/metrics/options.source")))
    (uiop:with-temporary-file (:pathname file :type "lisp")
      (uiop:copy-file source file)
      (dolist (entry '(("function-length" :max 3)
                       ("function-length" :max 4)
                       ("cyclomatic-complexity" :max 1)
                       ("cyclomatic-complexity" :max 1 :variant :standard)
                       ("comment-ratio")
                       ("comment-ratio" :max 0.2d0)
                       ("comment-ratio" :max 0.3d0 :min-lines 4)
                       ("comment-ratio" :max 0.3d0 :include-docstrings t)
                       ("comment-ratio" :max 0.3d0)))
        (check-rule-parity (first entry) file (rest entry))))))

(deftest metric-local-function-position-parity
  (let ((source (asdf:system-relative-pathname
                 "mallet/spec" "spec/rules/metrics/local-function-position.source")))
    (uiop:with-temporary-file (:pathname file :type "lisp")
      (uiop:copy-file source file)
      (check-rule-parity "function-length" file '(:max 2)))))

(deftest metric-reader-conditional-parity
  (let ((source (asdf:system-relative-pathname
                 "mallet/spec" "spec/rules/metrics/reader-conditional.source")))
    (uiop:with-temporary-file (:pathname file :type "lisp")
      (uiop:copy-file source file)
      (check-rule-parity "function-length" file nil)
      (check-rule-parity "comment-ratio" file nil))))

(deftest metric-block-comment-line-endings
  (let ((source (asdf:system-relative-pathname
                 "mallet/spec" "spec/rules/metrics/flat-block-comment.source")))
    (uiop:with-temporary-file (:pathname file :type "lisp")
      (uiop:copy-file source file)
      (check-rule-parity "comment-ratio" file nil)
      (with-open-file (stream file :direction :output :if-exists :supersede)
        (loop for char across (uiop:read-file-string source)
              when (char= char #\Newline) do (write-char #\Return stream)
              do (write-char char stream)))
      (check-rule-parity "comment-ratio" file nil)
      (check-rule-parity "function-length" file '(:max 3)))))

(deftest metric-nested-block-comment
  (let* ((file (asdf:system-relative-pathname
                "mallet/spec" "spec/rules/metrics/nested-block-comment.source"))
         (text (uiop:read-file-string file))
         (findings (corpus-diff::new-diagnostics
                    text "metric.lisp" (preset:find-built-in-rules "comment-ratio")))
         (counts (mallet/rule:map-metric-definitions
                  (lambda (definition source kinds)
                    (multiple-value-bind (code comments)
                        (mallet/rule:metric-line-counts definition source kinds nil)
                      (list comments (+ code comments))))
                  (reader:read-source text) :count-lines t)))
    (ok (equal '("1:0 comment-ratio info") (mapcar #'car findings)))
    (ok (equal '((6 8)) counts))))

(defparameter *token-rule-names*
  '("double-colon-access" "bare-float-literal" "asdf-redundant-package-prefix"
    "closing-paren-on-own-line"))

(deftest token-rules-read-source-once
  (let ((rules (mapcan #'preset:find-built-in-rules *token-rule-names*))
        (read-source (fdefinition 'reader:read-source))
        (source (format nil "(list asdf::name 1.0~% )~%"))
        (calls 0))
    (unwind-protect
         (progn
           (setf (fdefinition 'reader:read-source)
                 (lambda (text)
                   (when (string= text source) (incf calls))
                   (funcall read-source text)))
           (loop for (path expected) in
                 '(("example.lisp" ("bare-float-literal" "closing-paren-on-own-line"
                                    "double-colon-access"))
                   ("example.asd" ("asdf-redundant-package-prefix"))
                   ("example.lisp" ("bare-float-literal" "closing-paren-on-own-line"
                                    "double-colon-access")))
                 for count from 1
                 do (ok (equal expected
                               (sort (mapcar #'rule:diagnostic-rule-name
                                             (lint:lint source path rules))
                                     #'string<)))
                    (ok (= calls count))))
      (setf (fdefinition 'reader:read-source) read-source))))

(deftest token-rule-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *token-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/token/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules))))

(deftest double-colon-test-package
  (let ((rule (first (preset:find-built-in-rules "double-colon-access")))
         (index (project:make-project-index))
         (symbol-package "(in-package #:my-tests) (library::private)")
         (string-package "(in-package \"my-tests\") (library::private)"))
    (project:index-packages index (reader:read-source "(defpackage #:my-tests (:use #:rove))"))
    (ok (= 1 (length (lint:lint symbol-package "test.lisp" (list rule)))))
    (ok (null (lint:lint symbol-package "test.lisp" (list rule) :project-index index)))
    (ok (= 1 (length (lint:lint symbol-package "test.lisp"
                                (list (rule:with-rule-options rule :include-tests t))
                                :project-index index))))
    (ok (= 1 (length (lint:lint string-package "test.lisp" (list rule) :project-index index))))
    (ok (= 1 (length (lint:lint "(list #+in-package #:my-tests) (library::private)"
                                "test.lisp" (list rule) :project-index index))))))


(deftest token-rule-fixture-parity
  (dolist (name *token-rule-names*)
    (let ((type (if (string= name "asdf-redundant-package-prefix") "asd" "lisp")))
      (check-rule-parity name
                         (asdf:system-relative-pathname
                          "mallet/spec" (format nil "tests/fixtures/violations/~A.~A" name type))
                         nil))))

(deftest comment-and-form-suppression-spans
  (let ((rules (mapcan #'preset:find-built-in-rules
                       (append *text-rule-names* '("no-eval" "stale-suppression" "bare-float-literal")))))
    (dolist (case
             '(("comment scope"
                ("; mallet:suppress :trailing-whitespace" "  (list 1) " "(list 2) ")
                ((3 8 "trailing-whitespace")))
               ("missing final newline on a covered line"
                ("; mallet:suppress :missing-final-newline" "(list" (:no-newline " 1)"))
                ())
               ("missing final newline on an uncovered line"
                ("; mallet:suppress :all" "(eval x)" "(list" (:no-newline " 1)"))
                ((3 0 "missing-final-newline")))
               ("standalone comment covers a token after a form"
                ("; mallet:suppress :bare-float-literal" "(list 1) 2.0")
                ())
               ("declaim region leaves token diagnostics visible"
                ("(declaim (mallet:disable :bare-float-literal))" "(list 1) 2.0"
                 "(declaim (mallet:enable :bare-float-literal))")
                ((2 9 "bare-float-literal")))
               ("comment region"
                ("; mallet:disable :consecutive-blank-lines" "" "" "" "" "(list 1)"
                 "; mallet:enable :consecutive-blank-lines" "" "" "" "(list 2)")
                ((10 0 "consecutive-blank-lines")))
               ("line length outside a comment region"
                ("; mallet:disable :all" (:long-comment) "; mallet:enable :all" (:long-comment))
                ((4 0 "line-length")))
               ("next form"
                ("#+mallet (declaim (mallet:suppress-next :no-tabs))" (:tab "(list 1)")
                 (:tab "(list 2)"))
                ((3 0 "no-tabs")))
               ("scope declaration"
                ((:tab "(locally (declare (mallet:suppress :all)) (list 1))")
                 (:tab "(list 2)"))
                ((2 0 "no-tabs")))
               ("directive text in tokens"
                ("#| ; mallet:disable :all |#" "\"; mallet:disable :all\"" "(eval x)")
                ((3 0 "no-eval")))
               ("comment disable closed by declaim"
                ("; mallet:disable :no-eval" "(eval x)"
                 "(declaim (mallet:enable :no-eval))" "(eval y)")
                ((4 0 "no-eval")))
               ("declaim disable closed by comment"
                ("(declaim (mallet:disable :no-eval))" "(eval x)"
                 "; mallet:enable :no-eval" "(eval y)")
                ((4 0 "no-eval")))
               ("comment directive prefix is case sensitive"
                ("; MALLET:suppress :no-eval" "(eval x)")
                ((2 0 "no-eval")))
               ("comment directive allows adjacent rule name"
                ("; mallet:suppress:all" "(eval x)")
                ())
               ("region takes precedence over one-form suppression"
                ("; mallet:disable :all" "; mallet:suppress :no-eval" "(eval x)")
                ((2 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found)")))
               ("unused form-rule disable regions"
                ("; mallet:disable :no-eval" "(list 1)" "; mallet:enable :no-eval"
                 "(declaim (mallet:disable :no-eval))" "(list 2)"
                 "(declaim (mallet:enable :no-eval))" "(eval x)")
                ((7 0 "no-eval")))
               ("stale directives"
                ("; mallet:suppress :no-eval -- no call" "(list 1)"
                 "(declaim (mallet:suppress-next :no-eval))" "(list 2)")
                ((1 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found) (reason: \"no call\")")
                 (3 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found)")))))
      (destructuring-bind (label lines expected) case
        (testing label
          (let* ((text (with-output-to-string (out)
                         (dolist (line lines)
                           (etypecase line
                             (string (write-line line out))
                             (cons
                              (ecase (first line)
                                (:tab (write-char #\Tab out) (write-line (second line) out))
                                (:long-comment
                                 (write-string ";;; " out)
                                 (write-line (make-string 101 :initial-element #\x) out))
                                (:no-newline (write-string (second line) out))))))))
                 (source (source:make-source text))
                 (actual (loop for diagnostic in (lint:lint text "suppression.lisp" rules)
                               for name = (rule:diagnostic-rule-name diagnostic)
                               collect (multiple-value-bind (line column)
                                           (rule:diagnostic-location diagnostic source)
                                         (append (list line column name)
                                                 (when (equal name "stale-suppression")
                                                   (list (diagnostic-message diagnostic))))))))
            (ok (equal expected actual))))))))
