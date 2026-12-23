(defpackage #:mallet/spec/rules
  (:use #:cl #:rove)
  (:import-from #:mallet/core/rule/rule #:rule-name #:diagnostic-message)
  (:import-from #:mallet/core/rules/preset #:*built-in-rules*)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
  (:import-from #:mallet/spec/layer-check #:core-files #:form-operator #:tree-nodes)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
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
      (check-built-in-source (fixture "definitions.lisp.source") "definitions.lisp"
                             (mapcar (lambda (rule)
                                       (rule:with-rule-options rule :exported-only nil))
                                     rules)
                             :compare-message nil)
      (check-built-in-source (fixture "pythonic.lisp.source") "pythonic.lisp"
                             (mapcar (lambda (rule)
                                       (rule:with-rule-options rule :exported-only nil))
                                     rules)
                             :compare-message nil)
      ;; Without the option and with it set, only exported definitions are reported.
      (dolist (case-rules (list rules
                                (mapcar (lambda (rule)
                                          (rule:with-rule-options rule :exported-only t))
                                        rules)))
        (check-built-in-source (fixture "exports.lisp.source") "exports.lisp" case-rules
                               :compare-message nil
                               :project-index index)))))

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
          '("no-eval" "missing-else" "unused-imported-symbols" "unused-local-nicknames")))

(deftest reader-gap-package-cases
  (let ((rules (mapcan #'preset:find-built-in-rules *reader-gap-rule-names*))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/reader-gaps/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-built-in-source (uiop:read-file-string file) (pathname-name file) rules
                             :compare-message nil))))

(deftest guarded-package-cases
  (let ((rules (mapcan #'preset:find-built-in-rules '("no-eval" "missing-else")))
        (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/guarded-packages/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (let* ((text (uiop:read-file-string file))
             (source (source:make-source text))
             (unchecked-lines
               (mapcar #'parse-integer
                       (cddr (uiop:split-string (subseq text 0 (position #\Newline text)))))))
        (check-built-in-source text "example.lisp" rules :compare-message nil)
        (ok (equal unchecked-lines
                   (loop for start in (nth-value 5 (lint:lint text "example.lisp" rules))
                         collect (values (source:offset-line-column source start)))))))))

(deftest reader-gap-skipped-or-parity
  (call-timed "reader-gap-skipped-or-parity"
    (lambda ()
      (let ((rules (mapcan #'preset:find-built-in-rules *reader-gap-rule-names*))
            (directory (asdf:system-relative-pathname "mallet/spec" "spec/rules/reader-gaps/")))
        (flet ((diagnostics (file)
                 (built-in-diagnostic-marks
                  (uiop:read-file-string (merge-pathnames file directory)) "example.lisp" rules)))
          (ok (equal (diagnostics "without-conditional.lisp.source")
                     (diagnostics "skipped-or.lisp.source")))
          (ok (equal (mapcar #'third (diagnostics "without-conditional-eval.lisp.source"))
                     (mapcar #'third (diagnostics "skipped-eval-or.lisp.source")))))))))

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
    (dolist (entry (list (cons "x" "  1:1 ") (cons (format nil "x~%y") "  2:1 ")))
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
               (ok (= calls 0))
               (lint:lint (format nil "x~C~%" #\Tab) "example.lisp"
                          (append rules (preset:find-built-in-rules "stale-suppression")))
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

(defun expected-diagnostic (finding source)
  (multiple-value-bind (line column) (rule:diagnostic-location finding source)
    (cons (format nil "~D:~D ~A ~A" line column (rule:diagnostic-rule-name finding)
                  (string-downcase (rule:diagnostic-severity finding)))
          (rule:diagnostic-message finding))))

(deftest package-and-unreadable-text-fixture-diagnostics
  (let ((root (asdf:system-source-directory "mallet/spec")))
    (with-open-file (stream (merge-pathnames "spec/rules/package-diagnostics.expected" root))
      (let ((*read-eval* nil))
        (loop for entry = (read stream nil)
              while entry
              do (destructuring-bind (path names &rest expected) entry
                   (testing path
                     (let* ((fixture (merge-pathnames path root))
                            (text (uiop:read-file-string fixture))
                            (source (source:make-source text))
                            (rules (mapcan #'preset:find-built-in-rules names))
                            (actual (loop for finding in (lint:lint text (pathname-name fixture) rules)
                                          collect (expected-diagnostic finding source))))
                       (ok (equal (stable-sort expected #'string< :key #'car)
                                  (stable-sort actual #'string< :key #'car)))))))))))

(deftest metric-and-token-fixture-diagnostics
  (let ((baseline (asdf:system-relative-pathname "mallet/spec" "spec/rules/fixture-diagnostics.expected")))
    (with-open-file (stream baseline)
      (let ((*read-eval* nil))
        (dolist (entry (read stream))
          (destructuring-bind (name path options expected crlf) entry
            (let* ((fixture (asdf:system-relative-pathname "mallet/spec" path))
                   (text (uiop:read-file-string fixture))
                   (text (if crlf
                             (with-output-to-string (stream)
                               (loop for character across text
                                     when (char= character #\Newline) do (write-char #\Return stream)
                                     do (write-char character stream)))
                             text))
                   (rules (mapcar (lambda (rule) (apply #'rule:with-rule-options rule options))
                                  (preset:find-built-in-rules name)))
                   (source (source:make-source text))
                   (actual (loop for finding in (lint:lint text (if (equal (pathname-type fixture) "source") "fixture.lisp"
                                                                  (file-namestring fixture)) rules)
                                 collect (expected-diagnostic finding source))))
              (ok (= 1 (length rules)) name)
              (ok (equal (stable-sort (copy-list expected) #'string< :key #'car)
                         (stable-sort actual #'string< :key #'car))
                  (list name options path actual)))))))))

(deftest metric-nested-block-comment
  (let* ((file (asdf:system-relative-pathname
                "mallet/spec" "spec/rules/metrics/nested-block-comment.source"))
         (text (uiop:read-file-string file))
         (source (source:make-source text))
         (findings (loop for finding in (lint:lint text "metric.lisp"
                                                 (preset:find-built-in-rules "comment-ratio"))
                         collect (expected-diagnostic finding source)))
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
                 (lambda (text &rest options)
                   (when (string= text source) (incf calls))
                   (apply read-source text options)))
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
                ((4 0 "missing-final-newline")))
               ("standalone comment covers a token after a form"
                ("; mallet:suppress :bare-float-literal" "(list 1) 2.0")
                ())
               ("declaim region hides token diagnostics"
                ("(declaim (mallet:disable :bare-float-literal))" "(list 1) 2.0"
                 "(declaim (mallet:enable :bare-float-literal))")
                ())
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
               ("comment directive words ignore case"
                ("; MALLET:suppress :no-eval" "(eval x)")
                ())
               ("unknown directive word suppresses nothing in a form rule"
                ("; mallet:disable-next-line no-eval" "(eval x)" "; mallet:disabled no-eval"
                 "(eval y)" "; mallet:suppressed no-eval" "(eval z)")
                ((2 0 "no-eval") (4 0 "no-eval") (6 0 "no-eval")))
               ("unknown directive word suppresses nothing in token and text rules"
                ("; mallet:disabled :all" "; mallet:suppress-next :all" (:tab "(list 2.0)"))
                ((3 0 "no-tabs") (3 7 "bare-float-literal")))
               ("unknown directive word does not end a region"
                ("; mallet:disable :no-eval" "; mallet:enable-foo :no-eval" "(eval x)")
                ())
               ("directive words end at any white space"
                ((:tab "(list 1)") "; mallet:disableno-tabs" (:tab "(list 2)")
                 "; mallet:enableno-tabs" (:tab "(list 3)"))
                ((1 0 "no-tabs") (5 0 "no-tabs")))
               ("directive word without rules"
                ("; mallet:disable" "; mallet:suppress" "(eval x)")
                ((1 0 "stale-suppression"
                  "mallet:disable has no effect: it names no rule; write ; mallet:disable rule-name, or all")
                 (2 0 "stale-suppression"
                  "mallet:suppress has no effect: it names no rule; write ; mallet:suppress rule-name, or all")
                 (3 0 "no-eval")))
               ("trailing directive with several rules and a reason"
                ("(eval 2.0) ; mallet:suppress no-eval bare-float-literal -- why" "(eval x)")
                ((2 0 "no-eval")))
               ("disable without enable applies to the end of the file"
                ("; mallet:disable no-eval bare-float-literal" "(eval x)" "(eval 2.0)")
                ())
               ("comment directive allows adjacent rule name"
                ("; mallet:suppress:all" "(eval x)")
                ())
               ("disable allows adjacent rule name"
                ("; mallet:disable:no-eval" "(eval x)" "(eval y)")
                ())
               ("enable allows adjacent rule name"
                ("; mallet:disable :no-eval" "(eval x)" "; mallet:enable:no-eval" "(eval y)")
                ((4 0 "no-eval")))
               ("adjacent rule name in token and text rules"
                ("; mallet:disable:no-tabs" (:tab "(list 1)") "; mallet:enable:no-tabs"
                 "; mallet:suppress:bare-float-literal" "(list 2.0)")
                ())
               ("region takes precedence over one-form suppression"
                ("; mallet:disable :all" "; mallet:suppress :no-eval" "(eval x)")
                ((2 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found)")))
               ("unused form-rule disable regions"
                ("; mallet:disable :no-eval" "(list 1)" "; mallet:enable :no-eval"
                 "(declaim (mallet:disable :no-eval))" "(list 2)"
                 "(declaim (mallet:enable :no-eval))" "(eval x)")
                ((1 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found)")
                 (4 0 "stale-suppression"
                  "suppression for :NO-EVAL has no effect (no matching violation found)")
                 (7 0 "no-eval")))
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

;;; Region directives.  A step is (:disable NAME...), (:enable NAME...) or a line of code.

(defun region-source (form steps &key (final-newline t))
  "Write STEPS with the region directives in FORM, :comment or :declaim, one line each."
  (let ((text (format nil "~{~A~%~}"
                      (loop for step in steps
                            collect (if (stringp step)
                                        step
                                        (format nil (ecase form
                                                      (:comment "; mallet:~(~A~)~{ ~A~}")
                                                      (:declaim "#+mallet (declaim (mallet:~(~A~)~{ :~A~}))"))
                                                (first step) (rest step)))))))
    (if final-newline text (subseq text 0 (1- (length text))))))

(defun region-marks (text rules)
  (let ((source (source:make-source text)))
    (loop for diagnostic in (lint:lint text "region.lisp" rules)
          collect (multiple-value-bind (line column)
                      (rule:diagnostic-location diagnostic source)
                    (list line column (rule:diagnostic-rule-name diagnostic))))))

(deftest declaim-regions-hide-what-comment-regions-hide
  (loop for (name . code) in
        `(("line-length" ,(format nil "(list ~A)" (make-string 101 :initial-element #\x)))
          ("trailing-whitespace" "(list 1) ")
          ("no-tabs" ,(format nil "~C(list 1)" #\Tab))
          ("missing-final-newline" "(list 1)")
          ("consecutive-blank-lines" "(list 1)" "" "" "" "(list 2)")
          ("closing-paren-on-own-line" "(list 1" " )")
          ("bare-float-literal" "(list 2.0)")
          ("double-colon-access" "(list other::name)"))
        for rules = (preset:find-built-in-rules name)
        for final-newline = (not (string= name "missing-final-newline"))
        do (testing name
             (ok (region-marks (region-source :declaim code :final-newline final-newline) rules))
             (dolist (word (list name "all"))
               (let ((open `((:disable ,word) ,@code))
                     (closed `((:disable ,word) ,@code (:enable ,word) ,@code)))
                 (ok (null (region-marks (region-source :comment open :final-newline final-newline) rules)))
                 (ok (null (region-marks (region-source :declaim open :final-newline final-newline) rules)))
                 (let ((expected (region-marks
                                  (region-source :comment closed :final-newline final-newline) rules)))
                   ;; Without a final newline the report moves to the enable line.
                   (when final-newline (ok expected))
                   (ok (equal expected
                              (region-marks
                               (region-source :declaim closed :final-newline final-newline)
                               rules)))))))))

(deftest last-region-directive-naming-the-rule-or-all-wins
  (let ((rules (mapcan #'preset:find-built-in-rules
                       '("no-eval" "bare-float-literal" "trailing-whitespace")))
        ;; One violation each of a form, a token and a text rule.
        (code "(eval 2.0) "))
    (loop for (label steps expected) in
          `(("enable one after disable all"
             ((:disable "all") (:enable "no-eval") ,code) ("no-eval"))
            ("enable token rule after disable all"
             ((:disable "all") (:enable "bare-float-literal") ,code) ("bare-float-literal"))
            ("enable two in turn after disable all"
             ((:disable "all") (:enable "no-eval") (:enable "trailing-whitespace") ,code)
             ("no-eval" "trailing-whitespace"))
            ("disable again after enable one"
             ((:disable "all") (:enable "no-eval") (:disable "no-eval") ,code) ())
            ("disable all again after enable one"
             ((:disable "all") (:enable "no-eval") (:disable "all") ,code) ())
            ("enable all after disable one"
             ((:disable "no-eval") (:enable "all") ,code)
             ("bare-float-literal" "no-eval" "trailing-whitespace"))
            ("enable all after disable all and one"
             ((:disable "all") (:disable "no-eval") (:enable "all") ,code)
             ("bare-float-literal" "no-eval" "trailing-whitespace"))
            ("one enable after a repeated disable"
             ((:disable "no-eval") (:disable "no-eval") (:enable "no-eval") ,code)
             ("bare-float-literal" "no-eval" "trailing-whitespace"))
            ("enable before any disable"
             ((:enable "all") (:disable "no-eval") ,code)
             ("bare-float-literal" "trailing-whitespace")))
          do (testing label
               (dolist (form '(:comment :declaim))
                 (let ((actual (sort (mapcar #'third (region-marks (region-source form steps) rules))
                                     #'string<)))
                   (ok (equal expected actual)
                       (format nil "~(~A~): expected ~S, observed ~S" form expected actual))))))))

(defun suppression-case-marks (lines rules)
  (let* ((text (format nil "~{~A~%~}" lines))
         (source (source:make-source text)))
    (loop for diagnostic in (lint:lint text "suppression.lisp" rules)
          for name = (rule:diagnostic-rule-name diagnostic)
          collect (multiple-value-bind (line column)
                      (rule:diagnostic-location diagnostic source)
                    (declare (ignore column))
                    (append (list line name)
                            (when (equal name "stale-suppression")
                              (list (diagnostic-message diagnostic))))))))

(defun check-suppression-cases (cases)
  (let ((rules (mapcan #'preset:find-built-in-rules
                       '("no-eval" "needless-let*" "missing-else" "bare-float-literal"
                         "trailing-whitespace" "closing-paren-on-own-line" "stale-suppression"))))
    (loop for (label lines expected) in cases
          do (testing label
               (let ((actual (suppression-case-marks lines rules)))
                 (ok (equal expected actual)
                     (format nil "Expected ~S, observed ~S" expected actual)))))))

(defun unused-mark (line name)
  (list line "stale-suppression"
        (format nil "suppression for :~A has no effect (no matching violation found)" name)))

(defun unknown-mark (line word)
  (list line "stale-suppression"
        (format nil "suppression for ~A has no effect: no rule of this name is loaded" word)))

(deftest comment-inside-form-covers-next-element
  (check-suppression-cases
   `(("next element only"
      ("(progn" "  ; mallet:suppress no-eval" "  (eval x)" "  (eval y))")
      ((4 "no-eval")))
     ("binding"
      ("(let (" "      ; mallet:suppress no-eval" "      (a (eval x))" "      (b (eval y)))"
       "  (list a b))")
      ((4 "no-eval")))
     ("clause"
      ("(cond" "  ; mallet:suppress no-eval" "  (a (eval x))" "  (b (eval y)))")
      ((4 "no-eval")))
     ("stacked comments with other comments between"
      ("(progn" "  ; mallet:suppress no-eval" "  ;; note" "  ; mallet:suppress missing-else"
       "  #| block |#" "  (if x (eval y))" "  (eval z))")
      ((7 "no-eval")))
     ("enclosing form above the comment"
      ("(if x" "    ; mallet:suppress missing-else no-eval" "    (eval y))")
      ((1 "missing-else")))
     ("whole reader conditional"
      ("(progn" "  ; mallet:suppress bare-float-literal" "  #+sbcl (list 1.0)" "  (list 2.0))")
      ((4 "bare-float-literal")))
     ("whole negated reader conditional"
      ("(progn" "  ; mallet:suppress bare-float-literal" "  #-sbcl (list 1.0)" "  (list 2.0))")
      ((4 "bare-float-literal")))
     ("between a reader condition and its form"
      ("(progn" "  #+sbcl" "  ; mallet:suppress bare-float-literal" "  (list 1.0)" "  (list 2.0))")
      ((5 "bare-float-literal")))
     ("inside a quoted list"
      ("(list '(a" "        ; mallet:suppress bare-float-literal" "        1.0" "        2.0))")
      ((4 "bare-float-literal")))
     ("inside an inactive reader conditional"
      ("#+(or) (progn" "  ; mallet:suppress bare-float-literal" "  (list 1.0)" "  (list 2.0))")
      ((4 "bare-float-literal")))
     ("before the closing parenthesis"
      ("(progn" "  (list 1)" "  ; mallet:suppress trailing-whitespace" "  ) " "(eval x)")
      (,(unused-mark 3 "TRAILING-WHITESPACE") (4 "trailing-whitespace") (5 "no-eval")))
     ("trailing comment covers its line only"
      ("(progn (eval a)" "  (progn (eval x) ; mallet:suppress no-eval" "    (eval y))"
       "  (eval z))")
      ((1 "no-eval") (3 "no-eval") (4 "no-eval")))
     ("trailing comment after an opening line"
      ("(defun f (x) ; mallet:suppress no-eval" "  (eval x))")
      (,(unused-mark 1 "NO-EVAL") (2 "no-eval")))
     ("comment after a block comment is standalone"
      ("(progn" "  #| note |# ; mallet:suppress no-eval" "  (eval x)" "  (eval y))")
      ((4 "no-eval")))
     ("text and token rules use the lines of the element"
      ("(progn" "  ; mallet:suppress trailing-whitespace bare-float-literal"
       "  (list 1) (list 2.0) " "  (list 3.0) )")
      ((4 "bare-float-literal"))))))

(deftest fixes-skip-comment-covered-elements
  (let* ((text (format nil "~{~A~%~}" '("(progn" "  ; mallet:suppress trailing-whitespace"
                                        "  (list 1) " "  (list 2) )")))
         (rules (preset:find-built-in-rules "trailing-whitespace"))
         (after (format nil "~A(list 3) ~%" text))
         (source (source:make-source after)))
    (ok (equal '(5)
               (loop for diagnostic in (lint:lint after "suppression.lisp" rules)
                     when (rule:diagnostic-edits diagnostic)
                       collect (values (rule:diagnostic-location diagnostic source)))))))

(deftest directives-naming-no-rule
  (check-suppression-cases
   `(("comment words as written"
      (";; mallet:suppress :No-Such no-eval all" "(eval x)")
      (,(unknown-mark 1 ":No-Such")))
     ("disable and enable comments"
      ("; mallet:disable nope" "(list 1)" "; mallet:enable nope")
      (,(unknown-mark 1 "nope") ,(unknown-mark 3 "nope")))
     ("declaim and declare"
      ("(declaim (mallet:suppress-next :nope))" "(list 1)"
       "(declaim (mallet:disable \"Nix\") (mallet:suppress-function :zilch foo))"
       "(locally (declare (mallet:suppress :nada)) (list 1))")
      (,(unknown-mark 1 ":nope") ,(unknown-mark 3 "\"Nix\"") ,(unknown-mark 3 ":zilch")
       ,(unknown-mark 4 ":nada")))
     ("rules that are turned off and aliases"
      ("; mallet:suppress no-allow-other-keys eval-usage all" "(eval x)")
      ())
     ("reason and nothing after"
      ("(list 1)" "; mallet:suppress nope -- why")
      ((2 "stale-suppression"
          "suppression for nope has no effect: no rule of this name is loaded (reason: \"why\")")))
     ("loaded custom rule that is not enabled"
      (,(progn (mallet/rule:read-rules
                "(define-rule custom-loaded-only (:match (cl:terpri)) (:severity :info) (:message \"m\"))")
               "; mallet:suppress custom-loaded-only")
       "(list 1)")
      ()))))

(deftest directives-read-rule-names-alike
  (dolist (name '(":no-eval" "\"no-eval\"" "no-eval" "#:no-eval" "mallet:no-eval" "other::no-eval"
                  ":NO-EVAL" "\":No-Eval\"" "No-Eval" ":eval-usage" "eval-usage" ":all" "ALL"))
    (check-suppression-cases
     (loop for (label . lines) in
           `(("suppress-next" "(declaim (mallet:suppress-next ~A))" "(eval x)")
             ("suppress-function" "(declaim (mallet:suppress-function ~A f))" "(defun f (x) (eval x))")
             ("disable" "(declaim (mallet:disable ~A))" "(eval x)")
             ("enable" "(declaim (mallet:disable :all))" "(declaim (mallet:enable ~A))" "(eval x)")
             ("suppress" "(locally (declare (mallet:suppress ~A)) (eval x))")
             ("comment suppress" "; Mallet:Suppress ~A" "(eval x)")
             ("comment disable" "; MALLET:DISABLE ~A" "(eval x)")
             ("comment enable" "; mallet:disable all" "; Mallet:ENABLE ~A" "(eval x)"))
           for enable-p = (search "enable" label)
           collect (list (format nil "~A ~A" label name)
                         (mapcar (lambda (line) (format nil line name)) lines)
                         (cond
                           ((not enable-p) ())
                           ;; The disable all before it then hides nothing.
                           (t (list (unused-mark 1 "ALL")
                                    (list (length lines) "no-eval")))))))))

(defun ineffective-mark (line message)
  (list line "stale-suppression" message))

(deftest ineffective-directives-say-what-to-write
  (let ((top "; write (declaim (mallet:~A ...)) at top level")
        (next "; write (declaim (mallet:suppress-next ...)) before the form, or (declare (mallet:suppress ...)) in its body"))
    (flet ((declare-mark (line word instead)
             (ineffective-mark line (format nil "mallet:~A in declare has no effect~?" word instead (list word))))
           (nested-mark (line word)
             (ineffective-mark line (format nil "mallet:~A inside another form has no effect~?" word top (list word))))
           (unapplied-mark (line)
             (ineffective-mark line "mallet:suppress has no effect in this declare; write (declaim (mallet:suppress-next ...)) before the form"))
           (empty-mark (line word written)
             (ineffective-mark line (format nil "mallet:~A has no effect: it names no rule; write ~A" word written))))
      (check-suppression-cases
       `(("declaim suppress"
          ("(declaim (mallet:suppress :no-eval))" "(eval x)")
          (,(ineffective-mark 1 (concatenate 'string "mallet:suppress in declaim has no effect" next))
           (2 "no-eval")))
         ("top-level declare suppress"
          ("(declare (mallet:suppress :no-eval))" "(eval x)")
          (,(ineffective-mark 1 (concatenate 'string "mallet:suppress in a top-level declare has no effect" next))
           (2 "no-eval")))
         ("top-level declare disable"
          ("(declare (mallet:disable :no-eval))" "(eval x)")
          (,(declare-mark 1 "disable" top) (2 "no-eval")))
         ("region and next directives inside declare"
          ("(locally (declare (mallet:disable :no-eval) (mallet:enable :no-eval)) (eval x))"
           "(defun f () (declare (mallet:suppress-next :no-eval) (mallet:suppress-function :no-eval f)) (eval x))")
          (,(declare-mark 1 "disable" top) ,(declare-mark 1 "enable" top) (1 "no-eval")
           ,(declare-mark 2 "suppress-function" top)
           ,(declare-mark 2 "suppress-next" "; write (declaim (mallet:~A ...)) before the form")
           (2 "no-eval")))
         ("disable and enable inside another form"
          ("(progn (declaim (mallet:disable :no-eval)) (eval x))"
           "(progn (declaim (mallet:enable :no-eval)) (eval x))")
          (,(nested-mark 1 "disable") (1 "no-eval") ,(nested-mark 2 "enable") (2 "no-eval")))
         ("suppress-function inside another form"
          ("(progn (declaim (mallet:suppress-function :no-eval f)))" "(defun f (x) (eval x))")
          (,(nested-mark 1 "suppress-function") (2 "no-eval")))
         ("declare where it is not applied"
          ("(dolist (a b) (declare (mallet:suppress :no-eval)) (eval a))"
           "(when a (declare (mallet:suppress :no-eval)) (eval a))"
           "(defun f (x) \"doc\" (declare (mallet:suppress :no-eval)) (eval x))")
          (,(unapplied-mark 1) (1 "no-eval") ,(unapplied-mark 2) (2 "no-eval")
           ,(unapplied-mark 3) (3 "no-eval")))
         ("no rule named"
          ("(declaim (mallet:disable))" "(declaim (mallet:enable))" "(declaim (mallet:suppress-next))"
           "(eval x)" "(declaim (mallet:suppress-function))" "; mallet:enable"
           "; mallet:disable -- why")
          (,(empty-mark 1 "disable" "(declaim (mallet:disable :rule-name)), or :all")
           ,(empty-mark 2 "enable" "(declaim (mallet:enable :rule-name)), or :all")
           ,(empty-mark 3 "suppress-next" "(declaim (mallet:suppress-next :rule-name)), or :all")
           (4 "no-eval")
           ,(empty-mark 5 "suppress-function" "(declaim (mallet:suppress-function :rule-name name)), or :all")
           ,(empty-mark 6 "enable" "; mallet:enable rule-name, or all")
           ,(empty-mark 7 "disable" "; mallet:disable rule-name, or all (reason: \"why\")")))
         ("quoted data and applied declarations are quiet"
          ("'(declare (mallet:disable :no-eval))" "'(progn (declaim (mallet:suppress)))"
           "(defun f (x) (declare (ignore x) (mallet:suppress :no-eval)) (eval 1))")
          ()))))))

(deftest disables-that-hide-nothing-are-reported
  (dolist (form '(:comment :declaim))
    (flet ((marks (&rest steps)
             (sort (loop for (line nil name) in (region-marks
                                                 (region-source form steps)
                                                 (mapcan #'preset:find-built-in-rules
                                                         '("no-eval" "bare-float-literal"
                                                           "trailing-whitespace" "stale-suppression")))
                         collect (list line name))
                   #'< :key #'first)))
      (testing (string-downcase form)
        (dolist (name '("no-eval" "bare-float-literal" "trailing-whitespace" "all"))
          (ok (equal '((1 "stale-suppression")) (marks `(:disable ,name) "(list 1)")) name)
          (ok (equal '((1 "stale-suppression"))
                     (marks `(:disable ,name) `(:enable ,name) "(list 1)"))
              name))
        ;; Off, unknown to the run, or stale-suppression itself.
        (ok (null (marks '(:disable "needless-let*" "stale-suppression") "(list 1)")))
        (ok (null (marks '(:disable "no-eval") "(eval x)")))
        (ok (null (marks '(:disable "all") "(list 2.0)")))
        (ok (null (marks '(:disable "no-eval" "all") "(eval x)"))
            "one violation serves both names")
        ;; The later directive is the one in force.
        (ok (equal '((1 "stale-suppression"))
                   (marks '(:disable "no-eval") '(:disable "no-eval") "(eval x)")))
        (ok (null (marks '(:disable "no-eval") "(eval x)" '(:disable "no-eval") "(eval y)")))
        (ok (equal '((1 "stale-suppression"))
                   (marks '(:disable "all") '(:disable "no-eval") "(eval x)")))
        (ok (equal '((4 "stale-suppression"))
                   (marks '(:disable "all") '(:enable "no-eval") "(list 2.0)"
                          '(:disable "no-eval") '(:enable "no-eval"))))
        (ok (null (marks '(:disable "all") '(:enable "no-eval") "(list 2.0)")))))))

(defun rules-named (&rest names)
  (loop for name in names append (preset:find-built-in-rules name)))

(defun reported (source rules &optional (path "sibling.lisp"))
  "Return (rule-name text) for each diagnostic in SOURCE."
  (loop for diagnostic in (lint:lint source path rules)
        collect (list (rule:diagnostic-rule-name diagnostic)
                      (subseq source (rule:diagnostic-start diagnostic)
                              (rule:diagnostic-end diagnostic)))))

(deftest runtime-rules-share-exemptions
  (loop for (name form) in '(("no-eval" "(eval x)")
                             ("runtime-intern" "(intern x)")
                             ("runtime-unintern" "(unintern x)")
                             ("no-ignore-errors" "(ignore-errors x)"))
        for rules = (rules-named name)
        do (testing name
             (dolist (wrapper '("(defmacro m (x) ~A)"
                                "(eval-when (:compile-toplevel) ~A)"
                                "(eval-when (:load-toplevel) ~A)"
                                "(eval-when (:compile-toplevel :load-toplevel) ~A)"
                                "(eval-when (compile load) ~A)"
                                "(eval-when () ~A)"))
               (let ((source (format nil wrapper form)))
                 (ok (null (reported source rules)) source)))
             (dolist (wrapper '("~A"
                                "(defun f (x) ~A)"
                                "(eval-when (:execute) ~A)"
                                "(eval-when (:load-toplevel eval) ~A)"
                                "(eval-when (:compile-toplevel :load-toplevel :execute) ~A)"))
               (let ((source (format nil wrapper form)))
                 (ok (= 1 (length (reported source rules))) source))))))

(deftest defgeneric-and-continuable-case-siblings
  (let ((rules (rules-named "mixed-optional-and-key" "no-allow-other-keys")))
    (ok (equal '(("mixed-optional-and-key" "(a &optional b &key c &allow-other-keys)")
                 ("no-allow-other-keys" "(a &optional b &key c &allow-other-keys)"))
               (reported "(defgeneric f (a &optional b &key c &allow-other-keys))" rules)))
    (ok (= 2 (length (reported "(defgeneric (setf f) (v &optional b &key &allow-other-keys))" rules))))
    (dolist (source '("(defgeneric f ())" "(defgeneric f)" "'(defgeneric f (&key &allow-other-keys))"))
      (ok (null (reported source rules)) source)))
  (let ((rules (rules-named "wrong-otherwise")))
    (dolist (operator '("ecase" "etypecase" "ccase" "ctypecase"))
      (dolist (head '("t" "otherwise"))
        (let ((source (format nil "(~A x (a 1) (~A 2))" operator head)))
          (ok (= 1 (length (lint:lint source "sibling.lisp" rules))) source)))
      (let ((source (format nil "(~A x (a 1))" operator)))
        (ok (null (reported source rules)) source)))))

(deftest local-function-parameters-are-checked
  (let ((rules (rules-named "unused-variables")))
    (dolist (operator '("flet" "labels"))
      (flet ((found (lambda-list body)
               (reported (format nil "(~A ((h ~A ~A)) (h))" operator lambda-list body) rules)))
        (ok (equal '(("unused-variables" "x")) (found "(x)" "1")) operator)
        (ok (equal '(("unused-variables" "k") ("unused-variables" "p"))
                   (found "(&key k p)" "1")))
        (ok (equal '(("unused-variables" "o")) (found "(&optional (o 1))" "1")))
        (ok (null (found "(x)" "x")))
        (ok (null (found "(_x)" "1")))
        (ok (null (found "(x)" "(declare (ignore x)) 1")))
        (ok (null (found "(x)" "(declare (ignorable x)) 1")))
        (ok (null (found "(x)" "")))
        (ok (null (found "()" "1")))))
    (ok (null (reported "(macrolet ((m (x) 1)) (m 2))" rules)))))

(deftest form-rules-skip-disabled-forms
  (let* ((rules (preset:preset-rules :all))
         (source-only (remove-if-not (lambda (rule)
                                       (or (rule:rule-text-check rule) (rule:rule-token-check-p rule)))
                                     rules))
         (stale (rules-named "stale-suppression"))
         (form-rules (set-difference rules (append source-only stale))))
    (loop for (form path) in '(("(eval x)") ("(if x 1)") ("(error \"x\")") ("(defvar y 1)")
                               ("(progn (defconstant z 1))") ("(defpackage :p (:use :cl))")
                               ("(defun f (a) 1)") ("(flet ((h () 1)) nil)")
                               ("(let* ((a 1) (b 2)) (list a b))") ("(loop for i in x collect 1)")
                               ("(case x (a 1))") ("(defgeneric f (&key &allow-other-keys))")
                               ("(coalton-toplevel (define (f x) x))")
                               ("(defsystem \"x\" :components ((:file :a)))" "x.asd"))
          for file = (or path "sibling.lisp")
          do (ok (lint:lint form file form-rules) (format nil "reports without a guard: ~A" form))
             (dolist (guard '("#+nil" "#+(or)" "#-(and)" "#+NIL" "#+sbcl #+nil"))
               (dolist (wrapper '("~A ~A" "(progn ~A ~A)"))
                 (let ((source (format nil wrapper guard form)))
                   (ok (null (reported source form-rules file)) source)))))
    (dolist (source '("(error #+nil \"x\" 'my-error)" "#-nil (defun f () nil) #+(or) (eval x)"))
      (ok (null (reported source (rules-named "no-eval" "error-without-custom-condition"))) source))
    (testing "text and token rules still report"
      (ok (equal '(("bare-float-literal" "1.5"))
                 (reported "#+nil (f 1.5)" (rules-named "bare-float-literal")))))))

(deftest coalton-floats-and-nested-definition-names
  (let ((rules (rules-named "bare-float-literal")))
    (dolist (source '("(coalton-toplevel (define v 1.5))"
                      "(progn (coalton:coalton-toplevel (define v 1.5)))"))
      (ok (null (reported source rules)) source))
    (ok (equal '(("bare-float-literal" "2.5"))
               (reported "(coalton-toplevel (define v (+ 1.5 (lisp F () 2.5))))" rules)))
    (ok (= 2 (length (reported "(coalton-toplevel (define v (lisp F () (+ 1.5 2.5))))" rules))))
    (ok (= 1 (length (reported "(coalton-toplevel) 1.5" rules)))))
  (let ((rules (rules-named "special-variable-naming" "constant-naming")))
    (dolist (wrapper '("~A" "(progn ~A)" "(let () (eval-when (:execute) ~A))"))
      (ok (equal '(("special-variable-naming" "y"))
                 (reported (format nil wrapper "(defvar y 1)") rules)))
      (ok (equal '(("constant-naming" "z"))
                 (reported (format nil wrapper "(defconstant z 1)") rules))))))

(deftest closing-paren-reports-in-disabled-forms
  (let ((rules (rules-named "closing-paren-on-own-line"))
        (form (format nil "(progn~% (list 1~%  )~% )")))
    (ok (= 2 (length (reported form rules))))
    (dolist (guard '("#+nil" "#+(or)" "#-(and)" "#+sbcl #+nil"))
      (dolist (wrapper '("~A ~A" "(progn ~A ~A)"))
        (let ((source (format nil wrapper guard form)))
          (ok (equal (reported form rules) (reported source rules)) source))))))

(deftest coalton-lisp-body-floats-behind-reader-conditionals
  (let ((rules (rules-named "bare-float-literal")))
    (dolist (guard '("#+sbcl" "#-sbcl" "#+nil" "#+(or)" "#-(and)" "#+sbcl #+nil"))
      (dolist (body '("~A 1.5" "~A (f 1.5)" "(f ~A 1.5)"))
        (let ((source (format nil "(coalton-toplevel (define v (lisp F () ~?)))" body (list guard))))
          (ok (equal '(("bare-float-literal" "1.5")) (reported source rules)) source))))
    (dolist (head '("#+a F #-a G ()" "#-a F ()" "#+nil F G ()" "F #+a (x) #-a ()" "F #-a ()"))
      (let ((source (format nil "(coalton-toplevel (define v (lisp ~A 1.5)))" head)))
        (ok (equal '(("bare-float-literal" "1.5")) (reported source rules)) source)))
    (dolist (source '("(coalton-toplevel #+sbcl (define v 1.5))"
                      "(coalton-toplevel (define v (f #+nil 1.5 #-sbcl (g 2.5))))"
                      "(coalton-toplevel (define v (let ((lisp 1.5)) lisp)))"
                      "(coalton-toplevel (define v (let ((lisp #+a 1.5 #-a 2.5)) lisp)))"))
      (ok (null (reported source rules)) source))))

(defun package-entry-messages (source &optional packages)
  "The (line . message) of each :package-entry diagnostic for SOURCE."
  (let ((text (source:make-source source)))
    (loop for diagnostic in (lint:lint source "example.lisp"
                                       (mapcar (lambda (rule)
                                                 (rule:with-rule-options rule :packages packages))
                                               (preset:find-built-in-rules "package-entry")))
          collect (cons (nth-value 0 (source:offset-line-column text (rule:diagnostic-start diagnostic)))
                        (diagnostic-message diagnostic)))))

(defun below-message (target group entry)
  (format nil "~A is below the private ~A. Use ~A, and export from it what outside code needs."
          target group entry))

(defun undeclared-message (package group)
  (format nil "Package ~A is below ~A, which :package-entry does not declare. Add one of these ~
               lines to :packages: (\"~A/*\" :private :entry \"~A\") (change the entry if it is ~
               another package) or (\"~A/*\" :public :reason \"...\")"
          package group group group group))

(deftest package-entry-references
  (let ((lines '(("app/part/*" :private :entry "app/part"))))
    (flet ((messages (source) (package-entry-messages source lines))
           (below (line target)
             (cons line (below-message target "app/part/*" "app/part"))))
      (testing "each clause, at any depth and ignoring case"
        (dolist (clause '("(:use #:app/part/x)" "(:import-from \"APP/PART/X\" #:a)"
                          "(:shadowing-import-from :App/Part/x #:a)"
                          "(:local-nicknames (#:n #:app/part/x))" "(:mix #:app/part/x)"
                          "(:reexport #:app/part/x)" "(:use-reexport #:app/part/x)"
                          "(:mix-reexport #:app/part/x)" "#+sbcl (:use #+sbcl #:app/part/x)"))
          (dolist (operator '("defpackage" "uiop:define-package"))
            (let ((found (messages (format nil "(~A #:other ~A)" operator clause))))
              (ok (and (= 1 (length found))
                       (search "is below the private app/part/*. Use app/part," (cdr (first found))))
                  (format nil "~A ~A: ~S" operator clause found))))))
      (testing "qualified symbols, one report for each pair at its first occurrence"
        (ok (equal (list (below 1 "app/part/x/deep") (below 3 "App/Part/y")
                         (below 6 "app/part/x/deep"))
                   (messages "(app/part/x/deep:f)
(APP/PART/X/DEEP::g)
'App/Part/y::z
(in-package #:other)
\"app/part/z:s\" ; app/part/z:s
(app/part/x/deep:f) (app/part/x/deep:g)"))))
      (testing "inside is free"
        (dolist (source '("(app/part:f) (app/other:f) (app/partial/x:f)"
                          "(in-package #:app/part) (app/part/x:f)"
                          "(in-package :APP/PART/Y/Z) (app/part/x:f)"
                          "(defpackage #:app/part/y (:use #:app/part/x)) (in-package #:app/part/y)
                           (app/part/x::f)"
                          "(progn (in-package #:app/part) (app/part/x:f))"
                          "(defpackage #:app/part/y (:nicknames #:y)) (in-package #:y) (app/part/x:f)"
                          "#+(or) (app/part/x:f) '(defpackage #:o (:use #:app/part/x))"
                          "(defpackage #:o (:export #:app/part/x) (:intern \"app/part/x\"))"))
          (ok (null (remove-if-not (lambda (found) (search "private" (cdr found))) (messages source)))
              source)))
      (testing "a clause counts as its own package, not the current one"
        (ok (equal (list (below 2 "app/part/x"))
                   (messages "(in-package #:app/part)
(defpackage #:o (:use #:app/part/x))"))))
      (testing "a local nickname is read as its package"
        (ok (null (messages "(defpackage #:o (:local-nicknames (#:app/part/x #:cl)))
(in-package #:o) (app/part/x:car nil)")))))
    (testing "the entry below the group"
      (ok (equal (list (cons 1 (below-message "app/part/x" "App/Part/*" "app/part/api")))
                 (package-entry-messages "(app/part/api:f) (app/part:f) (app/part/x:f)"
                                         '(("App/Part/*" :private :entry "app/part/api"))))
          "group spelled as configured")
      (ok (null (package-entry-messages "(APP/PART/API:f)"
                                        '(("app/part/*" :private :entry "app/part/api"))))))
    (testing "a public line adds and lifts nothing"
      (let ((lines '(("a/b/*" :private :entry "a/b") ("a/b/c/*" :public :reason "r"))))
        (ok (equal (list (cons 1 (below-message "a/b/c/d" "a/b/*" "a/b")))
                   (package-entry-messages "(a/b/c/d:f)" lines)))
        (ok (null (package-entry-messages "(in-package #:a/b/e) (a/b/c/d:f)" lines))))
      (ok (null (package-entry-messages "(a/b/c:f)" '(("a/b/*" :public :reason "r"))))))
    (testing "several private lines"
      (dolist (lines '((("a/b/*" :private :entry "a/b") ("a/b/c/*" :private :entry "a/b/c"))
                       (("a/b/c/*" :private :entry "a/b/c") ("a/b/*" :private :entry "a/b"))))
        (ok (equal (list (cons 1 (below-message "a/b/c/d" "a/b/*" "a/b")))
                   (package-entry-messages "(a/b/c/d:f)" lines)))
        (ok (equal (list (cons 1 (below-message "a/b/c/d" "a/b/c/*" "a/b/c")))
                   (package-entry-messages "(in-package #:a/b/e) (a/b/c/d:f)" lines)))))))

(deftest package-entry-undeclared-groups
  (testing "one for each group, at its first definition"
    (ok (equal (list (cons 1 (undeclared-message "App/b/C" "App/b"))
                     (cons 3 (undeclared-message "app/b/e/f" "app/b/e")))
               (package-entry-messages "(defpackage #:App/b/C)
(uiop:define-package #:app/B/d)
(define-package \"app/b/e/f\")
(defpackage #:app/g) (defpackage #:h) (in-package #:app/x/y)"))))
  (testing "a line for the group itself is needed, whatever covers it"
    (ok (equal (list (cons 1 (undeclared-message "a/b/c/d" "a/b/c")))
               (package-entry-messages "(defpackage #:a/b/c/d)"
                                       '(("a/b/*" :private :entry "a/b")))))
    (dolist (line '(("A/B/C/*" :private :entry "a/b/c") ("a/b/c/*" :public :reason "r")))
      (ok (null (package-entry-messages "(defpackage #:a/b/c/d)" (list line)))))))

(deftest package-entry-preset-membership
  (ok (= 1 (length (preset:find-built-in-rules "package-entry"))))
  (dolist (name '(:default :strict :all))
    (ok (not (member "package-entry" (preset:preset-rules name) :key #'rule-name :test #'equal))
        (string name))))
