(defsystem "mallet"
  :version "0.9.3"
  :description "A sensible Common Lisp linter that catches mistakes, not style"
  :author "Eitaro Fukamachi <e.arrows@gmail.com>"
  :license "MIT"
  :depends-on ("mallet/core-cli")
  :in-order-to ((test-op (test-op "mallet/tests"))
                (program-op (program-op "mallet/executable")))
  :components
  ((:file "core/app/public")))

(defsystem "mallet/legacy"
  :depends-on ("alexandria"
               "cl-interpol"
               "cl-ppcre"
               "eclector"
               (:feature :sbcl "sb-posix")
               "trivial-glob")
  :pathname "src"
  :serial t
  :components
  (;; Shared utilities
   (:file "utils")
   (:file "utils/scope")

   ;; Error conditions
   (:file "errors")

   ;; Core data structures
   (:file "violation")
   (:file "suppression")
   (:file "parser")

   ;; Parsing implementations
   (:module "parser-impl"
    :pathname "parser"
    :components
    ((:file "text")
     (:file "tokenizer")
     (:file "reader")
     (:file "loop")))

   ;; Rule system
   (:module "rules-impl"
    :pathname "rules"
    :serial t
    :components
    ((:file "base")
     (:file "coalton-base")
     (:file "text")
     (:file "forms/package-exports")
     (:module "tokens"
      :pathname "tokens"
      :components
      ((:file "bare-float-literal")
       (:file "double-colon-access")))
     (:module "forms"
      :pathname "forms"
      :components
      ((:file "control-flow")
       (:file "variables")
       (:file "local-functions")
       (:file "package")
       (:file "naming")
       (:file "lambda-list")
       (:file "asdf")
       (:file "asdf-defsystem")
       (:file "metrics")
       (:file "no-eval")
       (:file "runtime-intern")
       (:file "runtime-unintern")
       (:file "no-ignore-errors")
       (:file "error-usage")
       (:file "docstring")
       (:file "coalton")
       (:file "coalton-to-boolean")))
     (:file "stale-suppression")
     (:file "asdf-reader-conditional")))
   (:file "rules")

   ;; Configuration
   (:file "config")

   ;; Linting engine and formatters
   (:file "engine")
   (:file "formatter")
   (:file "fixer")
   (:file "init")

   (:file "main")))

(defsystem "mallet/executable"
  :description "Executable build target for Mallet. Depends on flexi-streams so that cl-unicode's build-time subsystem is resolvable in bundled (no-Quicklisp) environments."
  :depends-on ("mallet"
               "flexi-streams")
  :build-operation "program-op"
  :build-pathname "mallet"
  :entry-point "mallet:main"
  ;; ASDF's program-op on SBCL calls uiop:dump-image without compression.
  ;; Override perform so the released binary uses zstd core compression
  ;; (~5x smaller). The :before method on program-op still runs and sets
  ;; *image-entry-point* from :entry-point above.
  :perform (program-op (op c)
            (dump-image (output-file op c)
                        :executable t
                        #+sb-core-compression :compression
                        #+sb-core-compression t)))

(defsystem "mallet/tests"
  :depends-on ("mallet"
               "yason"
               "cl-ppcre"
               "rove")
  :pathname "tests"
  :serial t
  :components
  ((:file "errors-test")
   (:file "utils-test")
   (:file "config-test")
   (:file "config-directives-test")
   (:file "config-ignore-test")
   (:file "cli-parsing-test")
   (:file "fixer-test")
   (:file "fixer-robustness-test")
   (:file "fixer-dedup-test")
   (:file "formatter-test")
   (:file "suppression")
   (:file "suppression-declarations")
   (:file "suppression-integration")
   (:file "comment-directives")
   (:file "engine-comment-suppression")
   (:file "engine-cross-file-integration-test")
   (:file "engine-unreadable-file-test")
   (:file "engine-parse-once-test")
   (:file "init-test")
   (:file "engine-coalton-lisp-test")
   (:file "engine-coalton-lisp-dispatch-test")
   (:file "engine-coalton-lisp-fixture-test")
   (:file "preset-integration-test")
   (:file "list-rules-test")
   (:file "format-stream-separation-test")
   (:file "public-api-docstrings-test")
   (:file "redundant-stub-guard-test")
   (:file "docstring-test-utils")
   (:file "test-quality-regression-test")

   (:module "parser"
    :pathname "parser"
    :components
    ((:file "tokenizer-test")
     (:file "reader-test")
     (:file "loop-test")
     (:file "unknown-reader-macros")
     (:file "read-eval-security")
     (:file "deep-nesting-test")
     (:file "nesting-limit-test")))

   (:module "rules"
    :pathname "rules"
    :components
    ((:file "line-length-test")
     (:file "if-without-else-test")
     (:file "progn-in-conditional-test")
     (:file "redundant-progn-test")
     (:file "missing-otherwise-test")
     (:file "wrong-otherwise-test")
     (:file "unused-variables-test")
     (:file "needless-let-star-test")
     (:file "unused-local-nicknames-test")
     (:file "interned-package-symbol-test")
     (:file "unused-imported-symbols-test")
     (:file "text-formatting-test")
     (:file "closing-paren-on-own-line-test")
     (:file "naming")
     (:file "lambda-list")
     (:file "asdf")
     (:file "asdf-defsystem-test")
     (:file "asdf-reader-conditional-test")
     (:file "special-forms-test")
     (:file "with-macros-test")
     (:file "metrics-test")
     (:file "bare-float-literal-test")
     (:file "no-eval-test")
     (:file "runtime-intern-test")
     (:file "runtime-unintern-test")
     (:file "no-ignore-errors-test")
     (:file "no-package-use-test")
     (:file "double-colon-access-test")
     (:file "test-framework-detection-test")
     (:file "error-without-custom-condition-test")
     (:file "docstring-utilities-test")
     (:file "missing-docstring-test")
     (:file "missing-package-docstring-test")
     (:file "missing-variable-docstring-test")
     (:file "missing-struct-docstring-test")
     (:file "one-package-per-file-test")
     (:file "rule-type-system-test")
     (:file "stale-suppression-test")
     (:file "package-exports-test")
     (:file "coalton-base-test")
     (:file "coalton-rule-base-test")
     (:file "coalton-missing-declare-test")
     (:file "coalton-missing-to-boolean-test")
     (:file "coalton-cyclomatic-complexity-test"))))

  :perform (test-op (o c) (symbol-call :rove '#:run c)))

(defsystem "mallet/core"
  :depends-on ("eclector" "trivial-glob" "sb-posix")
  :components
  ((:file "core/source/text")
   (:file "core/syntax/trivia" :depends-on ("core/source/text"))
   (:file "core/syntax/node" :depends-on ("core/syntax/trivia"))
   (:file "core/syntax/feature")
   (:file "core/syntax/reader" :depends-on ("core/syntax/node" "core/syntax/trivia" "core/syntax/feature"))
   (:file "core/syntax/verify" :depends-on ("core/syntax/node" "core/syntax/trivia"))
   (:file "core/analysis/symbol-resolve" :depends-on ("core/syntax/node"))
   (:file "core/analysis/project" :depends-on ("core/syntax/node"))
   (:file "core/analysis/package-table" :depends-on ("core/analysis/project"))
   (:file "core/analysis/definition" :depends-on ("core/analysis/package-table"))
   (:file "core/analysis/symbol-use" :depends-on ("core/analysis/package-table"))
   (:file "core/analysis/shape" :depends-on ("core/syntax/node"))
   (:file "core/analysis/cl-shapes" :depends-on ("core/analysis/shape" "core/analysis/symbol-resolve"
                                                                  "core/syntax/feature"))
   (:file "core/analysis/layout" :depends-on ("core/syntax/node" "core/analysis/cl-shapes"))
   (:file "core/analysis/region" :depends-on ("core/analysis/cl-shapes"))
   (:file "core/analysis/binding" :depends-on ("core/analysis/region"))
   (:file "core/analysis/lambda-list" :depends-on ("core/analysis/region"))
   (:file "core/analysis/function-reference" :depends-on ("core/analysis/region"))
   (:file "core/rule/pattern" :depends-on ("core/syntax/reader" "core/analysis/symbol-resolve"))
   (:file "core/rule/match" :depends-on ("core/rule/pattern" "core/analysis/region"))
   (:file "core/rule/template" :depends-on ("core/rule/pattern" "core/syntax/trivia"))
   (:file "core/rule/rule" :depends-on ("core/rule/match" "core/analysis/function-reference"
                                      "core/analysis/lambda-list" "core/analysis/binding" "core/analysis/region"
                                      "core/syntax/reader" "core/rule/template"
                                      "core/source/text" "core/analysis/symbol-use"
                                      "core/analysis/definition"))
   (:file "core/analysis/metrics" :depends-on ("core/analysis/definition"))
   (:file "core/rule/api" :depends-on ("core/rule/rule" "core/analysis/metrics"))
   (:file "core/engine/index" :depends-on ("core/rule/rule"))
   (:file "core/engine/traverse" :depends-on ("core/engine/index"))
   (:file "core/engine/suppression" :depends-on ("core/rule/api" "core/analysis/region"))
   (:file "core/engine/lint" :depends-on ("core/engine/traverse" "core/engine/suppression"))
   (:file "core/rules/token" :depends-on ("core/rule/api"))
   (:file "core/rules/text" :depends-on ("core/rule/api"))
   (:file "core/rules/package" :depends-on ("core/rule/api"))
   (:file "core/rules/asdf" :depends-on ("core/rule/api"))
   (:file "core/rules/form-walk" :depends-on ("core/rule/api"))
   (:file "core/rules/metrics" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/docstring" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/naming" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/coalton" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/error-usage" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/interned-package-symbol" :depends-on ("core/rules/form-walk"))
   (:module "core/rules" :depends-on ("core/rules/text" "core/rules/token" "core/rules/package" "core/rules/asdf"
                                    "core/rules/docstring" "core/rules/metrics" "core/rules/naming" "core/rules/coalton"
                                    "core/rules/error-usage" "core/rules/interned-package-symbol")
    :components
    ((:file "preset")
     (:static-file "no-eval.mallet.lisp")
     (:static-file "runtime-intern.mallet.lisp")
     (:static-file "runtime-unintern.mallet.lisp")
     (:static-file "no-ignore-errors.mallet.lisp")
     (:static-file "asdf-operate-in-perform.mallet.lisp")
     (:static-file "missing-else.mallet.lisp")
     (:static-file "progn-in-conditional.mallet.lisp")
     (:static-file "redundant-progn.mallet.lisp")
     (:static-file "missing-otherwise.mallet.lisp")
     (:static-file "wrong-otherwise.mallet.lisp")
     (:static-file "mixed-optional-and-key.mallet.lisp")
     (:static-file "no-allow-other-keys.mallet.lisp")
     (:static-file "unused-local-functions.mallet.lisp")
     (:static-file "unused-loop-variables.mallet.lisp")
     (:static-file "needless-let-star.mallet.lisp")
     (:static-file "unused-variables.mallet.lisp"))
    :perform (load-op :after (operation component)
               (declare (ignore operation))
               (symbol-call :mallet/core/rules/preset :load-built-in-rules
                            (loop for child in (component-children component)
                                  when (typep child 'static-file)
                                    collect (component-pathname child)))))
   (:file "core/app/config" :depends-on ("core/rules"))
   (:file "core/app/fix-plan" :depends-on ("core/analysis/cl-shapes" "core/analysis/layout"
                                         "core/rule/rule" "core/syntax/reader"))
   (:file "core/app/text-format" :depends-on ("core/source/text" "core/rule/rule"))
   (:file "core/app/project" :depends-on ("core/analysis/project" "core/syntax/reader" "core/rule/rule"))
   (:file "core/app/fix-files" :depends-on ("core/app/fix-plan" "core/app/project" "core/engine/lint"))
   (:file "core/app/dev-lint" :depends-on ("core/app/text-format" "core/engine/lint"
                                          "core/rules" "core/app/project"))))

(defsystem "mallet/spec"
  :depends-on ("mallet/core" "mallet/core-corpus-diff" "rove")
  :components
  ((:file "spec/source")
   (:file "spec/config")
   (:file "spec/file-cases")
   (:file "spec/syntax" :depends-on ("spec/file-cases"))
   (:file "spec/layer-check")
   (:file "spec/resolve" :depends-on ("spec/file-cases"))
   (:file "spec/region" :depends-on ("spec/file-cases"))
   (:file "spec/reference" :depends-on ("spec/file-cases"))
   (:file "spec/pattern" :depends-on ("spec/file-cases"))
   (:file "spec/rule" :depends-on ("spec/file-cases"))
   (:file "spec/expected-diff")
   (:file "spec/fix-plan" :depends-on ("spec/file-cases" "spec/expected-diff"))
   (:file "spec/engine" :depends-on ("spec/rule" "spec/file-cases"))
   (:file "spec/rules" :depends-on ("spec/rule" "spec/file-cases" "spec/layer-check"))
   (:file "spec/project-index" :depends-on ("spec/file-cases"))))

(defsystem "mallet/core-corpus-diff"
  :depends-on ("mallet/legacy" "mallet/core")
  :components
  ((:file "tools/corpus-diff")))

(defsystem "mallet/core-bench"
  :depends-on ("mallet/core")
  :components
  ((:file "tools/bench")))

(defsystem "mallet/core-cli"
  :depends-on ("mallet/legacy" "mallet/core")
  :components
  ((:file "core/app/cli")))
