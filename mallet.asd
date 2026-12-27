(defsystem "mallet"
  :version "0.10.1"
  :description "A sensible Common Lisp linter that catches mistakes, not style"
  :author "Eitaro Fukamachi <e.arrows@gmail.com>"
  :license "MIT"
  :depends-on ("mallet/core-cli")
  :in-order-to ((test-op (test-op "mallet/tests"))
                (program-op (program-op "mallet/executable")))
  :components
  ((:file "core/app/public")))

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
  :depends-on ("mallet" "cl-ppcre" "rove" "yason")
  :pathname "tests"
  :components
  ((:file "docstring-test-utils")
   (:file "errors-test")
   (:file "init-test" :depends-on ("docstring-test-utils"))
   (:file "formatter-test")
   (:file "format-stream-separation-test")
   (:file "public-api-docstrings-test" :depends-on ("docstring-test-utils"))
   (:file "rules/text-formatting-test"))
  :perform (test-op (o c) (symbol-call :rove '#:run c)))

(defsystem "mallet/core"
  :depends-on ("eclector" "trivial-glob" (:feature :sbcl "sb-posix"))
  :components
  ((:file "core/source/text")
   (:file "core/source/platform")
   (:file "core/syntax/trivia" :depends-on ("core/source/text"))
   (:file "core/syntax/node" :depends-on ("core/syntax/trivia"))
   (:file "core/syntax/feature" :depends-on ("core/syntax/node"))
   (:file "core/syntax/reader" :depends-on ("core/source/platform" "core/syntax/node" "core/syntax/trivia" "core/syntax/feature"))
   (:file "core/syntax/verify" :depends-on ("core/syntax/node" "core/syntax/trivia"))
   (:file "core/analysis/symbol-resolve" :depends-on ("core/syntax/node"))
   (:file "core/analysis/project" :depends-on ("core/syntax/node"))
   (:file "core/analysis/package-table" :depends-on ("core/analysis/project"))
   (:file "core/analysis/definition" :depends-on ("core/analysis/package-table"))
   (:file "core/analysis/package-reference" :depends-on ("core/analysis/package-table"))
   (:file "core/analysis/symbol-use" :depends-on ("core/analysis/package-table" "core/analysis/symbol-resolve"))
   (:file "core/analysis/shape" :depends-on ("core/syntax/node"))
   (:file "core/analysis/cl-shapes" :depends-on ("core/analysis/shape" "core/analysis/symbol-resolve"
                                                                  "core/syntax/feature"))
   (:file "core/analysis/layout" :depends-on ("core/syntax/node" "core/analysis/cl-shapes"))
   (:file "core/analysis/region" :depends-on ("core/source/platform" "core/analysis/cl-shapes"))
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
   (:file "core/analysis/metrics" :depends-on ("core/analysis/definition" "core/analysis/shape"))
   (:file "core/rule/api" :depends-on ("core/rule/rule" "core/analysis/metrics"
                                      "core/analysis/package-reference"))
   (:file "core/engine/index" :depends-on ("core/rule/rule"))
   (:file "core/engine/traverse" :depends-on ("core/engine/index"))
   (:file "core/engine/suppression" :depends-on ("core/rule/api" "core/analysis/region"))
   (:file "core/engine/lint" :depends-on ("core/engine/traverse" "core/engine/suppression"))
   (:file "core/rules/token" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/text" :depends-on ("core/rule/api"))
   (:file "core/rules/package" :depends-on ("core/rule/api"))
   (:file "core/rules/package-entry" :depends-on ("core/rule/api"))
   (:file "core/rules/asdf" :depends-on ("core/rule/api"))
   (:file "core/rules/form-walk" :depends-on ("core/rule/api"))
   (:file "core/rules/metrics" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/docstring" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/naming" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/coalton" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/error-usage" :depends-on ("core/rules/form-walk"))
   (:file "core/rules/interned-package-symbol" :depends-on ("core/rules/form-walk"))
   (:module "core/rules" :depends-on ("core/rules/text" "core/rules/token" "core/rules/package" "core/rules/asdf"
                                    "core/rules/package-entry"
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
   (:file "core/app/config" :depends-on ("core/source/platform" "core/rules" "core/syntax/reader"))
   (:file "core/app/fix-plan" :depends-on ("core/analysis/cl-shapes" "core/analysis/layout"
                                         "core/rule/rule" "core/syntax/reader"))
   (:file "core/app/text-format" :depends-on ("core/source/text" "core/rule/rule"))
   (:file "core/app/project" :depends-on ("core/source/platform" "core/analysis/project" "core/syntax/reader" "core/rule/rule"))
   (:file "core/app/fix-files" :depends-on ("core/source/platform" "core/app/fix-plan" "core/app/project" "core/engine/lint"))
   (:file "core/app/dev-lint" :depends-on ("core/engine/lint"
                                          "core/app/project"))))

(defsystem "mallet/spec"
  :depends-on ("mallet/core-cli" "rove")
  :components
  ((:file "spec/source")
   (:file "spec/config")
   (:file "spec/file-cases")
   (:file "spec/syntax" :depends-on ("spec/file-cases"))
   (:file "spec/brackets")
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

(defsystem "mallet/core-bench"
  :depends-on ("mallet/core")
  :components
  ((:file "tools/bench")))

(defsystem "mallet/core-cli"
  :depends-on ("mallet/core")
  :components
  ((:file "core/app/errors")
   (:file "core/app/violation")
   (:file "core/app/glob")
   (:file "core/app/formatter" :depends-on ("core/app/violation"))
   (:file "core/app/init" :depends-on ("core/app/errors" "core/app/formatter"))
   (:file "src/main" :depends-on ("core/app/errors"))
   (:file "core/app/cli" :depends-on ("core/app/formatter" "core/app/glob" "core/app/init"
                                      "src/main"))))
