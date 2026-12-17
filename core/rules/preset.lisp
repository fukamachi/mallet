(defpackage #:mallet/core/rules/preset
  (:use #:cl)
  (:import-from #:mallet/core/rules/no-eval #:*no-eval-rules*)
  (:import-from #:mallet/core/rules/runtime-intern #:*runtime-intern-rules*)
  (:import-from #:mallet/core/rules/runtime-unintern #:*runtime-unintern-rules*)
  (:import-from #:mallet/core/rules/no-ignore-errors #:*no-ignore-errors-rules*)
  (:import-from #:mallet/core/rules/asdf-operate-in-perform #:*asdf-operate-in-perform-rules*)
  (:export #:built-in-rules))
(in-package #:mallet/core/rules/preset)

(defun built-in-rules ()
  (append *no-eval-rules* *runtime-intern-rules* *runtime-unintern-rules*
          *no-ignore-errors-rules* *asdf-operate-in-perform-rules* nil))
