(defpackage #:mallet/core/rules/asdf-operate-in-perform
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules)
  (:export #:*asdf-operate-in-perform-rules*))
(in-package #:mallet/core/rules/asdf-operate-in-perform)

(defparameter *asdf-operate-in-perform-rules*
  (read-rules
   (format nil
           "~{(define-rule asdf-operate-in-perform
                (:function-reference asdf:operate asdf:oos asdf:load-system asdf:test-system
                                     asdf:clear-system asdf:require-system asdf:make asdf:compile-system)
                (:severity :warning)
                (:files \"*.asd\")
                (:inside (~A _ _* :perform (:and ?inside (_ _ . _)) . _))
                (:at ?reference)
                (:message \"Do not call ?reference inside :perform; use symbol-call instead\"))
             ~}"
           '("asdf:defsystem" "(:kind :keyword)"))))
