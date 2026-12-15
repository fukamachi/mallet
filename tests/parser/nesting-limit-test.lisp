(defpackage #:mallet/tests/parser/nesting-limit
  (:use #:cl #:rove)
  (:local-nicknames (#:parser #:mallet/parser)))
(in-package #:mallet/tests/parser/nesting-limit)

(defun nested-lists (depth)
  (concatenate 'string
               (make-string depth :initial-element #\()
               (make-string depth :initial-element #\))))

(deftest nesting-limit
  (testing "128 nested lists produce one form"
    (multiple-value-bind (forms errors)
        (parser:parse-forms (nested-lists 128) #P"nesting.lisp")
      (ok (= 1 (length forms)))
      (ok (null errors))))
  (dolist (case (list (list "129 nested lists" (nested-lists 129) nil)
                      (list "128 quote prefixes and an object"
                            (concatenate 'string
                                         (make-string 128 :initial-element #\') "x")
                            nil)
                      (list "a form before and after an over-deep form"
                            (concatenate 'string "(a) " (nested-lists 129) " (b)")
                            '("(a)"))))
    (destructuring-bind (description text expected-sources) case
      (testing description
        (multiple-value-bind (forms errors)
            (parser:parse-forms text #P"nesting.lisp")
          (ok (equal expected-sources (mapcar #'parser:form-source forms)))
          (ok (= 1 (length errors)))
          (when (= 1 (length errors))
            (let ((error-info (first errors)))
              (ok (string= "Expression too deeply nested"
                           (parser:parse-error-info-message error-info)))
              (ok (= 1 (parser:parse-error-info-line error-info)))
              (ok (zerop (parser:parse-error-info-column error-info))))))))))
