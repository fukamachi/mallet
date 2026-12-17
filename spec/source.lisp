(defpackage #:mallet/spec/source
  (:use #:cl #:rove))
(in-package #:mallet/spec/source)

(deftest source-coordinates
  (uiop:symbol-call :mallet/spec/file-cases :call-timed "source-coordinates"
    (lambda ()
      (dolist (case '(("first" "a" 0 1 0)
                      ("after newline" (#\Newline "a") 1 2 0)
                      ("after tab" ("a" #\Tab "b") 2 1 2)
                      ("after Unicode" "λ猫b" 2 1 2)
                      ("CRLF" ("a" #\Return #\Newline "b") 3 2 0)
                      ("lone CR" ("a" #\Return "b") 2 1 2)
                      ("empty" "" 0 1 0)
                      ("EOF after newline" ("a" #\Newline) 2 2 0)))
        (destructuring-bind (name input offset line column) case
          (testing name
            (let* ((text (apply #'concatenate 'string (mapcar #'string (uiop:ensure-list input))))
                   (source (mallet/core/source/text:make-source text))
                   (expected (list line column))
                   (actual (multiple-value-list
                            (mallet/core/source/text:offset-line-column source offset))))
              (ok (equal expected actual)))))))))
