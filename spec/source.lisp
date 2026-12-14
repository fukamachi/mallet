(defpackage #:mallet/spec/source
  (:use #:cl)
  (:export #:check-source))
(in-package #:mallet/spec/source)

(defun check-source (report)
  (dolist (case '(("first" "a" 0 1 0)
                  ("after newline" (:newline "a") 1 2 0)
                  ("after tab" ("a" :tab "b") 2 1 2)
                  ("after Unicode" "λ猫b" 2 1 2)
                  ("CRLF" ("a" :return :newline "b") 3 2 0)
                  ("lone CR" ("a" :return "b") 2 1 2)
                  ("empty" "" 0 1 0)
                  ("EOF after newline" ("a" :newline) 2 2 0)))
    (destructuring-bind (name input offset line column) case
      (let* ((text (etypecase input
                     (string input)
                     (list (apply #'concatenate 'string
                                  (mapcar (lambda (part)
                                            (case part
                                              (:newline (string #\Newline))
                                              (:return (string #\Return))
                                              (:tab (string #\Tab))
                                              (t part)))
                                          input)))))
             (source (mallet/core/source/text:make-source text)))
        (funcall report name (list line column)
                 (multiple-value-list
                  (mallet/core/source/text:offset-line-column source offset)))))))
