(defpackage #:mallet/spec/brackets
  (:use #:cl #:rove)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:source #:mallet/core/source/text)
                    (#:lint #:mallet/core/engine/lint)
                    (#:rule #:mallet/core/rule/rule)
                    (#:preset #:mallet/core/rules/preset)
                    (#:plan #:mallet/core/app/fix-plan)))
(in-package #:mallet/spec/brackets)

(defparameter *rule-names*
  '("unused-variables" "unused-imported-symbols" "unused-local-functions"
    "unused-local-nicknames" "missing-else"))

(defparameter *in-readtable* "(in-readtable :curry-compose-reader-macros)")

(defun findings (text)
  "The reports on TEXT as (RULE LINE COLUMN)."
  (let ((rules (loop for name in *rule-names* append (preset:find-built-in-rules name)))
        (source (source:make-source text)))
    (mapcar (lambda (diagnostic)
              (multiple-value-bind (line column)
                  (source:offset-line-column source (rule:diagnostic-start diagnostic))
                (list (rule:diagnostic-rule-name diagnostic) line column)))
            (lint:lint text "f.lisp" rules))))

(defun lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defun body-findings (body &key (in *in-readtable*))
  (findings (lines in body)))

(defun reported (rule found)
  (count rule found :key #'first :test #'string=))

(deftest forms-inside-brackets-are-checked
  (testing "each pair, at the source position"
    (loop for (body column) in '(("(f {g (if a 1)})" 6) ("(f {1 g (if a 1)})" 8)
                                 ("(f [(if a 1)])" 4) ("(f «g (if a 1)»)" 6)
                                 ("(f ‹if x (g (if a 1))›)" 12) ("(f {g {h (if a 1)}})" 9)
                                 ("(f `{g ,(if a 1)})" 8) ("(f {(lambda () (if a 1))})" 15))
          do (ok (equal (list (list "missing-else" 2 column)) (body-findings body)) body)))
  (testing "a template is checked as it is in a call"
    (ok (equal (body-findings "(f `(g (if a 1)))") (body-findings "(f `{g (if a 1)})"))))
  (testing "names, data and the lists of ‹› are not calls"
    (dolist (body '("(f {(if a 1)})" "(f {2 (if a 1)})" "(f «(if a 1)»)" "(f ‹(if a 1)›)"
                    "(f ‹cond (if a 1)›)" "(f ‹cond #+sbcl (if a 1)›)" "(f '{g (if a 1)})"
                    "(f '[(if a 1)])" "(f ‹cond '(if a 1)›)"))
      (ok (null (body-findings body)) body)))
  (testing "brackets split tokens"
    (dolist (body '("(f a{g (if a 1)}b)" "(f a[(if a 1)]b)"))
      (ok (= 1 (reported "missing-else" (body-findings body))) body))))

(deftest uses-inside-brackets-count
  (testing "variables"
    (dolist (form '("{g v}" "{v _ v}" "{1 g v}" "[v]" "«g v»" "‹cond (v 1)›" "‹cond (t v)›"
                    "‹case (v 1)›" "`{g ,v}" "{g . v}"))
      (let ((body (format nil "(defun f (v) ~A)" form)))
        (ok (null (body-findings body)) body))))
  (testing "local functions"
    (dolist (form '("{lf 1}" "{2 lf 1}" "{g (lf)}" "[(lf)]" "[#'lf]" "«lf g»" "«g (lf)»"
                    "‹lf›" "‹cond (lf 1)›" "‹cond (t (g (lf)))›" "{(lambda () (lf))}"
                    "{#+sbcl lf 1}" "«#+sbcl lf g»" "‹#-sbcl g lf›" "{#+sbcl 2 lf 1}"))
      (let ((body (format nil "(flet ((lf () 1)) ~A)" form)))
        (ok (null (body-findings body)) body))))
  (testing "a name is read as after #'"
    (ok (null (body-findings "(defun f (v) {v 1})")))
    (ok (null (body-findings "(defun f (v) (g #'v))"))))
  (testing "imports and nicknames"
    (dolist (form '("{imp 1}" "[imp]" "«imp g»" "«g (imp)»" "‹imp›" "‹cond (imp 1)›" "'{g imp}"
                    "{br:x}" "[br:x]" "«br:x»" "‹br:x›" "‹cond (br:x)›"))
      (let* ((import-p (search "imp" form))
             (text (lines (if import-p
                              "(defpackage #:p (:use #:cl) (:import-from #:q #:imp))"
                              "(defpackage #:p (:use #:cl) (:local-nicknames (#:br #:q)))")
                          "(in-package #:p)" *in-readtable*
                          (format nil "(f ~A)" form))))
        (ok (null (findings text)) form))))
  (testing "without the in-readtable form the file is read as before"
    (dolist (in '("" "(in-readtable :other)"))
      (ok (= 2 (reported "unused-variables"
                         (body-findings "(defun f (v) {g v})(defun h (w) (g [w]))" :in in)))
          "only the split at whitespace")
      (ok (null (body-findings "(f {g})" :in "")) "no new reports"))))

(deftest a-template-fix-keeps-brackets
  (let ((rules (rule:read-rules
                "(define-rule unwrap (:match (cl:progn ?x)) (:fix ?x)
                   (:message \"Unwrap\") (:severity :info))")))
    (flet ((fixed (body)
             (let ((source (lines *in-readtable* body)))
               (plan:apply-fixes source (lint:lint source "f.lisp" rules)))))
      (loop for (before after)
              in '(("(f {g (progn x)} (progn y))" "(f {g x} y)")
                   ("(progn {g [h] «i j» ‹k›})" "{g [h] «i j» ‹k›}")
                   ("{g a(progn b)c}" "{g a b c}")
                   ("(f ‹cond (x (progn [y]))›)" "(f ‹cond (x [y])›)"))
            do (ok (equal (lines *in-readtable* after) (fixed before))
                   (format nil "~A became ~A" before (fixed before)))))))

;; structural-guard: every node kind the reader can produce has a row saying which uses
;; inside it are seen, so that a new kind cannot be missed by an analysis.
;; Columns: a variable use, an import use, a local-function use, an if.
(defparameter *kind-table*
  '((:root "~A" t t t t)
    (:list "(list ~A)" t t t t)
    (:bracket "{g ~A}" t t t t)
    (:clause "‹cond (t ~A)›" t t t t)
    (:quote "'(~A)" nil t nil nil)
    (:function "#'(lambda () ~A)" t t t t)
    (:backquote "`(~A)" nil t nil t)
    (:unquote "`(g ,~A)" t t t t)
    (:unquote-splicing "`(g ,@~A)" t t t t)
    (:vector "#(~A)" nil t nil nil)
    (:feature "#+sbcl ~A" t t t t)
    (:read-eval "#.(list ~A)" t t nil nil)
    (:pathname "#P(~A)" nil t nil t)
    (:dispatch "#S(~A)" nil t nil nil)
    ;; Skipped code is not checked, but a name in it keeps a binding quiet.
    (:opaque "#Z(~A)" t t t nil)
    (:symbol "|~A|" nil t nil nil)
    (:string "\"~A\"" nil nil nil nil)
    (:comment "#| ~A |#" nil nil nil nil)
    ;; Nothing can be written inside these.
    (:number "1" :leaf)
    (:character "#\\a" :leaf)))

(defun kinds-in (tree)
  (remove-duplicates
   (labels ((visit (node)
              (cons (node:node-kind node) (mapcan #'visit (node:node-children node)))))
     (append (visit tree) (mapcar #'node:node-kind (node:tree-comments tree))))))

(defun kind-source (template use)
  (lines "(defpackage #:p (:use #:cl) (:import-from #:q #:imp))"
         "(in-package #:p)"
         *in-readtable*
         (format nil "(defun f (v) (flet ((lf () 1)) ~?))" template (list use))))

(deftest every-node-kind-is-analyzed
  (ok (null (set-exclusive-or node:*kinds* (mapcar #'first *kind-table*)))
      (format nil "The table and the reader's kinds differ: ~S"
              (set-exclusive-or node:*kinds* (mapcar #'first *kind-table*))))
  (loop for (kind template . expected) in *kind-table*
        do (ok (member kind (kinds-in (reader:read-source (kind-source template "v"))))
               (format nil "~S has a sample" kind))
           (unless (equal expected '(:leaf))
             (let ((observed
                     (loop for (use rule seen-when-reported)
                             in '(("v" "unused-variables" nil)
                                  ("(imp)" "unused-imported-symbols" nil)
                                  ("(lf)" "unused-local-functions" nil)
                                  ("(if t 1)" "missing-else" t))
                           for count = (reported rule (findings (kind-source template use)))
                           collect (eq seen-when-reported (plusp count)))))
               (ok (equal expected observed)
                   (format nil "~S: expected ~S, observed ~S" kind expected observed))))))
