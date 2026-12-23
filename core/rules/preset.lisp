(defpackage #:mallet/core/rules/preset
  (:use #:cl)
  (:import-from #:mallet/rule #:read-rules #:rule-name #:canonical-rule-name)
  (:export #:built-in-rules #:load-built-in-rules #:find-built-in-rules #:preset-rules #:built-in-preset-p
           #:built-in-preset-names))
(in-package #:mallet/core/rules/preset)

(defmacro built-in-rule-texts ()
  "The texts of the built-in rule files, in the order of mallet.asd."
  (list 'quote
        (loop for file in (asdf:component-children
                           (asdf:find-component (asdf:find-system "mallet/core") "core/rules"))
              when (typep file 'asdf:static-file)
                collect (uiop:read-file-string (asdf:component-pathname file)
                                               :external-format :utf-8))))

;; mallet.asd loads the rule files again whenever one changes.  A Lisp that builds a
;; program from the compiled files alone runs no such step and has only these texts.
(defvar *built-in-rules* (mapcan #'read-rules (built-in-rule-texts)))

(defparameter *stale-suppression-rule*
  (mallet/rule:make-tree-rule "stale-suppression" :warning :cleanliness nil (constantly nil)))

(defun load-built-in-rules (paths)
  (setf *built-in-rules*
        (loop for path in paths
              append (read-rules (uiop:read-file-string path :external-format :utf-8)))))

(defun built-in-rules ()
  (copy-list *built-in-rules*))

(defun find-built-in-rules (name)
  "Return all variants of NAME and whether NAME was a deprecated alias."
  (check-type name (or string symbol))
  (multiple-value-bind (canonical alias-p) (canonical-rule-name name)
    (values (loop for rule in (append *built-in-rules*
                                   mallet/core/rules/asdf:*asdf-rules*
                                   mallet/core/rules/text:*text-rules*
                                   mallet/core/rules/token:*token-rules*
                                   mallet/core/rules/package:*package-rules*
                                   (list mallet/core/rules/package-entry:*package-entry-rule*)
                                   mallet/core/rules/docstring:*docstring-rules*
                                   mallet/core/rules/metrics:*metric-rules*
                                   mallet/core/rules/naming:*naming-rules*
                                   mallet/core/rules/coalton:*coalton-rules*
                                   mallet/core/rules/error-usage:*error-rules*
                                   (list mallet/core/rules/interned-package-symbol:*interned-package-symbol-rule*
                                         *stale-suppression-rule*))
                  when (string-equal canonical (rule-name rule))
                    collect rule)
            alias-p)))

(defun built-in-preset-names ()
  (list :default :strict :all :none))

(defun built-in-preset-p (name)
  (member name (built-in-preset-names)))

(defun preset-rules (name)
  (mapcan #'find-built-in-rules
          (ecase name
            (:none nil)
            (:default '(:trailing-whitespace :no-tabs :missing-final-newline :wrong-otherwise
      :unused-variables :unused-local-functions :unused-local-nicknames :unused-imported-symbols
      :asdf-component-strings :asdf-operate-in-perform :asdf-secondary-system-name :asdf-if-feature-keyword
      :mixed-optional-and-key :missing-else :no-eval :no-ignore-errors
      :needless-let* :stale-suppression))
            (:strict
             (return-from preset-rules
               (append (preset-rules :default)
                       (mapcan #'find-built-in-rules '(:no-package-use :closing-paren-on-own-line :redundant-progn :no-allow-other-keys
      :error-without-custom-condition :bare-float-literal :asdf-redundant-package-prefix :asdf-reader-conditional
      :runtime-intern :runtime-unintern :unused-loop-variables :progn-in-conditional
      :defpackage-interned-symbol :missing-otherwise)))))
            (:all '(:wrong-otherwise :mixed-optional-and-key :asdf-if-feature-keyword :asdf-secondary-system-name
      :coalton-missing-to-boolean :no-eval :runtime-intern :runtime-unintern
      :asdf-operate-in-perform :coalton-missing-declare :no-allow-other-keys :no-ignore-errors
      :no-package-use :double-colon-access :error-without-custom-condition :asdf-component-strings
      :asdf-reader-conditional :bare-float-literal :unused-variables :unused-local-functions
      :unused-local-nicknames :unused-imported-symbols :unused-loop-variables :one-package-per-file
      :missing-else :progn-in-conditional :redundant-progn :missing-otherwise
      :defpackage-interned-symbol :special-variable-naming :constant-naming :asdf-redundant-package-prefix
      :needless-let* :missing-docstring :missing-package-docstring :missing-variable-docstring
      :missing-struct-docstring :stale-suppression :no-tabs :trailing-whitespace
      :missing-final-newline :closing-paren-on-own-line :line-length :consecutive-blank-lines
      :function-length :cyclomatic-complexity :comment-ratio)))))
