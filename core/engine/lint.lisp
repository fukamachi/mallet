(defpackage #:mallet/core/engine/lint
  (:use #:cl)
  (:local-nicknames (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule)
                    (#:traverse #:mallet/core/engine/traverse))
  (:export #:lint))
(in-package #:mallet/core/engine/lint)

(defun lint (source path rules &key project-index)
  "Return sorted diagnostics for SOURCE and the number of non-comment nodes visited.
PROJECT-INDEX supplies the cross-file facts available to opted-in rules."
  (check-type source string)
  (check-type path string)
  (check-type rules list)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree (if (uiop:string-suffix-p path ".asd")
                                                  "ASDF-USER" "CL-USER")))
         (analysis (region:analyze-regions tree resolver (if (uiop:string-suffix-p path ".ct")
                                                            :coalton :common-lisp)))
         (enabled (loop for rule in (remove-duplicates rules :test #'eq :from-end t)
                        do (check-type rule rule:rule)
                        when (rule:eligible-file-p rule path)
                          collect rule)))
    (multiple-value-bind (diagnostics count)
        (apply #'traverse:walk-rules tree source resolver analysis enabled
               (when project-index (list project-index)))
      (values (stable-sort diagnostics #'rule:diagnostic-before-p) count))))
