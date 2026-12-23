(defpackage #:mallet/core/engine/lint
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule)
                    (#:suppression #:mallet/core/engine/suppression)
                    (#:traverse #:mallet/core/engine/traverse))
  (:export #:lint))
(in-package #:mallet/core/engine/lint)

(defun parse-error-message (kind)
  (case kind
    (:unmatched-close "Unmatched closing parenthesis")
    (:unterminated-block-comment "Block comment is not closed")
    (:missing-feature-operand "No form follows this reader conditional")
    (:depth-limit "Expression too deeply nested")
    (t "File ends before this form is complete")))

(defun parse-error-diagnostics (problems)
  (loop for problem in problems
        when (eq :error (reader:read-problem-effect problem))
          collect (let ((start (reader:read-problem-start problem)))
                    (rule:make-diagnostic :rule-name "parse-error" :severity :error
                                          :message (parse-error-message
                                                    (reader:read-problem-kind problem))
                                          :start start :end (1+ start)))))

(defun unchecked-forms (tree offsets)
  "The starts of the top-level forms of TREE that hold one of OFFSETS."
  (loop for form in (node:node-children tree)
        when (some (lambda (offset)
                     (and (<= (node:node-start form) offset) (< offset (node:node-end form))))
                   offsets)
          collect (node:node-start form)))

(defun lint (source path rules &key project-index syntax)
  "Return sorted diagnostics for SOURCE, the number of non-comment nodes visited,
the suppression records collected during linting, reader problems, the source tree, and
where the top-level forms start that hold a name a guarded package form leaves undecided.
PROJECT-INDEX supplies the cross-file facts available to opted-in rules.  SYNTAX
lists the reader syntaxes in force from the start of SOURCE."
  (check-type source string)
  (check-type path string)
  (check-type rules list)
  (multiple-value-bind (tree problems) (reader:read-source source :syntax syntax)
    (let* ((resolver (resolve:make-resolver tree (if (uiop:string-suffix-p path ".asd")
                                                    "ASDF-USER" "CL-USER")))
           (analysis (region:analyze-regions tree resolver (if (uiop:string-suffix-p path ".ct")
                                                              :coalton :common-lisp)))
           (enabled (loop for rule in (remove-duplicates rules :test #'eq :from-end t)
                          do (check-type rule rule:rule)
                          when (rule:eligible-file-p rule path)
                            collect rule)))
      (multiple-value-bind (diagnostics count)
          (apply #'traverse:walk-rules tree source resolver analysis enabled path
                 (when project-index (list project-index)))
        (multiple-value-bind (filtered suppressions)
            (suppression:apply-suppressions tree analysis diagnostics enabled)
          (values (stable-sort (nconc (parse-error-diagnostics problems) filtered)
                               #'rule:diagnostic-before-p)
                  count suppressions problems tree
                  (unchecked-forms tree (resolve:undecided-offsets resolver))))))))
