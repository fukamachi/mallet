(defpackage #:mallet/core/engine/lint
  (:use #:cl)
  (:local-nicknames (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule)
                    (#:suppression #:mallet/core/engine/suppression)
                    (#:traverse #:mallet/core/engine/traverse))
  (:export #:lint))
(in-package #:mallet/core/engine/lint)

(defun unmatched-close-diagnostics (problems)
  (loop for problem in problems
        when (eq :unmatched-close (reader:read-problem-kind problem))
          collect (let ((start (reader:read-problem-start problem)))
                    (rule:make-diagnostic :rule-name "parse-error" :severity :error
                                          :message "Unmatched closing parenthesis"
                                          :start start :end (1+ start)))))

(defun lint (source path rules &key project-index)
  "Return sorted diagnostics for SOURCE, the number of non-comment nodes visited,
the suppression records collected during linting, reader problems, and the source tree.
PROJECT-INDEX supplies the cross-file facts available to opted-in rules."
  (check-type source string)
  (check-type path string)
  (check-type rules list)
  (multiple-value-bind (tree problems) (reader:read-source source)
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
          (values (stable-sort (nconc (unmatched-close-diagnostics problems) filtered)
                               #'rule:diagnostic-before-p)
                  count suppressions problems tree))))))
