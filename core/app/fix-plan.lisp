(defpackage #:mallet/core/app/fix-plan
  (:use #:cl)
  (:local-nicknames (#:layout #:mallet/core/analysis/layout)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:apply-fixes))
(in-package #:mallet/core/app/fix-plan)

(defun edit-before-p (left right)
  (if (= (rule:edit-start left) (rule:edit-start right))
      (< (rule:edit-end right) (rule:edit-end left))
      (< (rule:edit-start left) (rule:edit-start right))))

(defun layout-replacement (edit source tree length-limit lookup column)
  (let ((replacement (rule:edit-replacement edit))
        (captures (rule:edit-template-captures edit)))
    (if captures
        (multiple-value-bind (replacement-tree problems) (reader:read-source replacement)
          (unless problems
            (third (first (layout:layout-edits
                           source
                           (list (list (rule:edit-start edit) (rule:edit-end edit)
                                       :replacement-tree replacement-tree :captures captures
                                       :line-length length-limit :column column))
                           tree lookup)))))
        replacement)))

(defun column-after (text start end column)
  (loop for index from start below end
        do (setf column
                 (case (char text index)
                   (#\Newline 0)
                   (#\Tab (+ column (- 8 (mod column 8))))
                   (otherwise (1+ column)))))
  column)

(defun apply-fixes (source diagnostics &key (line-length 100) (shape-lookup #'shapes:layout-hint))
  "Return SOURCE after one round of safe, nonoverlapping edits from DIAGNOSTICS."
  (check-type source string)
  (check-type diagnostics list)
  (check-type line-length (integer 1))
  (let* ((edits (stable-sort (mapcan (lambda (diagnostic)
                                      (copy-list (rule:diagnostic-edits diagnostic)))
                                    diagnostics)
                             #'edit-before-p))
         (tree (when (some #'rule:edit-template-captures edits)
                 (reader:read-source source))))
    (with-output-to-string (output)
      (loop with position = 0
            with column = 0
            with previous-start = nil
            for edit in edits
            for start = (rule:edit-start edit)
            for end = (rule:edit-end edit)
            when (and (<= position start end (length source))
                      (not (eql start previous-start)))
              do (let* ((start-column (column-after source position start column))
                        (replacement (layout-replacement edit source tree line-length
                                                         shape-lookup start-column)))
                   (when (and replacement
                              (not (string= source replacement :start1 start :end1 end)))
                     (write-string source output :start position :end start)
                     (write-string replacement output)
                     (setf position end
                           previous-start start
                           column (column-after replacement 0 (length replacement) start-column))))
            finally (write-string source output :start position)))))
