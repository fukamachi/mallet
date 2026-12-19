(defpackage #:mallet/core/app/fix-plan
  (:use #:cl)
  (:local-nicknames (#:layout #:mallet/core/analysis/layout)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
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
                           tree (lambda (head)
                                  (funcall lookup head (rule:edit-start edit))))))))
        replacement)))

(defun column-after (text start end column)
  (loop for index from start below end
        do (setf column
                 (case (char text index)
                   (#\Newline 0)
                   (#\Tab (+ column (- 8 (mod column 8))))
                   (otherwise (1+ column)))))
  column)

(defun make-shape-lookup (tree run-trees shape-lookup)
  (cond
    (shape-lookup
     (lambda (head offset)
       (declare (ignore offset))
       (let ((name (node:node-name head)))
         (values (funcall shape-lookup name) name))))
    (t
     (let* ((trees (cons tree run-trees))
            (resolvers (resolve:share-package-context
                        (mapcar (lambda (tree) (resolve:make-resolver tree "CL-USER")) trees)))
            (macros (make-hash-table :test #'equal)))
       (mapc (lambda (tree resolver) (shapes:record-macro-shapes tree resolver macros))
             trees resolvers)
       (lambda (head offset) (shapes:layout-hint (first resolvers) head offset macros))))))

(defun apply-fixes (source diagnostics &key (line-length 100) shape-lookup run-trees)
  "Apply one round of safe, nonoverlapping edits. RUN-TREES holds the other files' syntax trees."
  (check-type source string)
  (check-type diagnostics list)
  (check-type line-length (integer 1))
  (let* ((edits (stable-sort (mapcan (lambda (diagnostic)
                                      (copy-list (rule:diagnostic-edits diagnostic)))
                                    diagnostics)
                             #'edit-before-p))
         (tree (when (some #'rule:edit-template-captures edits)
                 (reader:read-source source)))
         (lookup (when tree (make-shape-lookup tree run-trees shape-lookup))))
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
                                                         lookup start-column)))
                   (when (and replacement
                              (not (string= source replacement :start1 start :end1 end)))
                     (write-string source output :start position :end start)
                     (write-string replacement output)
                     (setf position end
                           previous-start start
                           column (column-after replacement 0 (length replacement) start-column))))
            finally (write-string source output :start position)))))
