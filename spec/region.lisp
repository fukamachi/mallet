(defpackage #:mallet/spec/region
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)))
(in-package #:mallet/spec/region)

(defun nodes-by-span (tree)
  (let ((spans (make-hash-table :test #'equal)))
    (labels ((visit (node)
               (push node (gethash (cons (node:node-start node) (node:node-end node)) spans))
               (mapc #'visit (node:node-children node))))
      (visit tree))
    spans))

(defun check-mark (analysis spans line previous caret end line-number)
  (let* ((nodes (gethash (cons (+ previous caret) (+ previous end)) spans))
         (expected (string-trim '(#\Space #\Tab) (subseq line end)))
         (actual (when (and (first nodes) (null (rest nodes)))
                   (multiple-value-bind (dialect certain-p class)
                       (region:node-region analysis (first nodes))
                     (format nil "~(~A~) ~A ~(~A~)" dialect
                             (if certain-p "certain" "uncertain") class)))))
    (ok (and (first nodes) (null (rest nodes)) (equal expected actual))
        (format nil "line ~D: expected ~A, got ~A (~D nodes at mark)"
                line-number expected actual (length nodes)))))

(defun check-source (source dialect)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree "CL-USER"))
         (spans (nodes-by-span tree))
         (analysis (region:analyze-regions tree resolver dialect)))
    (with-input-from-string (stream source)
      (loop with target-start = nil
            with target-end = nil
            for start = (file-position stream)
            for line = (read-line stream nil)
            for line-number from 1
            while line
            for caret = (position #\^ line)
            for mark-p = (and caret (position #\; line :end caret)
                              (every (lambda (char) (find char '(#\Space #\Tab #\;)))
                                     (subseq line 0 caret)))
            when mark-p
              count t into marks
              and do (let ((end (or (position-if-not (lambda (char) (char= char #\^))
                                                     line :start caret)
                                    (length line))))
                       (if (and target-start (<= (+ target-start end) target-end))
                           (check-mark analysis spans line target-start caret end line-number)
                           (ok nil (format nil "line ~D: mark extends past its source line" line-number))))
            else do (setf target-start start
                          target-end (+ start (length line)))
            finally (ok (plusp marks))))))

(defun source-dialect (source)
  (with-input-from-string (stream source)
    (cdr (assoc (read-line stream nil)
                '((";; dialect common-lisp" . :common-lisp)
                  (";; dialect coalton" . :coalton))
                :test #'equal))))

(deftest regions
  (let ((directory (merge-pathnames "spec/region/" (asdf:system-source-directory "mallet/spec"))))
    (do-file-cases (file directory (merge-pathnames "*.*" directory))
      (let* ((source (uiop:read-file-string file))
             (dialect (source-dialect source)))
        (ok dialect)
        (when dialect
          (check-source source dialect))))))
