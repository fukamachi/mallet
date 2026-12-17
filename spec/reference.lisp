(defpackage #:mallet/spec/reference
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:do-file-cases)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:reference #:mallet/core/analysis/function-reference)))
(in-package #:mallet/spec/reference)

(defun source-marks (source)
  (with-input-from-string (stream source)
    (loop with target-start
          for start = (file-position stream)
          for line = (read-line stream nil)
          while line
          for caret = (position #\^ line)
          when (and caret (position #\; line :end caret)
                    (every (lambda (char) (find char '(#\Space #\Tab #\;)))
                           (subseq line 0 caret)))
            collect (let ((end (or (position #\Space line :start caret) (length line))))
                      (list (string-trim " " (subseq line end))
                            (+ target-start caret) (+ target-start end)))
          else do (setf target-start start))))

(defun reference-marks (name references)
  (loop for (reference . diagnostic) in references
        append (list (list (concatenate 'string name " reference")
                           (node:node-start reference) (node:node-end reference))
                     (list (concatenate 'string name " diagnostic")
                           (node:node-start diagnostic) (node:node-end diagnostic)))))

(defun check-source (source)
  (let* ((tree (reader:read-source source))
         (resolver (resolve:make-resolver tree "CL-USER"))
         (analysis (region:analyze-regions tree resolver :common-lisp))
         (actual (loop for name in '("EVAL" "INTERN")
                       append (reference-marks
                               name (reference:find-function-references tree resolver analysis
                                                                  '("COMMON-LISP") name))))
         (expected (source-marks source)))
    (dolist (mark expected)
      (ok (member mark actual :test #'equal) (format nil "Expected ~S" mark)))
    (dolist (mark actual)
      (ok (member mark expected :test #'equal) (format nil "Observed ~S" mark)))
    (ok (= (length actual) (length expected)))))

(deftest function-references
  (let ((directory (merge-pathnames "spec/reference/" (asdf:system-source-directory "mallet/spec"))))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-source (uiop:read-file-string file)))))

(deftest print-reference-pair
  (let* ((tree (reader:read-source "`#'eval"))
         (resolver (resolve:make-resolver tree "CL-USER"))
         (analysis (region:analyze-regions tree resolver :common-lisp))
         (references (reference:find-function-references tree resolver analysis
                                                         '("COMMON-LISP") "EVAL")))
    (ok (= 1 (length references)))
    (ok (< (length (format nil "~S" references)) 128))))
