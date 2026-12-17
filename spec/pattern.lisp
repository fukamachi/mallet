(defpackage #:mallet/spec/pattern
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases #:source-marks)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:pat #:mallet/core/rule/pattern)
                    (#:matcher #:mallet/core/rule/match)))
(in-package #:mallet/spec/pattern)

(defun node-span (node)
  (list (node:node-start node) (node:node-end node)))

(defun capture-marks (match label)
  (loop for name in (mapcar #'car (matcher:match-captures match))
        for value = (matcher:capture match name)
        for mark = (concatenate 'string label "/" name)
        append (cond
                 ((typep value 'node:node) (list (cons mark (node-span value))))
                 (value (loop for node in value collect
                              (cons (concatenate 'string mark "*") (node-span node))))
                 (t (list (list (concatenate 'string mark "*empty")))))))

(defun expected-marks (source)
  (loop for (label start end) in (source-marks source)
        collect (if (uiop:string-suffix-p label "*empty")
                    (list label)
                    (list label start end))))

(defun source-without-marks (source)
  (let ((body (copy-seq source)))
    (with-input-from-string (stream source)
      (loop for start = (file-position stream)
            for line = (read-line stream nil)
            while line
            for caret = (position #\^ line)
            when (and caret (position #\; line :end caret)
                      (every (lambda (char) (find char '(#\Space #\Tab #\;)))
                             (subseq line 0 caret)))
              do (fill body #\Space :start start :end (+ start (length line)))))
    body))

(defun match-marks (tree pattern resolver analysis dialects expected)
  (labels ((visit (node)
             (let* ((span (node-span node))
                    (match (matcher:match pattern node resolver analysis dialects))
                    (unknown (eq :unknown (matcher:match-status pattern node resolver analysis dialects)))
                    (label (or (loop for (label . marked-span) in expected
                                     when (and (not (find #\/ label)) (not (equal label "unknown"))
                                               (equal marked-span span))
                                       return label)
                               "unmarked")))
               (append (when match (cons (cons label span) (capture-marks match label)))
                       (when unknown (list (cons "unknown" span)))
                       (mapcan #'visit (node:node-children node))))))
    (nconc (visit tree) (mapcan #'visit (node:tree-comments tree)))))

(defun check-source (source)
  (with-input-from-string (stream source)
    (let* ((*read-eval* nil)
           (*package* (find-package "CL-USER"))
           (header (read stream))
           (pattern-text (getf header :pattern))
           (pattern (pat:pattern pattern-text))
           (dialects (getf header :dialects '(:common-lisp)))
           (body (subseq source (file-position stream)))
           (tree (reader:read-source (source-without-marks body)))
           (resolver (resolve:make-resolver tree "CL-USER"))
           (analysis (region:analyze-regions tree resolver :common-lisp))
           (expected (expected-marks body))
           (actual (match-marks tree pattern resolver analysis dialects expected)))
      (when (getf header :packages-present)
        (ok (equal (prin1-to-string pattern)
                   (prin1-to-string (pat:pattern (read-from-string pattern-text))))))
      (dolist (mark expected)
        (ok (member mark actual :test #'equal) (format nil "Expected ~S" mark)))
      (dolist (label (remove-duplicates (mapcar #'first expected) :test #'equal))
        (when (uiop:string-suffix-p label "*")
          (flet ((matching-label-p (mark) (equal (first mark) label)))
            (ok (equal (remove-if-not #'matching-label-p expected)
                       (remove-if-not #'matching-label-p actual))
                (format nil "Capture order for ~A" label)))))
      (dolist (mark actual)
        (ok (member mark expected :test #'equal) (format nil "Observed ~S" mark)))
      (ok (= (length actual) (length expected))))))

(defun pattern-directory ()
  (merge-pathnames "spec/pattern/" (asdf:system-source-directory "mallet/spec")))

(deftest pattern-cases
  (let ((directory (pattern-directory)))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (check-source (uiop:read-file-string file)))))

(deftest invalid-patterns
  (call-timed "invalid-patterns"
    (lambda ()
      (with-open-file (stream (merge-pathnames "invalid-patterns" (pattern-directory)))
        (loop for text = (read-line stream nil)
              for line from 1
              while text
              do (ok (handler-case (progn (pat:pattern text) nil)
                       (pat:pattern-error () t))
                     (format nil "invalid-patterns line ~D: ~A" line text)))))))

(deftest package-families
  (call-timed "package-families"
    (lambda ()
      (dolist (package (list-all-packages))
        (let* ((name (package-name package))
               (family (cond ((uiop:string-prefix-p "ASDF/" name) "ASDF")
                             ((uiop:string-prefix-p "UIOP/" name) "UIOP"))))
          (when family
            (ok (member name (pat:package-family family) :test #'equal) name)))))))

(deftest string-construction-keeps-packages-unchanged
  (call-timed "string-construction-keeps-packages-unchanged"
    (lambda ()
      (let ((packages (list-all-packages))
            (name "MALLET-PATTERN-SPEC-UNINTERNED-PROBE"))
        (pat:pattern (format nil "(cl-user::~A :~A mallet-missing-pattern-package:~A)" name name name))
        (ok (null (find-symbol name "CL-USER")))
        (ok (null (find-symbol name "KEYWORD")))
        (ok (null (set-exclusive-or packages (list-all-packages))))))))

(deftest canonical-package-names
  (call-timed "canonical-package-names"
    (lambda ()
      (ok (equal (prin1-to-string (pat:pattern "cl:if"))
                 (prin1-to-string (pat:pattern "common-lisp:if"))))
      (ok (equal (prin1-to-string (pat:pattern "uiop:intern*"))
                 (prin1-to-string (pat:pattern 'uiop:intern*)))))))

(deftest invalid-quoted-patterns
  (call-timed "invalid-quoted-patterns"
    (lambda ()
      (dolist (form (list (make-symbol "ORDINARY") '(?x . ?x) '((:none :bad) . ?rest)))
        (ok (handler-case (progn (pat:pattern form) nil)
              (pat:pattern-error () t)))))))
