(defpackage #:mallet/spec/resolve
  (:use #:cl #:rove)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)))
(in-package #:mallet/spec/resolve)

(defparameter *case-packages* '(("source" . "CL-USER") ("asdf-source" . "ASDF-USER")))

(defun resolve-cases ()
  (let ((root (asdf:system-source-directory "mallet/spec")))
    (loop for (type . package) in *case-packages*
          append (loop for file in (directory (make-pathname :type type :defaults
                                                             (merge-pathnames "spec/resolve/*" root)))
                       collect (cons file package)))))

(defun symbols-by-span (tree)
  (let ((spans (make-hash-table :test #'equal)))
    (labels ((visit (node)
               (when (eq (node:node-kind node) :symbol)
                 (push node (gethash (cons (node:node-start node) (node:node-end node)) spans)))
               (mapc #'visit (node:node-children node))))
      (visit tree))
    spans))

(defun check-mark (resolver spans line start caret end)
  (let* ((fields (uiop:split-string (string-trim '(#\Space #\Tab) (subseq line end))
                                    :separator '(#\Space #\Tab)))
         (fields (remove "" fields :test #'string=))
         (target (first fields))
         (separator (and target (position #\: target)))
         (expected (cdr (assoc (second fields) '(("yes" . :yes) ("no" . :no) ("unknown" . :unknown))
                               :test #'equal)))
         (nodes (gethash (cons start (+ start (- end caret))) spans)))
    (when (and (= (length fields) 2) separator expected (first nodes) (null (rest nodes)))
      (let ((actual (resolve:names-symbol-p resolver (first nodes)
                                            (uiop:split-string (subseq target 0 separator)
                                                               :separator '(#\,))
                                            (subseq target (1+ separator)))))
        (list expected actual)))))

(defun case-observations (file default-package)
  (let* ((source (uiop:read-file-string file))
         (tree (reader:read-source source))
         (spans (symbols-by-span tree))
         (resolver (resolve:make-resolver tree default-package)))
    (with-input-from-string (stream source)
      (loop for previous = nil then start
            for start = (file-position stream)
            for line = (read-line stream nil)
            for line-number from 1
            while line
            for caret = (position #\^ line)
            when (and caret (every (lambda (char) (find char '(#\Space #\Tab #\;)))
                                   (subseq line 0 caret))
                      (position #\; line :end caret))
              collect (let* ((end (or (position-if-not (lambda (char) (char= char #\^)) line :start caret)
                                      (length line)))
                             (answer (when (and previous (< (+ previous end) start))
                                       (check-mark resolver spans line (+ previous caret) caret end))))
                        (cons line-number answer))))))

(defun package-symbol-counts ()
  (let ((counts (make-hash-table :test #'eq)))
    (dolist (package (list-all-packages) counts)
      (setf (gethash package counts) (let ((count 0))
                                      (do-symbols (symbol package count)
                                        (declare (ignore symbol))
                                        (incf count)))))))

(deftest symbol-resolution
  (let ((cases (resolve-cases))
        (before (package-symbol-counts)))
    (ok cases)
    (dotimes (pass 2)
      (dolist (case cases)
        (testing (file-namestring (car case))
          (let ((observations (case-observations (car case) (cdr case))))
            (ok observations)
            (dolist (observation observations)
              (destructuring-bind (line &optional expected actual) observation
                (ok (and expected (eq expected actual))
                    (if expected
                        (format nil "line ~D: expected ~S, got ~S" line expected actual)
                        (format nil "line ~D: expected a mark spanning exactly one symbol and a valid query"
                                line)))))))))
    (ok (equalp before (package-symbol-counts)))))

(deftest common-lisp-external-symbols
  (let ((expected (let ((names nil))
                    (do-external-symbols (symbol "COMMON-LISP")
                      (push (symbol-name symbol) names))
                    (sort names #'string<)))
        (actual (resolve:common-lisp-external-names)))
    (ok (= 978 (length actual)))
    (ok (equal expected actual))))
