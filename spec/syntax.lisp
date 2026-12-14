(defpackage #:mallet/spec/syntax
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:verify #:mallet/core/syntax/verify))
  (:export #:check-syntax))
(in-package #:mallet/spec/syntax)

(defun describe-node (node)
  (let ((kind (node:node-kind node)))
    (append (list kind (node:node-start node) (node:node-end node))
            (case kind
              (:symbol (list (node:node-prefix node) (node:node-marker node)
                             (node:node-name node)))
              (:character (list (char-code (node:node-value node))))
              ((:string :number) (list (node:node-value node))))
            (mapcar #'describe-node (node:node-children node)))))

(defun observed-tree (text)
  (handler-case
      (multiple-value-bind (tree problems) (reader:read-source text)
        (multiple-value-bind (issue node) (verify:verify-tree tree text)
          (with-standard-io-syntax
            (format nil "~S~%~S~%~@[~S~%~]"
                    (describe-node tree)
                    (mapcar #'reader:read-problem-start problems)
                    (when issue (list issue (node:node-start node)))))))
    (condition (condition)
      (list :signaled (type-of condition)))))

(defun describe-comment (comment)
  (let ((attachment (node:node-comment-attachment comment)))
    (list (node:node-start comment) (node:node-end comment)
          (node:node-marker comment) (node:node-comment-placement comment)
          (when attachment (node:node-start attachment)))))

(defun describe-spacing (node)
  (multiple-value-bind (before breaks) (node:node-text-before node)
    (multiple-value-bind (closing closing-breaks) (node:node-text-before-close node)
      (list (node:node-kind node) (node:node-start node)
            (node:node-start-column node) before breaks closing closing-breaks))))

(defun spacing-rows (node)
  (cons (describe-spacing node) (mapcan #'spacing-rows (node:node-children node))))

(defun written-symbols (node)
  (if (eq (node:node-kind node) :symbol)
      (list (node:node-text node))
      (mapcan #'written-symbols (node:node-children node))))

(defun observed-details (text kind)
  (let ((tree (reader:read-source text)))
    (with-standard-io-syntax
      (format nil "~{~S~%~}"
              (case kind
                (:comments (mapcar #'describe-comment (node:tree-comments tree)))
                (:symbols (written-symbols tree))
                (:spacing (append (spacing-rows tree)
                                  (mapcar #'describe-spacing (node:tree-comments tree)))))))))

(defun source-files (directory)
  (append (directory (merge-pathnames "*.lisp" directory))
          (directory (merge-pathnames "*.asd" directory))
          (mapcan #'source-files (uiop:subdirectories directory))))

(defun repository-problems (files)
  (loop for file in files
        for text = (uiop:read-file-string file)
        append (handler-case
                   (multiple-value-bind (problem node)
                       (verify:verify-tree (reader:read-source text) text)
                     (when problem
                       (list (list file problem (node:node-start node)))))
                 (condition (condition)
                   (list (list file (type-of condition)))))))

(defun observe-reader-effects ()
  (let* ((probe (intern "*MALLET-PROBE*" "CL-USER"))
         (names (loop repeat 5 collect (string-downcase (symbol-name (gensym "MALLET-PROBE-")))))
         (package (symbol-name (gensym "MALLET-MISSING-PACKAGE-")))
         (text (destructuring-bind (plain keyword qualified unknown feature) names
                 (format nil "~A :~A cl-user::~A ~A::~A #+~A a"
                         plain keyword qualified package unknown feature))))
    (progv (list probe) (list nil)
      (multiple-value-bind (tree problems)
          (reader:read-source
           (concatenate 'string "#.(setf (symbol-value 'cl-user::*mallet-probe*) t) "
                        "#S(no-such-struct) " text))
        (list (length (and tree (node:node-children tree)))
              problems (symbol-value probe) (find-package package)
              (mapcan (lambda (name)
                        (append (find-all-symbols name) (find-all-symbols (string-upcase name))))
                      names))))))

(defun check-syntax (root report)
  (dolist (file (sort (directory (merge-pathnames "spec/syntax/*.source" root))
                     #'string< :key #'namestring))
    (let ((text (uiop:read-file-string file)))
      (funcall report (pathname-name file)
               (uiop:read-file-string (make-pathname :type "expected" :defaults file))
               (observed-tree text))
      (dolist (kind '(:comments :symbols :spacing))
        (let ((details (make-pathname :type (string-downcase kind) :defaults file)))
          (when (probe-file details)
            (funcall report (file-namestring details) (uiop:read-file-string details)
                     (observed-details text kind)))))))
  (dolist (case '((#\( 100000) (#\' 100000) (#\` 100000)))
    (destructuring-bind (char count) case
      (funcall report (format nil "depth limit for ~S" char)
               (format nil "(:ROOT 0 ~D (:SYMBOL 0 1 NIL :NONE ~S) (:OPAQUE 2 ~D))~%(2)~%"
                       (+ count 2) "A" (+ count 2))
               (observed-tree (concatenate 'string "a " (make-string count :initial-element char))))))
  (funcall report "reader side effects" '(7 nil nil nil nil) (observe-reader-effects))
  (let ((files (append (source-files (merge-pathnames "src/" root))
                       (source-files (merge-pathnames "tests/" root)))))
    (format t "Checked ~D repository files~%" (length files))
    (funcall report "repository tree invariants" nil
             (if files (repository-problems files) :no-files))))
