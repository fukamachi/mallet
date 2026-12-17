(defpackage #:mallet/spec/syntax
  (:use #:cl #:rove)
  (:import-from #:mallet/spec/file-cases #:call-timed #:do-file-cases)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:verify #:mallet/core/syntax/verify)))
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

(defun describe-condition (node)
  (list (node:node-kind node) (node:node-start node)
        (node:node-feature-condition node)))

(defun condition-rows (node)
  (cons (describe-condition node) (mapcan #'condition-rows (node:node-children node))))

(defun written-symbols (node)
  (if (eq (node:node-kind node) :symbol)
      (list (node:node-text node))
      (mapcan #'written-symbols (node:node-children node))))

(defun syntax-directory ()
  (merge-pathnames "spec/syntax/" (asdf:system-source-directory "mallet/spec")))

(defun read-case-file (file type)
  (uiop:read-file-string (make-pathname :type type :defaults file)))

(defun print-rows (rows)
  (with-standard-io-syntax
    (format nil "~{~S~%~}" rows)))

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

(deftest syntax-trees
  (do-file-cases (file (syntax-directory) (merge-pathnames "*.source" (syntax-directory)))
    (let ((expected (read-case-file file "expected"))
          (actual (observed-tree (uiop:read-file-string file))))
      (ok (equal expected actual)))))

(deftest syntax-comments
  (do-file-cases (file (syntax-directory) (merge-pathnames "*.comments" (syntax-directory)))
    (let* ((expected (uiop:read-file-string file))
           (tree (reader:read-source (read-case-file file "source")))
           (actual (print-rows (mapcar #'describe-comment (node:tree-comments tree)))))
      (ok (equal expected actual)))))

(deftest syntax-written-symbols
  (do-file-cases (file (syntax-directory) (merge-pathnames "*.symbols" (syntax-directory)))
    (let* ((expected (uiop:read-file-string file))
           (tree (reader:read-source (read-case-file file "source")))
           (actual (print-rows (written-symbols tree))))
      (ok (equal expected actual)))))

(deftest syntax-spacing
  (do-file-cases (file (syntax-directory) (merge-pathnames "*.spacing" (syntax-directory)))
    (let* ((expected (uiop:read-file-string file))
           (tree (reader:read-source (read-case-file file "source")))
           (actual (print-rows (append (spacing-rows tree)
                                       (mapcar #'describe-spacing (node:tree-comments tree))))))
      (ok (equal expected actual)))))

(deftest syntax-feature-conditions
  (do-file-cases (file (syntax-directory) (merge-pathnames "*.conditions" (syntax-directory)))
    (let ((expected (uiop:read-file-string file))
          (source (read-case-file file "source")))
      (dolist (*features* '(nil (:x :y :z :sbcl :foo)))
        (let* ((tree (reader:read-source source))
               (rows (merge 'list (condition-rows tree)
                            (mapcar #'describe-condition (node:tree-comments tree))
                            #'< :key #'second)))
          (ok (equal expected (print-rows rows))))))))

(deftest syntax-feature-condition-side-effects
  (call-timed "syntax-feature-condition-side-effects"
    (lambda ()
      (let* ((name (symbol-name (gensym "MALLET-FEATURE-")))
             (tree (reader:read-source (format nil "#+~A a" name)))
             (operand (second (node:node-children (first (node:node-children tree))))))
        (ok (null (find-symbol name "KEYWORD")))
        (ok (equal (list :feature "KEYWORD" name) (node:node-feature-condition operand)))
        (ok (null (find-symbol name "KEYWORD")))))))

(deftest syntax-depth-limits
  (call-timed "syntax-depth-limits"
    (lambda ()
      (dolist (char '(#\( #\' #\`))
        (testing (format nil "depth limit for ~S" char)
          (let* ((count 100000)
                 (end (+ count 2))
                 (expected (format nil "(:ROOT 0 ~D (:SYMBOL 0 1 NIL :NONE ~S) (:OPAQUE 2 ~D))~%(2)~%"
                                   end "A" end))
                 (actual (observed-tree (concatenate 'string "a " (make-string count :initial-element char)))))
            (ok (equal expected actual))))))))

(deftest syntax-reader-side-effects
  (call-timed "syntax-reader-side-effects"
    (lambda ()
      (let ((expected '(7 nil nil nil nil))
            (actual (observe-reader-effects)))
        (ok (equal expected actual))))))

(deftest syntax-repository-invariants
  (call-timed "syntax-repository-invariants"
    (lambda ()
      (let* ((root (asdf:system-source-directory "mallet/spec"))
             (files (append (source-files (merge-pathnames "src/" root))
                            (source-files (merge-pathnames "tests/" root))))
             (n (length files)))
        (format t "~&Checked ~D repository files~%" n)
        (ok (plusp n))
        (ok (null (repository-problems files)))))))
