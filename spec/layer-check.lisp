(defpackage #:mallet/spec/layer-check
  (:use #:cl #:rove)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)))
(in-package #:mallet/spec/layer-check)

(defparameter *layers* '("source" "syntax" "analysis" "rule" "engine" "rules" "app"))

(defun package-layer (name)
  (let ((prefix "MALLET/CORE/"))
    (cond
      ((string= name "MALLET/RULE") (position "rule" *layers* :test #'equal))
      ((uiop:string-prefix-p prefix name)
       (let ((end (position #\/ name :start (length prefix))))
         (position (subseq name (length prefix) end) *layers* :test #'string-equal))))))

(defun eclector-package-p (name)
  (and name (or (string= name "ECLECTOR") (uiop:string-prefix-p "ECLECTOR." name))))

(defun designator-name (node)
  (case (node:node-kind node)
    (:symbol (node:node-name node))
    (:string (node:node-value node))))

(defun package-designator (node)
  (let ((name (designator-name node)))
    (when name (string-upcase name))))

(defun normalized-prefix (prefix)
  (string-upcase
   (with-output-to-string (out)
     (loop for index below (length prefix)
           for char = (char prefix index)
           do (case char
                (#\| nil)
                (#\\ (write-char (char prefix (incf index)) out))
                (otherwise (write-char char out)))))))

(defun form-operator (node)
  (when (eq (node:node-kind node) :list)
    (let ((head (first (node:node-children node))))
      (when (and head (eq (node:node-kind head) :symbol)
                 (member (node:node-marker head) '(:none :external :internal)))
        (node:node-name head)))))

(defun tree-nodes (tree)
  (cons tree (mapcan #'tree-nodes (node:node-children tree))))

(defun feature-operand (node)
  (if (eq (node:node-kind node) :feature)
      (feature-operand (second (node:node-children node)))
      node))

(defun package-references (nodes)
  (loop for node in nodes
        for operator = (form-operator node)
        when (and (equal operator "IN-PACKAGE") (second (node:node-children node)))
          collect (list (package-designator (second (node:node-children node))) :in-package)
        when (and (member operator '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal)
                  (second (node:node-children node)))
          collect (list (package-designator (second (node:node-children node))) :definition)
          and append (loop for entry in (cddr (node:node-children node))
                       for option = (feature-operand entry)
                       for parts = (mapcar #'feature-operand (node:node-children option))
                       for kind = (and parts (package-designator (first parts)))
                       append (cond
                                ((member kind '("USE" "USE-REEXPORT" "MIX" "MIX-REEXPORT") :test #'equal)
                                 (loop for name in (rest parts)
                                       collect (list (package-designator name) :use)))
                                ((equal kind "REEXPORT")
                                 (loop for name in (rest parts)
                                       collect (list (package-designator name) :reexport)))
                                ((or (equal kind "IMPORT-FROM")
                                     (equal kind "SHADOWING-IMPORT-FROM"))
                                 (when (second parts)
                                   (list (list* (package-designator (second parts)) :import
                                                (mapcar #'designator-name (cddr parts))))))
                                ((equal kind "SHADOW")
                                 (list (list* nil :shadow (mapcar #'designator-name (rest parts)))))
                                ((equal kind "LOCAL-NICKNAMES")
                                 (loop for pair in (rest parts)
                                       for names = (mapcar #'feature-operand (node:node-children pair))
                                       when (second names)
                                         collect (list (package-designator (second names)) :nickname
                                                       (package-designator (first names)))))))))

(defun referenced-package (node references)
  (when (and node (eq (node:node-kind node) :symbol))
    (let ((prefix (node:node-prefix node)))
      (cond
        (prefix
         (let ((name (normalized-prefix prefix)))
           (or (loop for (target kind nickname) in references
                     when (and (eq kind :nickname) (equal name nickname))
                       return target)
               name)))
        ((eq (node:node-marker node) :none)
         (loop for (target kind . imports) in references
               when (and (eq kind :import) (member (node:node-name node) imports :test #'equal))
                 return target))))))

(defun external-generic-p (name setf-p package)
  (multiple-value-bind (symbol status) (find-symbol name package)
    (when (eq status :external)
      (let ((function-name (if setf-p (list 'setf symbol) symbol)))
        (and (fboundp function-name)
             (typep (fdefinition function-name) 'generic-function))))))

(defun method-package (method references)
  (let* ((name (second (node:node-children method)))
         (setf-p (and name (equal (form-operator name) "SETF")))
         (symbol (if setf-p (second (node:node-children name)) name)))
    (or (referenced-package symbol references)
        (when (and symbol (eq (node:node-kind symbol) :symbol)
                   (eq (node:node-marker symbol) :none)
                   (not (loop for (nil kind . names) in references
                              thereis (and (eq kind :shadow)
                                           (member (node:node-name symbol) names :test #'equal)))))
          (loop for (target kind) in references
                for package = (and (eq kind :use) (eclector-package-p target)
                                   (find-package target))
                when (and package (external-generic-p (node:node-name symbol) setf-p package))
                  return target)))))

(defun layer-problems (path source)
  (let* ((directories (pathname-directory (pathname path)))
         (layer (and (equal (second directories) "core")
                     (position (third directories) *layers* :test #'equal)))
         (rules-file (and layer (equal (nth layer *layers*) "rules")))
         (reader-file (string= path "core/syntax/reader.lisp"))
         (problems nil))
    (unless layer
      (push (list :unknown-layer path) problems))
    (multiple-value-bind (tree read-problems) (reader:read-source source)
      (dolist (problem read-problems)
        (push (list :read-problem (reader:read-problem-kind problem)
                    (reader:read-problem-start problem)) problems))
      (let* ((nodes (tree-nodes tree))
             (references (package-references nodes))
             (layout "MALLET/CORE/ANALYSIS/LAYOUT")
             (fix-plan "MALLET/CORE/APP/FIX-PLAN")
             (packages (loop for (name kind) in references
                             when (member kind '(:definition :in-package))
                               collect name))
             (layout-file (or (equal path "core/analysis/layout.lisp")
                              (member layout packages :test #'equal)))
             (fix-plan-file (member fix-plan packages :test #'equal)))
        (flet ((check-package (name)
                 (when name
                   (let ((target (package-layer name)))
                     (when (and layout-file (uiop:string-prefix-p "MALLET/CORE/" name)
                                (not (member name
                                             (list layout "MALLET/CORE/SYNTAX/NODE"
                                                   "MALLET/CORE/ANALYSIS/CL-SHAPES")
                                             :test #'equal)))
                       (pushnew (list :layout-dependency name) problems :test #'equal))
                     (when (and (equal name layout) (not (or layout-file fix-plan-file)))
                       (pushnew (list :layout-caller name) problems :test #'equal))
                     (cond
                       ((and rules-file (not (string= name "MALLET/RULE"))
                             (not (uiop:string-prefix-p "MALLET/CORE/RULES/" name))
                             (or (string= name "MALLET") (uiop:string-prefix-p "MALLET/" name)))
                        (pushnew (list :non-public-rule-package name) problems :test #'equal))
                       ((and layer target (< layer target))
                        (pushnew (list :higher-layer name) problems :test #'equal))))
                   (when (and (eclector-package-p name) (not reader-file))
                     (pushnew (list :eclector name) problems :test #'equal)))))
          (dolist (reference references)
            (check-package (first reference)))
          (dolist (node nodes)
            (check-package (referenced-package node references))
            (when (and layer (< layer (1- (length *layers*))))
              (let ((operator (form-operator node)))
                (cond
                  ((equal operator "DEFGENERIC")
                   (push (list :defgeneric (node:node-start node)) problems))
                  ((and (equal operator "DEFMETHOD")
                        (not (and reader-file
                                  (eclector-package-p (method-package node references)))))
                   (push (list :defmethod (node:node-start node)) problems)))))))))
    (nreverse problems)))

(defun core-files (directory)
  (append (uiop:directory-files directory)
          (mapcan #'core-files (uiop:subdirectories directory))))

(deftest core-layer-rules
  (uiop:symbol-call :mallet/spec/file-cases :call-timed "core-layer-rules"
    (lambda ()
      (let* ((root (asdf:system-source-directory "mallet/spec"))
             (files (core-files (merge-pathnames "core/" root))))
        (ok files "core/ contains files to check")
        (dolist (file files)
          (let ((path (enough-namestring file root)))
            (testing path
              (let ((problems (handler-case (layer-problems path (uiop:read-file-string file))
                                ((or file-error stream-error) (error) (list (list :file-read-error error))))))
                (ok (null problems))))))))))

(deftest layer-check-cases
  (uiop:symbol-call :mallet/spec/file-cases :call-timed "layer-check-cases"
    (lambda ()
      (dolist (row '(("core/other/a.lisp" "" (:unknown-layer))
                     ("core/analysis/layout.lisp"
                      "(in-package #:mallet/core/analysis/layout) mallet/core/source/text:source-text"
                      (:layout-dependency))
                     ("core/app/other.lisp" "mallet/core/analysis/layout:layout-edits"
                      (:layout-caller))
                     ("core/app/fix-plan.lisp"
                      "(in-package #:mallet/core/app/fix-plan) mallet/core/analysis/layout:layout-edits"
                      nil)
                     ("core/source/a.lisp" "(defpackage #:a (:use \"MALLET/CORE/SYNTAX/NODE\"))"
                      (:higher-layer))
                     ("core/source/a.lisp" "(defpackage #:a #+x (:use #-y #:mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/source/a.lisp" "(defpackage #:a (:import-from :mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/source/a.lisp"
                      "(defpackage #:a (:shadowing-import-from #:mallet/core/syntax/node #:make-node))"
                      (:higher-layer))
                     ("core/source/a.lisp" "(defpackage #:a (:local-nicknames (#:n #:mallet/core/syntax/node)))"
                      (:higher-layer))
                     ("core/source/a.lisp" "|Mallet/Core/Syntax/Node|:make-node" (:higher-layer))
                     ("core/source/a.lisp" "mallet/rule:make-rule" (:higher-layer))
                     ("core/syntax/a.lisp" "(defpackage #:a (:import-from #:mallet/rule #:pattern))"
                      (:higher-layer))
                     ("core/analysis/a.lisp" "(defpackage #:a (:local-nicknames (#:r #:mallet/rule)))"
                      (:higher-layer))
                     ("core/rules/a.lisp" "mallet/core/rule/rule:make-rule" (:non-public-rule-package))
                     ("core/rules/a.lisp" "mallet/core/rules/other:rules" nil)
                     ("core/rules/dependency.lisp" "mallet/core/engine/lint:lint" (:non-public-rule-package))
                     ("core/rules/a.lisp" "(defpackage #:a (:use #:cl #:mallet/rule))" nil)
                     ("core/rule/api.lisp" "(defpackage #:mallet/rule (:use #:cl))
                       (in-package #:mallet/rule)" nil)
                     ("core/syntax/node.lisp" "Eclector.Reader:interpret-symbol" (:eclector))
                     ("core/syntax/node.lisp"
                      "(defpackage #:a (:shadowing-import-from #:eclector.reader #:interpret-symbol))"
                      (:eclector))
                     ("core/syntax/node.lisp"
                      "(uiop:define-package #:a (:import-from #:eclector.reader #:x))"
                      (:eclector))
                     ("core/source/a.lisp"
                      "(uiop:define-package #:a (:use-reexport #:mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/source/a.lisp"
                      "(uiop:define-package #:a (:mix #:mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/source/a.lisp"
                      "(uiop:define-package #:a (:mix-reexport #:mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/source/a.lisp"
                      "(uiop:define-package #:a (:reexport #:mallet/core/syntax/node))"
                      (:higher-layer))
                     ("core/syntax/node.lisp" "(in-package #:eclector.reader)" (:eclector))
                     ("core/source/a.lisp" "(in-package \"MALLET/CORE/SYNTAX/NODE\")" (:higher-layer))
                     ("core/source/a.lisp"
                      "(uiop:define-package #:mallet/core/source/a (:use #:cl))
                       (in-package :mallet/core/source/a)" nil)
                     ("core/syntax/reader.lisp"
                      "(uiop:define-package #:a (:mix #:eclector.reader))
                       (defmethod interpret-symbol (x) x)" nil)
                     ("core/syntax/node.lisp" "(eval-when (:load-toplevel) (defgeneric probe (x)))"
                      (:defgeneric))
                     ("core/syntax/node.lisp" "#+future (progn (let () (defmethod probe (x) x)))"
                      (:defmethod))
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:local-nicknames (#:reader #:eclector.reader)))
                       (defmethod reader:interpret-symbol (x) x)" nil)
                     ("core/syntax/node.lisp"
                      "(defpackage #:a (:local-nicknames (#:reader #:eclector.reader)))
                       (defmethod reader:interpret-symbol (x) x)" (:eclector :defmethod))
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:import-from #:eclector.reader #:interpret-symbol))
                       (defmethod interpret-symbol (x) x)" nil)
                     ("core/syntax/x.lisp"
                      "(defpackage #:a (:local-nicknames (#:lisp #:cl))) (lisp:defgeneric probe (x))"
                      (:defgeneric))
                     ("core/syntax/x.lisp"
                      "(defpackage #:a (:local-nicknames (#:lisp #:cl))) (lisp:defmethod probe (x) x)"
                      (:defmethod))
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:use #:eclector.reader)) (cl:defmethod interpret-symbol (x) x)"
                      nil)
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:use #:eclector.reader) (:shadow #:interpret-symbol))
                       (cl:defmethod interpret-symbol (x) x)" (:defmethod))
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:shadowing-import-from #:eclector.reader #:interpret-symbol))
                       (cl:defmethod interpret-symbol (x) x)" nil)
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:use #:eclector.reader)
                                      (:shadowing-import-from #:other #:interpret-symbol))
                       (cl:defmethod interpret-symbol (x) x)" (:defmethod))
                     ("core/syntax/reader.lisp"
                      "(defpackage #:a (:use #:eclector.reader)) (cl:defmethod probe (x) x)"
                      (:defmethod))
                     ("core/syntax/reader.lisp" "(defmethod probe (x) x)" (:defmethod))
                     ("core/app/a.lisp" "(defgeneric probe (x)) (defmethod probe (x) x)" nil)
                     ("core/syntax/node.lisp" "(" (:read-problem))
                     ("core/syntax/node.lisp" "(defun probe () mallet/core/source/text:source-text)" nil)))
        (destructuring-bind (path source expected) row
          (testing (format nil "~A ~S" path source)
            (ok (equal expected (remove-duplicates (mapcar #'first (layer-problems path source))
                                                   :from-end t)))))))))
