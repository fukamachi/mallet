(defpackage #:mallet/core/rule/pattern
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve))
  (:export #:pattern #:pattern-kind #:pattern-value #:pattern-parts #:pattern-tail
           #:pattern-packages #:pattern-error #:pattern-error-form #:package-family
           #:dotted-list-dot #:tree-comment-ends))
(in-package #:mallet/core/rule/pattern)

(defparameter *package-families*
  '(("COMMON-LISP" "CL")
    ("ASDF" "ASDF/ACTION" "ASDF/BACKWARD-INTERFACE" "ASDF/BACKWARD-INTERNALS"
     "ASDF/BUNDLE" "ASDF/COMPONENT" "ASDF/CONCATENATE-SOURCE" "ASDF/FIND-COMPONENT"
     "ASDF/FIND-SYSTEM" "ASDF/FOOTER" "ASDF/FORCING" "ASDF/INTERFACE" "ASDF/LISP-ACTION"
     "ASDF/OPERATE" "ASDF/OPERATION" "ASDF/OUTPUT-TRANSLATIONS" "ASDF/PACKAGE-INFERRED-SYSTEM"
     "ASDF/PARSE-DEFSYSTEM" "ASDF/PLAN" "ASDF/SESSION" "ASDF/SOURCE-REGISTRY" "ASDF/SYSTEM"
     "ASDF/SYSTEM-REGISTRY" "ASDF/UPGRADE" "ASDF/USER")
    ("UIOP" "UIOP/BACKWARD-DRIVER" "UIOP/COMMON-LISP" "UIOP/CONFIGURATION" "UIOP/DRIVER"
     "UIOP/FILESYSTEM" "UIOP/IMAGE" "UIOP/LAUNCH-PROGRAM" "UIOP/LISP-BUILD" "UIOP/OS"
     "UIOP/PACKAGE" "UIOP/PACKAGE*" "UIOP/PACKAGE-LOCAL-NICKNAMES" "UIOP/PATHNAME" "UIOP/RUN-PROGRAM" "UIOP/STREAM" "UIOP/UTILITY"
     "UIOP/VERSION")))

(defun package-family (name)
  (check-type name string)
  (let ((family (find-if (lambda (members) (member name members :test #'string=))
                         *package-families*)))
    (if family (copy-list family) (list name))))

(defparameter *node-kinds*
  '(:root :list :symbol :string :number :character :quote :function :backquote :unquote
    :unquote-splicing :vector :feature :read-eval :pathname :dispatch :opaque :comment :keyword))

(defstruct (pattern (:constructor make-pattern (kind &key value parts tail packages))
                    (:print-object print-pattern))
  (kind nil :type keyword :read-only t)
  (value nil :read-only t)
  (parts nil :type list :read-only t)
  (tail nil :read-only t)
  (packages nil :type list :read-only t))

(defstruct (pattern-symbol (:constructor make-pattern-symbol (name package &optional uninterned-p)))
  (name "" :type string :read-only t)
  (package nil :type (or string null) :read-only t)
  (uninterned-p nil :read-only t))

(defstruct (dotted-tail (:constructor make-dotted-tail (form)))
  (form nil :read-only t))

(define-condition pattern-error (error)
  ((form :initarg :form :reader pattern-error-form))
  (:report (lambda (condition stream)
             (let ((*print-circle* t) (*print-level* 8) (*print-length* 16)
                   (*print-readably* nil)
                   (form (pattern-error-form condition)))
               (format stream "Invalid pattern subform ~S"
                       (if (typep form 'node:node) (node:node-text form) form))))))

(defun invalid-pattern (form)
  (error 'pattern-error :form form))

(defun write-name (name stream)
  (cond
    ((and (plusp (length name))
          (every (lambda (char) (find char "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-+*/<>=!?_$%&~^@."))
                 name))
     (write-string name stream))
    (t
     (write-char #\| stream)
     (loop for char across name
           do (when (find char '(#\| #\\)) (write-char #\\ stream))
              (write-char char stream))
     (write-char #\| stream))))

(defun print-pattern (pattern stream)
  (let ((value (pattern-value pattern)))
    (case (pattern-kind pattern)
      (:capture (write-name value stream))
      (:wildcard (write-char #\_ stream))
      (:sequence (write-string "_*" stream))
      (:keyword
       (write-char #\: stream)
       (write-name value stream))
      (:symbol
       (write-name (first (pattern-packages pattern)) stream)
       (write-char #\: stream)
       (write-name value stream))
      ((:number :string)
       (with-standard-io-syntax (write value :stream stream)))
      (:kind (format stream "(:KIND :~A)" (symbol-name value)))
      (otherwise
       (let ((head (case (pattern-kind pattern)
                     (:quote "COMMON-LISP:QUOTE")
                     (:function "COMMON-LISP:FUNCTION")
                     (:list nil)
                     (otherwise (concatenate 'string ":" (symbol-name (pattern-kind pattern)))))))
         (write-char #\( stream)
         (when head (write-string head stream))
         (loop for part in (pattern-parts pattern)
               for separator = head then t
               do (when separator (write-char #\Space stream))
                  (print-pattern part stream))
         (when (pattern-tail pattern)
           (write-string " . " stream)
           (print-pattern (pattern-tail pattern) stream))
         (write-char #\) stream))))))

(defun dotted-list-dot (children comment-ends)
  (let ((last (first (last children))))
    (when (and last (rest children))
      (multiple-value-bind (gap newlines) (node:node-text-before last)
        (declare (ignore newlines))
        (loop with start = (- (node:node-start last) (length gap))
              for index from 0 below (length gap)
              for end = (gethash (+ start index) comment-ends)
              if end do (setf index (- end start 1))
              else when (char= (char gap index) #\.) return (+ start index))))))

(defun normalize-node (node comment-ends)
  (case (node:node-kind node)
    (:symbol
     (let ((marker (node:node-marker node)))
       (make-pattern-symbol (node:node-name node)
                            (if (eq marker :keyword) "KEYWORD" (resolve:symbol-prefix node))
                            (eq marker :uninterned))))
    ((:number :string) (node:node-value node))
    ((:quote :function)
     (list (make-pattern-symbol (if (eq (node:node-kind node) :quote) "QUOTE" "FUNCTION")
                                "COMMON-LISP")
           (normalize-node (first (node:node-children node)) comment-ends)))
    (:list
     (let* ((children (node:node-children node))
            (parts (mapcar (lambda (child) (normalize-node child comment-ends)) children)))
       (when (dotted-list-dot children comment-ends)
         (setf (cdr (last parts 2)) (make-dotted-tail (first (last parts)))))
       parts))
    (otherwise node)))

(defun tree-comment-ends (tree)
  (let ((ends (make-hash-table)))
    (dolist (comment (node:tree-comments tree))
      (setf (gethash (node:node-start comment) ends) (node:node-end comment)))
    ends))

(defun normalize-text (input)
  (multiple-value-bind (tree problems) (reader:read-source input)
    (let ((forms (node:node-children tree)))
      (unless (and (null problems) forms (null (rest forms)))
        (invalid-pattern input))
      (normalize-node (first forms) (tree-comment-ends tree)))))

(defun normalize-form (form active)
  (typecase form
    (null nil)
    (cons
     (when (gethash form active) (invalid-pattern form))
     (setf (gethash form active) t)
     (unwind-protect
          (cons (normalize-form (car form) active) (normalize-form (cdr form) active))
       (remhash form active)))
    (symbol
     (let ((package (symbol-package form)))
       (make-pattern-symbol (symbol-name form) (when package (package-name package)) (null package))))
    (otherwise form)))

(defun pattern-symbol-role (symbol)
  (when (and (typep symbol 'pattern-symbol) (not (pattern-symbol-uninterned-p symbol)))
    (let ((name (pattern-symbol-name symbol))
          (package (pattern-symbol-package symbol)))
      (cond
        ((and (< 1 (length name)) (char= (char name 0) #\?)) :capture)
        ((string= name "_") :wildcard)
        ((string= name "_*") :sequence)
        ((equal package "KEYWORD") :keyword)
        (package :symbol)))))

(defun operator-kind (head)
  (case (pattern-symbol-role head)
    (:keyword
     (let ((name (pattern-symbol-name head)))
       (find name '(:or :and :not :kind :none) :key #'symbol-name :test #'string=)))
    (:symbol
     (when (member (pattern-symbol-package head) '("COMMON-LISP" "CL") :test #'equal)
       (find (pattern-symbol-name head) '(:quote :function) :key #'symbol-name :test #'string=)))))

(defun compile-symbol (symbol captures)
  (let ((role (pattern-symbol-role symbol))
        (name (pattern-symbol-name symbol)))
    (case role
      (:capture
       (when (gethash name captures) (invalid-pattern symbol))
       (setf (gethash name captures) t)
       (make-pattern :capture :value name))
      (:wildcard (make-pattern :wildcard))
      (:keyword (make-pattern :keyword :value name))
      (:symbol (make-pattern :symbol :value name
                             :packages (package-family (pattern-symbol-package symbol))))
      (otherwise (invalid-pattern symbol)))))

(defun compile-list (form captures)
  (loop for remaining on form
        for element = (car remaining)
        for raw-tail = (cdr remaining)
        for tail = (if (typep raw-tail 'dotted-tail) (dotted-tail-form raw-tail) raw-tail)
        collect (cond
                  ((eq (pattern-symbol-role element) :sequence) (make-pattern :sequence))
                  ((and (consp element) (eq (operator-kind (car element)) :none))
                   (unless (null raw-tail) (invalid-pattern element))
                   (compile-operator :none element captures))
                  (t (compile-pattern element captures)))
          into parts
        unless (consp raw-tail)
          return (make-pattern :list :parts parts
                               :tail (when raw-tail
                                       (unless (member (pattern-symbol-role tail) '(:wildcard :capture))
                                         (invalid-pattern tail))
                                       (compile-symbol tail captures)))))

(defun compile-operator (operator form captures)
  (let ((args (cdr form)))
    (case operator
      ((:or :and)
       (unless (loop for tail = args then (cdr tail)
                     while (consp tail)
                     finally (return (null tail)))
         (invalid-pattern form))
       (make-pattern operator :parts (mapcar (lambda (arg) (compile-pattern arg captures)) args)))
      (otherwise
       (unless (and (consp args) (null (cdr args))) (invalid-pattern form))
       (let ((arg (car args)))
         (cond
           ((eq operator :kind)
            (let ((kind (when (eq :keyword (pattern-symbol-role arg))
                          (find (pattern-symbol-name arg) *node-kinds* :key #'symbol-name :test #'string=))))
              (unless kind (invalid-pattern arg))
              (make-pattern :kind :value kind)))
           (t (make-pattern operator :parts (list (compile-pattern arg captures))))))))))

(defun compile-pattern (form captures)
  (typecase form
    (null (make-pattern :list))
    (cons
     (let ((operator (operator-kind (car form))))
       (case operator
         (:none (invalid-pattern form))
         ((:or :and :not :kind :quote :function) (compile-operator operator form captures))
         (otherwise (compile-list form captures)))))
    (pattern-symbol (compile-symbol form captures))
    (string (make-pattern :string :value form))
    (number (make-pattern :number :value form))
    (otherwise (invalid-pattern form))))

(defun pattern (input)
  "Compile one pattern from CL data or from pattern source text."
  (compile-pattern (if (stringp input)
                       (normalize-text input)
                       (normalize-form input (make-hash-table :test #'eq)))
                   (make-hash-table :test #'equal)))
