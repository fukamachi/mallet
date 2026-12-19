(defpackage #:mallet/core/analysis/cl-shapes
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:shape #:mallet/core/analysis/shape))
  (:export #:form-roles #:part-roles #:define-form-shape #:layout-hint #:record-macro-shapes
           #:cl-head-p #:method-lambda-list))
(in-package #:mallet/core/analysis/cl-shapes)

(defparameter *form-shapes*
  '(("LET" (:bindings))
    ("LET*" (:bindings))
    ("DO" (:do-bindings :do-termination))
    ("DO*" (:do-bindings :do-termination))
    ("DOLIST" (:iteration))
    ("DOTIMES" (:iteration))
    ("SYMBOL-MACROLET" (:bindings))
    ("MULTIPLE-VALUE-BIND" (:part))
    ("DESTRUCTURING-BIND" (:destructuring-lambda))
    ("WITH-SLOTS" (:part))
    ("WITH-ACCESSORS" (:part))
    ("WITH-OPEN-FILE" (:file-binding))
    ("FLET" (:function-definitions))
    ("LABELS" (:function-definitions))
    ("MACROLET" (:macro-definitions))
    ("LAMBDA" (:lambda-list))
    ("DEFUN" (:form :lambda-list))
    ("DEFMACRO" (:form :destructuring-lambda))
    ("DEFINE-COMPILER-MACRO" (:form :destructuring-lambda))
    ("COND" () :cond-clause)
    ("CASE" (:form) :key-clause)
    ("CCASE" (:form) :key-clause)
    ("ECASE" (:form) :key-clause)
    ("TYPECASE" (:form) :key-clause)
    ("CTYPECASE" (:form) :key-clause)
    ("ETYPECASE" (:form) :key-clause)
    ("HANDLER-CASE" (:form) :handler-clause)
    ("RESTART-CASE" (:form) :restart-clause)
    ("HANDLER-BIND" (:handler-clauses))
    ("DEFCLASS" (:form :part :slot-specs) :class-option)
    ("DEFINE-CONDITION" (:form :part :slot-specs) :condition-option)))

(defun indent-spec-p (spec)
  (or (typep spec '(integer 0))
      (and (listp spec)
           (list-length spec)
           (loop for tail on spec
                 always (or (integerp (first tail))
                            (and (eq (first tail) '&body) (null (rest tail))))))))

(defun indent-hint (spec style &optional head-count)
  (cond
    ((and (integerp spec) (or (null head-count) (= head-count spec)))
     (list style spec))
    ((integerp spec)
     (list* style head-count (append (make-list spec :initial-element 4) (list :body))))
    (t
     (let* ((body-p (eq (car (last spec)) '&body))
             (count (- (length spec) (if body-p 1 0))))
        (list* style (or head-count count)
               (append (subseq spec 0 count) (list (if body-p :body :aligned))))))))

(defvar *declared-layouts* (make-hash-table :test #'equal))

(defun define-form-shape (package name indent-spec break-hint &optional head-count)
  "Declare an operator's indentation and break style using source names.
HEAD-COUNT defaults to the number of distinguished arguments in INDENT-SPEC."
  (check-type package string)
  (check-type name string)
  (check-type break-hint (member :per-body :per-clause :head))
  (check-type head-count (or null (integer 0)))
  (check-type indent-spec (satisfies indent-spec-p))
  (let ((package (resolve:canonical-package-name package))
        (hint (indent-hint indent-spec break-hint head-count)))
    (setf (gethash name *declared-layouts*)
          (acons package hint (remove package (gethash name *declared-layouts*)
                                      :key #'car :test #'equal)))))

(defparameter *shipped-layouts*
  (let ((*declared-layouts* (make-hash-table :test #'equal)))
    (define-form-shape "COALTON" "COALTON-TOPLEVEL" 0 :per-body)
    (define-form-shape "COALTON" "DEFINE" 1 :per-body)
    (define-form-shape "COALTON" "DECLARE" 1 :per-body)
    (define-form-shape "COALTON" "MATCH" 1 :per-clause)
    (define-form-shape "COALTON" "LET" 1 :per-body)
    (define-form-shape "COALTON" "DO" 0 :per-body)
    (define-form-shape "COALTON" "FN" 1 :per-body)
    (define-form-shape "COALTON" "LISP" 2 :per-body)
    (define-form-shape "ALEXANDRIA" "WHEN-LET" 1 :per-body)
    (define-form-shape "ALEXANDRIA" "WHEN-LET*" 1 :per-body)
    (define-form-shape "ALEXANDRIA" "IF-LET" '(4 4 2) :per-body 1)
    (define-form-shape "ALEXANDRIA" "WITH-GENSYMS" 1 :per-body)
    *declared-layouts*))

(defun layout-hint (resolver head offset macros)
  (let* ((name (node:node-name head))
         (shipped (gethash name *shipped-layouts*))
         (declared (gethash name *declared-layouts*))
         (learned (gethash name macros))
         (package (resolve:operator-package resolver head offset (mapcar #'car shipped))))
    (when package
      (values (or (cdr (assoc package declared :test #'equal))
                  (cdr (assoc package shipped :test #'equal))
                  (cdr (assoc package learned :test #'equal)))
              (when (equal package "COMMON-LISP") name)))))

(defun macro-shape-cl-symbol-p (resolver node name)
  (and node
       (eq :yes (resolve:names-symbol-p resolver node '("COMMON-LISP") name
                                       :uiop-cl-inheritance-p t))))

(defun macro-body-count (parameters resolver)
  (loop with count = 0
        with counting-p = t
        with skip-p = nil
        for parameter in parameters
        for name = (node:node-name parameter)
        for marker = (and name (macro-shape-cl-symbol-p resolver parameter name) name)
        do (cond
             (skip-p (setf skip-p nil))
             ((member marker '("&WHOLE" "&ENVIRONMENT") :test #'equal) (setf skip-p t))
             ((equal marker "&BODY") (return count))
             ((equal marker "&OPTIONAL"))
             ((member marker '("&REST" "&KEY" "&AUX" "&ALLOW-OTHER-KEYS")
                      :test #'equal)
              (setf counting-p nil))
             (counting-p (incf count)))))

(defun macro-body-counts (lambda-list resolver)
  (let ((list-node (shape:operand-node lambda-list))
        (counts nil))
    (labels ((visit (remaining condition parameters)
               (cond
                 ((endp remaining)
                  (let ((count (macro-body-count (reverse parameters) resolver)))
                    (when count
                      (pushnew count counts)
                      (when (rest counts) (return-from macro-body-counts counts)))))
                 ((eq :feature (node:node-kind (first remaining)))
                  (let* ((operand (shape:operand-node (first remaining)))
                         (guard (when operand (node:node-feature-condition operand)))
                         (included (list :and condition guard))
                         (excluded (list :and condition (list :not guard))))
                    (when (and operand (feature:condition-possible-p included))
                      (visit (rest remaining) included (cons operand parameters)))
                    (when (feature:condition-possible-p excluded)
                      (visit (rest remaining) excluded parameters))))
                 (t (visit (rest remaining) condition (cons (first remaining) parameters))))))
      (when (and list-node (eq :list (node:node-kind list-node))
                 (feature:condition-possible-p (node:node-feature-condition list-node)))
        (visit (node:node-children list-node) (node:node-feature-condition list-node) nil)))
    counts))

(defun cl-head-p (resolver node name)
  (and node (eq :yes (resolve:names-symbol-p resolver node '("COMMON-LISP") name))))

(defun loop-roles (arguments)
  (let ((remaining arguments)
        (roles nil))
    (labels ((word () (shape:operand-name (first remaining)))
             (take (&optional (role :form))
               (when remaining
                 (pop remaining)
                 (push role roles)))
             (accept (names)
               (when (member (word) names :test #'equal)
                 (take)
                 t))
             (take-expression-after (names)
               (when (accept names)
                 (take)
                 t))
             (take-type ()
               (cond
                 ((accept '("OF-TYPE")) (take))
                 ((accept '("FIXNUM" "FLOAT" "T" "NIL")))))
             (take-iterator ()
               (cond
                 ((accept '("BEING"))
                  (accept '("EACH" "THE"))
                  (let ((hash-p (member (word)
                                        '("HASH-KEY" "HASH-KEYS" "HASH-VALUE" "HASH-VALUES")
                                        :test #'equal)))
                    (take)
                    (take-expression-after '("IN" "OF"))
                    (when (and hash-p (accept '("USING")))
                      (take :data))))
                 ((take-expression-after '("IN" "ON"))
                  (take-expression-after '("BY")))
                 ((take-expression-after '("="))
                  (take-expression-after '("THEN")))
                 ((take-expression-after '("ACROSS")))
                 (t
                  (loop while (take-expression-after
                               '("FROM" "DOWNFROM" "UPFROM" "TO" "DOWNTO" "UPTO"
                                 "BELOW" "ABOVE" "BY"))))))
             (take-bindings (with-p)
               (loop do (take :data)
                        (take-type)
                        (if with-p
                            (take-expression-after '("="))
                            (take-iterator))
                     while (accept '("AND")))))
      (when (word)
        (loop while remaining
              do (cond
                   ((accept '("FOR" "AS")) (take-bindings nil))
                   ((accept '("WITH")) (take-bindings t))
                   ((take-expression-after
                     '("NAMED" "INTO" "RETURN" "IF" "WHEN" "UNLESS" "WHILE" "UNTIL"
                       "REPEAT" "ALWAYS" "NEVER" "THEREIS" "COLLECT" "COLLECTING"
                       "APPEND" "APPENDING" "NCONC" "NCONCING" "COUNT" "COUNTING"
                       "SUM" "SUMMING" "MAXIMIZE" "MAXIMIZING" "MINIMIZE" "MINIMIZING")))
                   (t (take)))))
      (nreconc roles (shape:positional-roles remaining nil :form)))))

(defun record-macro-shapes (tree resolver table)
  (labels ((record-shape (parts)
             (let* ((name (second parts))
                    (counts (macro-body-counts (third parts) resolver))
                    (key (when name (node:node-name name)))
                    (package (when (and key counts)
                               (resolve:operator-package resolver name
                                                         (node:node-start name)
                                                         (mapcar #'car (gethash key *shipped-layouts*))))))
               (when package
                 (let ((hint (when (null (rest counts)) (indent-hint (first counts) :per-body)))
                       (entry (assoc package (gethash key table) :test #'equal)))
                   (cond
                     ((null entry) (push (cons package hint) (gethash key table)))
                     ((not (equal (cdr entry) hint)) (setf (cdr entry) nil)))))))
           (visit-children (children depth)
             (dolist (child children)
               (visit child depth)))
           (visit (form depth)
             (let ((children (node:node-children form)))
               (case (node:node-kind form)
                 (:feature
                  (let ((operand (shape:operand-node form)))
                    (when operand (visit operand depth))))
                 (:list
                  (cond
                    ((plusp depth) (visit-children children depth))
                    ((macro-shape-cl-symbol-p resolver (first children) "QUOTE"))
                    ((cl-head-p resolver (first children) "LOOP")
                     (let* ((arguments (rest children))
                            (prefix (loop for argument in arguments
                                          until (eq :feature (node:node-kind argument))
                                          collect argument)))
                       (loop for argument in arguments
                             for roles = (loop-roles (mapcar #'list prefix)) then (rest roles)
                             unless (eq :data (first roles))
                               do (visit argument depth))))
                    (t
                     (when (macro-shape-cl-symbol-p resolver (first children) "DEFMACRO")
                       (record-shape children))
                     (visit-children children depth))))
                 (:backquote (visit-children children (1+ depth)))
                 ((:unquote :unquote-splicing)
                  (when (plusp depth)
                    (visit-children children (1- depth))))
                 (:function (visit-children children depth))
                 ((:quote :vector)
                  (when (plusp depth)
                    (visit-children children depth)))))))
    (visit-children (node:node-children tree) 0)))

(defparameter *part-shapes*
  '((:bindings () :binding)
    (:binding (:part :form) :part)
    (:do-bindings () :do-binding)
    (:do-binding (:part :form :form) :part)
    (:do-termination () :form)
    (:iteration (:part :form :form) :part)
    (:file-binding (:part) :form)
    (:function-definitions () :function-definition)
    (:function-definition (:part :lambda-list) :form)
    (:macro-definitions () :macro-definition)
    (:macro-definition (:part :destructuring-lambda) :form)
    (:method-parameter (:part :specializer) :part)
    (:parameter (:part :form) :part)
    (:destructuring-parameter (:destructuring-lambda :form) :part)
    (:destructuring-key (:key-name :form) :part)
    (:key-name (:part :destructuring-lambda) :part)
    (:cond-clause () :form)
    (:key-clause (:data) :form)
    (:handler-clauses () :handler-binding)
    (:handler-binding (:part :form) :part)
    (:slot-specs () :slot-spec)
    (:struct-name (:part) :struct-option)
    (:struct-slot (:part :form) :part)))

(defun method-lambda-list (resolver arguments)
  (check-type arguments list)
  (loop for argument in arguments
        for operand = (shape:operand-node argument)
        when (and operand (or (eq (node:node-kind operand) :list)
                              (cl-head-p resolver operand "NIL")))
          return argument))

(defun method-roles (resolver arguments)
  (loop with lambda-list = (method-lambda-list resolver (mapcar #'first arguments))
        for group in arguments
        collect (if (and lambda-list (eq (first group) lambda-list))
                    :method-lambda
                    :form)))

(defun struct-roles (arguments)
  (let ((first-slot (shape:operand-node (first (second arguments)))))
    (shape:positional-roles arguments
                            (if (and first-slot (eq (node:node-kind first-slot) :string))
                                '(:struct-name :form)
                                '(:struct-name))
                            :struct-slot)))

(defun keyword-option-p (group names)
  (let ((node (shape:operand-node (first group))))
    (and node (eq (node:node-kind node) :symbol)
         (or (eq (node:node-marker node) :keyword)
             (shape:package-prefix-p node "KEYWORD"))
         (member (node:node-name node) names :test #'equal))))

(defun generic-roles (arguments)
  (list* :form :lambda-list
         (loop for option in (cddr arguments)
               for node = (first option)
               collect (if (and (eq (node:node-kind node) :list)
                                (keyword-option-p (node:node-children node) '("METHOD")))
                           :inline-method
                           :form))))

(defun form-roles (resolver groups)
  (check-type groups list)
  (let* ((head (first (first groups)))
         (name (when head (node:node-name head)))
         (entry (assoc name *form-shapes* :test #'equal))
         (arguments (rest groups)))
    (cons :form
          (cond
            ((and (equal name "LOOP") (cl-head-p resolver head name))
             (loop-roles arguments))
            ((and (equal name "DEFGENERIC") (cl-head-p resolver head name))
             (generic-roles arguments))
            ((and entry (cl-head-p resolver head name))
             (shape:positional-roles arguments (second entry) (or (third entry) :form)))
            ((and (equal name "DEFSTRUCT") (cl-head-p resolver head name))
             (struct-roles arguments))
            ((and (equal name "DEFMETHOD") (cl-head-p resolver head name))
             (cons :form (method-roles resolver (rest arguments))))
            (t (shape:positional-roles arguments nil :form))))))

(defun lambda-roles (groups kind)
  (let ((destructuring-p (eq kind :destructuring-lambda))
        (mode :required)
        (next-role nil))
    (loop for group in groups
          for name = (shape:operand-name group)
          collect (cond
                    (next-role
                     (prog1 next-role
                       (setf next-role nil)))
                    ((member name '("&OPTIONAL" "&KEY" "&AUX") :test #'equal)
                     (setf mode (if (equal name "&KEY") :key :defaulted))
                     :part)
                    ((member name '("&REST" "&BODY" "&WHOLE" "&ENVIRONMENT") :test #'equal)
                     (setf next-role (if (and destructuring-p (not (equal name "&ENVIRONMENT")))
                                         :destructuring-lambda
                                         :part))
                     :part)
                    ((equal name "&ALLOW-OTHER-KEYS") :part)
                    ((eq mode :required)
                     (case kind
                       (:method-lambda :method-parameter)
                       (:destructuring-lambda :destructuring-lambda)
                       (otherwise :part)))
                    ((and destructuring-p (eq mode :key)) :destructuring-key)
                    (destructuring-p :destructuring-parameter)
                    (t :parameter)))))

(defun pair-roles (groups value-role)
  (loop for (key value) on groups by #'cddr
        collect :part
        when value collect (funcall value-role key)))

(defun class-option-roles (groups condition-p)
  (cons :part
        (cond
          ((keyword-option-p (first groups) '("DEFAULT-INITARGS"))
           (pair-roles (rest groups) (constantly :form)))
          ((and condition-p (keyword-option-p (first groups) '("REPORT")))
           (shape:positional-roles (rest groups) '(:form) :part))
          (t (shape:positional-roles (rest groups) nil :part)))))

(defun restart-roles (groups)
  (list* :data :lambda-list
         (loop while (keyword-option-p (first groups) '("REPORT" "INTERACTIVE" "TEST"))
               collect :part into roles
               do (pop groups)
               when groups collect :form into roles and do (pop groups)
               finally (return (nconc roles (shape:positional-roles groups nil :form))))))

(defun part-roles (resolver role groups)
  (check-type role keyword)
  (check-type groups list)
  (let ((entry (assoc role *part-shapes*)))
    (case role
      ((:lambda-list :destructuring-lambda :method-lambda) (lambda-roles groups role))
      (:specializer
       (shape:positional-roles groups
                               (when (cl-head-p resolver (first (first groups)) "EQL")
                                 '(:part :form))
                               :part))
      (:slot-spec
       (cons :part (pair-roles (rest groups)
                               (lambda (key)
                                 (if (keyword-option-p key '("INITFORM")) :form :part)))))
      (:class-option (class-option-roles groups nil))
      (:condition-option (class-option-roles groups t))
      (:struct-option
       (shape:positional-roles groups '(:part :part)
                               (if (keyword-option-p (first groups) '("INCLUDE"))
                                   :struct-slot
                                   :part)))
      (:handler-clause
       (shape:positional-roles groups
                               (if (keyword-option-p (first groups) '("NO-ERROR"))
                                   '(:part :lambda-list)
                                   '(:data :part))
                               :form))
      (:inline-method (cons :part (method-roles resolver (rest groups))))
      (:restart-clause (restart-roles (cddr groups)))
      (otherwise (shape:positional-roles groups (second entry) (or (third entry) :part))))))
