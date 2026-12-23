(defpackage #:mallet/core/analysis/function-reference
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:shape #:mallet/core/analysis/shape))
  (:export #:find-function-references))
(in-package #:mallet/core/analysis/function-reference)

(defparameter *designator-roles*
  (let ((roles (make-hash-table :test #'equal)))
    (dolist (group '((("FUNCALL" "APPLY") 0 nil nil t)
                     (("MAPCAR" "MAPC" "MAPCAN" "MAPLIST" "MAPL" "MAPCON" "MAPHASH"
                       "COMPLEMENT" "SOME" "EVERY" "NOTANY" "NOTEVERY") 0)
                     (("REDUCE" "ASSOC-IF" "ASSOC-IF-NOT" "RASSOC-IF" "RASSOC-IF-NOT"
                       "MEMBER-IF" "MEMBER-IF-NOT" "COUNT-IF" "COUNT-IF-NOT" "FIND-IF"
                       "FIND-IF-NOT" "POSITION-IF" "POSITION-IF-NOT" "REMOVE-IF"
                       "REMOVE-IF-NOT" "DELETE-IF" "DELETE-IF-NOT") 0 2 ("KEY"))
                     (("MAP" "MAP-INTO") 1)
                     (("SORT" "STABLE-SORT") 1 2 ("KEY"))
                     (("SUBSTITUTE-IF" "SUBSTITUTE-IF-NOT" "NSUBSTITUTE-IF" "NSUBSTITUTE-IF-NOT"
                       "SUBST-IF" "SUBST-IF-NOT" "NSUBST-IF" "NSUBST-IF-NOT") 1 3 ("KEY"))
                     (("MERGE") 3 4 ("KEY"))
                     (("ADJOIN" "ASSOC" "RASSOC" "MEMBER" "COUNT" "FIND" "POSITION"
                       "REMOVE" "DELETE" "MISMATCH" "SEARCH" "SUBLIS" "NSUBLIS" "UNION" "NUNION"
                       "INTERSECTION" "NINTERSECTION" "SET-DIFFERENCE" "NSET-DIFFERENCE"
                       "SET-EXCLUSIVE-OR" "NSET-EXCLUSIVE-OR" "SUBSETP") nil 2 ("KEY" "TEST" "TEST-NOT"))
                     (("SUBSTITUTE" "NSUBSTITUTE" "SUBST" "NSUBST") nil 3 ("KEY" "TEST" "TEST-NOT"))
                     (("REMOVE-DUPLICATES" "DELETE-DUPLICATES") nil 1 ("KEY" "TEST" "TEST-NOT"))
                     (("TREE-EQUAL") nil 2 ("TEST" "TEST-NOT"))
                     (("MAKE-HASH-TABLE") nil 0 ("TEST"))))
      (dolist (name (first group))
        (setf (gethash name roles) (rest group))))
    roles))

(defun common-lisp-form-p (analysis node)
  (multiple-value-bind (dialect certain-p class) (region:node-region analysis node)
    (declare (ignore certain-p))
    (and (eq dialect :common-lisp) (eq class :form))))

(defun names-symbol-p (resolver node packages name)
  (and node (eq :yes (resolve:names-symbol-p resolver node packages name))))

(defun global-function-p (resolver node packages name bindings)
  (and (names-symbol-p resolver node packages name)
       (notany (lambda (binding) (names-symbol-p resolver binding packages name)) bindings)))

(defun keyword-designator-p (analysis key names)
  (and (member (node:node-name key) names :test #'equal)
       (or (eq (node:node-marker key) :keyword) (shape:package-prefix-p key "KEYWORD"))
       (common-lisp-form-p analysis key)))

(defun designator-position-p (analysis node arguments position keyword-start keywords)
  (or (and position (eq node (nth position arguments)))
      (and keyword-start
           (loop for (key value) on (nthcdr keyword-start arguments) by #'cddr
                 thereis (and (eq value node) (keyword-designator-p analysis key keywords))))))

(defun designator-diagnostic (analysis resolver node bindings)
  (let ((parent (node:node-parent node)))
    (when (and parent (eq (node:node-kind parent) :list) (common-lisp-form-p analysis parent))
      (destructuring-bind (head . arguments) (node:node-children parent)
        (let* ((name (node:node-name head))
               (roles (gethash name *designator-roles*)))
          (when (and roles (common-lisp-form-p analysis head)
                     (global-function-p resolver head '("COMMON-LISP") name bindings))
            (destructuring-bind (position &optional keyword-start keywords indirect-call-p) roles
              (when (designator-position-p analysis node arguments position keyword-start keywords)
                (if indirect-call-p (values parent name) node)))))))))

(defun designator-syntax (resolver node comment-ends)
  "Return :QUOTE or :FUNCTION and the operand when NODE is written 'x, #'x, (quote x)
or (function x)."
  (case (node:node-kind node)
    ((:quote :function)
     (values (node:node-kind node) (first (node:node-children node))))
    (:list
     (destructuring-bind (&optional head operand &rest more) (node:node-children node)
       ;; (quote . x) is not (quote x).
       (when (and operand (not more)
                  (not (node:dotted-list-dot (node:node-children node) comment-ends)))
         (cond
           ((names-symbol-p resolver head '("COMMON-LISP") "QUOTE") (values :quote operand))
           ((names-symbol-p resolver head '("COMMON-LISP") "FUNCTION")
            (values :function operand))))))))

(defun symbol-designator-diagnostic (analysis resolver node packages name bindings comment-ends)
  (multiple-value-bind (syntax operand) (designator-syntax resolver node comment-ends)
    (case syntax
      (:quote
       (when (names-symbol-p resolver operand packages name)
         (designator-diagnostic analysis resolver node bindings)))
      (:function
       (when (global-function-p resolver operand packages name bindings)
         (multiple-value-bind (diagnostic via)
             (designator-diagnostic analysis resolver node bindings)
           (values (or diagnostic node) via)))))))

(defun local-binding-operator (analysis resolver head)
  (when (and head (common-lisp-form-p analysis head))
    (let ((name (node:node-name head)))
      (when (and (member name '("FLET" "LABELS" "MACROLET") :test #'equal)
                 (names-symbol-p resolver head '("COMMON-LISP") name))
        name))))

(defun definition-names (definition)
  (loop for child in (node:node-children (shape:operand-node definition))
        for candidate = (shape:operand-node child)
        when (and candidate (eq (node:node-kind candidate) :symbol))
          collect candidate
        until (eq child candidate)))

(defun bindings-in (definitions bindings)
  (if definitions
      (append (mapcan #'definition-names (node:node-children definitions)) bindings)
      bindings))

(defun declaration-part-p (resolver node)
  (loop for parent = (node:node-parent node) then (node:node-parent parent)
        while parent
        thereis (let ((head (and (eq (node:node-kind parent) :list)
                                 (first (node:node-children parent)))))
                  (or (names-symbol-p resolver head '("COMMON-LISP") "DECLARE")
                      (names-symbol-p resolver head '("COMMON-LISP") "DECLAIM")))))

(defun find-function-references (tree resolver analysis package-names name)
  "Return (reference diagnostic via) entries in source order. VIA is the indirect operator name or NIL."
  (check-type tree node:node)
  (check-type analysis hash-table)
  (check-type package-names list)
  (check-type name string)
  (let ((references nil)
        (comment-ends (node:tree-comment-ends tree)))
    (labels ((record (reference diagnostic &optional via)
               (push (list reference diagnostic via) references))
             (visit-children (children bindings template-bindings)
               (dolist (child children)
                 (visit child bindings template-bindings)))
             (visit-list (form bindings template-bindings)
               (destructuring-bind (&optional head definitions &rest body) (node:node-children form)
                 (when (and head (common-lisp-form-p analysis head)
                            (global-function-p resolver head package-names name bindings))
                   (record head form))
                 (let ((operator (local-binding-operator analysis resolver head)))
                   (cond
                     (operator
                      (let ((inner (bindings-in definitions bindings)))
                        (when definitions
                          (visit definitions (if (equal operator "LABELS") inner bindings)
                                 template-bindings))
                        (visit-children body inner template-bindings)))
                     (t (visit-children (node:node-children form) bindings template-bindings))))))
             (visit (node bindings template-bindings)
               (let ((kind (node:node-kind node))
                     (children (node:node-children node)))
                 (cond
                   ((eq kind :backquote)
                    (visit-children children bindings (cons bindings template-bindings)))
                   ((and template-bindings (member kind '(:unquote :unquote-splicing)))
                    (visit-children children (first template-bindings) (rest template-bindings)))
                   ((and (eq kind :list) (common-lisp-form-p analysis node))
                    ;; In a declaration, (function x) is a type specifier.
                    (unless (declaration-part-p resolver node)
                      (visit-designator node bindings))
                    (visit-list node bindings template-bindings))
                   (t
                    (when (and (member kind '(:quote :function))
                               (common-lisp-form-p analysis node))
                      (visit-designator node bindings))
                    (visit-children children bindings template-bindings)))))
             (visit-designator (node bindings)
               (multiple-value-bind (diagnostic via)
                   (symbol-designator-diagnostic analysis resolver node package-names name bindings comment-ends)
                 (when diagnostic
                   (record node diagnostic via)))))
      (visit tree nil nil))
    (nreverse references)))
