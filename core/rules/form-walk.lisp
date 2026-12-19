(defpackage #:mallet/core/rules/form-walk
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:form-elements #:parsed-symbol #:form-location #:symbol-spelling #:base-name
           #:operator-p #:walk-forms #:make-form-rule #:finding))
(in-package #:mallet/core/rules/form-walk)

(defun active-operand (node)
  (if (eq :feature (rule:node-kind node))
      (let ((operand (second (rule:node-children node))))
        (when (and operand (char= #\+ (char (rule:node-text node) 1)))
          (active-operand operand)))
      node))

(defun form-elements (node)
  (when (and node (member (rule:node-kind node) '(:root :list)))
    (loop for child in (rule:node-children node)
          for operand = (active-operand child)
          when operand collect operand)))

(defun form-location (node)
  (let ((parent (rule:node-parent node)))
    (if (and parent (eq :feature (rule:node-kind parent)))
        (form-location parent)
        node)))

(defun symbol-spelling (node)
  (when (and node (eq :symbol (rule:node-kind node)))
    (let ((text (rule:node-text node)))
      (with-output-to-string (out)
        (loop for i from (if (eq :uninterned (rule:node-marker node)) 2 0) below (length text)
              for char = (char text i)
              do (case char
                   (#\| nil)
                   (#\\ (write-char (char text (incf i)) out))
                   (otherwise (write-char char out))))))))

(defun parsed-symbol (node)
  (let ((spelling (symbol-spelling node)))
    (when spelling
      (case (rule:node-marker node)
        (:none (concatenate 'string "CURRENT:" spelling))
        (:internal
         (let ((colon (search "::" spelling)))
           (concatenate 'string (subseq spelling 0 colon) (subseq spelling (1+ colon)))))
        (otherwise spelling)))))

(defun base-name (node)
  (let ((spelling (case (and node (rule:node-kind node))
                    (:symbol (symbol-spelling node))
                    (:string (rule:node-value node))
                    (:unquote (base-name (first (rule:node-children node)))))))
    (when spelling
      (subseq spelling (1+ (or (position #\: spelling :from-end t) -1))))))

(defun operator-p (node name)
  (and node
       (or (and (eq :symbol (rule:node-kind node))
                (or (not (eq :uninterned (rule:node-marker node)))
                    (find #\: (symbol-spelling node))))
           (and (eq :string (rule:node-kind node))
                (find #\: (rule:node-value node))))
       (string-equal name (base-name node))))

(defun finding (rule location message)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message
                        :start (rule:node-start location)
                        :end (rule:node-end location)))

(defun walk-forms (root check comment-ends &key skip-head-form)
  "Call CHECK on proper list forms. SKIP-HEAD-FORM visits only the elements of a list in operator position."
  (labels ((walk (node)
             (case (rule:node-kind node)
               (:list
                (let* ((parts (form-elements node))
                       (head (first parts)))
                  (unless (or (rule:dotted-list-dot (rule:node-children node) comment-ends)
                              (operator-p head "QUOTE"))
                    (funcall check node parts)
                    (when head
                      (cond
                        ((and skip-head-form (eq :list (rule:node-kind head)))
                         (mapc #'walk (form-elements head)))
                        (t (walk head))))
                    (mapc #'walk (rest parts)))))
               ((:backquote :unquote :unquote-splicing :function)
                (mapc #'walk (rule:node-children node))))))
    (walk root)))

(defun coalton-toplevel-p (form)
  (string-equal "COALTON-TOPLEVEL" (base-name (first (form-elements form)))))

(defun reader-form-p (node)
  (member (rule:node-kind node) '(:quote :backquote :unquote :unquote-splicing :function)))

(defun lisp-bodies (form)
  (let ((bodies nil))
    (labels ((visit (node)
               (let ((parts (form-elements node)))
                 (when (operator-p (first parts) "LISP")
                   (dolist (body (cdddr parts))
                     (when (and (or (eq :list (rule:node-kind body)) (reader-form-p body))
                                (not (coalton-toplevel-p body)))
                       (push body bodies))))
                 (mapc #'visit (if (reader-form-p node) (rule:node-children node) parts)))))
      (visit form))
    (nreverse bodies)))

(defun make-form-rule (name severity category check &key coalton)
  (rule:make-tree-rule
   name severity category nil
   (lambda (rule tree path)
     (let ((type (pathname-type (uiop:parse-native-namestring path))))
       (when (or (null type) (string-equal type "lisp"))
         (let ((comment-ends (rule:tree-comment-ends tree)))
           (loop for form in (form-elements tree)
                 for coalton-form = (coalton-toplevel-p form)
                 append (cond
                          (coalton
                           (when coalton-form (funcall check rule form comment-ends)))
                          (coalton-form
                           (loop for body in (lisp-bodies form)
                                 append (funcall check rule body comment-ends)))
                          (t (funcall check rule form comment-ends))))))))))
