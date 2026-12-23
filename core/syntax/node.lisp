(defpackage #:mallet/core/syntax/node
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text)
                    (#:trivia #:mallet/core/syntax/trivia))
  (:export #:node #:make-node #:make-tree #:node-kind #:node-start #:node-end #:node-parent
           #:node-children #:node-source #:node-text #:node-label-number #:node-prefix #:node-marker #:node-name #:node-value
           #:keyword-named-p #:node-recovery-heads #:node-recovery-text
           #:map-interpolation-forms #:map-interpolation-tokens
           #:tree-comments #:nested-block-comment-p #:node-comment-placement #:node-comment-attachment
           #:node-prefix-end #:node-close-start #:node-start-column #:node-text-before
           #:node-text-before-close #:node-feature-condition
           #:*kinds* #:*form-wrapper-kinds* #:*brackets* #:bracket-name-operand #:unchecked-name-operand
           #:mark-clauses #:dotted-list-dot #:tree-comment-ends))
(in-package #:mallet/core/syntax/node)

(defparameter *kinds*
  '(:root :list :bracket :clause :symbol :string :number :character :quote :function
    :backquote :unquote :unquote-splicing :vector :feature :read-eval :pathname
    :dispatch :opaque :comment)
  "Every kind a node can have.  MAKE-NODE accepts no other, and spec/brackets.lisp
states for each which uses inside it an analysis sees.")

(defparameter *form-wrapper-kinds*
  '(:bracket :clause :quote :backquote :unquote :unquote-splicing :function)
  "The kinds other than :LIST that wrap the forms written directly in them.")

(defparameter *brackets*
  '((:curry #\{ #\}) (:compose #\[ #\]) (:join #\LEFT-POINTING_DOUBLE_ANGLE_QUOTATION_MARK
                                               #\RIGHT-POINTING_DOUBLE_ANGLE_QUOTATION_MARK)
    (:fork #\SINGLE_LEFT-POINTING_ANGLE_QUOTATION_MARK
           #\SINGLE_RIGHT-POINTING_ANGLE_QUOTATION_MARK))
  "The MARKER of each kind of :BRACKET node, with its opening and closing characters.")

(defstruct (node (:constructor %make-node)
                 (:print-object print-node))
  ;; Written again only by MARK-CLAUSES.
  (kind :opaque :type keyword)
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (parent nil :type (or null node))
  (feature-condition nil)
  (children nil :type list :read-only t)
  (interpolation nil :type list :read-only t)
  (source nil :read-only t)
  (prefix nil :type (or null string) :read-only t)
  (marker nil :type (or null keyword (integer 1)) :read-only t)
  (name nil :type (or null string) :read-only t)
  (value nil :read-only t)
  (recovery-start nil :type (or null (integer 0)) :read-only t)
  (recovery-end nil :type (or null (integer 0)) :read-only t)
  (recovery-heads nil :type list :read-only t)
  (prefix-end nil :type (or null (integer 0)) :read-only t)
  (close-start nil :type (or null (integer 0)) :read-only t)
  (before-start 0 :type (integer 0))
  (comment-placement nil :type (or null keyword) :read-only t)
  (comment-attachment nil :type (or null node))
  (comments nil :type list))

(defun keyword-named-p (node name)
  (check-type node (or null node))
  (check-type name string)
  (and node (eq :keyword (node-marker node))
       (string-equal name (node-name node))))

(defun print-node (node stream)
  (print-unreadable-object (node stream :type t)
    (format stream "~S ~D ~D" (node-kind node) (node-start node) (node-end node))
    (when (node-name node)
      (format stream " ~S" (node-name node)))))

(defun opening-end (kind text start end children)
  (case kind
    (:root start)
    ((:list :bracket :clause :quote :backquote :unquote) (1+ start))
    (:unquote-splicing (+ start 2))
    ((:vector :function :feature :read-eval :pathname :dispatch :number)
     (when (or children (eq kind :vector))
       (1+ (position-if-not #'digit-char-p text :start (1+ start) :end end))))))

(defun make-node (kind source start end &key children prefix marker name value feature-condition interpolation
                                             recovery-start recovery-end recovery-heads)
  (assert (member kind *kinds*))
  (let* ((text (text:source-text source))
         (opening-end (opening-end kind text start end children))
         (node (%make-node :kind kind :source source :start start :end end
                           :children children :interpolation interpolation :prefix prefix :marker marker
                           :name name :value value :prefix-end opening-end
                           :recovery-start recovery-start :recovery-end recovery-end :recovery-heads recovery-heads
                           :feature-condition feature-condition
                           :close-start (when (member kind '(:list :vector :bracket :clause)) (1- end))
                           :comment-placement
                           (when (eq kind :comment)
                             (trivia:comment-placement source start)))))
    (loop with before = opening-end
          for child in children
          do (setf (node-parent child) node
                   (node-before-start child) before
                   before (node-end child)))
    node))

(defun bracket-name-operand (node)
  "The element of the :BRACKET node NODE that names a function or operator rather
than being evaluated, or NIL."
  (let ((children (node-children node)))
    (case (node-marker node)
      (:curry (let ((first (first children)))
                (if (and first (eq :number (node-kind first)) (typep (node-value first) '(integer 0)))
                    (second children)
                    first)))
      ((:join :fork) (first children)))))

(defun unchecked-name-operand (node)
  "The BRACKET-NAME-OPERAND of NODE when it is a list other than a LAMBDA
expression, whose contents are not calls."
  (let* ((name (bracket-name-operand node))
         (head (when (and name (eq :list (node-kind name)))
                 (first (node-children name)))))
    (when (and name (eq :list (node-kind name))
               (not (and head (equal "LAMBDA" (node-name head)))))
      name)))

(defun mark-clauses (nodes)
  "Make each list among NODES, one under a reader conditional included, a :CLAUSE,
which is not a call."
  (dolist (node nodes)
    (case (node-kind node)
      (:list (setf (node-kind node) :clause))
      (:feature (mark-clauses (rest (node-children node)))))))

(defun attach-comment (comment parent previous next)
  (setf (node-parent comment) parent
        (node-feature-condition comment) (node-feature-condition parent)
        (node-before-start comment) (if previous (node-end previous) (node-prefix-end parent))
        (node-comment-attachment comment)
        (or (case (node-comment-placement comment)
              (:own-line next)
              (:trailing previous))
            (unless (eq (node-kind parent) :root) parent))))

(defun assign-comments (tree comments)
  (let ((assigned nil))
    (labels ((before-child (parent previous next limit)
               (loop while (and comments (< (node-start (first comments)) limit))
                     for comment = (pop comments)
                     do (attach-comment comment parent previous next)
                        (push comment assigned)))
             (visit (parent)
               (cond
                 ((node-prefix-end parent)
                  (let ((previous nil))
                    (dolist (child (node-children parent))
                      (before-child parent previous child (node-start child))
                      (visit child)
                      (setf previous child))
                    (before-child parent previous nil (node-end parent))))
                 (t
                  (loop while (and comments (< (node-start (first comments)) (node-end parent)))
                        do (pop comments))))))
      (visit tree))
    (nreverse assigned)))

(defun make-tree (source children comments)
  (let ((tree (make-node :root source 0 (length (text:source-text source)) :children children)))
    (setf (node-comments tree) (assign-comments tree comments))
    tree))

(defun tree-comments (tree)
  (node-comments tree))

(defun node-text (node)
  (subseq (text:source-text (node-source node)) (node-start node) (node-end node)))

(defun nested-block-comment-p (node)
  (when (eq :block (node-marker node))
    (let* ((text (node-text node))
           (opening (position #\| text)))
      (search "#|" text :start2 (1+ opening)))))

(defun node-label-number (node marker)
  (when (eq (node-kind node) :dispatch)
    (let* ((text (node-text node))
           (end (position-if-not #'digit-char-p text :start 1)))
      (when (and end (< 1 end) (char= (char text end) marker))
        (parse-integer text :start 1 :end end)))))

(defun node-recovery-text (node)
  (when (or (node-recovery-start node) (node-recovery-end node))
    (subseq (text:source-text (node-source node))
            (or (node-recovery-start node) (node-start node))
            (or (node-recovery-end node) (node-end node)))))

(defun map-interpolation-forms (function node)
  (when (eq (node-kind node) :opaque)
    (dolist (group (node-interpolation node))
      (destructuring-bind (delimiter start end forms) group
        (funcall function delimiter start end forms)))))

(defun interpolation-token-char-p (char)
  (not (find char '(#\Space #\Tab #\Newline #\Return #\( #\) #\{ #\}
                    #\" #\' #\` #\, #\; #\\))))

(defun map-interpolation-tokens (function node)
  (let* ((text (text:source-text (node-source node)))
         (start (node-start node))
         (double-quoted-p (and (node-interpolation node)
                               (string= "#?\"" text :start2 start :end2 (+ start 3)))))
    (map-interpolation-forms
     (lambda (delimiter start end forms)
       (declare (ignore forms))
       (when (or (char= delimiter #\{) (not double-quoted-p))
         (loop for index = start then next
               while (< index end)
               for current = (char text index)
               for token-p = (interpolation-token-char-p current)
               for next = (cond
                            (token-p
                             (or (position-if-not #'interpolation-token-char-p text
                                                  :start index :end end)
                                 end))
                            ((char= current #\") (trivia:escaped-text-end text index end #\"))
                            (t (1+ index)))
               when token-p do (funcall function text index next))))
     node)))

(defun node-start-column (node)
  (nth-value 1 (text:offset-line-column (node-source node) (node-start node))))

(defun spacing (node start end)
  (let ((text (text:source-text (node-source node))))
    (values (subseq text start end) (count #\Newline text :start start :end end))))

(defun node-text-before (node)
  (spacing node (node-before-start node) (node-start node)))

(defun node-text-before-close (node)
  (when (node-close-start node)
    (let ((last (first (last (node-children node)))))
      (spacing node (if last (node-end last) (node-prefix-end node)) (node-close-start node)))))

(defun dot-before (node comment-ends)
  (let ((text (text:source-text (node-source node))))
    (loop for index from (node-before-start node) below (node-start node)
          for end = (gethash index comment-ends)
          if end do (setf index (1- end))
          else when (char= (char text index) #\.) return index)))

(defun dotted-list-dot (children comment-ends)
  (when (rest children)
    (destructuring-bind (penultimate last) (last children 2)
      (or (dot-before last comment-ends)
          (when (and (cddr children)
                     (eq :feature (node-kind penultimate))
                     (eq :feature (node-kind last)))
            (dot-before penultimate comment-ends))))))

(defun tree-comment-ends (tree)
  (let ((ends (make-hash-table)))
    (dolist (comment (tree-comments tree))
      (setf (gethash (node-start comment) ends) (node-end comment)))
    ends))
