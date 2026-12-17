(defpackage #:mallet/core/rule/template
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:pat #:mallet/core/rule/pattern))
  (:export #:template #:fix-template #:data-template #:fix-template-parts
           #:template-capture #:template-capture-name #:template-capture-splice-p
           #:map-template #:rule-error #:invalid-rule))
(in-package #:mallet/core/rule/template)

(define-condition rule-error (error)
  ((detail :initarg :detail :reader rule-error-detail))
  (:report (lambda (condition stream)
             (write-string (rule-error-detail condition) stream))))

(defun invalid-rule (control &rest arguments)
  (error 'rule-error :detail (apply #'format nil control arguments)))

(defstruct (fix-template (:constructor make-fix-template (parts)))
  (parts nil :type list :read-only t))

(defstruct (template-capture (:constructor make-template-capture (name &optional splice-p)))
  (name "" :type string :read-only t)
  (splice-p nil :type boolean :read-only t))

(defun capture-character-p (char)
  (or (alpha-char-p char) (digit-char-p char) (char= char #\-)))

(defun map-captures (text function)
  (loop with start = 0
        for question = (position #\? text :start start)
        while question
        for end = (or (position-if-not #'capture-character-p text :start (1+ question))
                      (length text))
        when (< (1+ question) end)
          do (funcall function question end)
        do (setf start end)))

(defun map-template (text write-text write-capture)
  (let ((position 0))
    (map-captures text (lambda (start end)
                         (funcall write-text text position start)
                         (funcall write-capture (subseq text start end))
                         (setf position end)))
    (funcall write-text text position (length text))))

(defun capture-name-p (name)
  (and (< 1 (length name)) (char= (char name 0) #\?)))

(defun capture-node-p (node)
  (and (eq :symbol (node:node-kind node))
       (not (eq :uninterned (node:node-marker node)))
       (capture-name-p (node:node-name node))))

(defun node-capture-sites (form comment-ends)
  (let ((sites nil))
    (labels ((visit (node gap-start dot)
               (cond
                 ((capture-node-p node)
                  (push (list (node:node-start node) (node:node-end node)
                              (node:node-name node) gap-start dot)
                        sites))
                 (t
                  (let* ((children (node:node-children node))
                         (dot (when (eq :list (node:node-kind node))
                                (pat:dotted-list-dot children comment-ends))))
                    (loop with previous = nil
                          for (child . rest) on children
                          do (if (and dot (null rest))
                                 (visit child (node:node-end previous) dot)
                                 (visit child nil nil))
                             (setf previous child)))))))
      (visit form nil nil))
    (nreverse sites)))

(defun splice-omissions (text sites base)
  (loop for (start nil nil gap-start dot) in sites
        when dot
          collect (if (loop for index from gap-start below start
                            always (or (= index dot)
                                       (trivia:whitespace-p (char text (- index base)))))
                      (cons gap-start start)
                      (cons dot (1+ dot)))))

(defun source-template (text sites &optional (base 0))
  (let ((parts nil)
        (position base)
        (omissions (splice-omissions text sites base)))
    (flet ((emit-text (end)
             (push (subseq text (- position base) (- end base)) parts)))
      (loop for (start end name nil dot) in sites
            do (loop while (and omissions (< (caar omissions) start))
                     for (omit-start . omit-end) = (pop omissions)
                     do (emit-text omit-start)
                        (setf position omit-end))
               (emit-text start)
               (push (make-template-capture name (not (null dot))) parts)
               (setf position end))
      (emit-text (+ base (length text))))
    (make-fix-template (nreverse parts))))

(defun data-template (form comment-ends)
  (source-template (node:node-text form) (node-capture-sites form comment-ends)
                   (node:node-start form)))

(defun string-template (text)
  (let* ((tree (reader:read-source text))
         (sites (node-capture-sites tree (pat:tree-comment-ends tree)))
         (captures nil))
    (map-captures text (lambda (start end)
                         (let ((site (find start sites :key #'first)))
                           (push (if (and site (= end (second site)))
                                     site
                                     (list start end (subseq text start end) nil nil))
                                 captures))))
    (source-template text (nreverse captures))))

(defun capture-symbol-name (symbol)
  (when (and (symbolp symbol) (symbol-package symbol) (capture-name-p (symbol-name symbol)))
    (symbol-name symbol)))

(defun template-symbol-text (symbol)
  (let ((package (symbol-package symbol)))
    (cond
      ((eq package (find-package "COMMON-LISP")) (string-downcase (symbol-name symbol)))
      ((keywordp symbol) (concatenate 'string ":" (string-downcase (symbol-name symbol))))
      (t (invalid-rule "Unsupported symbol in fix template: ~S" symbol)))))

(defun readable-template-atom (value)
  (with-standard-io-syntax
    (write-to-string (if (stringp value)
                         (make-array (length value) :element-type 'character :initial-contents value)
                         value)
                     :pretty nil)))

(defun form-template (form)
  (let ((parts nil)
        (active (make-hash-table :test #'eq)))
    (labels ((emit-symbol (symbol)
               (let ((name (capture-symbol-name symbol)))
                 (push (if name (make-template-capture name) (template-symbol-text symbol)) parts)))
             (emit-list (form first-p)
               (cond
                 ((consp form)
                  (when (gethash form active)
                    (invalid-rule "Circular fix template"))
                  (setf (gethash form active) t)
                  (unless first-p (push " " parts))
                  (emit (car form))
                  (emit-list (cdr form) nil)
                  (remhash form active))
                 ((null form))
                 ((capture-symbol-name form)
                  (push (make-template-capture (symbol-name form) t) parts))
                 (t
                  (push " . " parts)
                  (emit form))))
             (emit (form)
               (typecase form
                 (cons
                  (let ((head (car form))
                        (tail (cdr form)))
                    (cond
                      ((and (member head '(quote function)) (consp tail) (null (cdr tail)))
                       (when (gethash form active)
                         (invalid-rule "Circular fix template"))
                       (setf (gethash form active) t)
                       (push (if (eq head 'quote) "'" "#'") parts)
                       (emit (car tail))
                       (remhash form active))
                      (t
                       (push "(" parts)
                       (emit-list form t)
                       (push ")" parts)))))
                 (symbol (emit-symbol form))
                 ((or string character number) (push (readable-template-atom form) parts))
                 (otherwise (invalid-rule "Unsupported value in fix template: ~S" form)))))
      (emit form))
    (make-fix-template (nreverse parts))))

(defun template (form)
  (if (stringp form) (string-template form) (form-template form)))
