(defpackage #:mallet/core/rule/match
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:pat #:mallet/core/rule/pattern))
  (:export #:match #:match-status #:capture #:match-captures #:match-project-index
           #:match-held-conditional))
(in-package #:mallet/core/rule/match)

(defstruct (match (:constructor make-match (captures &optional held-conditional)))
  (captures nil :type list :read-only t)
  ;; NIL, or how a matched list that holds a reader conditional bound CAPTURES:
  ;; :SAME under every set of features, or :VARYING with the features.
  (held-conditional nil :type (member nil :same :varying) :read-only t)
  project-index)

(defun capture (match name)
  "Return the node or node list bound to capture NAME, a symbol or string."
  (check-type match match)
  (let ((key (etypecase name
               (symbol (symbol-name name))
               (string name))))
    (cdr (assoc key (match-captures match) :test #'string=))))

(defun bind-capture (pattern value)
  (values :yes (list (cons (pat:pattern-value pattern) value))))

(defun answer (value)
  (if value :yes :no))

(defun and-status (first second)
  (cond
    ((or (eq first :no) (eq second :no)) :no)
    ((or (eq first :unknown) (eq second :unknown)) :unknown)
    (t :yes)))

(defun match-any (parts node resolver analysis)
  (loop with status = :no
        for part in parts
        do (multiple-value-bind (result captures) (match-node part node resolver analysis)
             (case result
               (:yes (return (values :yes captures)))
               (:unknown (setf status :unknown))))
        finally (return status)))

(defun match-all (parts node resolver analysis)
  (loop with status = :yes
        for part in parts
        for (result bindings) = (multiple-value-list (match-node part node resolver analysis))
        do (setf status (and-status status result))
        when (eq status :no) return :no
        append bindings into captures
        finally (return (values status captures))))

(defun match-none (pattern children resolver analysis)
  (loop with status = :yes
        for child in children
        do (case (match-node pattern child resolver analysis)
             (:yes (return :no))
             (:unknown (setf status :unknown)))
        finally (return status)))

(defun match-sequence (parts tail children resolver analysis)
  (cond
    ((null parts)
     (case (when tail (pat:pattern-kind tail))
       (:capture (bind-capture tail children))
       (:wildcard :yes)
       (otherwise (answer (null children)))))
    (t
     (let ((part (first parts))
           (remaining (rest parts)))
       (case (pat:pattern-kind part)
         (:sequence (match-splits remaining tail children resolver analysis))
         (:none (match-none (first (pat:pattern-parts part)) children resolver analysis))
         (otherwise
          (unless children (return-from match-sequence :no))
          (multiple-value-bind (status captures) (match-node part (first children) resolver analysis)
            (when (eq status :no) (return-from match-sequence :no))
            (multiple-value-bind (rest-status rest-captures)
                (match-sequence remaining tail (rest children) resolver analysis)
              (values (and-status status rest-status) (append captures rest-captures))))))))))

(defun match-splits (parts tail children resolver analysis)
  (loop with status = :no
        for remaining = children then (rest remaining)
        do (multiple-value-bind (result captures) (match-sequence parts tail remaining resolver analysis)
             (case result
               (:yes (return (values :yes captures)))
               (:unknown (setf status :unknown))))
        until (null remaining)
        finally (return status)))

(defvar *held-conditional* nil
  "The HELD-CONDITIONAL of the match being made.")

(defparameter *max-features* 8
  "The most features a list may be guarded by and still be matched under each set.")

(defun direct-feature-p (children)
  (find :feature children :key #'node:node-kind))

(defun variants (node)
  "Return the lists of children NODE has under the sets of features that its
reader conditionals tell apart, or NIL when they cannot all be told."
  (let ((condition (node:node-feature-condition node))
        (entries nil)
        (features nil))
    (flet ((note (guard)
             (setf features (union features (feature:condition-features guard) :test #'equal))))
      (when condition (note condition))
      ;; Each entry is a child with the guard it needs, if any.
      (dolist (child (node:node-children node))
        (if (eq :feature (node:node-kind child))
            (let ((operand (shape:operand-node child)))
              (when operand
                (let ((guard (node:node-feature-condition operand)))
                  (note guard)
                  (push (cons operand guard) entries))))
            (push (cons child nil) entries))))
    (when (< *max-features* (length features))
      (return-from variants nil))
    (setf entries (nreverse entries))
    (let ((found (make-hash-table :test #'equal))
          (variants nil))
      (dotimes (bits (ash 1 (length features)) (nreverse variants))
        (let ((present (loop for feature in features
                             for index from 0
                             when (logbitp index bits) collect feature)))
          (when (or (null condition) (feature:condition-holds-p condition present))
            (let ((children (loop for (child . guard) in entries
                                  when (or (null guard) (feature:condition-holds-p guard present))
                                    collect child)))
              (unless (gethash (mapcar #'node:node-start children) found)
                (setf (gethash (mapcar #'node:node-start children) found) t)
                (push children variants)))))))))

(defun match-variants (node function)
  "Call FUNCTION on each variant of NODE's children.  Return its status and
captures when every call agrees on the status, and :UNKNOWN otherwise."
  (let ((status nil)
        (captures nil)
        (varying nil))
    (dolist (children (variants node))
      (multiple-value-bind (result bindings) (funcall function children)
        (cond
          ((eq result :unknown) (return-from match-variants :unknown))
          ((null status) (setf status result captures bindings))
          ((not (eq result status)) (return-from match-variants :unknown))
          ((not (equal bindings captures)) (setf varying t)))))
    (when (eq status :yes)
      (cond
        (varying (setf *held-conditional* :varying))
        ((null *held-conditional*) (setf *held-conditional* :same))))
    (values (or status :unknown) captures)))

(defun prefix-fails-p (parts children resolver analysis)
  "Return true when PARTS already fail on the children before the first reader
conditional, which every set of features has."
  (loop for part in parts
        for child in children
        until (or (member (pat:pattern-kind part) '(:sequence :none))
                  (eq :feature (node:node-kind child)))
        thereis (eq :no (match-node part child resolver analysis))))

(defun match-list (pattern node resolver analysis)
  (unless (eq :list (node:node-kind node)) (return-from match-list :no))
  (flet ((match-children (children)
           (match-sequence (pat:pattern-parts pattern) (pat:pattern-tail pattern)
                           children resolver analysis)))
    (let ((children (node:node-children node)))
      (cond
        ((not (direct-feature-p children)) (match-children children))
        ((prefix-fails-p (pat:pattern-parts pattern) children resolver analysis) :no)
        (t (match-variants node #'match-children))))))

(defun names-p (node resolver packages name)
  (and (eq (node:node-kind node) :symbol)
       (eq :yes (resolve:names-symbol-p resolver node packages name))))

(defun match-reader-form (pattern node resolver analysis)
  (let ((kind (pat:pattern-kind pattern)))
    (labels ((match-operand (operand)
               (if operand
                   (match-node (first (pat:pattern-parts pattern)) operand resolver analysis)
                   :no))
             (match-children (children)
               (match-operand
                (and (= 2 (length children))
                     (names-p (first children) resolver '("COMMON-LISP") (symbol-name kind))
                     (second children)))))
      (let ((children (node:node-children node)))
        (cond
          ((eq kind (node:node-kind node)) (match-operand (first children)))
          ((not (eq :list (node:node-kind node))) :no)
          ((direct-feature-p children) (match-variants node #'match-children))
          (t (match-children children)))))))

(defun keyword-node-p (node)
  (and (eq :symbol (node:node-kind node))
       (or (eq :keyword (node:node-marker node))
           (equal "KEYWORD" (resolve:symbol-prefix node)))))

(defun match-symbol (pattern node resolver analysis)
  (let* ((name (pat:pattern-value pattern))
         (packages (pat:pattern-packages pattern))
         (targets (if (and (eq (node:node-kind node) :symbol)
                           (equal (first packages) "COMMON-LISP")
                           (equal (node:node-name node) name)
                           (eq (region:node-region analysis node) :coalton)
                           (resolve:coalton-common-lisp-export-p name))
                      (cons "COALTON" packages)
                      packages)))
    (answer (names-p node resolver targets name))))

(defun match-node (pattern node resolver analysis)
  (let ((kind (node:node-kind node))
        (value (pat:pattern-value pattern))
        (parts (pat:pattern-parts pattern)))
    (case (pat:pattern-kind pattern)
      (:capture (bind-capture pattern node))
      (:wildcard :yes)
      (:keyword (answer (and (keyword-node-p node) (equal value (node:node-name node)))))
      (:string (answer (and (eq kind :string) (string= value (node:node-value node)))))
      (:number (answer (and (eq kind :number) (eql value (node:node-value node)))))
      (:symbol (match-symbol pattern node resolver analysis))
      (:kind (answer (if (eq value :keyword) (keyword-node-p node) (eq value kind))))
      (:or (match-any parts node resolver analysis))
      (:and (match-all parts node resolver analysis))
      (:not (case (match-node (first parts) node resolver analysis)
              (:yes :no)
              (:no :yes)
              (:unknown :unknown)))
      ((:quote :function) (match-reader-form pattern node resolver analysis))
      (:list (match-list pattern node resolver analysis)))))

(defun match-root (pattern node resolver analysis dialects)
  (check-type pattern pat:pattern)
  (check-type dialects list)
  (multiple-value-bind (dialect certain-p class) (region:node-region analysis node)
    (declare (ignore certain-p))
    (if (and (eq class :form) (member dialect dialects))
        (match-node pattern node resolver analysis)
        :no)))

(defun match (pattern node resolver analysis dialects)
  "Return a match with the captured nodes when PATTERN matches the eligible root NODE."
  (let ((*held-conditional* nil))
    (multiple-value-bind (status captures) (match-root pattern node resolver analysis dialects)
      (when (eq status :yes) (make-match captures *held-conditional*)))))

(defun match-status (pattern node resolver analysis dialects)
  "Return :YES, :NO, or :UNKNOWN for PATTERN at NODE, under the same root gate as MATCH."
  (let ((*held-conditional* nil))
    (nth-value 0 (match-root pattern node resolver analysis dialects))))
