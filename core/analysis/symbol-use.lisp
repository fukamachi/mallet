(defpackage #:mallet/core/analysis/symbol-use
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:packages #:mallet/core/analysis/package-table)
                    (#:project #:mallet/core/analysis/project))
  (:export #:walk-nodes #:name-used-p #:nickname-used-p))
(in-package #:mallet/core/analysis/symbol-use)

(defstruct table
  (names (make-hash-table :test #'equalp))
  (nicknames (make-hash-table :test #'equalp)))

(defun name-used-p (table name start)
  (<= start (gethash name (table-names table) -1)))

(defun nickname-used-p (table nickname start)
  (<= start (gethash nickname (table-nicknames table) -1)))

(defun record-position (positions name start)
  (setf (gethash name positions) (max start (gethash name positions -1))))

(defun record-use (table node)
  (let ((spelling (packages:legacy-designator node)))
    (when spelling
      (let ((start (node:node-start node))
            (colon (position #\: spelling)))
        (record-position (table-names table) (packages:unqualified-name spelling) start)
        (when colon
          (record-position (table-nicknames table) (subseq spelling 0 colon) start))))))

(defun label-number (node marker)
  (when (eq (node:node-kind node) :dispatch)
    (let* ((text (node:node-text node))
           (end (position-if-not #'digit-char-p text :start 1)))
      (when (and end (< 1 end) (char= (char text end) marker))
        (parse-integer text :start 1 :end end)))))

(defun operands-visible-p (node)
  (case (node:node-kind node)
    ((:root :list :quote :function :backquote :unquote :unquote-splicing :feature) t)
    (:dispatch (label-number node #\=))))

(defun map-interpolated-nodes (function node)
  (node:map-interpolation-forms
   (lambda (delimiter start end forms)
     (declare (ignore delimiter start end))
     (mapc function forms))
   node))

(defun form-labels (form)
  (let ((labels nil))
    (labels ((index (node)
               (let ((number (label-number node #\=)))
                 (when number
                   (push (cons number (first (node:node-children node))) labels)))
               (mapc #'index (node:node-children node))
               (map-interpolated-nodes #'index node)))
      (index form))
    labels))

(defun visible-operands (node)
  (case (node:node-kind node)
    (:feature (let ((operand (project:legacy-feature-operand node)))
                (when operand (list operand))))
    (otherwise (when (operands-visible-p node)
                 (node:node-children node)))))

(defun collect-form-uses (table form)
  (let ((labels (form-labels form))
        (followed (make-hash-table)))
    (labels ((scan (node interpolation-p)
               (unless (and interpolation-p (eq :string (node:node-kind node)))
                 (record-use table node))
               (let ((reference (label-number node #\#)))
                 (when (and reference (not (gethash reference followed)))
                   (setf (gethash reference followed) t)
                   (let ((target (cdr (assoc reference labels))))
                     (when target (scan target interpolation-p)))))
               (dolist (child (visible-operands node))
                 (scan child interpolation-p))
               (map-interpolated-nodes (lambda (child) (scan child t)) node)))
      (scan form nil))))

(defun walk-nodes (tree visit &key collect-symbol-uses)
  (let ((table (when collect-symbol-uses (make-table))))
    (labels ((walk (node)
               (funcall visit node)
               (mapc #'walk (node:node-children node))))
      (walk tree))
    (when table
      (dolist (form (node:node-children tree))
        (collect-form-uses table form)))
    table))
