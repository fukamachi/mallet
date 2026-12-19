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

(defun record-use (table node)
  (let ((spelling (packages:legacy-designator node)))
    (when spelling
      (let ((start (node:node-start node))
            (colon (position #\: spelling)))
        (setf (gethash (packages:unqualified-name spelling) (table-names table)) start)
        (when colon
          (setf (gethash (subseq spelling 0 colon) (table-nicknames table)) start))))))

(defun visit-operands-p (node)
  (case (node:node-kind node)
    ((:root :list :quote :function :backquote :unquote :unquote-splicing :feature) t)
    (:dispatch
     (let ((end (node:node-prefix-end node)))
       (and end (char= #\= (char (node:node-text node) (- end (node:node-start node) 1))))))))

(defun walk-nodes (tree visit &key collect-symbol-uses)
  (let ((table (when collect-symbol-uses (make-table))))
    (labels ((walk (node visible)
               (funcall visit node)
               (when visible
                 (record-use table node))
               (let* ((operands-visible (and visible (visit-operands-p node)))
                      (feature-p (and operands-visible (eq :feature (node:node-kind node))))
                      (operand (when feature-p (project:legacy-feature-operand node))))
                 (dolist (child (node:node-children node))
                   (walk child (and operands-visible (or (not feature-p) (eq child operand))))))))
      (walk tree table))
    table))
