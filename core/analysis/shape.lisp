(defpackage #:mallet/core/analysis/shape
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:operand-node #:outermost-conditional #:operand-name #:package-prefix-p #:positional-roles))
(in-package #:mallet/core/analysis/shape)

(defun feature-p (node)
  (and node (eq (node:node-kind node) :feature)))

(defun operand-node (node)
  (check-type node (or null node:node))
  (loop while (feature-p node)
        do (setf node (second (node:node-children node)))
        finally (return node)))

(defun outermost-conditional (node)
  "Return the outermost reader conditional whose operand is NODE, or NODE."
  (check-type node node:node)
  (loop while (feature-p (node:node-parent node))
        do (setf node (node:node-parent node))
        finally (return node)))

(defun operand-name (group)
  (check-type group list)
  (let ((operand (operand-node (first group))))
    (when (and operand (eq (node:node-kind operand) :symbol))
      (node:node-name operand))))

(defun package-prefix-p (node package-name)
  (check-type node node:node)
  (check-type package-name string)
  (let ((prefix (node:node-prefix node)))
    (when prefix
      (equal package-name
             (with-output-to-string (output)
               (loop with escaped-p = nil
                     for index below (length prefix)
                     for char = (char prefix index)
                     do (case char
                          (#\\ (write-char (char prefix (incf index)) output))
                          (#\| (setf escaped-p (not escaped-p)))
                          (otherwise
                           (write-char (if escaped-p char (char-upcase char)) output)))))))))

(defun positional-roles (groups roles default)
  (check-type groups list)
  (check-type roles list)
  (loop repeat (length groups)
        collect (if roles (pop roles) default)))
