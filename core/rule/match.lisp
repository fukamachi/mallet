(defpackage #:mallet/core/rule/match
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:pat #:mallet/core/rule/pattern))
  (:export #:match #:match-status #:capture #:match-captures #:match-project-index))
(in-package #:mallet/core/rule/match)

(defstruct (match (:constructor make-match (captures)))
  (captures nil :type list :read-only t)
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

(defun direct-feature-p (children)
  (find :feature children :key #'node:node-kind))

(defun match-list (pattern node resolver analysis)
  (unless (eq :list (node:node-kind node)) (return-from match-list :no))
  (let ((children (node:node-children node)))
    (multiple-value-bind (status captures)
        (match-sequence (pat:pattern-parts pattern) (pat:pattern-tail pattern) children resolver analysis)
      (if (direct-feature-p children)
          (and-status status :unknown)
          (values status captures)))))

(defun names-p (node resolver packages name)
  (and (eq (node:node-kind node) :symbol)
       (eq :yes (resolve:names-symbol-p resolver node packages name))))

(defun match-reader-form (pattern node resolver analysis)
  (let* ((kind (pat:pattern-kind pattern))
         (children (node:node-children node))
         (operand (cond
                    ((eq kind (node:node-kind node)) (first children))
                    ((and (eq :list (node:node-kind node)) (= 2 (length children))
                          (names-p (first children) resolver '("COMMON-LISP") (symbol-name kind)))
                     (second children)))))
    (unless operand (return-from match-reader-form :no))
    (multiple-value-bind (status captures)
        (match-node (first (pat:pattern-parts pattern)) operand resolver analysis)
      (if (and (eq :list (node:node-kind node)) (direct-feature-p children))
          (and-status status :unknown)
          (values status captures)))))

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
  (multiple-value-bind (status captures) (match-root pattern node resolver analysis dialects)
    (when (eq status :yes) (make-match captures))))

(defun match-status (pattern node resolver analysis dialects)
  "Return :YES, :NO, or :UNKNOWN for PATTERN at NODE, under the same root gate as MATCH."
  (nth-value 0 (match-root pattern node resolver analysis dialects)))
