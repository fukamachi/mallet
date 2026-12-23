(defpackage #:mallet/core/analysis/symbol-use
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:packages #:mallet/core/analysis/package-table)
                    (#:project #:mallet/core/analysis/project)
                    (#:resolve #:mallet/core/analysis/symbol-resolve))
  (:export #:walk-nodes #:name-used-p #:nickname-used-p #:name-in-code-p))
(in-package #:mallet/core/analysis/symbol-use)

(defstruct table
  resolver
  tree
  code
  package
  (names (make-hash-table :test #'equalp))
  (nicknames (make-hash-table :test #'equal))
  (symbol-nicknames (make-hash-table :test #'equal))
  (raw-names (make-hash-table :test #'equalp))
  (raw-nicknames (make-hash-table :test #'equal)))

(defun name-used-p (table name start raw-name)
  (or (<= start (gethash name (table-names table) -1))
      (<= start (gethash raw-name (table-raw-names table) -1))))

(defun package-at (table start)
  (let ((resolver (table-resolver table)))
    (when resolver
      (let ((name (resolve:current-package resolver start)))
        (when name (resolve:source-package-name resolver name))))))

(defun nickname-key (name package)
  (cons package (when name (string-upcase name))))

(defun nickname-position (positions name package)
  (max (gethash (nickname-key name package) positions -1)
       (gethash (nickname-key name nil) positions -1)))

(defun nickname-used-p (table entry nickname raw-name symbol-designator-p)
  (let* ((designator (packages:package-entry-designator entry))
         (package (case (and designator (node:node-kind designator))
                    (:symbol (node:node-name designator))
                    (:string (node:node-value designator))))
         (start (packages:package-entry-code-start entry)))
    (or (<= start (nickname-position (if symbol-designator-p
                                        (table-symbol-nicknames table)
                                        (table-nicknames table))
                                     nickname package))
        (<= start (nickname-position (table-raw-nicknames table) raw-name package)))))

(defun record-position (positions name start)
  (setf (gethash name positions) (max start (gethash name positions -1))))

(defun record-nickname-position (table positions name start)
  (record-position positions (nickname-key name (table-package table)) start))

(defun record-nickname-use (table node prefix start)
  (let* ((marker (node:node-marker node))
         (spelling (case marker
                     (:keyword ":")
                     (:uninterned (packages:designator-spelling node))
                     (otherwise prefix)))
         (colon (when spelling (position #\: spelling))))
    (when prefix
      (record-nickname-position table (table-nicknames table) prefix start))
    (when (or prefix colon)
      (record-nickname-position table (table-symbol-nicknames table) (subseq spelling 0 colon) start))))

(defun record-use (table node)
  (when (eq :symbol (node:node-kind node))
    (let ((prefix (packages:designator-prefix node))
          (start (node:node-start node)))
      (record-position (table-names table) (packages:designator-name node) start)
      (record-nickname-use table node prefix start))))

(defun cl-call-p (node name)
  (and node (eq :symbol (node:node-kind node))
       (string-equal name (node:node-name node))
       (or (eq :none (node:node-marker node))
           (member (packages:designator-prefix node) '("CL" "COMMON-LISP") :test #'string-equal))))

(defun record-export-strings (table node)
  (when (eq :list (node:node-kind node))
    (destructuring-bind (&optional head operand &rest arguments) (project:legacy-children node)
      (declare (ignore arguments))
      (when (and operand (cl-call-p head "EXPORT"))
        (flet ((record-string (node)
                 (when (eq :string (node:node-kind node))
                   (record-position (table-names table) (node:node-value node) (node:node-start node)))))
          (case (node:node-kind operand)
            (:quote
             (let ((quoted (first (node:node-children operand))))
               (when quoted
                 (case (node:node-kind quoted)
                   (:list (mapc #'record-string (project:legacy-children quoted)))
                   (otherwise (record-string quoted))))))
            (:string (record-string operand))))))))

(defun raw-token-delimiter-p (char)
  (or (trivia:whitespace-p char) (find char "()\"';`,#")))

(defun raw-block-close-p (text index)
  (and (char= (char text index) #\|)
       (< (1+ index) (length text))
       (char= (char text (1+ index)) #\#)))

(defun raw-token-end (text start in-block-comment-p)
  (loop with limit = (length text)
        with index = start
        while (< index limit)
        for char = (char text index)
        do (cond
             ((or (raw-token-delimiter-p char)
                  (and in-block-comment-p (raw-block-close-p text index)))
              (return index))
             ((char= char #\\) (setf index (min limit (+ index 2))))
             ((char= char #\|)
              (multiple-value-bind (end closed-p) (trivia:escaped-text-end text index limit #\|)
                (unless closed-p (return index))
                (setf index end)))
             (t (incf index)))
        finally (return index)))

(defun record-raw-token (table text start end offset)
  (let* ((colon (trivia:raw-package-marker text start end))
         (name-start (if colon
                         (if (and (< (1+ colon) end) (char= (char text (1+ colon)) #\:))
                             (+ colon 2)
                             (1+ colon))
                         start)))
    (record-position (table-raw-names table) (trivia:preserved-token-name text name-start end) offset)
    (when colon
      (record-position (table-raw-names table) (trivia:preserved-token-name text start end) offset))
    (when (and colon (< start colon))
      (record-nickname-position table (table-raw-nicknames table)
                                (trivia:preserved-token-name text start colon) offset))))

(defun record-raw-uses (table node text)
  (when (eq :brackets (node:node-marker node))
    (setf text (substitute-if #\Space (lambda (char)
                                       (some (lambda (pair) (member char (rest pair)))
                                             node:*brackets*))
                              text)))
  (loop with limit = (length text)
        with start = 0
        with block-depth = 0
        while (< start limit)
        for char = (char text start)
        for dispatch = (when (char= char #\#)
                         (if (plusp block-depth)
                             (1+ start)
                             (position-if-not #'digit-char-p text :start (1+ start))))
        do (cond
             ((and dispatch (< dispatch limit) (char= (char text dispatch) #\|))
              (incf block-depth)
              (setf start (1+ dispatch)))
             ((and (plusp block-depth) (raw-block-close-p text start))
              (decf block-depth)
              (incf start 2))
             ((raw-token-delimiter-p char) (incf start))
             (t
              (let ((end (raw-token-end text start (plusp block-depth))))
                (when (< start end)
                  (record-raw-token table text start end (+ (node:node-start node) start)))
                (setf start (max (1+ start) end)))))))

(defun operands-visible-p (node)
  (case (node:node-kind node)
    ((:root :list :feature) t)
    (:dispatch (node:node-label-number node #\=))
    (otherwise (member (node:node-kind node) node:*form-wrapper-kinds*))))

(defun map-interpolated-nodes (function node)
  (node:map-interpolation-forms
   (lambda (delimiter start end forms)
     (declare (ignore delimiter start end))
     (mapc function forms))
   node))

(defun form-labels (form)
  (let ((labels nil))
    (labels ((index (node)
               (let ((number (node:node-label-number node #\=)))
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
    (labels ((scan (node)
               (record-use table node)
               (record-export-strings table node)
               (let ((reference (node:node-label-number node #\#)))
                 (when (and reference (not (gethash reference followed)))
                   (setf (gethash reference followed) t)
                   (let ((target (cdr (assoc reference labels))))
                     (when target (scan target)))))
               (dolist (child (visible-operands node))
                 (scan child))
               (map-interpolated-nodes #'scan node)))
      (scan form))))

(defun interpolation-node-p (node)
  (and (eq :opaque (node:node-kind node))
       (let ((text (node:node-text node)))
         (and (< 1 (length text)) (string= "#?" text :end2 2)))))

(defun code-text (tree)
  "Return the source of TREE with strings and comments blanked.
Keep them when the reader left out part of the file or may have misread a string."
  (let ((text (node:node-text tree))
        (pythonic nil)
        (strings nil)
        (holes nil))
    (labels ((visit (node)
               (when (node:node-recovery-text node)
                 (return-from code-text text))
               (when (or (eq :string (node:node-kind node)) (interpolation-node-p node))
                 (push (cons (node:node-start node) (node:node-end node)) strings))
               (when (packages:pythonic-string-node-p node)
                 (push (cons (node:node-start node) (node:node-end node)) pythonic))
               (node:map-interpolation-forms
                (lambda (delimiter start end forms)
                  (declare (ignore delimiter))
                  (push (cons start end) holes)
                  (mapc #'visit forms))
                node)
               (mapc #'visit (node:node-children node))))
      (visit tree))
    ;; Three double quotes that are not a pythonic string may hide a misread one.
    (when (search "\"\"\"" (trivia:blank-ranges text pythonic))
      (return-from code-text text))
    (let ((code (trivia:blank-ranges text strings)))
      (loop for (start . end) in holes
            do (replace code text :start1 start :end1 end :start2 start))
      ;; Holes bring back their own strings and comments.
      (trivia:blank-ranges
       code
       (append (remove-if-not (lambda (string)
                                (some (lambda (hole)
                                        (<= (car hole) (car string) (cdr string) (cdr hole)))
                                      holes))
                              strings)
               (mapcar (lambda (comment)
                         (cons (node:node-start comment) (node:node-end comment)))
                       (node:tree-comments tree)))))))

(defun name-in-code-p (table names own-nodes)
  "True when one of NAMES occurs in code outside OWN-NODES."
  (let ((code (trivia:blank-ranges
               (or (table-code table)
                   (setf (table-code table) (code-text (table-tree table))))
               (mapcar (lambda (node) (cons (node:node-start node) (node:node-end node)))
                       own-nodes))))
    (some (lambda (name) (trivia:name-bounded-p name code)) names)))

(defun walk-nodes (tree visit &key collect-symbol-uses visit-interpolation resolver)
  (let ((table (when collect-symbol-uses (make-table :resolver resolver :tree tree))))
    (labels ((record-recovered-uses (node)
               (when table
                 (let ((raw (node:node-recovery-text node)))
                   (when raw (record-raw-uses table node raw)))))
             (walk-interpolated (node)
               (when visit-interpolation (funcall visit-interpolation node))
               (record-recovered-uses node)
               (map-interpolated-nodes #'walk-interpolated node)
               (mapc #'walk-interpolated (node:node-children node)))
             (walk (node)
               (funcall visit node)
               (record-recovered-uses node)
               (when (or table visit-interpolation)
                 (map-interpolated-nodes #'walk-interpolated node))
               (mapc #'walk (node:node-children node))))
      (funcall visit tree)
      (dolist (form (node:node-children tree))
        (when table (setf (table-package table) (package-at table (node:node-start form))))
        (walk form)))
    (when table
      (dolist (form (node:node-children tree))
        (setf (table-package table) (package-at table (node:node-start form)))
        (collect-form-uses table form)))
    table))
