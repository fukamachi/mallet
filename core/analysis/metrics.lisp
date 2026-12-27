(defpackage #:mallet/core/analysis/metrics
  (:use #:cl)
  (:local-nicknames (#:defs #:mallet/core/analysis/definition)
                    (#:packages #:mallet/core/analysis/package-table)
                    (#:project #:mallet/core/analysis/project)
                    (#:node #:mallet/core/syntax/node)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:source #:mallet/core/source/text))
  (:export #:map-metric-definitions #:metric-line-counts #:metric-complexity))
(in-package #:mallet/core/analysis/metrics)

(defun form-elements (node)
  (when (and node (eq :list (node:node-kind node)))
    (project:legacy-children node)))

(defun base-name (node)
  (case (and node (node:node-kind node))
    ((:symbol :string) (packages:designator-name node))
    (:unquote (base-name (first (node:node-children node))))))

(defun operator-p (node name)
  (string-equal (base-name node) name))

(defun definition-body (definition)
  (let ((parts (form-elements (defs:definition-form definition))))
    (case (defs:definition-kind definition)
      ((:defun :defmacro) (cdddr parts))
      (:defmethod
       (rest (member-if (lambda (node)
                          (and (eq :list (node:node-kind node))
                               (node:node-children node)))
                        (cddr parts))))
      (:defgeneric nil)
      (otherwise (cddr parts)))))

(defun metric-docstring (definition)
  (when (member (defs:definition-kind definition) '(:defun :defmacro :defmethod))
    (let ((body (member-if-not
                 (lambda (form)
                   (operator-p (first (form-elements form)) "DECLARE"))
                 (definition-body definition))))
      (when (and (rest body) (eq :string (node:node-kind (first body))))
        (first body)))))

(defun last-position (form)
  (reduce #'max (node:node-children form)
          :key #'last-position :initial-value (node:node-start form)))

(defun first-empty-list-position (form)
  (let ((children (project:legacy-children form)))
    (if (and (eq :list (node:node-kind form)) (null children))
        (node:node-start form)
        (some #'first-empty-list-position children))))

(defun definition-end-position (form)
  (let ((end (last-position form))
        (top-level (loop for ancestor = form then parent
                         for parent = (node:node-parent ancestor)
                         until (eq :root (node:node-kind parent))
                         finally (return ancestor))))
    ;; The legacy position map gives NIL the first explicit empty list's position.
    ;; A proper definition list contains NIL as its terminating cdr.
    (if (eq form top-level)
        end
        (max end (or (first-empty-list-position top-level) end)))))

(defun line-number (source offset)
  (source:offset-line-column source offset))

(defun whitespace-line-p (line)
  (every (lambda (char) (find char '(#\Space #\Tab #\Return))) line))

(defun line-comment-p (line)
  (uiop:string-prefix-p ";" (string-left-trim '(#\Space #\Tab) line)))

(defun disabled-ranges (tree)
  (let ((ranges nil))
    (labels ((visit (node)
               (let* ((operand (and (eq :feature (node:node-kind node))
                                    (shape:operand-node node)))
                      (condition (and operand (node:node-feature-condition operand))))
                 (if (and (consp condition) (not (feature:condition-possible-p condition)))
                     (push (cons (node:node-start node) (node:node-end node)) ranges)
                     (mapc #'visit (node:node-children node))))))
      (visit tree))
    ranges))

(defun line-code-presence (lines tree)
  (let* ((text (node:node-text tree))
         (disabled (make-array (length text) :element-type 'bit :initial-element 0))
         (comments (make-array (length text) :element-type 'bit :initial-element 0))
         (result (make-array (length lines) :initial-element nil)))
    (dolist (comment (node:tree-comments tree))
      (fill comments 1 :start (node:node-start comment) :end (node:node-end comment)))
    (loop for (start . end) in (disabled-ranges tree)
          do (fill disabled 1 :start start :end end)
             (loop for position from end below (length text)
                   for char = (char text position)
                   unless (or (= 1 (bit comments position))
                              (find char '(#\Space #\Tab #\Return #\Newline)))
                     do (if (char= char #\))
                            (setf (bit disabled position) 1)
                            (return))))
    (loop for line across lines
          for index from 0
          for start = 0 then next
          for next = (+ start (length line) 1)
          do (let* ((end (+ start (length line)))
                    (live (loop for position from start below end
                                unless (or (= 1 (bit disabled position))
                                           (= 1 (bit comments position))
                                           (find (char text position) '(#\) #\Space #\Tab #\Return)))
                                  return position)))
               (setf (aref result index)
                     (cond (live :live)
                           ((find 1 disabled :start start :end end) :disabled)))))
    result))

(defun block-comment-delimiters-alone-p (text)
  (let ((first-break (position #\Newline text))
        (last-break (position #\Newline text :from-end t))
        (closing (- (length text) 2)))
    (flet ((non-padding-p (char) (not (find char '(#\Space #\Tab)))))
      (and first-break
           (<= (1+ last-break) closing)
           (string= "|#" text :start2 closing)
           (not (position-if #'non-padding-p text :start 2 :end first-break))
           (not (position-if #'non-padding-p text :start (1+ last-break) :end closing))))))

(defun classify-lines (lines tree source)
  (let ((kinds (make-array (length lines) :initial-element :code))
        (presence (line-code-presence lines tree)))
    (loop for line across lines
          for index from 0
          do (setf (aref kinds index)
                   (cond
                     ((whitespace-line-p line) :blank)
                     ((eq :disabled (aref presence index)) :disabled)
                     ((line-comment-p line) :comment)
                     (t :code))))
    (dolist (comment (node:tree-comments tree))
      (let ((text (node:node-text comment)))
        (when (or (node:nested-block-comment-p comment)
                  (and (uiop:string-prefix-p "#|" text)
                       (block-comment-delimiters-alone-p text)))
          (let ((first (line-number source (node:node-start comment)))
                (last (line-number source (1- (node:node-end comment)))))
            (loop for index from (1- first) below last
                  when (and (eq :code (aref kinds index))
                            (not (eq :live (aref presence index))))
                    do (setf (aref kinds index) :comment))))))
    kinds))

(defun metric-line-counts (definition source kinds include-docstrings)
  (let* ((form (defs:definition-form definition))
         (docstring (metric-docstring definition))
         (first-doc (when docstring (line-number source (node:node-start docstring))))
         (last-doc (when docstring (line-number source (1- (node:node-end docstring)))))
         (code 0)
         (comments 0))
    (loop for line from (line-number source (node:node-start form))
            to (line-number source (definition-end-position form))
          do (case (aref kinds (1- line))
               (:comment (incf comments))
               (:code
                (if (and first-doc (<= first-doc line last-doc))
                    (when include-docstrings (incf comments))
                    (incf code)))))
    (values code comments)))

(defun named-node-p (node names)
  (member (base-name node) names :test #'string-equal))

(defun clauses-count (clauses &optional default-names)
  (- (count-if #'form-elements clauses)
     (if (named-node-p (first (form-elements (car (last clauses)))) default-names)
         1
         0)))

(defun decision-count (parts variant coalton)
  (let ((head (base-name (first parts))))
    (cond
      ((member head '("IF" "WHEN" "UNLESS" "DO" "DO*" "AND" "OR" "IGNORE-ERRORS"
                      "IF-LET" "WHEN-LET" "WHEN-LET*" "XOR" "IF-MATCH" "WHEN-MATCH"
                      "UNLESS-MATCH")
               :test #'string-equal)
       1)
      ((string-equal head "COND")
       (clauses-count (rest parts) '("T" "OTHERWISE")))
      (coalton
       (if (string-equal head "MATCH")
           (if (eq variant :modified)
               1
               (count-if (lambda (clause)
                           (let ((parts (form-elements clause)))
                             (and parts (not (named-node-p (first parts) '("_"))))))
                         (cddr parts)))
           0))
      ((string-equal head "LOOP")
       (count-if (lambda (part) (named-node-p part '("WHEN" "UNLESS" "IF" "WHILE" "UNTIL")))
                 (rest parts)))
      ((member head '("HANDLER-CASE" "RESTART-CASE") :test #'string-equal)
       (clauses-count (cddr parts)))
      ((member head '("HANDLER-BIND" "RESTART-BIND") :test #'string-equal)
       (clauses-count (form-elements (second parts))))
      (t
       (let ((case-family
               (find-if (lambda (family) (member head (rest family) :test #'string-equal))
                        '((("T" "OTHERWISE") "CASE" "TYPECASE" "DESTRUCTURING-CASE" "STRING-CASE")
                          (("_" "OTHERWISE") "MATCH" "MATCH*" "MULTIPLE-VALUE-MATCH")
                          (nil "ECASE" "ETYPECASE" "CCASE" "CTYPECASE" "DESTRUCTURING-ECASE"
                           "EMATCH" "MULTIPLE-VALUE-EMATCH")))))
         (cond
           ((null case-family) 0)
           ((eq variant :modified) 1)
           (t (clauses-count (cddr parts) (first case-family)))))))))

(defun metric-complexity (definition variant)
  (unless (defs:definition-complexity-p definition)
    (return-from metric-complexity nil))
  (let ((coalton (eq :coalton-function (defs:definition-kind definition))))
    (labels ((score (form)
               (let* ((parts (form-elements form))
                      (head (first parts)))
                 (cond
                   ((and coalton (operator-p head "DEFINE")
                         (form-elements (second parts))) 0)
                   ((and (not coalton) (named-node-p head '("FLET" "LABELS"))) 0)
                   (parts (+ (decision-count parts variant coalton)
                             (reduce #'+ (rest parts) :key #'score)))
                   ((member (node:node-kind form) node:*form-wrapper-kinds*)
                    (reduce #'+ (node:node-children form) :key #'score))
                   (t 0)))))
      (1+ (reduce #'+ (definition-body definition) :key #'score)))))

(defun map-metric-definitions (function tree &key count-lines)
  (let* ((source (when count-lines (source:make-source (node:node-text tree))))
         (kinds (when count-lines
                  (classify-lines (coerce (uiop:split-string (source:source-text source)
                                                             :separator '(#\Newline))
                                          'vector)
                                  tree source))))
    (loop for definition being the hash-values of (defs:build-metric-table tree)
          for result = (funcall function definition source kinds)
          when result collect result)))
