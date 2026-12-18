(defpackage #:mallet/core/analysis/layout
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:layout-edits))
(in-package #:mallet/core/analysis/layout)

(defstruct piece
  node
  text
  origin
  children
  comment-p
  (open "(")
  (close ")"))

(defstruct placement
  source
  protected
  lookup
  limit
  (column 0)
  (output (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))

(defun line-start (text offset)
  (let ((newline (position #\Newline text :end offset :from-end t)))
    (if newline (1+ newline) 0)))

(defun advance-column (column char)
  (case char
    (#\Newline 0)
    (#\Tab (+ column (- 8 (mod column 8))))
    (otherwise (1+ column))))

(defun text-column (text start end &optional (column 0))
  (loop for index from start below end
        do (setf column (advance-column column (char text index))))
  column)

(defun emit (placement text &optional (start 0) (end (length text)))
  (let ((output (placement-output placement)))
    (loop for index from start below end
          do (vector-push-extend (char text index) output)))
  (setf (placement-column placement)
        (text-column text start end (placement-column placement))))

(defun newline-at (placement column)
  (emit placement (string #\Newline))
  (emit placement (make-string column :initial-element #\Space)))

(defun protected-start-p (placement start)
  (some (lambda (node) (< (node:node-start node) start (node:node-end node)))
        (placement-protected placement)))

(defun emit-capture (placement piece)
  (let* ((text (piece-text piece))
         (origin (piece-origin piece))
         (source (placement-source placement))
         (delta (- (placement-column placement)
                   (text-column source (line-start source origin) origin))))
    (if (zerop delta)
        (emit placement text)
        (loop for start = 0 then (1+ newline)
              for newline = (position #\Newline text :start start)
              for stop = (if newline (1+ newline) (length text))
              for content = (and (plusp start)
                                 (not (protected-start-p placement (+ origin start)))
                                 (position-if-not (lambda (char)
                                                    (member char '(#\Space #\Tab #\Return)))
                                                  text :start start :end (or newline stop)))
              do (when content
                   (let ((indent (+ delta (text-column text start content))))
                     (when (minusp indent)
                       (throw 'unsafe-layout nil))
                     (emit placement (make-string indent :initial-element #\Space))))
                 (emit placement text (or content start) stop)
              while newline))))

(defun protected-nodes (tree)
  (labels ((literals (node)
             (case (node:node-kind node)
               ((:string :symbol :opaque)
                (when (find #\Newline (node:node-text node)) (list node)))
               (otherwise (mapcan #'literals (node:node-children node))))))
    (nconc (literals tree)
           (remove-if-not (lambda (node) (eq :block (node:node-marker node)))
                          (node:tree-comments tree)))))

(defun leaf-piece (text &key node origin comment-p)
  (make-piece :text text :node node :origin origin :comment-p comment-p))

(defun flat-pieces-end (pieces column)
  (loop for (piece . rest) on pieces
        do (setf column (flat-piece-end piece column))
           (unless column (return nil))
           (when rest (incf column))
        finally (return column)))

(defun flat-piece-end (piece column)
  (let ((text (piece-text piece)))
    (cond
      ((piece-comment-p piece) nil)
      (text
       (unless (find #\Newline text)
         (text-column text 0 (length text) column)))
      (t
       (let ((end (flat-pieces-end (piece-children piece) (+ column (length (piece-open piece))))))
         (when end (+ end (length (piece-close piece)))))))))

(defun layout-pieces (tree captures)
  (let ((comments (make-hash-table :test #'eq))
        (text (node:node-text tree)))
    (dolist (comment (node:tree-comments tree))
      (push comment (gethash (node:node-parent comment) comments)))
    (labels ((parts (node)
               (stable-sort (append (node:node-children node)
                                    (copy-list (gethash node comments)))
                            #'< :key #'node:node-start))
             (gap (start end)
               (loop for index from start below end
                     unless (member (char text index) '(#\Space #\Tab #\Newline #\Return #\Page))
                       return (leaf-piece (string-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                                       (subseq text index end)))))
             (children (node start end)
               (loop with position = start
                     for part in (parts node)
                     for offset = (node:node-start part)
                     for capture = (find offset captures :key #'first)
                     for preceding = (gap position offset)
                     for stop = (node:node-end part)
                     for piece = (if (and capture (= (second capture) stop))
                                     (leaf-piece (subseq text offset stop)
                                                 :origin (third capture) :node part)
                                     (build part))
                     append (if preceding (list preceding piece) (list piece)) into collected
                     do (setf position stop)
                     finally (let ((trailing (gap position end)))
                               (return (if trailing (nconc collected (list trailing)) collected)))))
             (compound (node close-start close)
               (let* ((prefix-end (node:node-prefix-end node))
                      (open (subseq text (node:node-start node) prefix-end))
                      (parts (children node prefix-end close-start)))
                 (make-piece :node node :open open :close close :children parts)))
             (build (node)
               (case (node:node-kind node)
                 ((:list :vector) (compound node (node:node-close-start node) ")"))
                 ((:quote :backquote :unquote :unquote-splicing :function)
                  (compound node (node:node-end node) nil))
                 (otherwise
                  (leaf-piece (node:node-text node) :node node
                              :comment-p (eq :comment (node:node-kind node)))))))
      (children tree 0 (length text)))))

(defun operator-name (piece)
  (let ((node (when piece (piece-node piece))))
    (when (and node (eq :symbol (node:node-kind node))
               (member (node:node-marker node) '(:none :external :internal)))
      (node:node-name node))))

(defparameter *loop-clauses*
  '("NAMED" "WITH" "INITIALLY" "FINALLY" "FOR" "AS" "DO" "DOING" "RETURN"
    "COLLECT" "COLLECTING" "APPEND" "APPENDING" "NCONC" "NCONCING" "COUNT"
    "COUNTING" "SUM" "SUMMING" "MAXIMIZE" "MAXIMIZING" "MINIMIZE" "MINIMIZING"
    "WHEN" "UNLESS" "IF" "ELSE" "END" "WHILE" "UNTIL" "REPEAT"
    "ALWAYS" "NEVER" "THEREIS"))

(defun fits-p (placement end reserve)
  (and end (<= (+ end reserve) (placement-limit placement))))

(defun first-line-end (piece column)
  (let ((text (piece-text piece)))
    (when text
      (text-column text 0 (or (position #\Newline text) (length text)) column))))

(defun nested-role (role name hint index)
  (cond
    ((eq role :bindings) :binding)
    ((eq role :definitions) :definition)
    ((and (zerop index)
          (member name '("LET" "LET*" "DO" "DO*" "SYMBOL-MACROLET" "HANDLER-BIND")
                  :test #'equal))
     :bindings)
    ((and (zerop index) (member name '("FLET" "LABELS" "MACROLET") :test #'equal))
     :definitions)
    ((and (eq (first hint) :per-clause) (<= (second hint) index))
     (if (member name '("HANDLER-CASE" "RESTART-CASE") :test #'equal)
         :definition
         :clause))))

(defun emit-piece (placement piece role force-break reserve)
  (cond
    ((piece-origin piece) (emit-capture placement piece))
    ((piece-text piece) (emit placement (piece-text piece)))
    ((piece-close piece) (emit-list placement piece role force-break reserve))
    (t (emit-prefixed placement piece force-break reserve))))

(defun emit-prefixed (placement piece force-break reserve)
  (emit placement (piece-open piece))
  (let ((column (placement-column placement)))
    (loop for (child . rest) on (piece-children piece)
          do (emit-piece placement child nil force-break (if rest 0 reserve))
             (when rest (newline-at placement column)))))

(defun argument-indentation (opening offset sequence hint index first-column)
  (destructuring-bind (&optional style (head-count 0)) hint
    (cond
      ((or sequence (minusp index)) (+ opening offset))
      ((<= 0 index (1- head-count)) (+ opening 4))
      ((eq style :per-body) (+ opening 2))
      ((and (eq style :per-clause) (plusp head-count)) (+ opening 2))
      (t (or first-column (1+ opening))))))

(defun inline-argument-p (placement part index hint sequence loop-p reserve)
  (destructuring-bind (&optional style (head-count 0)) hint
    (cond
      ((or (piece-comment-p part) (minusp index) (< index head-count)) t)
      ((eq style :per-clause) (zerop index))
      (loop-p (or (zerop index)
                  (not (member (operator-name part) *loop-clauses* :test #'equal))))
      ((and (null hint) (not sequence) (zerop index))
       (let* ((column (1+ (placement-column placement)))
              (end (flat-piece-end part column)))
         (if end
             (fits-p placement end reserve)
             (fits-p placement (first-line-end part column) 0)))))))

(defun list-operator (parts role)
  (unless (member role '(:bindings :definitions :binding :definition :clause))
    (operator-name (find-if-not #'piece-comment-p parts))))

(defun list-hint (placement role name)
  (cond
    ((eq role :definition) '(:per-body 1))
    (name (funcall (placement-lookup placement) name))))

(defun separate-argument (placement previous inline-p indentation)
  (when previous
    (if (or (piece-comment-p previous) (not inline-p))
        (newline-at placement indentation)
        (emit placement " "))))

(defun emit-list (placement piece role force-break reserve)
  (let* ((open-column (placement-column placement))
         (parts (piece-children piece))
         (flat (and (not force-break) (fits-p placement (flat-piece-end piece open-column) reserve)))
         (name (list-operator parts role))
         (hint (list-hint placement role name))
         (sequence (or (member role '(:bindings :definitions))
                       (eq :vector (node:node-kind (piece-node piece)))))
         (offset (length (piece-open piece)))
         (loop-p (equal name "LOOP"))
         (argument-column nil)
         (index -1)
         (previous nil))
    (emit placement (piece-open piece))
    (loop for (part . rest) on parts
          for comment-p = (piece-comment-p part)
          for tail-reserve = (if rest 0 (1+ reserve))
          for indentation = (argument-indentation open-column offset sequence hint
                                                   index argument-column)
          do (separate-argument placement previous
                                (or flat (inline-argument-p placement part index hint sequence
                                                            loop-p tail-reserve))
                                indentation)
             (when (and (zerop index) (not comment-p))
               (setf argument-column (placement-column placement)))
             (emit-piece placement part (when (and (not comment-p) (or sequence (<= 0 index)))
                                          (nested-role role name hint index))
                         nil tail-reserve)
             (unless comment-p (incf index))
             (setf previous part))
    (when (and previous (piece-comment-p previous))
      (newline-at placement open-column))
    (emit placement (piece-close piece))))

(defun comments-carried-p (tree start end captures)
  (loop for comment in (node:tree-comments tree)
        for from = (node:node-start comment)
        for to = (node:node-end comment)
        always (or (<= to start) (<= end from)
                   (some (lambda (capture)
                           (destructuring-bind (offset limit origin) capture
                             (<= origin from to (+ origin (- limit offset)))))
                         captures))))

(defun suffix-reserve (source start end limit)
  (loop with column = limit
        for index downfrom (1- end) to start
        do (setf column (if (char= #\Tab (char source index))
                            (1- (* 8 (floor column 8)))
                            (1- column)))
        finally (return (- limit column))))

(defun lay-out-span (source tree lookup span)
  (destructuring-bind (start end &key replacement-tree captures line-length column) span
    (when (comments-carried-p tree start end captures)
      (catch 'unsafe-layout
        (let* ((placement (make-placement :source source :protected (protected-nodes tree)
                                          :lookup lookup :limit line-length :column column))
               (pieces (layout-pieces replacement-tree captures))
               (suffix (or (position #\Newline source :start end) (length source)))
               (reserve (suffix-reserve source end suffix line-length))
               (force-break (position #\Newline source :start start :end end))
               (flat (and (not force-break)
                          (fits-p placement (flat-pieces-end pieces column) reserve)))
               (previous nil))
          (loop for (piece . rest) on pieces
                do (when previous
                     (if flat (emit placement " ") (newline-at placement column)))
                   (emit-piece placement piece nil force-break (if rest 0 reserve))
                   (setf previous piece))
          (when (and previous (piece-comment-p previous)
                     (plusp reserve))
            (newline-at placement column))
          (list start end (placement-output placement)))))))

(defun layout-edits (text edited-spans tree shape-lookup)
  "Return safe (start end replacement) edits for template spans in TEXT."
  (loop for span in edited-spans
        for edit = (lay-out-span text tree shape-lookup span)
        when edit collect edit))
