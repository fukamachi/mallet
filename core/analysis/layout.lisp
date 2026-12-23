(defpackage #:mallet/core/analysis/layout
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:shapes #:mallet/core/analysis/cl-shapes))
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
  (line-break (string #\Newline))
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
  (emit placement (placement-line-break placement))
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
                 ((:list :vector :clause) (compound node (node:node-close-start node) ")"))
                 (:bracket
                  (compound node (node:node-close-start node)
                            (string (third (assoc (node:node-marker node) node:*brackets*)))))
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

(defparameter *standard-layouts*
  '((:per-body 0 "PROGN" "RETURN" "WITH-STANDARD-IO-SYNTAX")
    (:per-body 1 "BLOCK" "CATCH" "DOLIST" "DOTIMES" "EVAL-WHEN" "FLET" "LABELS"
                 "MACROLET" "LAMBDA" "LET" "LET*" "HANDLER-BIND" "RESTART-BIND"
                 "SYMBOL-MACROLET" "LOCALLY" "MULTIPLE-VALUE-CALL" "MULTIPLE-VALUE-PROG1"
                 "PRINT-UNREADABLE-OBJECT" "PROG1" "THROW" "UNLESS" "WHEN"
                 "WITH-COMPILATION-UNIT" "WITH-OPEN-FILE")
    (:per-body 2 "DEFINE-COMPILER-MACRO" "DEFINE-MODIFY-MACRO" "DEFINE-SETF-EXPANDER"
                 "DEFUN" "DEFMACRO" "DEFTYPE" "DEFGENERIC" "DESTRUCTURING-BIND"
                 "PROG2" "PROGV")
    (:per-clause 0 "COND")
    (:per-clause 1 "CASE" "CCASE" "ECASE" "TYPECASE" "ETYPECASE" "CTYPECASE"
                   "HANDLER-CASE" "RESTART-CASE")))

(defun lambda-list-piece-p (piece)
  (let ((node (when piece (piece-node piece))))
    (and node (or (eq :list (node:node-kind node))
                  (equal (operator-name piece) "NIL")))))

(defun method-head-count (parts)
  (1+ (loop for part in (cddr parts)
            count t
            until (lambda-list-piece-p part))))

(defun standard-hint (name parts)
  (cond
    ((equal name "DEFMETHOD")
     (list :per-body (method-head-count (remove-if #'piece-comment-p parts))))
    ((equal name "DEFSETF")
     (let ((arguments (rest (remove-if #'piece-comment-p parts))))
       (list :per-body (if (lambda-list-piece-p (second arguments)) 3 2))))
    ((member name '("DEFCLASS" "DEFINE-CONDITION") :test #'equal) '(:per-body 1 6 4))
    ((member name '("MULTIPLE-VALUE-BIND" "WITH-ACCESSORS" "WITH-SLOTS"
                    "WITH-CONDITION-RESTARTS") :test #'equal)
     '(:per-body 2 6 4))
    ((equal name "UNWIND-PROTECT") '(:per-body 1 5))
    ((equal name "RETURN-FROM") '(:per-body 1 nil))
    ((equal name "IF") '(:head 1 nil))
    ((member name '("DEFPACKAGE" "DEFSTRUCT" "DEFVAR" "DEFPARAMETER" "DEFCONSTANT"
                    "MULTIPLE-VALUE-SETQ" "PPRINT-LOGICAL-BLOCK" "WITH-OUTPUT-TO-STRING")
             :test #'equal)
     '(:per-body 1))
    ((member name '("DO" "DO*") :test #'equal) '(:do 2 nil nil))
    ((member name '("PROG" "PROG*") :test #'equal) '(:tagbody 1))
    ((equal name "TAGBODY") '(:tagbody 0))
    (t (let ((group (find-if (lambda (group) (member name (cddr group) :test #'equal))
                            *standard-layouts*)))
         (when group (list (first group) (second group)))))))

(defun guessed-hint (name)
  (when (or (and (uiop:string-prefix-p "DEF" name)
                 (notany (lambda (prefix) (uiop:string-prefix-p prefix name))
                         '("DEFAULT" "DEFINITION" "DEFINER")))
            (some (lambda (prefix) (uiop:string-prefix-p prefix name)) '("WITH-" "WITHOUT-" "DO-")))
    '(:per-body 1)))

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

(defun standard-lambda-role (name hint index)
  (cond
    ((equal name "DEFMETHOD")
     (when (= index (1- (second hint))) :lambda-list))
    ((zerop index)
     (cond
       ((equal name "DESTRUCTURING-BIND") :destructuring-lambda)
       ((equal name "LAMBDA") :lambda-list)))
    ((= index 1)
     (cond
       ((member name '("DEFMACRO" "DEFTYPE" "DEFINE-COMPILER-MACRO") :test #'equal)
        :destructuring-lambda)
       ((member name '("DEFUN" "DEFGENERIC" "DEFSETF" "DEFINE-MODIFY-MACRO"
                       "DEFINE-SETF-EXPANDER")
                :test #'equal)
        :lambda-list)))))

(defun standard-argument-role (name index)
  (cond
    ((and (equal name "DEFGENERIC") (<= 2 index)) :generic-option)
    ((equal name "DEFSTRUCT") (if (zerop index) :struct-name :one-column))
    ((member name '("DEFCLASS" "DEFINE-CONDITION") :test #'equal)
     (case index
       ((1 2) :bindings)
       (3 :one-column)))
    ((zerop index)
     (cond
       ((member name '("DOLIST" "DOTIMES") :test #'equal) :iteration)
       ((member name '("MULTIPLE-VALUE-BIND" "WITH-SLOTS" "WITH-ACCESSORS"
                       "LET" "DO" "DO*" "PROG" "PROG*") :test #'equal)
        :bindings)
       ((member name '("LET*" "SYMBOL-MACROLET" "HANDLER-BIND" "RESTART-BIND") :test #'equal)
        :standard-bindings)
       ((member name '("WITH-CONDITION-RESTARTS" "WITH-COMPILATION-UNIT" "PRINT-UNREADABLE-OBJECT")
                :test #'equal)
        :one-column)
       ((member name '("FLET" "LABELS") :test #'equal) :definitions)
       ((equal name "MACROLET") :macro-definitions)))
    ((and (= index 1) (member name '("DO" "DO*") :test #'equal)) :one-column)))

(defun clause-role (name)
  (cond
    ((equal name "HANDLER-CASE") :definition)
    ((equal name "RESTART-CASE") :restart-clause)
    ((member name '("CCASE" "ECASE" "TYPECASE" "CTYPECASE" "ETYPECASE") :test #'equal)
     :key-clause)
    (t :clause)))

(defun nested-role (role name hint index)
  (case role
    (:bindings :binding)
    (:standard-bindings :standard-binding)
    (:definitions :local-definition)
    (:macro-definitions :macro-definition)
    (:macro-definition (when (zerop index) :destructuring-lambda))
    (:local-definition (when (zerop index) :lambda-list))
    (:struct-name (when (<= 0 index) :struct-option))
    (:constructor (when (= index 1) :lambda-list))
    (:inline-method (when (= index (1- (second hint))) :lambda-list))
    (otherwise
     (cond
       ((and (eq (first hint) :per-clause) (<= (second hint) index)) (clause-role name))
       ((and name (<= 0 index))
        (or (standard-lambda-role name hint index) (standard-argument-role name index)))))))

(defun emit-piece (placement piece role force-break reserve &optional function-column)
  (cond
    ((piece-origin piece) (emit-capture placement piece))
    ((piece-text piece) (emit placement (piece-text piece)))
    ((piece-close piece) (emit-list placement piece role force-break reserve function-column))
    (t (emit-prefixed placement piece force-break reserve))))

(defun emit-prefixed (placement piece force-break reserve)
  (emit placement (piece-open piece))
  (let ((column (placement-column placement)))
    (loop for (child . rest) on (piece-children piece)
          do (emit-piece placement child nil force-break (if rest 0 reserve))
             (when rest (newline-at placement column)))))

(defun tag-p (piece)
  (let ((node (piece-node piece)))
    (and node (or (eq :symbol (node:node-kind node))
                  (and (eq :number (node:node-kind node)) (integerp (node:node-value node)))))))

(defun atomic-lambda-list-p (part child-role name index)
  (and (not (piece-comment-p part))
       (not (equal name "DEFSETF"))
       (or (member child-role '(:lambda-list :destructuring-lambda))
           (and (zerop index) (member name '("PROG" "PROG*") :test #'equal)))
       (let ((text (or (piece-text part) (piece-close part)
                       (node:node-text (piece-node part)))))
         (not (and text (plusp (length text))
                   (char= #\) (char text (1- (length text)))))))))

(defun lambda-argument-indentation (opening part child-role name index body-column)
  (cond
    ((atomic-lambda-list-p part child-role name index) (+ opening 2))
    ((plusp index) body-column)))

(defun leading-offset (role offset part)
  (case role
    ((:restart-clause :struct-name) 2)
    (:one-column 1)
    ((:local-definition :macro-definition) (if (piece-comment-p part) offset 4))
    (otherwise offset)))

(defun argument-indentation (opening offset sequence hint role index first-column part)
  (destructuring-bind (&optional style (head-count 0) &rest offsets) hint
    (let ((aligned (or first-column (1+ opening)))
          (indent (when (<= 0 index) (nth index offsets)))
          (tail (car (last offsets))))
      (cond
        ((minusp index) (+ opening (leading-offset role offset part)))
        ((eq role :one-column) (1+ opening))
        ((and (eq role :standard-binding) (<= 0 index 1)) (+ opening 2))
        (sequence (+ opening offset))
        ((integerp indent) (max 0 (+ opening indent)))
        ((eq tail :body) (+ opening 2))
        ((or (< index (length offsets)) (eq tail :aligned)) aligned)
        ((< index head-count) (+ opening 4))
        ((member style '(:tagbody :do)) (+ opening (cond ((tag-p part) 1)
                                                       ((eq style :do) 2)
                                                       (t 3))))
        ((eq style :per-body) (+ opening 2))
        ((and (eq style :per-clause) (plusp head-count)) (+ opening 2))
        (t aligned)))))

(defun inline-argument-p (placement part index hint sequence loop-p reserve)
  (destructuring-bind (&optional style (head-count 0) &rest offsets) hint
    (declare (ignore offsets))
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

(defun list-head (parts role)
  (unless (member role '(:bindings :definitions :binding :definition :clause
                         :iteration :key-clause :restart-clause :struct-name
                         :one-column :standard-bindings :standard-binding
                         :local-definition :macro-definitions :macro-definition :lambda-list
                         :destructuring-lambda :destructuring-parameter :destructuring-key
                         :key-name :inline-method :constructor))
    (let ((piece (find-if-not #'piece-comment-p parts)))
      (when (operator-name piece) (piece-node piece)))))

(defun list-hint (placement role head parts)
  (cond
    ((member role '(:definition :local-definition :macro-definition))
     '(:per-body 1))
    ((eq role :constructor) '(:head 2 4 4))
    ((eq role :inline-method)
     (list :per-body (loop for part in (rest (remove-if #'piece-comment-p parts))
                           count t until (lambda-list-piece-p part))))
    ((eq role :iteration) '(:head 0 2 1))
    ((eq role :key-clause) '(:head 0 1))
    ((eq role :restart-clause) '(:per-body 1))
    (head
     (multiple-value-bind (hint standard-name) (funcall (placement-lookup placement) head)
       (values (or hint (standard-hint standard-name parts)
                   (guessed-hint (node:node-name head)))
               (unless hint standard-name))))))

(defun separate-argument (placement previous inline-p indentation)
  (when previous
    (if (or (piece-comment-p previous) (not inline-p))
        (newline-at placement indentation)
        (emit placement " "))))

(defun option-role (parts role)
  (if (member role '(:generic-option :struct-option))
      (let* ((head (find-if-not #'piece-comment-p parts))
             (node (when head (piece-node head)))
             (name (when (and node (eq (node:node-marker node) :keyword))
                     (node:node-name node))))
        (case role
          (:generic-option (when (equal name "METHOD") :inline-method))
          (:struct-option (if (equal name "CONSTRUCTOR") :constructor :one-column))))
      role))

(defun destructuring-roles (parts role)
  (when (member role '(:destructuring-lambda :destructuring-parameter :destructuring-key :key-name))
    (shapes:part-roles nil role (loop for part in parts
                                     unless (piece-comment-p part)
                                       collect (list (piece-node part))))))

(defun lambda-keyword (part)
  (let ((name (operator-name part)))
    (cond
      ((member name '("&WHOLE" "&ENVIRONMENT") :test #'equal) :single)
      ((member name '("&OPTIONAL" "&REST" "&KEY" "&AUX" "&BODY" "&ALLOW-OTHER-KEYS" "&MORE")
               :test #'equal)
       :section))))

(defun emit-list-parts (placement parts role hint name flat sequence opening offset reserve
                        function-column lambda-body-column)
  (let* ((lambda-column (when (member role '(:lambda-list :destructuring-lambda))
                          (+ opening offset)))
         (part-roles (destructuring-roles parts role))
         (parameter-column lambda-column)
         (argument-column nil)
         (index -1)
         (previous nil))
    (loop for (part . rest) on parts
          for comment-p = (piece-comment-p part)
          for tail-reserve = (if rest 0 (1+ reserve))
          for keyword = (and lambda-column (lambda-keyword part))
          for child-role = (unless comment-p
                             (if part-roles
                                 (pop part-roles)
                                 (nested-role role name hint index)))
          for indentation = (or (when keyword lambda-column)
                                parameter-column
                                (lambda-argument-indentation opening part child-role name
                                                             index lambda-body-column)
                                (argument-indentation opening offset sequence hint role
                                                      index argument-column part))
          do (separate-argument placement previous
                                (or flat (inline-argument-p placement part index hint sequence
                                                            (equal name "LOOP") tail-reserve))
                                indentation)
             (when keyword
               (setf parameter-column (+ (placement-column placement)
                                         (if (eq keyword :section) 2 0))))
             (when (and (zerop index) (not comment-p))
               (setf argument-column (placement-column placement)))
             (emit-piece placement part child-role nil tail-reserve
                         (when (zerop index) function-column))
             (unless comment-p (incf index))
             (setf previous part))))

(defun function-lambda-p (head name parts)
  (and (equal name "FUNCTION")
       (string-equal (node:node-text head) "FUNCTION")
       (let ((argument (second (remove-if #'piece-comment-p parts))))
         (and argument
              (piece-close argument)
              (equal (operator-name (find-if-not #'piece-comment-p (piece-children argument)))
                     "LAMBDA")))))

(defun emit-list (placement piece role force-break reserve function-column)
  (let* ((opening (placement-column placement))
         (parts (piece-children piece))
         (role (option-role parts role))
         (flat (and (not force-break) (fits-p placement (flat-piece-end piece opening) reserve)))
         (head (when (eq :list (node:node-kind (piece-node piece))) (list-head parts role)))
         (sequence (or (member role '(:bindings :standard-bindings :definitions :macro-definitions :struct-name))
                       (member (node:node-kind (piece-node piece)) '(:bracket :clause))
                       (eq :vector (node:node-kind (piece-node piece)))))
         (offset (length (piece-open piece))))
    (multiple-value-bind (hint name) (list-hint placement role head parts)
      (let ((function-lambda-p (function-lambda-p head name parts)))
        (emit placement (piece-open piece))
        (emit-list-parts placement parts role (if function-lambda-p '(:head 1) hint)
                         name flat sequence opening offset reserve
                         (when function-lambda-p opening)
                         (when (and function-column (equal name "LAMBDA"))
                           (+ function-column 2))))
      (when (and parts (piece-comment-p (car (last parts))))
        (newline-at placement opening))
      (emit placement (piece-close piece)))))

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
  (destructuring-bind (start end &key replacement-tree captures line-length column
                                 (line-break (string #\Newline))) span
    (when (comments-carried-p tree start end captures)
      (catch 'unsafe-layout
        (let* ((placement (make-placement :source source :protected (protected-nodes tree)
                                          :lookup lookup :limit line-length :column column
                                          :line-break line-break))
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
  "Return safe (start end replacement) edits. SHAPE-LOOKUP receives an operator node."
  (loop for span in edited-spans
        for edit = (lay-out-span text tree shape-lookup span)
        when edit collect edit))
