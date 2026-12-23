(defpackage #:mallet/core/engine/index
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:pat #:mallet/core/rule/pattern)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:build-index #:candidates #:interpolation-candidates #:candidate-rule #:candidate-matcher
           #:candidate-prepared #:candidate-priority #:rule-index-deferred))
(in-package #:mallet/core/engine/index)

(defstruct (candidate (:constructor make-candidate (rule matcher prepared priority order)))
  rule
  matcher
  prepared
  priority
  order)

(defstruct (rule-index (:constructor make-rule-index (heads fallback node-buckets deferred)))
  heads
  fallback
  node-buckets
  deferred)

(defun symbol-head-names (pattern)
  (case (pat:pattern-kind pattern)
    (:symbol (list (pat:pattern-value pattern)))
    ((:or :and)
     (let ((names (mapcar #'symbol-head-names (pat:pattern-parts pattern))))
       (when (every #'identity names)
         (remove-duplicates (apply #'append names) :test #'equal))))))

(defun pattern-head-names (pattern)
  (when (eq :list (pat:pattern-kind pattern))
    (let ((head (first (pat:pattern-parts pattern))))
      (when head (symbol-head-names head)))))

(defun restore-bucket-order (table)
  (maphash (lambda (key bucket) (setf (gethash key table) (nreverse bucket))) table)
  table)

(defun build-index (rules tree resolver analysis)
  (let ((heads (make-hash-table :test #'equal))
        (node-buckets (make-hash-table :test #'eq))
        (analysis-cache (make-hash-table :test #'equal))
        (fallback nil)
        (deferred nil)
        (order 0))
    (dolist (rule rules)
      (loop for matcher in (rule:alternatives (rule:rule-match rule))
            for priority from 0
            for candidate = (make-candidate rule matcher
                                            (rule:prepare-matcher matcher tree resolver analysis
                                                                  analysis-cache)
                                            priority (incf order))
            do (etypecase matcher
                 (pat:pattern
                  (let ((names (pattern-head-names matcher)))
                    (cond
                      (names (dolist (name names) (push candidate (gethash name heads))))
                      (t (push candidate fallback)))))
                 ((or rule:function-reference rule:lambda-list-matcher rule:binding-matcher
                      rule:package-matcher rule:definition-matcher)
                  (cond
                    ((rule:deferred-package-matcher-p matcher) (push candidate deferred))
                    (t (maphash (lambda (node target)
                                  (declare (ignore target))
                                  (push candidate (gethash node node-buckets)))
                                (candidate-prepared candidate))))))))
    (make-rule-index (restore-bucket-order heads) (nreverse fallback)
                     (restore-bucket-order node-buckets) (nreverse deferred))))

(defun node-head-name (node)
  (when (eq :list (node:node-kind node))
    (let ((head (first (node:node-children node))))
      (when (and head (eq :symbol (node:node-kind head)))
        (node:node-name head)))))

(defun merge-candidates (left right)
  (loop while (and left right)
        collect (if (< (candidate-order (first left)) (candidate-order (first right)))
                    (pop left)
                    (pop right))
          into prefix
        finally (return (nconc prefix (or left right)))))

(defun candidates (index node)
  (merge-candidates
   (merge-candidates (gethash (node-head-name node) (rule-index-heads index))
                     (rule-index-fallback index))
   (gethash node (rule-index-node-buckets index))))

(defun interpolation-candidates (index node)
  (remove-if-not (lambda (candidate)
                   (rule:local-function-matcher-p (candidate-matcher candidate)))
                 (gethash node (rule-index-node-buckets index))))
