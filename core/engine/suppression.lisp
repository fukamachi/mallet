(defpackage #:mallet/core/engine/suppression
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:source #:mallet/core/source/text)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule))
  (:import-from #:mallet/rule #:canonical-rule-name)
  (:export #:apply-suppressions #:suppression #:suppression-kind
           #:suppression-start #:suppression-end #:suppression-rules
           #:suppression-used-p))
(in-package #:mallet/core/engine/suppression)

(defstruct suppression
  kind start end rules reason targets used-p (check-stale-p t))

(defstruct target
  start end line-start line-end rules)

(defun active-operand (form)
  (loop while (and form (eq (node:node-kind form) :feature))
        when (char= (char (node:node-text form) 1) #\-)
          do (return-from active-operand nil)
        do (setf form (second (node:node-children form)))
        finally (return form)))

(defun active-forms (forms)
  (if (find :feature forms :key #'node:node-kind)
      (loop for form in forms for operand = (active-operand form)
            when operand collect operand)
      forms))

(defun list-operator (form)
  (when (eq (node:node-kind form) :list)
    (first (node:node-children form))))

(defun directive-kind (form)
  (let ((head (list-operator form)))
    (when (and head (shape:package-prefix-p head "MALLET"))
      (cdr (assoc (node:node-name head)
                  '(("SUPPRESS-NEXT" . :next) ("DISABLE" . :disable) ("ENABLE" . :enable)
                    ("SUPPRESS-FUNCTION" . :function) ("SUPPRESS" . :scope))
                  :test #'string-equal)))))

(defun declaim-directives (form)
  (let ((head (list-operator form)))
    (when (and head (equal (node:node-name head) "DECLAIM")
               (or (eq (node:node-marker head) :none)
                   (shape:package-prefix-p head "CL")))
      (remove-if-not (lambda (declaration)
                       (member (directive-kind declaration) '(:next :disable :enable :function)))
                     (active-forms (rest (node:node-children form)))))))

(defun legacy-rule-name (operand scope-p)
  (let ((name (case (node:node-kind operand)
                (:string (node:node-value operand))
                (:symbol
                 (when (or scope-p (member (node:node-marker operand) '(:keyword :uninterned)))
                   (node:node-name operand))))))
    (when name
      (let* ((colon (if scope-p (position #\: name :from-end t)
                        (when (and (plusp (length name)) (char= (char name 0) #\:)) 0)))
             (plain (string-downcase (subseq name (if colon (1+ colon) 0)))))
        (if scope-p plain (canonical-rule-name plain))))))

(defun directive-rules (directive kind)
  (let ((operands (active-forms (rest (node:node-children directive)))))
    (when (eq kind :function)
      (setf operands (when operands (list (first operands)))))
    (remove nil (mapcar (lambda (operand) (legacy-rule-name operand (eq kind :scope))) operands))))

(defun declaration-body (operator children)
  (cond
    ((member operator '("LET" "LET*" "FLET" "LABELS" "LAMBDA" "WITH-OPEN-FILE"
                        "WITH-OUTPUT-TO-STRING" "WITH-INPUT-FROM-STRING"
                        "HANDLER-BIND" "RESTART-BIND") :test #'equal)
     (nthcdr 2 children))
    ((equal operator "LOCALLY") (rest children))
    ((member operator '("DEFUN" "DEFMACRO") :test #'equal) (nthcdr 3 children))
    ((equal operator "DEFMETHOD")
     (rest (member-if (lambda (form)
                        (or (eq (node:node-kind form) :list) (equal (node:node-name form) "NIL")))
                      (nthcdr 2 children))))
    ((member operator '("HANDLER-CASE" "RESTART-CASE") :test #'equal)
     (when (second children) (list (second children))))))

(defun function-key (form)
  (when form
    (case (node:node-kind form)
      (:symbol (list (when (node:node-prefix form) (string-upcase (node:node-prefix form)))
                     (node:node-name form)))
      (:string (node:node-value form))
      (:list (mapcar #'function-key (node:node-children form))))))

(defun line-start (source offset)
  (- offset (nth-value 1 (source:offset-line-column source offset))))

(defun line-limit (source offset)
  (let ((text (source:source-text source)))
    (1+ (or (position #\Newline text :start offset) (length text)))))

(defun add-span (suppression source start end rules)
  (let ((target (make-target :start start :end end :rules rules
                             :line-start (line-start source start)
                             :line-end (line-limit source (max start (1- end))))))
    (push target (suppression-targets suppression))
    target))

(defun add-target (suppression form)
  (add-span suppression (node:node-source form) (node:node-start form)
            (node:node-end form) (suppression-rules suppression)))

(defun close-region (target source end)
  (setf (target-end target) end
        (target-line-end target) (line-start source end)))

(defun collect-form-suppressions (tree analysis)
  (let ((suppressions nil)
        (source (node:node-source tree))
        (regions (make-hash-table :test #'equal))
        (functions (make-hash-table :test #'equal)))
    (labels ((record (directive kind)
               (let ((entry (make-suppression :kind kind :start (node:node-start directive)
                                              :end (node:node-end directive)
                                              :rules (directive-rules directive kind))))
                 (push entry suppressions)
                 entry))
             (region-or-function (directive)
               (let ((kind (directive-kind directive)))
                 (case kind
                   (:disable
                    (let ((entry (record directive kind)))
                      (dolist (name (suppression-rules entry))
                        (let* ((end (node:node-end (node:node-parent directive)))
                               (target (add-span entry source end (node:node-end tree) (list name))))
                          (setf (target-line-start target)
                                (if (position-if-not #'trivia:whitespace-p
                                                     (source:source-text source)
                                                     :start end :end (1- (line-limit source end)))
                                    (line-start source end)
                                    (line-limit source end)))
                          (push target (gethash name regions))))))
                   (:enable
                    (dolist (name (directive-rules directive kind))
                      (let ((target (pop (gethash name regions))))
                        (when target
                          (close-region target source (node:node-start (node:node-parent directive)))))))
                   (:function
                    (let ((entry (record directive kind)))
                      (dolist (name (nthcdr 2 (active-forms (node:node-children directive))))
                        (push entry (gethash (function-key name) functions))))))))
             (visit-form (form)
               (let* ((children (active-forms (node:node-children form)))
                      (head (first children))
                      (operator (when head (node:node-name head))))
                 (when (and (eq (node:node-kind form) :list) operator)
                   (when (member operator '("DEFUN" "DEFMACRO" "DEFMETHOD") :test #'equal)
                     (dolist (entry (gethash (function-key (second children)) functions))
                       (add-target entry form)))
                   (loop for declaration in (declaration-body operator children)
                         for declare-head = (list-operator declaration)
                         while (and declare-head (string-equal (node:node-name declare-head) "DECLARE"))
                         do (dolist (directive (active-forms (rest (node:node-children declaration))))
                              (when (eq (directive-kind directive) :scope)
                                (add-target (record directive :scope) form)))))
                 (visit-siblings children nil)))
             (visit-siblings (forms top-level-p)
               (let ((pending nil))
                 (dolist (form forms)
                   (when (and (or pending (node:node-children form))
                              (not (eq :data (nth-value 2 (region:node-region analysis form)))))
                     (let* ((directives (declaim-directives form))
                            (next (remove-if-not (lambda (directive) (eq (directive-kind directive) :next))
                                                 directives)))
                       (cond
                         (next
                          (unless top-level-p (setf pending nil))
                          (dolist (directive next) (push (record directive :next) pending)))
                         ((and directives top-level-p)
                          (setf pending nil)
                          (mapc #'region-or-function directives))
                         (t
                          (dolist (entry pending) (add-target entry form))
                          (setf pending nil)
                          (when (node:node-children form) (visit-form form)))))))
                 (unless top-level-p
                   (dolist (entry pending)
                     (setf (suppression-check-stale-p entry) nil))))))
      (visit-siblings (active-forms (node:node-children tree)) t))
    suppressions))

(defun comment-rule-name (name)
  (canonical-rule-name (string-downcase (if (uiop:string-prefix-p ":" name) (subseq name 1) name))))

(defun comment-rule-words (text start end)
  (loop with names
        for word-start = (position-if-not #'trivia:whitespace-p text :start start :end end)
        while word-start
        for word-end = (or (position-if #'trivia:whitespace-p text :start word-start :end end) end)
        for word = (subseq text word-start word-end)
        do (when (member word '("--" "—") :test #'string=)
             (let ((reason (string-trim '(#\Space #\Tab) (subseq text word-end end))))
               (return (values (nreverse names) (unless (equal reason "") reason)))))
           (push (comment-rule-name word) names)
           (setf start word-end)
        finally (return (values (nreverse names) nil))))

(defun parse-comment-directive (comment)
  (when (integerp (node:node-marker comment))
    (let* ((source (node:node-source comment))
           (text (source:source-text source))
           (start (node:node-start comment))
           (end (node:node-end comment))
           (head (position-if-not #'trivia:whitespace-p text
                                  :start (+ start (node:node-marker comment)) :end end))
           (prefix "mallet:"))
      (when (and head (<= (+ head (length prefix)) end)
                 (string-equal prefix text :start2 head :end2 (+ head (length prefix))))
        (let* ((kind-start (+ head (length prefix)))
               (kind-end (or (position-if #'trivia:whitespace-p text :start kind-start :end end)
                             end))
               (kind (cdr (assoc (subseq text kind-start kind-end)
                                 '(("suppress" . :comment) ("disable" . :comment-disable)
                                   ("enable" . :comment-enable))
                                 :test #'string=))))
          (when kind
            (multiple-value-bind (names reason) (comment-rule-words text kind-end end)
              (when names
                (make-suppression :kind kind :start start :end end :rules names
                                  :reason reason)))))))))

(defun comment-suppression-form (forms directive-line)
  (loop for tail on forms
        for form = (first tail)
        for source = (node:node-source form)
        for end-line = (source:offset-line-column source (1- (node:node-end form)))
        when (<= directive-line end-line)
          do (return (values form tail))))

(defun collect-comment-suppressions (tree)
  (let ((entries (loop for comment in (node:tree-comments tree)
                       for entry = (parse-comment-directive comment)
                       when entry collect entry)))
    (when entries
      (let ((source (node:node-source tree))
            (forms (active-forms (node:node-children tree)))
            (regions (make-hash-table :test #'equal)))
        (loop for entry in entries
              for start = (line-start source (suppression-start entry))
              for names = (suppression-rules entry)
              do (case (suppression-kind entry)
                   (:comment
                    (multiple-value-bind (form tail)
                        (comment-suppression-form forms (source:offset-line-column source start))
                      (setf forms tail)
                      (loop for directives = (when form (declaim-directives form))
                            while (find :next directives :key #'directive-kind)
                            do (setf form (second tail)
                                     tail (rest tail)))
                      (when (and form (null (declaim-directives form)))
                        (add-span entry source (max start (node:node-start form))
                                  (node:node-end form) names))))
                   (:comment-disable
                    (dolist (name names)
                      (push (add-span entry source start (1+ (node:node-end tree)) (list name))
                            (gethash name regions))))
                   (:comment-enable
                    (dolist (name names)
                      (let ((target (pop (gethash name regions))))
                        (when target (close-region target source start)))))))
        (remove :comment-enable entries :key #'suppression-kind)))))

(defun suppresses-p (entry name start text-p)
  (when (some (lambda (target)
                (let ((from (if text-p (target-line-start target) (target-start target)))
                      (to (if text-p (target-line-end target) (target-end target))))
                  (and (<= from start) (< start to)
                       (or (member name (target-rules target) :test #'string=)
                           (member "all" (target-rules target) :test #'string=)))))
              (suppression-targets entry))
    (setf (suppression-used-p entry) t)))

(defun stale-diagnostics (suppressions source rules stale-rule)
  (loop for entry in suppressions
        when (and (suppression-check-stale-p entry) (not (suppression-used-p entry)))
          append (loop with start = (line-start source (suppression-start entry))
                       for name in (suppression-rules entry)
                       when (or (string= name "all")
                                (find name rules :test #'string= :key #'rule:rule-name))
                         collect (rule:make-diagnostic
                                  :rule-name (rule:rule-name stale-rule)
                                  :severity (rule:rule-severity stale-rule)
                                  :start start :end start
                                  :message (let ((*print-gensym* nil))
                                             (format nil "suppression for :~S has no effect (no matching violation found)~@[ (reason: \"~A\")~]"
                                                     (make-symbol (string-upcase name))
                                                     (suppression-reason entry)))))))

(defun form-directive-possible-p (source)
  (let ((text (source:source-text source)))
    (or (search "mallet" text :test #'char-equal)
        (find #\| text)
        (find #\\ text))))

(defun apply-suppressions (tree analysis diagnostics rules)
  (let* ((source (node:node-source tree))
         (suppressions (nconc (collect-comment-suppressions tree)
                              (when (form-directive-possible-p source)
                                (collect-form-suppressions tree analysis)))))
    (when suppressions
      (let ((text-rules (remove-if-not #'rule:rule-text-check rules))
            (stale-rule (find "stale-suppression" rules :key #'rule:rule-name :test #'string=)))
        (setf suppressions (stable-sort suppressions #'> :key #'suppression-start))
        (setf diagnostics
              (remove-if (lambda (diagnostic)
                           (let* ((name (rule:diagnostic-rule-name diagnostic))
                                  (text-p (find name text-rules :key #'rule:rule-name :test #'string=))
                                  (line (when text-p (rule:diagnostic-reported-line diagnostic)))
                                  (start (if line (source:line-offset source line)
                                             (rule:diagnostic-start diagnostic))))
                             (and start
                                  (some (lambda (entry) (suppresses-p entry name start text-p))
                                        suppressions))))
                         diagnostics))
        (when stale-rule
          (setf diagnostics (nconc (stale-diagnostics suppressions source rules stale-rule)
                                   diagnostics)))))
    (values diagnostics suppressions)))
