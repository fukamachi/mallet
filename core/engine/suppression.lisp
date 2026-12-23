(defpackage #:mallet/core/engine/suppression
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:source #:mallet/core/source/text)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:region #:mallet/core/analysis/region)
                    (#:rule #:mallet/core/rule/rule))
  (:import-from #:mallet/rule #:canonical-rule-name)
  (:export #:apply-suppressions #:directive-possible-p #:suppression #:suppression-kind
           #:suppression-start #:suppression-end #:suppression-rules
           #:suppression-used-p))
(in-package #:mallet/core/engine/suppression)

(defstruct suppression
  kind start end rules unknown-words reason region-boundary targets used-p (check-stale-p t))

(defstruct target
  start end line-start line-end rules except used-p)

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

(defun cl-form-contents (form name)
  "Return the operands of FORM when it is a list headed by the CL operator NAME."
  (let ((head (list-operator form)))
    (when (and head (equal (node:node-name head) name)
               (or (eq (node:node-marker head) :none)
                   (shape:package-prefix-p head "CL")))
      (active-forms (rest (node:node-children form))))))

(defun declaim-directives (form)
  (remove-if-not (lambda (declaration)
                   (member (directive-kind declaration) '(:next :disable :enable :function)))
                 (cl-form-contents form "DECLAIM")))

(defun read-rule-name (word)
  "Return the rule name WORD spells, as every directive reads it: any case, with
or without quotes or a package prefix, and aliases resolved."
  (let* ((word (string-trim "\"" word))
         (colon (position #\: word :from-end t)))
    (canonical-rule-name (string-downcase (if colon (subseq word (1+ colon)) word)))))

(defun unknown-rule-name-p (name)
  (not (or (string= name "all") (rule:rule-name-loaded-p name))))

(defun directive-rules (directive kind)
  "Return the rule names DIRECTIVE reads, and the words among them that name no rule."
  (let ((operands (active-forms (rest (node:node-children directive)))))
    (when (eq kind :function)
      (setf operands (when operands (list (first operands)))))
    (loop for operand in operands
          ;; An operand that is neither is kept as written, so that it is reported.
          for name = (case (node:node-kind operand)
                       (:string (read-rule-name (node:node-value operand)))
                       (:symbol (read-rule-name (node:node-name operand)))
                       (t (node:node-text operand)))
          collect name into names
          when (unknown-rule-name-p name)
            collect (node:node-text operand) into unknown-words
          finally (return (values names unknown-words)))))

(defun directive-word (kind)
  (ecase kind
    (:next "suppress-next")
    ((:disable :comment-disable) "disable")
    ((:enable :comment-enable) "enable")
    (:function "suppress-function")
    ((:scope :comment) "suppress")))

(defun ineffective-message (kind container top-level-p)
  "Say why a directive of KIND that nothing applied has no effect, and what to
write instead.  CONTAINER is the declaration that holds it, :declaim or :declare."
  (let ((word (directive-word kind))
        (before "(declaim (mallet:suppress-next ...)) before the form")
        (in-body "(declare (mallet:suppress ...)) in its body"))
    (case kind
      (:scope
       (cond
         ((eq container :declaim)
          (format nil "mallet:suppress in declaim has no effect; write ~A, or ~A" before in-body))
         (top-level-p
          (format nil "mallet:suppress in a top-level declare has no effect; write ~A, or ~A"
                  before in-body))
         (t (format nil "mallet:suppress has no effect in this declare; write ~A" before))))
      (otherwise
       (cond
         ((eq container :declare)
          (format nil "mallet:~A in declare has no effect; write ~:[(declaim (mallet:~A ...)) at top level~;(declaim (mallet:~A ...)) before the form~]"
                  word (eq kind :next) word))
         (top-level-p
          (format nil "mallet:~A in one declaim with mallet:suppress-next has no effect; write it in its own declaim"
                  word))
         (t (format nil "mallet:~A inside another form has no effect; write (declaim (mallet:~A ...)) at top level"
                    word word)))))))

(defun no-rule-message (kind)
  (let ((word (directive-word kind)))
    (format nil "mallet:~A has no effect: it names no rule; write ~A" word
            (case kind
              ((:comment :comment-disable :comment-enable)
               (format nil "; mallet:~A rule-name, or all" word))
              (:scope "(declare (mallet:suppress :rule-name)), or :all")
              (:function "(declaim (mallet:suppress-function :rule-name name)), or :all")
              (otherwise (format nil "(declaim (mallet:~A :rule-name)), or :all" word))))))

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

(defun add-span (suppression source start end rules &optional except)
  (let ((target (make-target :start start :end end :rules rules :except except
                             :line-start (line-start source start)
                             :line-end (line-limit source (max start (1- end))))))
    (push target (suppression-targets suppression))
    target))

(defun add-target (suppression form &optional (from 0))
  "Cover FORM from offset FROM, and always from the reader conditional that
guards it, where its reports start."
  (let ((outer (shape:outermost-conditional form)))
    (add-span suppression (node:node-source form)
              (if (eq outer form) (max from (node:node-start form)) (node:node-start outer))
              (node:node-end form) (suppression-rules suppression))))

(defun region-disable-p (entry)
  (member (suppression-kind entry) '(:disable :comment-disable)))

(defun region-enable-p (entry)
  (member (suppression-kind entry) '(:enable :comment-enable)))

(defun add-regions (entries tree)
  "Cover what each region directive turns off.  Whether a rule is off at a place
follows the last disable or enable before it that names the rule or \"all\"."
  (let ((source (node:node-source tree))
        (end (1+ (node:node-end tree)))
        (ordered (stable-sort (loop for entry in entries
                                    when (or (region-disable-p entry) (region-enable-p entry))
                                      collect entry)
                              #'< :key #'suppression-start))
        ;; (entry . target) for each target that no enable has ended yet
        (running nil))
    (flet ((start-span (entry start name &optional except)
             (push (cons entry (add-span entry source start end (list name) except))
                   running)))
      (dolist (entry ordered)
        (let ((boundary (suppression-region-boundary entry))
              (names (suppression-rules entry)))
          (if (region-disable-p entry)
              (dolist (name names)
                (start-span entry boundary name))
              (let ((ended (remove-if-not
                            (lambda (pair)
                              (let ((name (first (target-rules (cdr pair)))))
                                (or (member "all" names :test #'string=)
                                    (if (string= name "all")
                                        names
                                        (member name names :test #'string=)))))
                            running)))
                (setf running (set-difference running ended))
                (loop for (disable . target) in ended
                      do (setf (target-end target) boundary
                               (target-line-end target) (line-start source boundary))
                         ;; "all" goes on for every rule that this enable does not name.
                         (when (and (string= (first (target-rules target)) "all")
                                    (not (member "all" names :test #'string=)))
                           (start-span disable (max boundary (target-start target)) "all"
                                       (union names (target-except target) :test #'string=)))))))))))

(defun collect-form-suppressions (tree analysis)
  "Return the suppressions that form directives make, and (offset . message) for
each directive written where it is not applied."
  (let ((suppressions nil)
        (ineffective nil)
        (applied (make-hash-table :test #'eq))
        (functions (make-hash-table :test #'equal)))
    (labels ((record (directive kind)
               (setf (gethash directive applied) t)
               (multiple-value-bind (names unknown-words) (directive-rules directive kind)
                 (let ((entry (make-suppression :kind kind :start (node:node-start directive)
                                                :end (node:node-end directive)
                                                :rules names :unknown-words unknown-words)))
                   (push entry suppressions)
                   entry)))
             (region-or-function (directive)
               (let ((kind (directive-kind directive)))
                 (case kind
                   ((:disable :enable)
                    (let ((entry (record directive kind))
                          (form (node:node-parent directive)))
                      (setf (suppression-region-boundary entry)
                            (if (eq kind :disable) (node:node-end form) (node:node-start form)))))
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
             ;; Run after what applies the directives in FORM.
             (report-unapplied (form container top-level-p)
               (dolist (directive (cl-form-contents form (symbol-name container)))
                 (let ((kind (directive-kind directive)))
                   (when (and kind (not (gethash directive applied)))
                     (push (cons (node:node-start directive)
                                 (ineffective-message kind container top-level-p))
                           ineffective)))))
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
                          (when (node:node-children form) (visit-form form))))
                       (report-unapplied form :declaim top-level-p)
                       (report-unapplied form :declare top-level-p))))
                 (unless top-level-p
                   (dolist (entry pending)
                     (setf (suppression-check-stale-p entry) nil))))))
      (visit-siblings (active-forms (node:node-children tree)) t))
    (values suppressions (nreverse ineffective))))

(defun comment-rule-words (text start end)
  "Return the rule words between START and END as written, and the reason."
  (loop with words
        for word-start = (position-if-not #'trivia:whitespace-p text :start start :end end)
        while word-start
        for word-end = (or (position-if #'trivia:whitespace-p text :start word-start :end end) end)
        for word = (subseq text word-start word-end)
        do (when (member word '("--" "—") :test #'string=)
             (let ((reason-start (position-if-not #'trivia:whitespace-p text :start word-end :end end)))
               (return (values (nreverse words)
                               (when reason-start
                                 (string-right-trim " " (subseq text reason-start end)))))))
           (push word words)
           (setf start word-end)
        finally (return (values (nreverse words) nil))))

(defun parse-comment-directive (comment)
  (when (integerp (node:node-marker comment))
    (let* ((source (node:node-source comment))
           (text (source:source-text source))
           (start (node:node-start comment))
           (end (node:node-end comment))
           (head (position-if-not #'trivia:whitespace-p text
                                  :start (+ start (node:node-marker comment)) :end end)))
      (when head
        (loop for (prefix kind) in '(("mallet:suppress" :comment)
                                     ("mallet:disable" :comment-disable)
                                     ("mallet:enable" :comment-enable))
              for rules-start = (+ head (length prefix))
              when (and (<= rules-start end)
                        (string-equal prefix text :start2 head :end2 rules-start)
                        (or (= rules-start end)
                            (char= (char text rules-start) #\:)
                            (trivia:whitespace-p (char text rules-start))))
                do (return
                     (multiple-value-bind (words reason) (comment-rule-words text rules-start end)
                       (let ((names (mapcar #'read-rule-name words)))
                         (make-suppression
                          :kind kind :start start :end end
                          :region-boundary (line-start source start)
                          :rules names
                          :unknown-words (loop for word in words
                                               for name in names
                                               when (unknown-rule-name-p name)
                                                 collect word)
                          :reason reason)))))))))

(defun comment-suppression-form (forms directive-line)
  (loop for tail on forms
        for form = (first tail)
        for source = (node:node-source form)
        for end-line = (source:offset-line-column source (1- (node:node-end form)))
        when (<= directive-line end-line)
          do (return (values form tail))))

(defun enclosing-list (node)
  (loop for parent = (node:node-parent node) then (node:node-parent parent)
        while parent
        when (member (node:node-kind parent) '(:list :vector :bracket :clause))
          return parent))

(defun code-before-p (comment comments)
  "True when something other than white space and comments precedes COMMENT on its line."
  (let* ((source (node:node-source comment))
         (text (source:source-text source))
         (index (line-start source (node:node-start comment))))
    (loop while (< index (node:node-start comment))
          do (let ((other (find-if (lambda (other)
                                     (and (<= (node:node-start other) index)
                                          (< index (node:node-end other))))
                                   comments)))
               (cond
                 (other (setf index (node:node-end other)))
                 ((trivia:whitespace-p (char text index)) (incf index))
                 (t (return t)))))))

(defun add-inner-target (entry comment comments)
  "Cover what a suppression COMMENT inside a list names: its own line when it follows
code, otherwise the next element."
  (let ((source (node:node-source comment)))
    (if (code-before-p comment comments)
        (let ((start (line-start source (node:node-start comment))))
          (add-span entry source start (line-limit source start) (suppression-rules entry)))
        ;; The parent is the list itself, or a prefix such as #+ between it and the comment.
        (let ((next (find-if (lambda (child) (<= (node:node-end comment) (node:node-start child)))
                             (node:node-children (node:node-parent comment)))))
          (when next
            (add-target entry next))))))

(defun collect-comment-suppressions (tree)
  (let* ((comments (node:tree-comments tree))
         (pairs (loop for comment in comments
                      for entry = (parse-comment-directive comment)
                      when entry collect (cons comment entry))))
    (when pairs
      (let ((source (node:node-source tree))
            (forms (active-forms (node:node-children tree))))
        (loop for (comment . entry) in pairs
              when (eq (suppression-kind entry) :comment)
                do (if (enclosing-list comment)
                       (add-inner-target entry comment comments)
                       (let ((start (line-start source (suppression-start entry))))
                         (multiple-value-bind (form tail)
                             (comment-suppression-form
                              forms (source:offset-line-column source start))
                           (setf forms tail)
                           (loop for directives = (when form (declaim-directives form))
                                 while (find :next directives :key #'directive-kind)
                                 do (setf form (second tail)
                                          tail (rest tail)))
                           (when (and form (null (declaim-directives form)))
                             (add-target entry form start))))))))
    (mapcar #'cdr pairs)))

(defun suppresses-p (entry name start text-p token-p)
  (let ((line-p (or text-p (and token-p (eq (suppression-kind entry) :comment))))
        (hit nil))
    ;; Every target that covers the place counts as used, so that a directive
    ;; naming both a rule and "all" is not reported for one of them.
    (dolist (target (suppression-targets entry) hit)
      (let ((from (if line-p (target-line-start target) (target-start target)))
            (to (if line-p (target-line-end target) (target-end target))))
        (when (and (<= from start) (< start to)
                   (or (member name (target-rules target) :test #'string=)
                       (and (member "all" (target-rules target) :test #'string=)
                            (not (member name (target-except target) :test #'string=)))))
          (setf hit t
                (target-used-p target) t
                (suppression-used-p entry) t))))))

(defun suppression-offsets (diagnostic source text-p)
  "The offsets at which a directive can hide DIAGNOSTIC. One with a reported line is
also hidden from the line before it."
  (let ((line (and text-p (rule:diagnostic-reported-line diagnostic))))
    (if line
        (loop for candidate in (list line (1- line))
              for offset = (source:line-offset source candidate)
              when offset collect offset)
        (list (rule:diagnostic-start diagnostic)))))

(defun stale-rule-names (entry rules)
  (flet ((enabled-p (name)
           (or (string= name "all")
               (find name rules :test #'string= :key #'rule:rule-name))))
    (case (suppression-kind entry)
      ((:disable :comment-disable)
       (remove-if-not (lambda (name)
                        (and (enabled-p name)
                             (string/= name "stale-suppression")
                             (notany (lambda (target)
                                       (and (target-used-p target)
                                            (string= name (first (target-rules target)))))
                                     (suppression-targets entry))))
                      (remove-duplicates (suppression-rules entry) :test #'string= :from-end t)))
      ((:enable :comment-enable) nil)
      (otherwise
       (when (and (suppression-check-stale-p entry) (not (suppression-used-p entry)))
         (remove-if-not #'enabled-p (suppression-rules entry)))))))

(defun stale-diagnostic (source offset stale-rule message)
  (let ((start (line-start source offset)))
    (rule:make-diagnostic :rule-name (rule:rule-name stale-rule)
                          :severity (rule:rule-severity stale-rule)
                          :start start :end start :message message)))

(defun stale-diagnostics (suppressions source rules stale-rule)
  (loop for entry in suppressions
        append (loop for message
                       in (if (suppression-rules entry)
                              (loop for name in (stale-rule-names entry rules)
                                    collect (let ((*print-gensym* nil))
                                              (format nil "suppression for :~S has no effect (no matching violation found)~@[ (reason: \"~A\")~]"
                                                      (make-symbol (string-upcase name))
                                                      (suppression-reason entry))))
                              (list (format nil "~A~@[ (reason: \"~A\")~]"
                                            (no-rule-message (suppression-kind entry))
                                            (suppression-reason entry))))
                     collect (stale-diagnostic source (suppression-start entry) stale-rule message))))

(defun unknown-name-diagnostics (suppressions source stale-rule)
  (loop for entry in suppressions
        append (loop with start = (line-start source (suppression-start entry))
                     for word in (suppression-unknown-words entry)
                     collect (rule:make-diagnostic
                              :rule-name (rule:rule-name stale-rule)
                              :severity (rule:rule-severity stale-rule)
                              :start start :end start
                              :message (format nil "suppression for ~A has no effect: no rule of this name is loaded~@[ (reason: \"~A\")~]"
                                               word (suppression-reason entry))))))

(defun form-directive-possible-p (source)
  (let ((text (source:source-text source)))
    (or (search "mallet" text :test #'char-equal)
        (find #\| text)
        (find #\\ text))))

(defun directive-possible-p (text)
  "False when TEXT, not yet read, holds no directive.  Every directive spells
\"mallet:\", in a form possibly with escapes inside the package name."
  (search "mallet:" (remove-if (lambda (char) (member char '(#\\ #\|))) text)
          :test #'char-equal))

(defun apply-suppressions (tree analysis diagnostics rules)
  (let ((source (node:node-source tree))
        (suppressions (collect-comment-suppressions tree))
        (ineffective nil))
    (when (form-directive-possible-p source)
      (multiple-value-bind (found unapplied) (collect-form-suppressions tree analysis)
        (setf suppressions (nconc suppressions found)
              ineffective unapplied)))
    (when (or suppressions ineffective)
      (add-regions suppressions tree)
      (setf suppressions (stable-sort suppressions #'> :key #'suppression-start))
      (let* ((text-rules (remove-if-not #'rule:rule-text-check rules))
             (text-or-token-rules
               (append text-rules (remove-if-not #'rule:rule-token-check-p rules)))
             (regions (remove-if-not #'region-disable-p suppressions))
             (local (remove-if (lambda (entry)
                                 (or (region-disable-p entry) (region-enable-p entry)))
                               suppressions))
             (stale-rule (find "stale-suppression" rules :key #'rule:rule-name :test #'string=)))
        (setf diagnostics
              (remove-if (lambda (diagnostic)
                           (let* ((name (rule:diagnostic-rule-name diagnostic))
                                  (text-p (find name text-rules :key #'rule:rule-name :test #'string=))
                                  (token-p (find name text-or-token-rules
                                                 :key #'rule:rule-name :test #'string=)))
                             (some (lambda (start)
                                     (flet ((hides-p (entry)
                                              (suppresses-p entry name start text-p token-p)))
                                       (or (some #'hides-p regions)
                                           (some #'hides-p local))))
                                   (suppression-offsets diagnostic source text-p))))
                         diagnostics))
        (when stale-rule
          ;; SUPPRESSIONS holds the enables too, which only report naming no rule.
          (setf diagnostics
                (nconc (stale-diagnostics suppressions source rules stale-rule)
                       (unknown-name-diagnostics suppressions source stale-rule)
                       (loop for (offset . message) in ineffective
                             collect (stale-diagnostic source offset stale-rule message))
                       diagnostics)))))
    (values diagnostics (remove-if #'region-enable-p suppressions))))
