(defpackage #:mallet/core/syntax/reader
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text)
                    (#:platform #:mallet/core/source/platform)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:reader #:eclector.reader)
                    (#:readtable #:eclector.readtable))
  (:export #:read-source #:read-problem-start #:read-problem-kind
           #:read-problem-effect #:syntax-at #:bundled-syntax-ids))
(in-package #:mallet/core/syntax/reader)

(defstruct client source (comments nil :type list))
;; AT is where the reader noticed the problem.  EFFECT is :ERROR for a file that is
;; broken for certain, :UNREAD for code that was not checked, or NIL.
(defstruct read-problem start kind at effect)
(defstruct dispatch-token kind interpolation recovery-start marker)

(defvar *depth*)
(defvar *children*)
(defvar *form-start*)
(defvar *node-start*)
(defvar *problems*)
(defvar *feature-condition*)
(defvar *allow-skipped-token*)
(defvar *conditional-tail*)
;; The IDs of the bundled reader syntaxes in force, and where a pythonic string
;; that is never closed opens.
(defvar *syntaxes* nil)
(defvar *unclosed* nil)

(defparameter *bundled-syntaxes*
  '((:pythonic-string . "pythonic-string-syntax")
    (:curry-compose . "curry-compose-reader-macros"))
  "The bundled reader syntaxes, each with the readtable name that turns it on.")

(defun bundled-syntax-ids ()
  (mapcar #'car *bundled-syntaxes*))

(defconstant +max-depth+ 128)

(define-condition syntax-read-error (reader-error)
  ((kind :initarg :kind :reader syntax-read-error-kind)
   (form-ended-p :initarg :form-ended-p :initform nil :reader syntax-read-error-form-ended-p)
   (comment-start :initarg :comment-start :initform nil :reader syntax-read-error-comment-start)))

(defmethod reader:interpret-symbol ((client client) stream package name internp)
  (declare (ignore stream internp))
  (feature:make-symbol-token package name))

(defun infinite-p (value)
  (and (floatp value) (< most-positive-long-float (abs value))))

(defmethod reader:interpret-token :around ((client client) stream token escape-ranges)
  (declare (ignore token escape-ranges))
  (flet ((interpret ()
           (let ((value (call-next-method)))
             ;; Not every Lisp signals an error for a float too large for its format.
             (when (infinite-p value)
               (error 'syntax-read-error :stream stream :kind :arithmetic-error))
             value)))
    (if *allow-skipped-token*
        (handler-case (interpret)
          (reader-error ()
            (make-dispatch-token :kind :opaque)))
        (interpret))))

(defmethod reader:find-character ((client client) (designator string))
  (or (call-next-method)
      (name-char designator)
      (platform:unknown-character)))

(defun symbol-node (source text start end token)
  (let* ((uninterned (and (< (1+ start) end)
                          (char= (char text start) #\#)
                          (char= (char text (1+ start)) #\:)))
         (colon (unless uninterned (trivia:raw-package-marker text start end)))
         (prefix (when (and colon (< start colon)) (subseq text start colon)))
         (marker (cond
                   (uninterned :uninterned)
                   ((null colon) :none)
                   ((null prefix) :keyword)
                   ((and (< (1+ colon) end) (char= (char text (1+ colon)) #\:))
                    :internal)
                   (t :external))))
    (node:make-node :symbol source start end :prefix prefix :marker marker
                    :name (feature:symbol-token-name token) :feature-condition *feature-condition*)))

(defun expression-kind (value text start)
  (typecase value
    (dispatch-token (dispatch-token-kind value))
    (string :string)
    (character :character)
    (number :number)
    (t (case (char text start)
         (#\( :list)
         (#\' :quote)
         (#\` :backquote)
         (#\, (if (find (char text (1+ start)) "@.")
                  :unquote-splicing
                  :unquote))
         (#\# (cond
                ((typep value 'simple-vector) :vector)
                ((eql (char text (position-if-not #'digit-char-p text :start (1+ start))) #\')
                 :function)
                (t :dispatch)))
         (t :opaque)))))

(defun expression-node (source text start end value children)
  (cond
    ((typep value 'feature:symbol-token) (symbol-node source text start end value))
    ((and (= end (1+ start)) (char= (char text start) #\.)) nil)
    (t (when (and (dispatch-token-p value) (eq :fork (dispatch-token-marker value)))
         (node:mark-clauses (rest children)))
       (node:make-node (expression-kind value text start) source start end
                       :marker (when (dispatch-token-p value) (dispatch-token-marker value))
                       :children children :feature-condition *feature-condition*
                       :recovery-start (when (dispatch-token-p value) (dispatch-token-recovery-start value))
                       :interpolation (when (dispatch-token-p value)
                                        (dispatch-token-interpolation value))
                       :value (when (typep value '(or string number character)) value)))))

(defmethod reader:read-maybe-nothing :around ((client client) stream eof-error-p eof-value)
  (declare (ignore eof-error-p eof-value))
  (let* ((start (file-position stream))
         (source (client-source client))
         (text (text:source-text source)))
    (when (zerop *depth*)
      (setf *form-start* start))
    (when (= *depth* +max-depth+)
      (file-position stream :end)
      (error 'syntax-read-error :stream stream :kind :depth-limit))
    (multiple-value-bind (value status children)
        (let ((*node-start* start)
              (*depth* (1+ *depth*))
              (*conditional-tail* nil)
              (*children* nil))
          (multiple-value-bind (value status) (call-next-method)
            (when (and *conditional-tail* (not (eq *conditional-tail* (first *children*))))
              (error 'syntax-read-error :stream stream :kind :multiple-objects-following-consing-dot))
            (values value status (nreverse *children*))))
      (when (eq status :object)
        (let ((node (expression-node source text start (file-position stream) value children)))
          (when node
            (push node *children*))))
      (values value status))))

(defun shebang-p (client start)
  (and (zerop start)
       (uiop:string-prefix-p "#!" (text:source-text (client-source client)))))

(defmethod reader:call-reader-macro :around ((client client) stream char readtable)
  (declare (ignore char readtable))
  (handler-case (call-next-method)
    (readtable:unknown-macro-sub-character ()
      ;; Recorded before the operand is read, which can fail.
      (unless (shebang-p client *node-start*)
        (record-problem *node-start* :dropped-code))
      (let ((operand-start (file-position stream))
            (*children* nil)
            (*problems* nil))
        (handler-case (reader:read stream t nil t)
          ;; mallet:suppress double-colon-access -- Eclector signals this private delimiter condition
          (eclector.reader::end-of-list ()
            (unread-char #\) stream)))
        (make-dispatch-token :kind :opaque :recovery-start operand-start)))))

(defun record-comment (client start end marker)
  (push (node:make-node :comment (client-source client) start end :marker marker)
        (client-comments client)))

(defun read-line-comment (stream char)
  (declare (ignore char))
  (let* ((client eclector.base:*client*)
         (text (text:source-text (client-source client)))
         (start (1- (file-position stream)))
         (end (trivia:line-comment-end text start)))
    (record-comment client start end (trivia:line-comment-marker text start end))
    (file-position stream end)
    (values)))

(defun read-block-comment (stream char parameter)
  (declare (ignore char parameter))
  (let* ((client eclector.base:*client*)
         (text (text:source-text (client-source client)))
         (delimiter (1- (file-position stream)))
         (start (loop for index from (1- delimiter) downto 0
                      unless (digit-char-p (char text index))
                        return index))
         (end (trivia:block-comment-end text delimiter (length text))))
    (file-position stream (or end (length text)))
    (record-comment client start (file-position stream) :block)
    (unless end
      (error 'syntax-read-error :stream stream :kind :unterminated-block-comment
                               :comment-start start))
    (values)))

(defun record-problem (start kind &optional (at start))
  (push (make-read-problem :start start :kind kind :at at) *problems*))

(defun certainly-possible-p (condition)
  (and (feature:evaluable-p condition) (feature:condition-possible-p condition)))

(defun read-feature (stream char parameter)
  (declare (ignore parameter))
  (handler-case
      (let* ((expression (reader:read stream t nil t))
             (condition (feature:expression-condition expression (first *children*))))
        (unless (feature:evaluable-p condition)
          (record-problem *node-start* :invalid-feature-expression))
        (let* ((negative-p (char= char #\-))
               (*feature-condition* (feature:guard-condition *feature-condition* condition negative-p))
               (*allow-skipped-token*
                 (or *allow-skipped-token*
                     (and (feature:evaluable-p condition)
                          (or negative-p (not (certainly-possible-p *feature-condition*)))))))
          (reader:read stream t nil t))
        (make-dispatch-token :kind :feature))
    ;; mallet:suppress double-colon-access -- Eclector signals this private delimiter condition
    (eclector.reader::end-of-list ()
      (unread-char #\) stream)
      (record-problem *node-start* :missing-feature-operand (1+ (file-position stream)))
      (setf *children* nil)
      (make-dispatch-token :kind :opaque))))

(defun read-dispatch-operand (stream char parameter)
  (declare (ignore parameter))
  (reader:read stream t nil t)
  (make-dispatch-token :kind (case (char-upcase char)
                              (#\. :read-eval)
                              (#\P :pathname)
                              (otherwise :dispatch))))

(defun read-label-reference (stream char parameter)
  (declare (ignore stream char parameter))
  (make-dispatch-token :kind :dispatch))

(defun paired-interpolation-delimiter (char)
  (cdr (assoc char '((#\( . #\)) (#\{ . #\}) (#\< . #\>) (#\[ . #\])))))

(defun read-interpolation-forms (stream open close)
  (read-char stream)
  (let ((start (file-position stream))
        (*children* nil)
        (reader:*readtable* (if (char= close #\))
                                reader:*readtable*
                                (readtable:copy-readtable reader:*readtable*))))
    (unless (char= close #\))
      (readtable:set-syntax-from-char close #\) reader:*readtable* reader:*readtable*))
    (reader:read-delimited-list close stream t)
    (list open start (1- (file-position stream)) (nreverse *children*))))

(defun interpolation-opening (stream)
  (let* ((first (read-char stream))
         (regex-p (char-equal first #\r))
         (open (if regex-p (read-char stream) first))
         (extended-p (char-equal open #\x)))
    (when extended-p
      (setf open (read-char stream)))
    (let ((paired-close (paired-interpolation-delimiter open)))
      (unless (or paired-close (find open "\"'|#/"))
        (error 'syntax-read-error :stream stream :kind :unknown-dispatch))
      (values open paired-close (or regex-p (char= open #\/)) extended-p))))

(defun interpolation-hole-close (stream regex-p)
  (let ((open (peek-char nil stream nil)))
    (when (and open (or (not regex-p) (char= open #\{)))
      (paired-interpolation-delimiter open))))

(defun interpolation-regex-state (state char)
  (case state
    ((nil) nil)
    (:outside
     (if (char= char #\[) :class-start :outside))
    (:class-start
     (if (char= char #\^) :negated-class-start :in-class))
    (:negated-class-start :in-class)
    (:in-class
     (if (char= char #\]) :outside :in-class))))

(defun interpolation-embedded-comment-p (stream close)
  (when (and (char/= close #\#) (eql (peek-char nil stream nil) #\?))
    (read-char stream)
    (cond ((eql (peek-char nil stream nil) #\#) t)
          (t (unread-char #\? stream) nil))))

(defun skip-interpolation-regex-comment (stream close terminator)
  (loop for next = (peek-char nil stream)
        until (or (char= next close) (char= next terminator))
        do (read-char stream)
        finally
           (cond ((char/= next close) (read-char stream))
                 ((char= terminator #\))
                  (read-char stream)
                  (error 'syntax-read-error :stream stream :kind :incomplete-regex-comment
                                                  :form-ended-p (= *depth* 1))))))

(defun read-interpolation (stream char parameter)
  (declare (ignore char parameter))
  (multiple-value-bind (open paired-close regex-p extended-p) (interpolation-opening stream)
    (loop with close = (or paired-close open)
          with depth = 0
          with regex-state = (when regex-p :outside)
          with quote-scopes = nil
          with forms = nil
          for current = (read-char stream)
          do (setf regex-state (interpolation-regex-state regex-state current))
             (when (and paired-close (char= current open))
               (incf depth))
             (cond
               ((char= current close)
                (when (zerop depth)
                  (return (make-dispatch-token :kind :opaque :interpolation (nreverse forms))))
                (decf depth))
               ((char= current #\\)
                (case (read-char stream)
                  (#\c (unless (char= (peek-char nil stream) close)
                         (read-char stream)))
                  (#\Q (push regex-state quote-scopes))
                  (#\E (when quote-scopes (setf regex-state (pop quote-scopes))))))
               ((and (eq regex-state :outside) (null quote-scopes)
                     (char= current #\() (interpolation-embedded-comment-p stream close))
                (skip-interpolation-regex-comment stream close #\)))
               ((and (eq regex-state :outside) (null quote-scopes)
                     extended-p (char= current #\#))
                (skip-interpolation-regex-comment stream close #\Newline))
               ((find current "$@")
                (let ((hole-close (interpolation-hole-close stream regex-p)))
                  (when hole-close
                    (push (read-interpolation-forms stream (peek-char nil stream) hole-close)
                          forms))))))))

(defun unpadded-vector-reader (macro-function)
  (lambda (stream char parameter)
    (let* ((vector (funcall macro-function stream char nil))
           (count (length vector)))
      (when (and parameter
                 (or (< parameter count) (and (plusp parameter) (zerop count))))
        (error 'syntax-read-error :stream stream :kind :vector-length))
      vector)))

(defun pythonic-strings-p ()
  (member :pythonic-string *syntaxes*))

(defun string-reader (standard)
  (lambda (stream char)
    (let ((text (text:source-text (client-source eclector.base:*client*)))
          (start (1- (file-position stream))))
      (multiple-value-bind (end count)
          (when (pythonic-strings-p)
            (trivia:pythonic-string-end text start))
        (cond
          (end
           (file-position stream end)
           (subseq text (+ start count) (- end count)))
          (t
           (when (and (pythonic-strings-p) (trivia:pythonic-string-opening-p text start))
             (pushnew start *unclosed*))
           (funcall standard stream char)))))))

(defun make-readtable ()
  ;; mallet:suppress double-colon-access -- Eclector exposes no public pristine standard readtable
  (let ((table (readtable:copy-readtable eclector.reader::*standard-readtable*)))
    (readtable:set-macro-character table #\; #'read-line-comment)
    (readtable:set-macro-character
     table #\" (string-reader (readtable:get-macro-character table #\")))
    (dolist (char '(#\( #\*))
      (readtable:set-dispatch-macro-character
       table #\# char
       (unpadded-vector-reader (readtable:get-dispatch-macro-character table #\# char))))
    (dolist (entry '((#\+ . read-feature) (#\- . read-feature)
                     (#\. . read-dispatch-operand) (#\S . read-dispatch-operand)
                     (#\P . read-dispatch-operand) (#\A . read-dispatch-operand)
                     (#\= . read-dispatch-operand) (#\# . read-label-reference)
                     (#\? . read-interpolation) (#\| . read-block-comment)))
      (readtable:set-dispatch-macro-character table #\# (car entry)
                                              (symbol-function (cdr entry))))
    table))

(defparameter *syntax-readtable* (make-readtable))

(defun bracket-reader (marker close)
  (lambda (stream char)
    (declare (ignore char))
    (reader:read-delimited-list close stream t)
    (make-dispatch-token :kind :bracket :marker marker)))

(defun make-bracket-readtable ()
  "*SYNTAX-READTABLE* with the curry-compose brackets, each of which splits a token."
  (let ((table (readtable:copy-readtable *syntax-readtable*)))
    (loop for (marker open close) in node:*brackets*
          do (readtable:set-macro-character table open (bracket-reader marker close))
             (readtable:set-syntax-from-char close #\) table table))
    table))

(defparameter *bracket-readtable* (make-bracket-readtable))

(defun brackets-p ()
  (member :curry-compose *syntaxes*))

(defun recovery-interpolation-end (stream start)
  (file-position stream start)
  (handler-case
      (progn (read-interpolation stream #\? nil) (file-position stream))
    (reader-error () nil)
    ;; mallet:suppress double-colon-access -- an interpolation hole can encounter this delimiter
    (eclector.reader::end-of-list () nil)
    (end-of-file () nil)
    (arithmetic-error () nil)))

(defun recovery-list-head (stream start)
  (file-position stream start)
  (let ((*children* nil))
    (handler-case
        (progn (reader:read-preserving-whitespace stream nil nil)
               (let ((head (first *children*)))
                 (when (and head (eq (node:node-kind head) :symbol))
                   head)))
      (reader-error () nil)
      (end-of-file () nil)
      (arithmetic-error () nil))))

(defun recovery-token-delimiter-p (char)
  (or (trivia:whitespace-p char) (find char "()\"';`,")))

(defun recovery-token-end (text start limit)
  (loop with index = start
        while (< index limit)
        for char = (char text index)
        do (cond
             ((recovery-token-delimiter-p char) (return index))
             ((char= char #\|) (setf index (trivia:escaped-text-end text index limit char)))
             ((char= char #\\) (setf index (min limit (+ index 2))))
             (t (incf index)))
        finally (return index)))

(defun recovery-trivia-end (text index limit char dispatch next)
  (cond
    ((trivia:whitespace-p char) (1+ index))
    ((char= char #\;) (trivia:line-comment-end text index))
    ((eql next #\|) (or (trivia:block-comment-end text dispatch limit) limit))))

(defun recovery-object-end (stream text index limit char dispatch next)
  (cond
    ((eql next #\?) (or (recovery-interpolation-end stream (1+ dispatch)) (1+ dispatch)))
    ((eql next #\\) (trivia:character-literal-end text (1+ dispatch) limit))
    ((eql next #\() (values (1+ dispatch) 1))
    (dispatch (1+ dispatch))
    ((char= char #\") (values (or (and (pythonic-strings-p)
                                      (trivia:pythonic-string-end text index limit))
                                 (trivia:escaped-text-end text index limit char))))
    ((char= char #\() (values (1+ index) 1))
    ((char= char #\)) (values (1+ index) -1))
    ((recovery-token-delimiter-p char) (1+ index))
    (t (recovery-token-end text index limit))))

(defun unreadable-form-end (source start failure)
  (let* ((text (text:source-text source))
         (limit (length text))
         (eclector.base:*client* (make-client :source source))
         (*depth* 1)
         (*problems* nil))
    (with-input-from-string (stream text)
      (loop with index = start
            with depth = 0
            with head-p = nil
            with heads = nil
            while (< index limit)
            for char = (char text index)
            for dispatch = (when (char= char #\#) (position-if-not #'digit-char-p text :start (1+ index)))
            for next = (when dispatch (char text dispatch))
            for trivia-end = (recovery-trivia-end text index limit char dispatch next)
            do (when (and (zerop depth) (<= failure index))
                 (return (values index heads)))
               (cond
                 (trivia-end (setf index trivia-end))
                 (t
                  (when (and head-p
                             (if (char= char #\#) (eql next #\:) (not (recovery-token-delimiter-p char))))
                    (let ((head (recovery-list-head stream index)))
                      (when head (push head heads))))
                  (setf head-p (char= char #\())
                  (multiple-value-bind (end depth-change)
                      (recovery-object-end stream text index limit char dispatch next)
                    (setf index end
                          depth (max 0 (+ depth (or depth-change 0)))))))
            finally (return (values limit heads))))))

(defun unreadable-nodes (source start end comments heads)
  (let ((nodes nil)
        (recovery-end end))
    (loop for comment in comments
          while (<= start (node:node-start comment))
          do (when (< (node:node-end comment) end)
               (push (node:make-node :opaque source (node:node-end comment) end) nodes))
             (setf end (node:node-start comment)))
    (when (< start end)
      (push (node:make-node :opaque source start end
                            ;; Names in unread code are split at the brackets too.
                            :marker (when (brackets-p) :brackets)
                            :recovery-end recovery-end :recovery-heads heads) nodes))
    nodes))

(defun conditional-tail-guard (node)
  (when (and node (eq (node:node-kind node) :feature))
    (let ((operand (second (node:node-children node))))
      (when operand (node:node-feature-condition operand)))))

(defun recover-conditional-tail (condition)
  (let ((right (conditional-tail-guard (first *children*)))
        (left (conditional-tail-guard (second *children*))))
    (when (and left right (not (certainly-possible-p (list :and left right))))
      (setf *conditional-tail* (first *children*))
      (reader:recover condition))))

(defun bracket-mismatch-kind (kind stream)
  "The kind of problem to record when KIND is one closing sign met where another was
expected and brackets are read, or NIL.  It is a parenthesis missing or left over when
the brackets of the file match."
  (let ((position (file-position stream)))
    (when (and (brackets-p)
               (plusp position)
               (string= "INVALID-CONTEXT-FOR-RIGHT-PARENTHESIS" (symbol-name kind)))
      (if (char= #\) (char (text:source-text (client-source eclector.base:*client*))
                           (1- position)))
          :stray-parenthesis
          :open-parenthesis))))

(defun read-next (stream client)
  (let ((*form-start* (file-position stream))
        (reader:*readtable* (if (brackets-p) *bracket-readtable* *syntax-readtable*))
        (*children* nil)
        (*depth* 0))
    (flet ((problem (kind &optional comment-start form-ended-p)
             (when (= *form-start* (file-position stream))
               (read-char stream nil))
             (record-problem (or comment-start *form-start*) kind (file-position stream))
             (let ((source (client-source client)))
               (multiple-value-bind (end heads)
                   (if form-ended-p
                       (file-position stream)
                       (unreadable-form-end source *form-start* (file-position stream)))
                 (file-position stream end)
                 (unreadable-nodes source *form-start* end (client-comments client) heads)))))
      (handler-case
          (handler-bind ((reader:multiple-objects-following-consing-dot #'recover-conditional-tail)
                         (reader:numeric-parameter-supplied-but-ignored #'reader:recover))
            (reader:read-preserving-whitespace stream nil nil)
            *children*)
        (syntax-read-error (condition)
          (problem (syntax-read-error-kind condition)
                   (syntax-read-error-comment-start condition)
                   (syntax-read-error-form-ended-p condition)))
        ;; mallet:suppress double-colon-access -- Eclector signals this private delimiter condition
        (eclector.reader::end-of-list () (problem :unmatched-close))
        ;; Before READER-ERROR: Eclector's end-of-input errors are both.
        (end-of-file () (problem :incomplete))
        (reader-error (condition)
          (let* ((kind (type-of condition))
                 (problem-kind (bracket-mismatch-kind kind stream)))
            (problem (or problem-kind kind))))
        (arithmetic-error () (problem :arithmetic-error))))))

(defun sign-position (problems text pythonic-p)
  "The first offset in TEXT showing syntax Mallet does not know, or NIL.
PYTHONIC-P says at which offsets pythonic strings are read."
  (let ((positions (loop for problem in problems
                         unless (member (read-problem-kind problem)
                                        '(:incomplete :unterminated-block-comment :unmatched-close
                                          :missing-feature-operand :invalid-feature-expression
                                          :depth-limit :stray-parenthesis :open-parenthesis))
                           collect (read-problem-at problem)))
        (quotes (trivia:triple-quote-position text pythonic-p)))
    (when quotes (push quotes positions))
    (when positions (reduce #'min positions))))

(defun parenthesis-problem (problem)
  "PROBLEM, a parenthesis inside matching brackets, as the problem it is."
  (case (read-problem-kind problem)
    (:stray-parenthesis
     (setf (read-problem-kind problem) :unmatched-close
           (read-problem-start problem) (1- (read-problem-at problem))))
    (:open-parenthesis
     (setf (read-problem-kind problem) :incomplete)))
  problem)

(defun classify-problems (problems text pythonic-p brackets-p)
  "Set the effect of each of PROBLEMS.  A form or parenthesis left open or unmatched
after unknown syntax may only look broken, so it is code that was not read."
  (let ((sign (sign-position problems text pythonic-p))
        (bracket (and problems (trivia:unmatched-bracket-position
                                text node:*brackets* brackets-p pythonic-p))))
    (unless bracket
      (mapc #'parenthesis-problem problems))
    (when bracket
      (setf sign (if sign (min sign bracket) bracket)))
    (dolist (problem problems problems)
      (setf (read-problem-effect problem)
            (case (read-problem-kind problem)
              (:invalid-feature-expression nil)
              (:depth-limit :error)
              ((:incomplete :unterminated-block-comment) (if sign :unread :error))
              ((:unmatched-close :missing-feature-operand)
               ;; A closing bracket with no opening is itself where the problem starts.
               (if (or (and sign (< sign (read-problem-start problem)))
                       (and bracket (< bracket (read-problem-at problem))))
                   :unread
                   :error))
              (t :unread))))))

(defun readtable-name (node)
  "The name of the readtable that NODE, a top-level form, switches to, or NIL."
  (when (eq :list (node:node-kind node))
    (destructuring-bind (&optional head name &rest more) (node:node-children node)
      (when (and head name (null more)
                 (eq :symbol (node:node-kind head))
                 (string-equal "IN-READTABLE" (node:node-name head))
                 (or (eq :none (node:node-marker head))
                     (string-equal "NAMED-READTABLES" (node:node-prefix head))))
        (case (node:node-kind name)
          (:symbol (node:node-name name))
          (:string (node:node-value name)))))))

(defun syntax-at (changes offset)
  "The IDs of the reader syntaxes in force at OFFSET, given the CHANGES that
READ-SOURCE returns."
  (cdr (find offset changes :key #'car :test #'>=)))

(defun read-source (text &key syntax)
  "Read TEXT and return its tree, its problems and where its reader syntax changes,
as a list of (OFFSET . IDS), latest first.  SYNTAX is the list of IDs of the bundled
reader syntaxes in force from the start of TEXT."
  (check-type text string)
  (check-type syntax list)
  (let* ((source (text:make-source text))
         (client (make-client :source source))
         (eclector.base:*client* client)
         (reader:*readtable* *syntax-readtable*)
         (*package* (find-package "COMMON-LISP"))
         (*read-base* 10)
         (*read-default-float-format* 'single-float)
         (*read-eval* nil)
         (*read-suppress* nil)
         (*feature-condition* nil)
         (*allow-skipped-token* nil)
         (*syntaxes* syntax)
         (*unclosed* nil)
         (changes (list (cons 0 syntax)))
         (nodes nil)
         (*problems* nil))
    (with-input-from-string (stream text)
      (loop while (< (file-position stream) (length text))
            do (dolist (node (read-next stream client))
                 (push node nodes)
                 (let ((name (readtable-name node)))
                   (when name
                     (let ((bundled (car (rassoc name *bundled-syntaxes* :test #'string-equal))))
                       (setf *syntaxes* (if bundled (adjoin bundled syntax) syntax))
                       (push (cons (node:node-end node) *syntaxes*) changes)))))))
    (dolist (start *unclosed*)
      (record-problem start :unterminated-pythonic-string))
    (flet ((in-force (id)
             (lambda (offset)
               (member id (syntax-at changes offset)))))
      (let ((problems (classify-problems (nreverse *problems*) text
                                         (in-force :pythonic-string)
                                         (in-force :curry-compose))))
        (values (node:make-tree source (nreverse nodes) (nreverse (client-comments client)))
                (stable-sort problems #'< :key #'read-problem-start)
                changes)))))
