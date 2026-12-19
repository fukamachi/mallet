(defpackage #:mallet/core/syntax/reader
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:reader #:eclector.reader)
                    (#:readtable #:eclector.readtable))
  (:export #:read-source #:read-problem-start #:read-problem-kind))
(in-package #:mallet/core/syntax/reader)

(defstruct client source (comments nil :type list))
(defstruct read-problem start kind)
(defstruct dispatch-token kind interpolation)

(defvar *depth*)
(defvar *children*)
(defvar *form-start*)
(defvar *node-start*)
(defvar *problems*)
(defvar *feature-condition*)
(defvar *allow-skipped-token*)
(defvar *conditional-tail*)

(defconstant +max-depth+ 128)

(define-condition syntax-read-error (reader-error)
  ((kind :initarg :kind :reader syntax-read-error-kind)
   (comment-start :initarg :comment-start :initform nil :reader syntax-read-error-comment-start)))

(defmethod reader:interpret-symbol ((client client) stream package name internp)
  (declare (ignore stream internp))
  (feature:make-symbol-token package name))

(defmethod reader:interpret-token :around ((client client) stream token escape-ranges)
  (declare (ignore stream token escape-ranges))
  (if *allow-skipped-token*
      (handler-case (call-next-method)
        (reader-error ()
          (make-dispatch-token :kind :opaque)))
      (call-next-method)))

(defmethod reader:find-character ((client client) (designator string))
  (or (call-next-method)
      (name-char designator)))

(defun raw-package-marker (text start end)
  (loop with escaped = nil
        for index from start below end
        for char = (char text index)
        do (case char
             (#\\ (incf index))
             (#\| (setf escaped (not escaped)))
             (#\: (unless escaped (return index))))))

(defun symbol-node (source text start end token)
  (let* ((uninterned (and (< (1+ start) end)
                          (char= (char text start) #\#)
                          (char= (char text (1+ start)) #\:)))
         (colon (unless uninterned (raw-package-marker text start end)))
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
                ((char= (char text (1+ start)) #\') :function)
                (t :dispatch)))
         (t :opaque)))))

(defun expression-node (source text start end value children)
  (cond
    ((typep value 'feature:symbol-token) (symbol-node source text start end value))
    ((and (= end (1+ start)) (char= (char text start) #\.)) nil)
    (t (node:make-node (expression-kind value text start) source start end
                       :children children :feature-condition *feature-condition*
                       :interpolation (when (dispatch-token-p value)
                                        (dispatch-token-interpolation value))
                       :value (when (typep value '(or string number character)) value)))))

(defmethod reader:read-maybe-nothing :around ((client client) stream eof-error-p eof-value)
  (declare (ignore eof-error-p eof-value))
  (let ((start (file-position stream))
        (source (client-source client)))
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
        (let ((node (expression-node source (text:source-text source)
                                     start (file-position stream) value children)))
          (when node (push node *children*))))
      (values value status))))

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
  (declare (ignore char))
  (when parameter
    (error 'syntax-read-error :stream stream :kind :block-comment-parameter))
  (let* ((client eclector.base:*client*)
         (text (text:source-text (client-source client)))
         (start (- (file-position stream) 2))
         (end (trivia:block-comment-end text start (length text))))
    (file-position stream (or end (length text)))
    (record-comment client start (file-position stream) :block)
    (unless end
      (error 'syntax-read-error :stream stream :kind :unterminated-block-comment
                               :comment-start start))
    (values)))

(defun record-problem (start kind)
  (push (make-read-problem :start start :kind kind) *problems*))

(defun read-feature (stream char parameter)
  (declare (ignore parameter))
  (handler-case
      (let ((condition (feature:expression-condition (reader:read stream t nil t))))
        (unless condition
          (record-problem *node-start* :invalid-feature-expression))
        (let* ((negative-p (char= char #\-))
               (*feature-condition* (feature:guard-condition *feature-condition* condition negative-p))
               (*allow-skipped-token*
                 (or *allow-skipped-token*
                     (and condition
                          (or negative-p (not (feature:condition-possible-p *feature-condition*)))))))
          (reader:read stream t nil t))
        (make-dispatch-token :kind :feature))
    ;; mallet:suppress double-colon-access -- Eclector signals this private delimiter condition
    (eclector.reader::end-of-list ()
      (unread-char #\) stream)
      (record-problem *node-start* :missing-feature-operand)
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
                  (error 'syntax-read-error :stream stream :kind :incomplete-regex-comment)))))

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

(defun make-readtable ()
  ;; mallet:suppress double-colon-access -- Eclector exposes no public pristine standard readtable
  (let ((table (readtable:copy-readtable eclector.reader::*standard-readtable*)))
    (readtable:set-macro-character table #\; #'read-line-comment)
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

(defun unreadable-nodes (source start end comments)
  (let ((nodes nil))
    (loop for comment in comments
          while (<= start (node:node-start comment))
          do (when (< (node:node-end comment) end)
               (push (node:make-node :opaque source (node:node-end comment) end) nodes))
             (setf end (node:node-start comment)))
    (when (< start end)
      (push (node:make-node :opaque source start end) nodes))
    nodes))

(defun conditional-tail-guard (node)
  (when (and node (eq (node:node-kind node) :feature))
    (let ((operand (second (node:node-children node))))
      (when operand (node:node-feature-condition operand)))))

(defun recover-conditional-tail (condition)
  (let ((right (conditional-tail-guard (first *children*)))
        (left (conditional-tail-guard (second *children*))))
    (when (and left right (not (feature:condition-possible-p (list :and left right))))
      (setf *conditional-tail* (first *children*))
      (reader:recover condition))))

(defun read-next (stream client)
  (let ((*form-start* (file-position stream))
        (*children* nil)
        (*depth* 0))
    (flet ((problem (kind &optional comment-start)
             (when (= *form-start* (file-position stream))
               (read-char stream nil))
             (record-problem (or comment-start *form-start*) kind)
             (unreadable-nodes (client-source client) *form-start*
                               (file-position stream) (client-comments client))))
      (handler-case
          (handler-bind ((reader:multiple-objects-following-consing-dot #'recover-conditional-tail))
            (reader:read-preserving-whitespace stream nil nil)
            *children*)
        (syntax-read-error (condition)
          (problem (syntax-read-error-kind condition) (syntax-read-error-comment-start condition)))
        ;; mallet:suppress double-colon-access -- Eclector signals this private delimiter condition
        (eclector.reader::end-of-list () (problem :unmatched-close))
        (reader-error (condition) (problem (type-of condition)))
        (end-of-file () (problem :end-of-file))
        (arithmetic-error () (problem :arithmetic-error))))))

(defun read-source (text)
  (check-type text string)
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
         (nodes nil)
         (*problems* nil))
    (with-input-from-string (stream text)
      (loop while (< (file-position stream) (length text))
            do (dolist (node (read-next stream client))
                 (push node nodes))))
    (values (node:make-tree source (nreverse nodes) (nreverse (client-comments client)))
            (stable-sort (nreverse *problems*) #'< :key #'read-problem-start))))
