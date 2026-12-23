(defpackage #:mallet/core/rules/token
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule)
                    (#:walk #:mallet/core/rules/form-walk))
  (:export #:*token-rules*))
(in-package #:mallet/core/rules/token)

(defun tree-nodes (tree)
  (let ((nodes nil))
    (labels ((visit (node)
               (push node nodes)
               (mapc #'visit (rule:node-children node))))
      (visit tree))
    (nreverse nodes)))

(defun symbol-base (text)
  (subseq text (1+ (or (position #\: text :from-end t) -1))))

(defun token-start (node)
  (let ((parent (rule:node-parent node)))
    (if (and (member (rule:node-kind parent) '(:feature :dispatch :read-eval :pathname))
             (eql (rule:node-start node) (rule:node-prefix-end parent)))
        (token-start parent)
        (rule:node-start node))))

(defun first-in-package (events)
  (loop for (token . rest) on events
        when (and (stringp token) (string-equal (symbol-base token) "IN-PACKAGE"))
          return (let ((name (find-if #'stringp rest)))
                   (when name (symbol-base name)))))

(defun parenthesized-vector-p (node source)
  (and (eq :vector (rule:node-kind node))
       (char= #\( (char source (1- (rule:node-prefix-end node))))))

(defun dispatch-event-end (node source)
  (let ((kind (rule:node-kind node))
        (start (rule:node-start node))
        (prefix-end (rule:node-prefix-end node))
        (first-child (first (rule:node-children node))))
    (case kind
      (:function (1- prefix-end))
      (:vector (if (parenthesized-vector-p node source) (1- prefix-end) (rule:node-end node)))
      ((:dispatch :feature :number :pathname :read-eval)
       (cond
         ((and first-child (member (rule:node-kind first-child) '(:symbol :character))
               (= (token-start first-child) start))
          nil)
         (prefix-end prefix-end)
         ((eq kind :dispatch) (rule:node-end node)))))))

(defun package-token-events (tree)
  (let ((source (rule:node-text tree))
        (events nil))
    (labels ((visit (node)
               (let ((end (dispatch-event-end node source)))
                 (when end
                   (push (subseq source (rule:node-start node) end) events)))
               (case (rule:node-kind node)
                 ((:symbol :character)
                  (push (subseq source (token-start node) (rule:node-end node)) events))
                 ((:list :vector)
                  (when (or (eq :list (rule:node-kind node))
                            (parenthesized-vector-p node source))
                    (push :open events)
                    (mapc #'visit (rule:node-children node))
                    (push :close events)))
                 (otherwise (mapc #'visit (rule:node-children node))))))
      (visit tree))
    (nreverse events)))

(defun framework-after-package-p (tokens)
  (loop with depth = 0
        with opened = nil
        with clause = nil
        for token in tokens
        do (case token
             (:open (incf depth) (setf opened t))
             (:close (decf depth) (when (and opened (minusp depth)) (return nil)))
             (otherwise
              (cond
                ((string-equal token ":use") (setf clause :use))
                ((string-equal token ":import-from") (setf clause :import-from))
                ((uiop:string-prefix-p ":" token)
                 (setf clause nil))
                (clause
                 (when (rule:test-framework-p (symbol-base token))
                   (return t))
                 (when (eq clause :import-from) (setf clause nil))))))))

(defun local-test-package-p (events)
  (loop for (token . rest) on events
        thereis (and (stringp token)
                     (member (symbol-base token) '("DEFPACKAGE" "DEFINE-PACKAGE")
                             :test #'string-equal)
                     (framework-after-package-p rest))))

(defun finding (rule start end message)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :start start :end end :message message))

(defun symbol-token-p (node raw)
  (or (eq :symbol (rule:node-kind node))
      (and (eq :opaque (rule:node-kind node))
           (rule:node-feature-condition node)
           (null (rule:node-recovery-text node))
           (not (uiop:string-prefix-p "#?" raw)))))

(defun double-colon-p (raw)
  (loop with bars = nil
        with escaped = nil
        for index from 0 below (length raw)
        for char = (char raw index)
        when (and (not bars) (char= char #\:) (plusp index)
                  (< (1+ index) (length raw))
                  (char= (char raw (1+ index)) #\:)
                  (char/= (char raw (1- index)) #\#))
          return t
        do (cond
             (escaped (setf escaped nil))
             ((char= char #\\) (setf escaped t))
             ((char= char #\|) (setf bars (not bars))))))

(defun double-colon-findings (rule tree nodes)
  (let ((source (rule:node-text tree)))
    (loop for node in nodes
          for raw = (when (member (rule:node-kind node) '(:symbol :opaque))
                      (rule:node-text node))
          when (and raw (symbol-token-p node raw))
            append (let* ((start (token-start node))
                          (end (rule:node-end node))
                          (token (subseq source start end)))
                     (when (and (char/= (char token (1- (length token))) #\\)
                                (double-colon-p token))
                       (list (finding rule start end
                                      (format nil "Avoid internal symbol access via '::': ~A"
                                              token))))))))

(defun double-colon-access (rule tree path index)
  (declare (ignore path))
  (when (or (rule:rule-option rule :include-tests)
            (let* ((events (package-token-events tree))
                   (package (first-in-package events)))
              (not (or (local-test-package-p events)
                       (and package (rule:test-package-p index package))))))
    (double-colon-findings rule tree (tree-nodes tree))))

(defun coalton-nodes (tree)
  "Return a table of the nodes of TREE that are Coalton code: those inside a
COALTON-TOPLEVEL form and outside its (lisp ...) bodies."
  (let ((table (make-hash-table :test #'eq)))
    (labels ((visit (node coalton-p)
               (when coalton-p (setf (gethash node table) t))
               (let* ((children (rule:node-children node))
                      (parts (walk:form-elements node))
                      (head (walk:base-name (first parts)))
                      ;; The return type and variable list hold no floats, so
                      ;; extra reader conditional alternatives there are harmless.
                      (bodies (when (and coalton-p (string-equal head "LISP"))
                                (cdddr children)))
                      (inner-p (or coalton-p
                                   (and (eq :list (rule:node-kind node))
                                        (string-equal head "COALTON-TOPLEVEL")))))
                 (dolist (child children)
                   (visit child (and inner-p (not (member child bodies))))))))
      (visit tree nil))
    table))

(defun bare-float-literal (rule tree path)
  (declare (ignore path))
  (loop with coalton = (coalton-nodes tree)
        for node in (tree-nodes tree)
        unless (gethash node coalton)
        when (and (eq :number (rule:node-kind node))
                  (floatp (rule:node-value node))
                  (= (token-start node) (rule:node-start node))
                  (every (lambda (char) (or (digit-char-p char) (find char "+-.eE")))
                         (rule:node-text node)))
          collect (finding rule (rule:node-start node) (rule:node-end node)
                           "Use explicit float precision (e.g., 1.0f0 or 1.0d0)")))

(defparameter *token-rules*
  (list (rule:make-tree-rule "double-colon-access" :warning :practice nil #'double-colon-access
                             :options '((:include-tests boolean nil)) :project-index t :token-check-p t :lisp-only t)
        (rule:make-tree-rule "bare-float-literal" :info :practice nil #'bare-float-literal
                             :token-check-p t :lisp-only t)))
