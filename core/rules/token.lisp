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
        when (and (not escaped) (not bars) (char= char #\:) (plusp index)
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

(defun package-designator (node)
  (case (and node (rule:node-kind node))
    (:symbol (rule:node-name node))
    (:string (rule:node-value node))))

(defun package-form-p (node name)
  (let ((head (first (rule:node-children node))))
    (and (eq :list (rule:node-kind node))
         head (eq :symbol (rule:node-kind head))
         (equal name (rule:node-name head)))))

(defun cl-package-form-p (form name)
  (and (package-form-p form name)
       (let ((head (first (rule:node-children form))))
         (or (eq :none (rule:node-marker head))
             (member (rule:symbol-prefix head) '("CL" "COMMON-LISP") :test #'equal)))))

(defun plain-package-switches (tree nodes events)
  (let ((switches (remove-if-not (lambda (node) (package-form-p node "IN-PACKAGE")) nodes)))
    (when (and (= (length switches)
                  (count-if (lambda (token)
                              (and (stringp token)
                                   (string-equal (symbol-base token) "IN-PACKAGE")))
                            events))
               (every (lambda (form)
                        (and (eq tree (rule:node-parent form))
                             (cl-package-form-p form "IN-PACKAGE")
                             (= 2 (length (rule:node-children form)))
                             (package-designator (second (rule:node-children form)))))
                      switches))
      switches)))

(defun package-clause-p (clause name)
  (let ((head (first (rule:node-children clause))))
    (and (eq :list (rule:node-kind clause))
         head (eq :symbol (rule:node-kind head))
         (equal name (rule:node-name head))
         (or (eq :keyword (rule:node-marker head))
             (equal "KEYWORD" (rule:symbol-prefix head))))))

(defun package-names (form)
  (cons (package-designator (second (rule:node-children form)))
        (loop for clause in (cddr (rule:node-children form))
              when (package-clause-p clause "NICKNAMES")
                append (mapcar #'package-designator (rest (rule:node-children clause))))))

(defun package-dependencies (clause)
  (cond
    ((package-clause-p clause "USE") (rest (rule:node-children clause)))
    ((or (package-clause-p clause "IMPORT-FROM")
         (package-clause-p clause "SHADOWING-IMPORT-FROM"))
     (list (second (rule:node-children clause))))))

(defun test-package-name-p (name index definitions &optional visited)
  (or (null name)
      (rule:test-framework-p name)
      (rule:test-package-p index name)
      (some (lambda (form)
              (and (not (member form visited))
                   (member name (package-names form) :test #'equal)
                   (or (some (lambda (alias)
                               (or (null alias) (rule:test-package-p index alias)
                                   (rule:test-framework-p alias)))
                             (package-names form))
                       (some (lambda (clause)
                               (or (not (eq :list (rule:node-kind clause)))
                                   (some (lambda (dependency)
                                           (test-package-name-p (package-designator dependency)
                                                                index definitions (cons form visited)))
                                         (package-dependencies clause))))
                             (cddr (rule:node-children form))))))
            definitions)))

(defun non-test-package-p (name tree index definitions)
  (let ((matching (remove-if-not (lambda (form) (member name (package-names form) :test #'equal))
                                 definitions)))
    (and matching
         (every (lambda (form)
                  (and (eq tree (rule:node-parent form))
                       (cl-package-form-p form "DEFPACKAGE")))
                matching)
         (not (test-package-name-p name index definitions)))))

(defun package-at-position (switches position)
  (let ((form (or (find-if (lambda (switch) (<= (rule:node-start switch) position))
                          switches :from-end t)
                  (first switches))))
    (package-designator (second (rule:node-children form)))))

(defun double-colon-access (rule tree path index)
  (declare (ignore path))
  (let ((nodes (tree-nodes tree)))
    (cond
      ((rule:rule-option rule :include-tests)
       (double-colon-findings rule tree nodes))
      (t
       (let* ((events (package-token-events tree))
              (package (first-in-package events)))
         (cond
           ((not (or (local-test-package-p events)
                     (and package (rule:test-package-p index package))))
            (double-colon-findings rule tree nodes))
           (t
            (let ((switches (plain-package-switches tree nodes events))
                  (definitions (remove-if-not (lambda (node)
                                                (or (package-form-p node "DEFPACKAGE")
                                                    (package-form-p node "DEFINE-PACKAGE")))
                                              nodes)))
              (when switches
                (remove-if-not
                 (lambda (diagnostic)
                   (non-test-package-p
                    (package-at-position switches (rule:diagnostic-start diagnostic))
                    tree index definitions))
                 (double-colon-findings rule tree nodes)))))))))))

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
