(defpackage #:mallet/core/analysis/region
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:platform #:mallet/core/source/platform)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:shape #:mallet/core/analysis/shape)
                    (#:feature #:mallet/core/syntax/feature)
                    (#:cl-shapes #:mallet/core/analysis/cl-shapes))
  (:export #:analyze-regions #:node-region #:lisp-head-p
           #:included-feature-operand #:selected-form))
(in-package #:mallet/core/analysis/region)

(defstruct (region (:constructor make-region (dialect certain-p)))
  (dialect :common-lisp :type (member :common-lisp :coalton) :read-only t)
  (certain-p t :type boolean :read-only t))

(defstruct (classification (:constructor make-classification (region class)))
  (region (make-region :common-lisp t) :type region :read-only t)
  (class :form :type (member :form :part :data :unknown) :read-only t))

(defun node-region (analysis node)
  "Return NODE's dialect, certainty, and class from ANALYSIS.
Data takes precedence over reader-conditional ambiguity."
  (check-type analysis hash-table)
  (check-type node node:node)
  (let ((entry (gethash node analysis)))
    (when entry
      (let ((region (classification-region entry)))
        (values (region-dialect region) (region-certain-p region)
                (classification-class entry))))))

(defun coalton-region (resolver head)
  (let ((name (when head (node:node-name head))))
    (when (member name '("COALTON-TOPLEVEL" "COALTON") :test #'equal)
      (let ((answer (resolve:names-symbol-p resolver head '("COALTON") name)))
        (cond
          ((eq answer :yes) (make-region :coalton t))
          ((and (eq (node:node-marker head) :none) (not (eq answer :no)))
           (make-region :coalton nil)))))))

(defun lisp-head-p (resolver head)
  (and head (equal (node:node-name head) "LISP")
       (or (eq (node:node-marker head) :none)
           (eq :yes (resolve:names-symbol-p resolver head '("COALTON") "LISP"))
           (shape:package-prefix-p head "COALTON"))))

(defun active-feature-condition-p (condition)
  (when (consp condition)
    (destructuring-bind (operator &rest operands) condition
      (case operator
        (:feature
         (destructuring-bind (package name) operands
           (or (and (equal package "KEYWORD") (equal name "MALLET"))
               (some (lambda (feature)
                       (and (equal name (symbol-name feature))
                            (let ((home (symbol-package feature)))
                              (and home (equal package (package-name home))))))
                     (platform:source-features)))))
        (:and (every #'active-feature-condition-p operands))
        (:or (some #'active-feature-condition-p operands))
        (:not (not (active-feature-condition-p (first operands))))))))

(defun included-feature-operand (form)
  (let* ((operand (second (node:node-children form)))
         (outer (node:node-feature-condition form))
         (condition (when operand (node:node-feature-condition operand)))
         (guard (if outer (third condition) condition)))
    (when (and guard
               (or (char= #\+ (char (node:node-text form) 1))
                   (not (feature:evaluable-p guard))
                   (active-feature-condition-p guard)))
      operand)))

(defun selected-form (form)
  (if (and form (eq :feature (node:node-kind form)))
      (selected-form (included-feature-operand form))
      form))

(defun reader-data-p (node)
  (case (node:node-kind node)
    ((:vector :read-eval) t)
    (:dispatch
     (let* ((text (node:node-text node))
            (dispatch (position-if-not #'digit-char-p text :start 1)))
       (and dispatch (char-equal (char text dispatch) #\S))))))

(defun role-class (role)
  (case role
    ((:form :data :unknown) role)
    (otherwise :part)))

(defun lint-feature-state (node)
  (when (eq (node:node-kind node) :feature)
    (let* ((feature (first (node:node-children node)))
           (operand (shape:operand-node node))
           (head (when (and operand (eq (node:node-kind operand) :list))
                   (first (node:node-children operand)))))
      (when (or (and feature (equal (node:node-name feature) "MALLET")
                     (member (node:node-marker feature) '(:none :keyword)))
                (and head (member (node:node-name head) '("DECLARE" "DECLAIM") :test #'equal)))
        (if (char= (char (node:node-text node) 1) #\+) :active :inactive)))))

(defun uncertain-feature-p (node)
  (and (eq (node:node-kind node) :feature) (null (lint-feature-state node))))

(defun included-code-p (node)
  "Return true when NODE is a #+ conditional that some set of features includes.
Rules read its operand as code.  A #- operand stays unread."
  (and (uncertain-feature-p node)
       (char= #\+ (char (node:node-text node) 1))
       (let* ((operand (shape:operand-node node))
              (condition (when operand (node:node-feature-condition operand))))
         (and (consp condition) (feature:condition-possible-p condition)))))

(defparameter *position-free-roles* '(:form :cond-clause :key-clause :binding :do-binding)
  "Roles of list elements that do not depend on the number of elements before them.")

(defun role-after-guard (resolver role prefix guard)
  "Return the role of the elements from GUARD on in a list of ROLE that starts
with PREFIX, or :UNKNOWN when it depends on which features are present."
  (let ((head (first prefix)))
    (cond
      ;; A binding has one place after its name, for its value.
      ((and head (member role '(:binding :do-binding))) :form)
      ((and (eq role :form)
            (or (null head)
                (cl-shapes:cl-head-p resolver head "LOOP")
                (cl-shapes:cl-head-p resolver head "DEFGENERIC")
                (and (cl-shapes:cl-head-p resolver head "DEFMETHOD")
                     (not (cl-shapes:method-lambda-list resolver (cddr prefix))))))
       :unknown)
      (t
        ;; Stand GUARD in for more elements than any shape gives a fixed role.
        (let* ((groups (mapcar #'list (append prefix (make-list 8 :initial-element guard))))
               (roles (nthcdr (length prefix)
                              (if (eq role :form)
                                  (cl-shapes:form-roles resolver groups)
                                  (cl-shapes:part-roles resolver role groups)))))
          (if (and (member (first roles) *position-free-roles*)
                   (every (lambda (other) (eq other (first roles))) roles))
              (first roles)
              :unknown))))))

(defun loop-body-roles (resolver prefix rest)
  "Return the roles of REST, the elements of a LOOP from its first reader
conditional on, after PREFIX.  Return NIL unless that conditional stands in a
body and every conditional in REST holds a compound form or nothing."
  (flet ((compound-p (node)
           (let ((operand (shape:operand-node node)))
             (and operand (eq (node:node-kind operand) :list))))
         (conditional-p (node)
           (eq (node:node-kind node) :feature)))
    (let* ((arguments (remove-if #'conditional-p (rest prefix)))
           (word (find :symbol arguments :key #'node:node-kind :from-end t))
           (plain (remove-if #'conditional-p rest)))
      (when (and (every (lambda (node) (or (not (conditional-p node)) (compound-p node))) rest)
                 (if word
                     (member (node:node-name word) '("DO" "DOING" "INITIALLY" "FINALLY")
                             :test #'equal)
                     ;; A simple LOOP holds only compound forms.
                     (every #'compound-p (append arguments plain))))
        (let ((roles (nthcdr (length arguments)
                             (rest (cl-shapes:form-roles
                                    resolver
                                    (mapcar #'list (append (list (first prefix))
                                                           arguments plain)))))))
          (loop for node in rest
                collect (if (conditional-p node) :form (pop roles))))))))

(defun cl-case-family-p (resolver head)
  (let ((name (when head (node:node-name head))))
    (and (member name '("CASE" "CCASE" "ECASE" "TYPECASE" "CTYPECASE" "ETYPECASE")
                 :test #'equal)
         (cl-shapes:cl-head-p resolver head name))))

(defun analyze-regions (tree resolver dialect)
  (check-type tree node:node)
  (check-type dialect (member :common-lisp :coalton))
  (let ((analysis (make-hash-table :test #'eq)))
    (labels ((visit-children (children region role depth &optional quote-depth deferred-p)
               (dolist (child children)
                 (visit child region role depth quote-depth deferred-p)))
             (visit-groups (groups roles region)
               (loop for group in groups
                     for role in roles
                     do (visit (first group) region role 0)))
             (visit-list (children region role depth deferred-p)
               (let ((head (first children)))
                 (cond
                   ((and (member role '(:form :unknown))
                         (eq (region-dialect region) :common-lisp)
                         head (equal (node:node-name head) "QUOTE")
                         (eq :yes (resolve:names-symbol-p resolver head
                                                         '("COMMON-LISP") "QUOTE")))
                    (visit head region role depth nil deferred-p)
                    (visit-children (rest children) region role depth depth deferred-p))
                   ((and (member role '(:form :unknown))
                         (zerop depth)
                         (eq (region-dialect region) :coalton)
                         (lisp-head-p resolver (some #'selected-form children)))
                    (visit-coalton-escape children region role))
                   ((eq role :unknown)
                    (visit-children children region role depth nil deferred-p))
                   (t (visit-code-list children region role depth deferred-p)))))
             (visit-code-list (children region role depth deferred-p)
               (let* ((guard (position-if #'uncertain-feature-p children))
                      (prefix (if guard (subseq children 0 guard) children)))
                 (when (find :feature prefix :key #'node:node-kind)
                   (setf prefix (remove-if (lambda (child)
                                             (when (eq (lint-feature-state child) :inactive)
                                               (visit child region :data depth)
                                               t))
                                           prefix)))
                 (cond
                   ((and (plusp depth)
                         (eq role :form)
                         (eq (region-dialect region) :common-lisp)
                         (cl-shapes:cl-head-p resolver (first prefix) "LOOP"))
                    (let* ((groups (mapcar #'list prefix))
                           (roles (cl-shapes:form-roles resolver groups)))
                      (loop for child in prefix
                            for child-role in roles
                            do (visit child region :form depth
                                      (when (eq child-role :data) depth) deferred-p))))
                   ((plusp depth)
                    (visit-children prefix region (role-class role) depth nil deferred-p))
                   ((not (eq role :form))
                    (let ((groups (mapcar #'list prefix)))
                      (visit-groups groups (cl-shapes:part-roles resolver role groups) region)))
                   ((or (eq (region-dialect region) :common-lisp)
                        (cl-case-family-p resolver (first prefix)))
                    (let ((groups (mapcar #'list prefix)))
                      (visit-groups groups (cl-shapes:form-roles resolver groups) region)))
                   (t (visit-children prefix region :form 0)))
                 (when guard
                   (let* ((rest (nthcdr guard children))
                          (loop-roles
                            (when (and (zerop depth)
                                       (eq role :form)
                                       (eq (region-dialect region) :common-lisp)
                                       (cl-shapes:cl-head-p resolver (first prefix) "LOOP"))
                              (loop-body-roles resolver prefix rest)))
                          (guard-role
                            (unless loop-roles
                              (cond
                                ((plusp depth)
                                 (if (cl-shapes:cl-head-p resolver (first prefix) "LOOP")
                                     :unknown
                                     (role-class role)))
                                ((and (eq (region-dialect region) :coalton)
                                      (not (cl-case-family-p resolver (first prefix))))
                                 (if prefix :form :unknown))
                                (t (role-after-guard resolver role prefix (nth guard children)))))))
                     (dolist (child rest)
                       (visit child region (if loop-roles (pop loop-roles) guard-role)
                              depth nil deferred-p))))))
             (visit-coalton-escape (children region role)
               (let ((body-region (make-region :common-lisp t))
                     (position 0))
                 (dolist (child children)
                   (cond
                     ((null (selected-form child)) (visit child region :data 0))
                     (t
                      (case position
                        (0 (visit child region :form 0))
                        ((1 2) (visit child region :part 0))
                        (otherwise (visit child body-region role 0)))
                      (incf position))))))
             (visit (node region role depth &optional quote-depth deferred-p)
               (let* ((kind (node:node-kind node))
                      (children (node:node-children node))
                      (feature-state (when (eq kind :feature) (lint-feature-state node)))
                      (data-p (or (eq role :data) (eq feature-state :inactive) (reader-data-p node)))
                      (unread-p (and (eq kind :feature) (null feature-state)
                                     (not (included-code-p node))))
                      (escape-p (and (plusp depth) (member kind '(:unquote :unquote-splicing))))
                      (deferred-p (if escape-p (< 1 depth) deferred-p))
                      (quote-depth (unless (and escape-p (eql depth quote-depth)) quote-depth))
                      (child-role (cond
                                    (data-p :data)
                                    ((or (eq role :unknown) unread-p) :unknown)
                                    (escape-p :form)
                                    (t (role-class role))))
                      (class (if (or quote-depth deferred-p) :data child-role))
                      (region (or (when (and (eq class :form) (zerop depth) (eq kind :list))
                                    (coalton-region resolver (first children)))
                                  region)))
                 (setf (gethash node analysis) (make-classification region class))
                 (cond
                   ((eq kind :feature)
                    (when (first children)
                      (visit (first children) region :data 0))
                    (visit-children (rest children) region
                                    ;; An operand stands where its conditional stands,
                                    ;; so it keeps the role of that position.
                                    (cond (data-p :data)
                                          (unread-p :unknown)
                                          (t role))
                                    depth quote-depth deferred-p))
                   (data-p (visit-children children region :data depth))
                   (quote-depth
                    (visit-children children region role
                                    (cond
                                      (escape-p (1- depth))
                                      ((eq kind :backquote) (1+ depth))
                                      (t depth))
                                    quote-depth deferred-p))
                   ((eq kind :list) (visit-list children region role depth deferred-p))
                   ;; Arguments of a call.  A name among them is read as after #'.
                   ;; A clause of ‹› is not a call, and its elements are forms.
                   ((member kind '(:bracket :clause))
                    (let ((name (and (eq kind :bracket) (node:unchecked-name-operand node))))
                      (dolist (child children)
                        (visit child region
                               (cond
                                 ((eq child-role :unknown) :unknown)
                                 ((eq child name) :part)
                                 (t :form))
                               depth nil deferred-p))))
                   ((and (eq kind :opaque) (eq class :form))
                    (node:map-interpolation-forms
                     (lambda (delimiter start end forms)
                       (declare (ignore delimiter start end))
                       (visit-children forms region :form 0))
                     node))
                   (escape-p (visit-children children region child-role (1- depth) nil deferred-p))
                   ((eq kind :quote) (visit-children children region child-role depth depth deferred-p))
                   ((eq kind :backquote)
                    (visit-children children region (if (eq child-role :unknown) :unknown :form)
                                    (1+ depth) nil deferred-p))
                   (t (visit-children children region child-role depth nil deferred-p))))))
      (visit tree (make-region dialect t) :form 0)
      (dolist (comment (node:tree-comments tree))
        (setf (gethash comment analysis) (gethash (node:node-parent comment) analysis))))
    analysis))
