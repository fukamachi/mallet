(defpackage #:mallet/core/analysis/symbol-resolve
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:make-resolver #:names-symbol-p #:common-lisp-external-names #:symbol-prefix
           #:coalton-common-lisp-export-p #:canonical-package-name))
(in-package #:mallet/core/analysis/symbol-resolve)

(defparameter *common-lisp-externals*
  (let ((names (make-hash-table :test #'equal)))
    (do-external-symbols (symbol "COMMON-LISP" names)
      (setf (gethash (symbol-name symbol) names) t))))

(defun common-lisp-external-names ()
  (sort (loop for name being the hash-keys of *common-lisp-externals*
              collect (copy-seq name))
        #'string<))

;; COMMON-LISP names exported in Coalton's src/package.lisp (Quicklisp 2026-01-01).
(defun coalton-common-lisp-export-p (name)
  (member name '("=" "AND" "ASSERT" "BIT" "BOOLEAN" "BREAK" "CATCH" "CHAR" "COND" "CONS"
                 "CONTINUE" "DECLARE" "DEFMACRO" "DEFPACKAGE" "DO" "DOUBLE-FLOAT" "IF"
                 "IN-PACKAGE" "INLINE" "INTEGER" "LET" "LIST" "LOOP" "MAKE-LIST" "NIL" "OR"
                 "PROGN" "RETURN" "SINGLE-FLOAT" "SOME" "STRING" "THE" "THROW" "TYPE-OF"
                 "UNLESS" "WHEN")
          :test #'equal))

(defstruct package-definition
  (options nil :type list)
  (uncertain-p nil :type boolean)
  (uiop-p nil :type boolean))

(defstruct (resolver (:constructor %make-resolver (default-package definitions nicknames switches mutation)))
  (default-package "" :type string :read-only t)
  (definitions (make-hash-table :test #'equal) :type hash-table :read-only t)
  (nicknames (make-hash-table :test #'equal) :type hash-table :read-only t)
  (switches nil :type list :read-only t)
  (mutation nil :type (or null (integer 0)) :read-only t))

(defun common-lisp-p (name)
  (member name '("COMMON-LISP" "CL") :test #'equal))

(defun canonical-package-name (name)
  (check-type name string)
  (cond
    ((common-lisp-p name) "COMMON-LISP")
    ((uiop:string-prefix-p "ASDF/" name) "ASDF")
    ((uiop:string-prefix-p "UIOP/" name) "UIOP")
    (t name)))

(defun normalize-prefix (prefix)
  (with-output-to-string (output)
    (loop with quoted = nil
          for index below (length prefix)
          for char = (char prefix index)
          do (case char
               (#\\ (write-char (char prefix (incf index)) output))
               (#\| (setf quoted (not quoted)))
               (otherwise (write-char (if quoted char (char-upcase char)) output))))))

(defun symbol-prefix (node)
  (let ((prefix (node:node-prefix node)))
    (when prefix (normalize-prefix prefix))))

(defun operand (node)
  (if (and node (eq (node:node-kind node) :feature))
      (operand (second (node:node-children node)))
      node))

(defun guarded-p (node)
  (and node (or (eq (node:node-kind node) :feature)
                (node:node-feature-condition node))))

(defun designator (node)
  (when node
    (case (node:node-kind node)
      (:symbol (node:node-name node))
      (:string (node:node-value node)))))

(defun option-parts (option)
  (when (and option (eq (node:node-kind option) :list))
    (node:node-children option)))

(defun option-name (head)
  (when (and head (eq (node:node-kind head) :symbol)
             (or (eq (node:node-marker head) :keyword)
                 (equal (symbol-prefix head) "KEYWORD")))
    (node:node-name head)))

(defun operator-name (head)
  (when (and head (eq (node:node-kind head) :symbol)
             (member (node:node-marker head) '(:none :external :internal)))
    (node:node-name head)))

(defun record-definition (definitions nicknames args uiop-p uncertain-p)
  (let* ((name-node (first args))
         (name (designator (operand name-node)))
         (options (rest args)))
    (when name
      (push (make-package-definition
             :options options :uiop-p uiop-p
             :uncertain-p (not (null (or (guarded-p name-node) uncertain-p))))
            (gethash name definitions))
      (dolist (option options)
        (let* ((parts (option-parts (operand option)))
               (head (first parts)))
          (when (equal (option-name (operand head)) "NICKNAMES")
            (dolist (entry (rest parts))
              (let ((nickname (designator (operand entry))))
                (when nickname
                  (pushnew (unless (or (guarded-p option) (guarded-p head) (guarded-p entry))
                             name)
                           (gethash nickname nicknames) :test #'equal))))))))))

(defun package-definitions (name definitions nicknames)
  (let ((aliases (gethash name nicknames))
        (direct (gethash name definitions)))
    (cond
      ((null aliases) (values direct nil))
      ((or (rest aliases) (null (first aliases))
           (and direct (not (equal name (first aliases)))))
       (values nil t))
      (t (values (gethash (first aliases) definitions) nil)))))

(defun current-package (resolver offset)
  (let ((switch (find-if (lambda (entry) (<= (car entry) offset))
                         (resolver-switches resolver))))
    (if switch (cdr switch) (resolver-default-package resolver))))

(defun target-package-p (package targets)
  (and package
       (member (canonical-package-name package) targets
               :key #'canonical-package-name :test #'equal)))

(defun local-prefix-package (prefix definition)
  (let ((matches nil))
    (dolist (option (package-definition-options definition))
      (let* ((parts (option-parts (operand option)))
             (head (first parts)))
        (when (equal (option-name (operand head)) "LOCAL-NICKNAMES")
          (dolist (entry (rest parts))
            (let* ((pair (option-parts (operand entry)))
                   (nickname (first pair))
                   (target (second pair))
                   (name (designator (operand nickname))))
              (when (or (null name) (equal prefix name))
                (push (unless (or (guarded-p option) (guarded-p head) (guarded-p entry)
                                  (guarded-p nickname) (guarded-p target) (cddr pair))
                        (designator (operand target)))
                      matches)))))))
    (cond
      ((null matches) prefix)
      ((and (null (rest matches)) (first matches)) (first matches)))))

(defun qualified-answer (prefix targets name)
  (if (and (target-package-p prefix targets)
           (or (not (common-lisp-p prefix)) (gethash name *common-lisp-externals*)))
      :yes
      :unknown))

(defun inherited-answer (uses targets name)
  (let ((standard-p (gethash name *common-lisp-externals*)))
    (cond
      ((null uses) (if (some #'common-lisp-p targets) :no :unknown))
      ((some (lambda (package)
               (and (target-package-p package targets)
                    (cond
                      ((common-lisp-p package) standard-p)
                      ((not standard-p) t)
                      ((equal package "COALTON") (coalton-common-lisp-export-p name)))))
             uses)
       :yes)
      (t :unknown))))

(defun undecided-entry-p (entry)
  (or (guarded-p entry) (null (designator entry))))

(defun unqualified-option (option name)
  (let* ((parts (option-parts (operand option)))
         (head (first parts))
         (kind (option-name (operand head)))
         (entries (rest parts))
         (effect (cond
                   ((equal kind "USE") :use)
                   ((equal kind "SHADOW") :shadow)
                   ((member kind '("IMPORT-FROM" "SHADOWING-IMPORT-FROM") :test #'equal)
                    :import)
                   ((or (null kind)
                        (member kind '("MIX" "REEXPORT" "USE-REEXPORT" "MIX-REEXPORT" "RECYCLE")
                                :test #'equal))
                    :unsupported)))
         (relevant (case effect
                     ((:shadow :import)
                      (remove-if (lambda (entry)
                                   (let ((candidate (designator (operand entry))))
                                     (and candidate (not (equal candidate name)))))
                                 (if (eq effect :import) (rest entries) entries))))))
    (cond
      ((eq effect :use)
       (cond
         ((some (lambda (entry) (null (designator (operand entry)))) entries)
          (values :unknown :use))
         ((or (guarded-p option) (guarded-p head))
          (values :use nil t))
         (t
          (values :use (mapcar #'designator (remove-if #'guarded-p entries))
                  (some #'guarded-p entries)))))
      ((and (member effect '(:shadow :import)) (null relevant)) nil)
      ((and (member effect '(:shadow :import))
            (or (guarded-p option) (guarded-p head) (some #'undecided-entry-p relevant)
                (and (eq effect :import) (undecided-entry-p (first entries)))))
       (values :unknown effect))
      (t (values effect (mapcar #'designator entries))))))

(defun imported-answer (imports targets name)
  (if (every (lambda (package)
               (and (target-package-p package targets)
                    (or (not (common-lisp-p package)) (gethash name *common-lisp-externals*))))
             imports)
      :yes
      :unknown))

(defun unqualified-answer (definition current targets name)
  (unless definition
    (return-from unqualified-answer
      (inherited-answer (if (equal current "ASDF-USER") '("CL" "ASDF" "UIOP") '("CL"))
                        targets name)))
  (let ((uses nil)
        (explicit-use-p nil)
        (guarded-use-p nil)
        (shadowed-p nil)
        (imports nil))
    (dolist (option (package-definition-options definition))
      (multiple-value-bind (effect entries guarded-p) (unqualified-option option name)
        (case effect
          (:use
           (setf explicit-use-p t)
           (when guarded-p (setf guarded-use-p t))
           (dolist (entry entries) (push entry uses)))
          (:shadow (setf shadowed-p t))
          (:import (push (first entries) imports))
          ((:unknown :unsupported) (return-from unqualified-answer :unknown)))))
    (cond
      ((and imports shadowed-p) :unknown)
      (imports (imported-answer imports targets name))
      (shadowed-p :no)
      (explicit-use-p
       (let ((answer (inherited-answer uses targets name)))
         (if (and guarded-use-p (eq answer :no)) :unknown answer)))
      ((package-definition-uiop-p definition) (inherited-answer '("CL") targets name))
      (t :unknown))))

(defun contextual-package-name (name definitions ambiguous-p)
  (unless ambiguous-p
    (let ((target name)
          (targets nil))
      (dolist (definition definitions)
        (setf target (if definition (local-prefix-package name definition) name))
        (pushnew target targets :test #'equal)
        (when (and definition (package-definition-uncertain-p definition))
          (pushnew name targets :test #'equal)))
      (when (null (rest targets)) target))))

(defun unqualified-operator (name definition)
  (let ((answer (if (equal name "DEFINE-PACKAGE") :unknown :yes)))
    (when definition
      (dolist (option (package-definition-options definition))
        (multiple-value-bind (effect entries) (unqualified-option option name)
          (case effect
            (:shadow (setf answer :no))
            (:import
             (unless (and (not (equal name "DEFINE-PACKAGE")) (common-lisp-p (first entries)))
               (return-from unqualified-operator :unknown)))
            (:unknown
             (unless (eq entries :use)
               (return-from unqualified-operator :unknown)))))))
    answer))

(defun package-operator (head name definitions ambiguous-p)
  (let ((prefix (symbol-prefix head)))
    (cond
      (prefix
       (let ((package (contextual-package-name prefix definitions ambiguous-p)))
         (cond
           ((null package) :unknown)
           ((if (equal name "DEFINE-PACKAGE")
                (member package '("UIOP" "UIOP/PACKAGE" "UIOP/DRIVER") :test #'equal)
                (common-lisp-p package))
            :yes)
           (t :foreign))))
      (ambiguous-p :unknown)
      (t
       (let* ((fallback (if (equal name "DEFINE-PACKAGE") :unknown :yes))
              (answer (if definitions (unqualified-operator name (first definitions)) fallback)))
         (if (every (lambda (definition)
                      (and (eq answer (unqualified-operator name definition))
                           (or (null definition) (not (package-definition-uncertain-p definition))
                               (eq answer fallback))))
                    definitions)
             answer
             :unknown))))))

(defun operator-context (current definitions nicknames)
  (if current
      (package-definitions current definitions nicknames)
      (values (cons nil (loop for records being the hash-values of definitions append (copy-list records)))
              nil)))

(defun make-resolver (tree default-package)
  (check-type tree node:node)
  (check-type default-package string)
  (let ((definitions (make-hash-table :test #'equal))
        (nicknames (make-hash-table :test #'equal))
        (switches nil)
        (mutation nil))
    (labels ((visit (form &optional uncertain-p)
               (case (node:node-kind form)
                 (:feature
                  (let ((body (operand form)))
                    (when body (visit body uncertain-p))))
                 (:list
                  (destructuring-bind (&optional operator &rest args) (node:node-children form)
                    (let* ((head (operand operator))
                           (name (operator-name head)))
                      (when (member name '("IN-PACKAGE" "DEFPACKAGE" "DEFINE-PACKAGE" "SHADOW"
                                           "SHADOWING-IMPORT" "IMPORT" "UNINTERN" "USE-PACKAGE"
                                           "UNUSE-PACKAGE" "PROGN" "EVAL-WHEN") :test #'equal)
                        (visit-operator form operator head name args uncertain-p)))))))
             (visit-operator (form operator head name args uncertain-p)
               (multiple-value-bind (visible ambiguous-p)
                   (operator-context (if switches (cdar switches) default-package) definitions nicknames)
                 (let* ((answer (package-operator head name visible ambiguous-p))
                        (uncertain (or uncertain-p (guarded-p form) (guarded-p operator)
                                       (member answer '(:unknown :foreign)))))
                   (unless (eq answer :no)
                     (cond
                       ((equal name "IN-PACKAGE")
                        (let ((target (designator (first args))))
                          (push (cons (node:node-end form)
                                      (when (and target (null (rest args))
                                                 (not (or uncertain (guarded-p (first args)))))
                                        (contextual-package-name target visible ambiguous-p)))
                                switches)))
                       ((member name '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal)
                        (unless (eq answer :foreign)
                          (record-definition definitions nicknames args
                                             (equal name "DEFINE-PACKAGE") uncertain)))
                       ((member name '("PROGN" "EVAL-WHEN") :test #'equal)
                        (dolist (child (if (equal name "PROGN") args (rest args)))
                          (visit child uncertain)))
                       (t (unless mutation (setf mutation (node:node-end form))))))))))
      (mapc #'visit (node:node-children tree)))
    (%make-resolver default-package definitions nicknames switches mutation)))

(defun names-symbol-p (resolver node package-names name)
  (check-type resolver resolver)
  (check-type node node:node)
  (check-type package-names list)
  (check-type name string)
  (cond
    ((not (eq (node:node-kind node) :symbol)) :unknown)
    ((or (not (equal (node:node-name node) name))
         (member (node:node-marker node) '(:keyword :uninterned)))
     :no)
    (t
     (let* ((offset (node:node-start node))
            (current (current-package resolver offset))
            (raw-prefix (symbol-prefix node))
            (mutation (resolver-mutation resolver)))
       (multiple-value-bind (definitions ambiguous-p)
           (package-definitions current (resolver-definitions resolver) (resolver-nicknames resolver))
         (let ((definition (first definitions)))
           (cond
             ((or (null current) ambiguous-p (rest definitions)
                  (and definition (package-definition-uncertain-p definition)))
              :unknown)
             (t
              (let ((prefix (if (and raw-prefix definition)
                                (local-prefix-package raw-prefix definition)
                                raw-prefix)))
                (cond
                  ((equal prefix "KEYWORD") :no)
                  ((and mutation (<= mutation offset)) :unknown)
                  (raw-prefix (qualified-answer prefix package-names name))
                  (t (unqualified-answer definition current package-names name))))))))))))
