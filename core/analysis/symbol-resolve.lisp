(defpackage #:mallet/core/analysis/symbol-resolve
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node))
  (:export #:make-resolver #:names-symbol-p #:common-lisp-external-names #:symbol-prefix
           #:coalton-common-lisp-export-p #:canonical-package-name
           #:operator-package #:share-package-context))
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

(defun package-option-effect (kind uiop-cl-inheritance-p layout-p)
  (cond
    ((equal kind "USE") :use)
    ((equal kind "SHADOW") :shadow)
    ((member kind '("IMPORT-FROM" "SHADOWING-IMPORT-FROM") :test #'equal) :import)
    ((null kind) :unsupported)
    ((member kind '("MIX" "REEXPORT" "USE-REEXPORT" "MIX-REEXPORT" "RECYCLE") :test #'equal)
     (cond
       ((not uiop-cl-inheritance-p) :unsupported)
       ((equal kind "USE-REEXPORT") :use)
       ((equal kind "MIX") :mix)
       ((equal kind "MIX-REEXPORT") :mix-reexport)
       ((and layout-p (equal kind "REEXPORT")) :reexport)))))

(defun unqualified-option (option name &optional uiop-cl-inheritance-p layout-p)
  (let* ((parts (option-parts (operand option)))
         (head (first parts))
         (kind (option-name (operand head)))
         (entries (rest parts))
         (effect (package-option-effect kind uiop-cl-inheritance-p layout-p))
         (relevant (case effect
                     ((:shadow :import)
                      (remove-if (lambda (entry)
                                   (let ((candidate (designator (operand entry))))
                                     (and candidate (not (equal candidate name)))))
                                 (if (eq effect :import) (rest entries) entries))))))
    (cond
      ((and layout-p (member effect '(:use :mix :mix-reexport :reexport)))
       (if (or (guarded-p option) (guarded-p head) (some #'undecided-entry-p entries))
           (values effect nil t)
           (values effect (mapcar #'designator entries))))
      ((member effect '(:use :mix :mix-reexport))
       (cond
         ((some (lambda (entry) (null (designator (operand entry)))) entries)
          (values :unknown effect))
         ((or (guarded-p option) (guarded-p head))
          (values effect nil t))
         (t
          (values effect (mapcar #'designator (remove-if #'guarded-p entries))
                  (if (eq effect :use)
                      (some #'guarded-p entries)
                      (guarded-p (first entries)))))))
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

(defun package-inheritance-answer (uses first-mixed-package default-use-p guarded-use-p targets name)
  (cond
    ;; UIOP/PACKAGE:ENSURE-PACKAGE processes mix via ENSURE-MIX before ordinary uses.
    ;; The first mixed exporter can shadow even a symbol explicitly inherited from CL.
    ((common-lisp-p first-mixed-package)
     (inherited-answer (list first-mixed-package) targets name))
    (first-mixed-package :unknown)
    (t
     (let ((answer (inherited-answer (if default-use-p '("CL") uses) targets name)))
       (if (and guarded-use-p (eq answer :no)) :unknown answer)))))

(defun unqualified-answer (definition current targets name uiop-cl-inheritance-p)
  (unless definition
    (return-from unqualified-answer
      (inherited-answer (if (equal current "ASDF-USER") '("CL" "ASDF" "UIOP") '("CL"))
                        targets name)))
  (let ((uses nil)
        (explicit-use-p nil)
        (guarded-use-p nil)
        (first-mixed-package nil)
        (shadowed-p nil)
        (imports nil))
    (dolist (option (package-definition-options definition))
      (multiple-value-bind (effect entries guarded-p)
          (unqualified-option option name
                              (and uiop-cl-inheritance-p (package-definition-uiop-p definition)))
        (case effect
          (:use
           (setf explicit-use-p t)
           (when guarded-p (setf guarded-use-p t))
           (dolist (entry entries) (push entry uses)))
          ((:mix :mix-reexport)
           (when (eq effect :mix-reexport) (setf explicit-use-p t))
           (unless first-mixed-package
             (setf first-mixed-package (if guarded-p :unknown (first entries)))))
          (:shadow (setf shadowed-p t))
          (:import (push (first entries) imports))
          ((:unknown :unsupported) (return-from unqualified-answer :unknown)))))
    (cond
      ((and imports shadowed-p) :unknown)
      (imports (imported-answer imports targets name))
      (shadowed-p :no)
      ((or first-mixed-package explicit-use-p (package-definition-uiop-p definition))
       (package-inheritance-answer uses first-mixed-package (not explicit-use-p) guarded-use-p
                                   targets name))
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

(defun names-symbol-p (resolver node package-names name &key uiop-cl-inheritance-p)
  "Resolve a source symbol. UIOP CL inheritance is opt-in for standard CL names."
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
                  (t (unqualified-answer definition current package-names name
                                         (and uiop-cl-inheritance-p
                                              (gethash name *common-lisp-externals*)
                                              (equal package-names '("COMMON-LISP")))))))))))))))

(defun share-package-context (resolvers)
  (let ((definitions (make-hash-table :test #'equal))
        (nicknames (make-hash-table :test #'equal)))
    (dolist (resolver resolvers)
      (maphash (lambda (name records)
                 (setf (gethash name definitions)
                       (append records (gethash name definitions))))
               (resolver-definitions resolver))
      (maphash (lambda (name targets)
                 (setf (gethash name nicknames)
                       (union targets (gethash name nicknames) :test #'equal)))
               (resolver-nicknames resolver)))
    (mapcar (lambda (resolver)
              (%make-resolver (resolver-default-package resolver) definitions nicknames
                              (resolver-switches resolver) (resolver-mutation resolver)))
            resolvers)))

(defun package-identity (resolver name)
  (when name
    (let ((aliases (gethash name (resolver-nicknames resolver))))
      (cond
        ((null aliases) (canonical-package-name name))
        ((and (null (rest aliases))
              (first aliases)
              (not (gethash name (resolver-definitions resolver))))
         (canonical-package-name (first aliases)))))))

(defun source-export-p (resolver package name known-exporters &optional visited)
  (let* ((definitions (gethash package (resolver-definitions resolver)))
         (definition (first definitions))
         (exported-p (not (null (member package known-exporters :test #'equal)))))
    (cond
      ((or (null package) (member package visited :test #'equal) (rest definitions)
           (and definition (package-definition-uncertain-p definition)))
       :unknown)
      ((common-lisp-p package) (gethash name *common-lisp-externals*))
      (t
       (dolist (option (when definition (package-definition-options definition)))
         (let* ((parts (option-parts (operand option)))
                (head (first parts))
                (kind (option-name (operand head)))
                (entries (rest parts)))
           (cond
             ((equal kind "EXPORT")
              (dolist (entry entries)
                (when (equal name (designator (operand entry)))
                  (when (or (guarded-p option) (guarded-p head) (guarded-p entry))
                    (return-from source-export-p :unknown))
                  (setf exported-p t))))
             ((and (package-definition-uiop-p definition)
                   (member kind '("REEXPORT" "USE-REEXPORT" "MIX-REEXPORT") :test #'equal))
              (when (or (guarded-p option) (guarded-p head) (some #'undecided-entry-p entries))
                (return-from source-export-p :unknown))
              (dolist (entry entries)
                (let* ((target (package-identity resolver (designator entry)))
                       (answer (source-export-p resolver target name known-exporters
                                                (cons package visited))))
                  (cond
                    ((eq answer :unknown) (return-from source-export-p :unknown))
                    (answer (setf exported-p t)))))))))
       exported-p))))

(defun package-symbol-origin (resolver name package known-exporters visited)
  (when (and package (not (member package visited :test #'equal)))
    (let* ((definitions (gethash package (resolver-definitions resolver)))
           (definition (first definitions)))
      (cond
        ((null definition) package)
        ((and (null (rest definitions)) (not (package-definition-uncertain-p definition)))
         (unqualified-package resolver name package definition known-exporters
                              (cons package visited)))))))

(defun mixed-package-origin (resolver name mixes known-exporters visited)
  (dolist (mix mixes)
    (let* ((package (package-identity resolver mix))
           (exported-p (source-export-p resolver package name known-exporters)))
      (cond
        ((eq exported-p :unknown) (return (values nil t)))
        (exported-p
         (return (values (package-symbol-origin resolver name package known-exporters visited) t)))))))

(defun used-package-origin (resolver name current uses known-exporters visited)
  (let ((inherited nil))
    (dolist (use uses)
      (let* ((package (package-identity resolver use))
             (exported-p (source-export-p resolver package name known-exporters)))
        (cond
          ((eq exported-p :unknown) (return-from used-package-origin nil))
          (exported-p
           (let ((origin (package-symbol-origin resolver name package known-exporters visited)))
             (unless origin (return-from used-package-origin nil))
             (pushnew origin inherited :test #'equal))))))
    (cond
      ((null inherited) current)
      ((null (rest inherited)) (first inherited)))))

(defun unqualified-package (resolver name current definition known-exporters visited)
  (let ((uses nil)
        (mixes nil)
        (explicit-use-p nil)
        (uncertain-inheritance-p nil)
        (imports nil)
        (shadowed-p nil))
    (when definition
      (dolist (option (package-definition-options definition))
        (multiple-value-bind (effect entries guarded-p)
            (unqualified-option option name (package-definition-uiop-p definition) t)
          (when guarded-p (setf uncertain-inheritance-p t))
          (case effect
            (:use
             (setf explicit-use-p t
                   uses (revappend entries uses)))
            ((:mix :mix-reexport)
             (when (eq effect :mix-reexport) (setf explicit-use-p t))
             (setf mixes (revappend entries mixes)))
            (:shadow (setf shadowed-p t))
            (:import (pushnew (package-identity resolver (first entries)) imports :test #'equal))
            (:unknown (return-from unqualified-package nil))))))
    (unless (or explicit-use-p (and definition (not (package-definition-uiop-p definition))))
      (setf uses '("CL")))
    (cond
      (imports
       (when (and (null (rest imports)) (not shadowed-p))
         (package-symbol-origin resolver name (first imports) known-exporters visited)))
      (shadowed-p current)
      (uncertain-inheritance-p nil)
      (t
       (multiple-value-bind (origin handled-p)
           (mixed-package-origin resolver name (nreverse mixes) known-exporters visited)
         (when handled-p (return-from unqualified-package origin)))
       (used-package-origin resolver name current uses known-exporters visited)))))

(defun operator-package (resolver node offset known-exporters)
  "Resolve a source operator using known exporters of its name."
  (when (operator-name node)
    (let ((current (current-package resolver offset))
          (mutation (resolver-mutation resolver))
          (prefix (symbol-prefix node)))
      (when (and current (or (null mutation) (< offset mutation)))
        (multiple-value-bind (definitions ambiguous-p)
            (package-definitions current (resolver-definitions resolver) (resolver-nicknames resolver))
          (let ((definition (first definitions)))
            (unless (or ambiguous-p (rest definitions)
                        (and definition (package-definition-uncertain-p definition)))
              (let ((name (node:node-name node))
                    (package (package-identity resolver current)))
                (if prefix
                    (package-symbol-origin
                     resolver name
                     (package-identity resolver (if definition
                                                    (local-prefix-package prefix definition)
                                                    prefix))
                     known-exporters nil)
                    (unqualified-package resolver name package definition known-exporters
                                         (list package)))))))))))
