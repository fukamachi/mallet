(defpackage #:mallet/core/analysis/symbol-resolve
  (:use #:cl)
  (:local-nicknames (#:node #:mallet/core/syntax/node)
                    (#:feature #:mallet/core/syntax/feature))
  (:export #:make-resolver #:names-symbol-p #:common-lisp-external-names #:symbol-prefix
           #:coalton-common-lisp-export-p #:canonical-package-name
           #:operator-package #:share-package-context #:current-package #:source-package-name
           #:undecided-offsets))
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
  (guarded-p nil :type boolean)
  (uncertain-p nil :type boolean)
  (uiop-p nil :type boolean))

(defstruct (resolver (:constructor %make-resolver (default-package definitions nicknames switches mutations)))
  (default-package "" :type string :read-only t)
  (definitions (make-hash-table :test #'equal) :type hash-table :read-only t)
  (nicknames (make-hash-table :test #'equal) :type hash-table :read-only t)
  (switches nil :type list :read-only t)
  (mutations nil :type list :read-only t)
  (undecided (make-hash-table) :type hash-table :read-only t))

(defun conditional-definition-p (definition)
  (or (package-definition-guarded-p definition)
      (package-definition-uncertain-p definition)))

(defun common-lisp-p (name)
  (member name '("COMMON-LISP" "CL") :test #'equal))

(defun cl-export-package-p (name)
  (or (common-lisp-p name)
      (member name '("UIOP/COMMON-LISP" "UIOP/CL") :test #'equal)))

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
  "Return true when a reader conditional guards NODE where it stands.  Inside a
guarded form, only what has a conditional of its own counts."
  (and node (eq (node:node-kind node) :feature)))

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

(defun record-definition (definitions nicknames args uiop-p guarded-p uncertain-p)
  (let* ((name-node (first args))
         (name (designator (operand name-node)))
         (options (rest args)))
    (when name
      (push (make-package-definition
             :options options :uiop-p uiop-p :guarded-p (not (null guarded-p))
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

(defun current-packages (resolver offset)
  "The packages that may be current at OFFSET.  NIL among them stands for one not known."
  (let ((switch (find-if (lambda (entry) (<= (car entry) offset))
                         (resolver-switches resolver))))
    (if switch (cdr switch) (list (resolver-default-package resolver)))))

(defun current-package (resolver offset)
  (let ((packages (current-packages resolver offset)))
    (unless (rest packages) (first packages))))

(defun readings (resolver offset)
  "Return each (CURRENT . DEFINITION) the package at OFFSET may be, or NIL when
one of them is not known.  A guarded definition is read with and without it."
  (let ((readings nil))
    (dolist (current (current-packages resolver offset) (nreverse readings))
      (unless current (return nil))
      (multiple-value-bind (definitions ambiguous-p)
          (package-definitions current (resolver-definitions resolver) (resolver-nicknames resolver))
        (let ((unguarded (remove-if #'package-definition-guarded-p definitions)))
          (when (or ambiguous-p (rest unguarded)
                    (some #'package-definition-uncertain-p definitions))
            (return nil))
          (dolist (definition (remove-if-not #'package-definition-guarded-p definitions))
            (push (cons current definition) readings))
          (push (cons current (first unguarded)) readings))))))

(defun mutated-p (resolver offset kind guarded-p name)
  "Return true when a change of KIND before OFFSET may affect NAME."
  (some (lambda (mutation)
          (destructuring-bind (end mutation-kind mutation-guarded-p names) mutation
            (and (<= end offset) (eq kind mutation-kind) (eq guarded-p mutation-guarded-p)
                 (or (eq names :all) (member name names :test #'equal)))))
        (resolver-mutations resolver)))

(defun quoted-operand (node)
  "The object that NODE quotes, or NIL when NODE is not a quotation."
  (case (and node (node:node-kind node))
    (:quote (first (node:node-children node)))
    (:list (destructuring-bind (&optional head object &rest more) (node:node-children node)
             (when (and (null more) (equal (operator-name head) "QUOTE"))
               object)))))

(defun removed-names (operator argument)
  "The names that OPERATOR, a removal form, affects when ARGUMENT names them
literally, else :ALL."
  (let ((quoted (quoted-operand argument))
        (shadow-p (equal operator "SHADOW")))
    (labels ((literal (node)
               (when node
                 (case (node:node-kind node)
                   (:symbol (node:node-name node))
                   (:string (when shadow-p (node:node-value node))))))
             (self-evaluating-p (node)
               (case (node:node-kind node)
                 (:string t)
                 (:symbol (eq (node:node-marker node) :keyword)))))
      (cond
        ((or (equal operator "UNUSE-PACKAGE") (null argument)) :all)
        ((and quoted (eq (node:node-kind quoted) :list) (not (equal operator "UNINTERN")))
         (let ((names (mapcar (lambda (entry) (literal (operand entry)))
                              (node:node-children quoted))))
           (if (member nil names) :all names)))
        (t (let ((name (literal (cond (quoted quoted)
                                      ((self-evaluating-p argument) argument)))))
             (if name (list name) :all)))))))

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
  (if (if (cl-export-package-p prefix)
          (and (some #'cl-export-package-p targets) (gethash name *common-lisp-externals*))
          (target-package-p prefix targets))
      :yes
      :unknown))

(defun inherited-answer (resolver uses targets name)
  (let ((standard-p (gethash name *common-lisp-externals*)))
    (cond
      ((null uses) (if (some #'cl-export-package-p targets) :no :unknown))
      ((and standard-p (some #'cl-export-package-p targets)
            (common-lisp-p (used-package-origin resolver name nil uses nil nil)))
       :yes)
      ((some (lambda (package)
               (and (not (cl-export-package-p package))
                    (target-package-p package targets)
                    (or (not standard-p)
                        (and (equal package "COALTON") (coalton-common-lisp-export-p name)))))
             uses)
       :yes)
      (t :unknown))))

(defun undecided-entry-p (entry)
  (or (guarded-p entry) (null (designator entry))))

(defun skipped-token-p (option)
  "Return true when OPTION is a guarded atom, which no reading of a valid form has."
  (and (guarded-p option)
       (let ((form (operand option)))
         (and form (not (eq (node:node-kind form) :list))))))

(defun package-option-effect (kind uiop-p)
  (cond
    ((equal kind "USE") :use)
    ((equal kind "SHADOW") :shadow)
    ((member kind '("IMPORT-FROM" "SHADOWING-IMPORT-FROM") :test #'equal) :import)
    ((null kind) :unsupported)
    ((member kind '("MIX" "REEXPORT" "USE-REEXPORT" "MIX-REEXPORT" "RECYCLE") :test #'equal)
     (cond
       ((not uiop-p) :unsupported)
       ((equal kind "USE-REEXPORT") :use)
       ((equal kind "MIX") :mix)
       ((equal kind "MIX-REEXPORT") :mix-reexport)))))

(defun use-option (entries option-guarded-p)
  "Return :USE with the packages always used and those used in some readings."
  (let ((always nil)
        (sometimes (when option-guarded-p (list nil))))
    (dolist (entry entries (values :use (nreverse always) sometimes))
      (let ((package (designator (operand entry))))
        (cond
          ((null package) (return (values :unknown :use)))
          ((or option-guarded-p (guarded-p entry)) (push package sometimes))
          (t (push package always)))))))

(defun unqualified-option (option name uiop-p)
  (when (skipped-token-p option)
    (return-from unqualified-option nil))
  (let* ((parts (option-parts (operand option)))
         (head (first parts))
         (kind (option-name (operand head)))
         (entries (rest parts))
         (effect (package-option-effect kind uiop-p))
         (relevant (case effect
                     ((:shadow :import)
                      (remove-if (lambda (entry)
                                   (let ((candidate (designator (operand entry))))
                                     (and candidate (not (equal candidate name)))))
                                 (if (eq effect :import) (rest entries) entries))))))
    (cond
      ((member effect '(:mix :mix-reexport))
       (values effect
               (if (or (guarded-p option) (guarded-p head))
                   (list nil)
                   (mapcar (lambda (entry)
                             (unless (undecided-entry-p entry) (designator entry)))
                           entries))))
      ((eq effect :use)
       (use-option entries (or (guarded-p option) (guarded-p head))))
      ((and (member effect '(:shadow :import)) (null relevant)) nil)
      ((and (member effect '(:shadow :import))
            (or (guarded-p option) (guarded-p head) (some #'undecided-entry-p relevant)
                (and (eq effect :import) (undecided-entry-p (first entries)))))
       (values :unknown effect (when (eq effect :import) (designator (first entries)))))
      (t (values effect (mapcar #'designator entries))))))

(defun imported-answer (imports targets name)
  (if (every (lambda (package) (eq (qualified-answer package targets name) :yes)) imports)
      :yes
      :unknown))

(defun answer-with-guarded-uses (resolver uses guarded-uses targets name)
  (let ((answer (inherited-answer resolver uses targets name)))
    (cond
      ((or (null guarded-uses) (eq answer :yes)) answer)
      ((some (lambda (use)
               (eq :yes (inherited-answer resolver (cons use uses) targets name)))
             guarded-uses)
       :maybe)
      (t :unknown))))

(defun merge-answers (answers)
  "Return the answer that ANSWERS agree on, :MAYBE when they differ and one is yes."
  (let ((answer (first answers)))
    (cond
      ((every (lambda (other) (eq other answer)) answers) answer)
      ((intersection answers '(:yes :maybe)) :maybe)
      (t :unknown))))

(defun unqualified-answer (resolver definition current targets name)
  (unless definition
    (return-from unqualified-answer
      (inherited-answer resolver
                        (if (equal current "ASDF-USER") '("CL" "ASDF" "UIOP") '("CL"))
                        targets name)))
  (let ((uses nil)
        (explicit-use-p nil)
        (guarded-uses nil)
        (mixes nil)
        (shadowed-p nil)
        (imports nil)
        (conditional-answers nil))
    (dolist (option (package-definition-options definition))
      (multiple-value-bind (effect entries guarded)
          (unqualified-option option name (package-definition-uiop-p definition))
        (case effect
          (:use
           (setf explicit-use-p t
                 guarded-uses (append guarded guarded-uses)
                 uses (revappend entries uses)))
          ((:mix :mix-reexport)
           (when (eq effect :mix-reexport) (setf explicit-use-p t))
           (setf mixes (revappend entries mixes)))
          (:shadow (setf shadowed-p t))
          (:import (push (first entries) imports))
          (:unknown
           (push (case entries
                   (:shadow :no)
                   (:import (if guarded (qualified-answer guarded targets name) :unknown))
                   (otherwise (return-from unqualified-answer :unknown)))
                 conditional-answers))
          (:unsupported (return-from unqualified-answer :unknown)))))
    (flet ((inherited ()
             (multiple-value-bind (origin handled-p)
                 (mixed-package-origin resolver name (nreverse mixes) nil (list current))
               (cond
                 (handled-p (qualified-answer origin targets name))
                 (explicit-use-p
                  (answer-with-guarded-uses resolver uses guarded-uses targets name))
                 ((package-definition-uiop-p definition)
                  (inherited-answer resolver '("CL") targets name))
                 (t :unknown)))))
      (merge-answers (cons (cond
                             ((and imports shadowed-p) :unknown)
                             (imports (imported-answer imports targets name))
                             (shadowed-p :no)
                             (t (inherited)))
                           conditional-answers)))))

(defun contextual-package-name (name definitions ambiguous-p)
  (unless ambiguous-p
    (let ((target name)
          (targets nil))
      (dolist (definition definitions)
        (setf target (if definition (local-prefix-package name definition) name))
        (pushnew target targets :test #'equal)
        (when (and definition (conditional-definition-p definition))
          (pushnew name targets :test #'equal)))
      (when (null (rest targets)) target))))

(defun unqualified-operator (resolver name definition)
  (let ((answer (if (equal name "DEFINE-PACKAGE") :unknown :yes))
        (mixes nil)
        (imported-p nil))
    (when definition
      (dolist (option (package-definition-options definition))
        (multiple-value-bind (effect entries)
            (unqualified-option option name (package-definition-uiop-p definition))
          (case effect
            ((:mix :mix-reexport) (setf mixes (revappend entries mixes)))
            (:shadow (setf answer :no))
            (:import
             (unless (and (not (equal name "DEFINE-PACKAGE")) (cl-export-package-p (first entries)))
               (return-from unqualified-operator :unknown))
             (setf imported-p t))
            (:unknown
             (unless (eq entries :use)
               (return-from unqualified-operator :unknown)))))))
    (when (and mixes (eq answer :yes) (not imported-p))
      (multiple-value-bind (origin handled-p)
          (mixed-package-origin resolver name (nreverse mixes) nil nil)
        (when handled-p
          (return-from unqualified-operator
            (cond ((null origin) :unknown)
                  ((common-lisp-p origin) :yes)
                  (t :no))))))
    answer))

(defun package-operator (resolver head name definitions ambiguous-p)
  (let ((prefix (symbol-prefix head)))
    (cond
      (prefix
       (let ((package (contextual-package-name prefix definitions ambiguous-p)))
         (cond
           ((null package) :unknown)
           ((if (equal name "DEFINE-PACKAGE")
                (member package '("UIOP" "UIOP/PACKAGE" "UIOP/DRIVER") :test #'equal)
                (cl-export-package-p package))
            :yes)
           (t :foreign))))
      (ambiguous-p :unknown)
      (t
       (let* ((fallback (if (equal name "DEFINE-PACKAGE") :unknown :yes))
              (answer (if definitions
                          (unqualified-operator resolver name (first definitions))
                          fallback)))
         (if (every (lambda (definition)
                      (and (eq answer (unqualified-operator resolver name definition))
                           (or (null definition) (not (conditional-definition-p definition))
                               (eq answer fallback))))
                    definitions)
             answer
             :unknown))))))

(defun operator-context (current definitions nicknames)
  (if current
      (package-definitions current definitions nicknames)
      (values (cons nil (loop for records being the hash-values of definitions append (copy-list records)))
              nil)))

(defun never-read-p (node)
  (let ((condition (node:node-feature-condition node)))
    (and (consp condition) (not (feature:condition-possible-p condition)))))

(defun switched-packages (packages answers target-node extra-p guarded-p definitions nicknames)
  "The packages that may be current after an IN-PACKAGE read in PACKAGES, where
ANSWERS says for each whether its operator is COMMON-LISP's."
  (let ((target (designator target-node))
        (result nil))
    (loop for current in packages
          for answer in answers
          do (flet ((add (package) (pushnew package result :test #'equal)))
               (when (or guarded-p (not (eq answer :yes)))
                 (add current))
               (case answer
                 (:yes
                  (add (when (and target (not extra-p))
                         (multiple-value-bind (visible ambiguous-p)
                             (operator-context current definitions nicknames)
                           (contextual-package-name target visible ambiguous-p)))))
                 (:no)
                 (t (add nil)))))
    (nreverse result)))

(defun make-resolver (tree default-package)
  (check-type tree node:node)
  (check-type default-package string)
  (let* ((definitions (make-hash-table :test #'equal))
         (nicknames (make-hash-table :test #'equal))
         (context (%make-resolver default-package definitions nicknames nil nil))
         (packages (list default-package))
         (switches nil)
         (mutations nil))
    (labels ((visit (form &optional guarded uncertain)
               (case (node:node-kind form)
                 (:feature
                  (let ((body (operand form)))
                    (when body (visit body t uncertain))))
                 (:list
                  (destructuring-bind (&optional operator &rest args) (node:node-children form)
                    (let* ((head (operand operator))
                           (name (operator-name head)))
                      (when (and (member name '("IN-PACKAGE" "DEFPACKAGE" "DEFINE-PACKAGE" "SHADOW"
                                                "SHADOWING-IMPORT" "IMPORT" "UNINTERN" "USE-PACKAGE"
                                                "UNUSE-PACKAGE" "PROGN" "EVAL-WHEN") :test #'equal)
                                 (not (never-read-p form)))
                        (visit-operator form operator head name args guarded uncertain)))))))
             (visit-operator (form operator head name args guarded uncertain)
               (let* ((answers (mapcar (lambda (current)
                                         (multiple-value-bind (visible ambiguous-p)
                                             (operator-context current definitions nicknames)
                                           (package-operator context head name visible ambiguous-p)))
                                       packages))
                      (answer (if (every (lambda (other) (eq other (first answers))) answers)
                                  (first answers)
                                  :unknown))
                      (guarded (or guarded (guarded-p operator)))
                      (uncertain (or uncertain (member answer '(:unknown :foreign)))))
                 (unless (eq answer :no)
                   (cond
                     ((equal name "IN-PACKAGE")
                      (setf packages (switched-packages
                                      packages
                                      (if uncertain
                                          (mapcar (lambda (other) (if (eq other :no) :no :unknown))
                                                  answers)
                                          answers)
                                      (first args) (rest args) guarded definitions nicknames))
                      (push (cons (node:node-end form) packages) switches))
                     ((member name '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal)
                      (unless (eq answer :foreign)
                        (record-definition definitions nicknames args
                                           (equal name "DEFINE-PACKAGE") guarded uncertain)))
                     ((member name '("PROGN" "EVAL-WHEN") :test #'equal)
                      (dolist (child (if (equal name "PROGN") args (rest args)))
                        (visit child guarded uncertain)))
                     (t (let ((addition-p (member name '("USE-PACKAGE" "IMPORT") :test #'equal)))
                          (push (list (node:node-end form)
                                      (if addition-p :addition :removal)
                                      (not (null guarded))
                                      (if addition-p :all (removed-names name (first args))))
                                mutations))))))))
      (mapc #'visit (node:node-children tree)))
    (%make-resolver default-package definitions nicknames switches mutations)))

(defun reading-answer (resolver reading raw-prefix targets name)
  (destructuring-bind (current . definition) reading
    (let ((prefix (if (and raw-prefix definition)
                      (local-prefix-package raw-prefix definition)
                      raw-prefix)))
      (cond
        ((equal prefix "KEYWORD") :no)
        (raw-prefix (qualified-answer prefix targets name))
        (t (unqualified-answer resolver definition current targets name))))))

(defun changed-answers (resolver offset name answers)
  "Apply to ANSWERS, one for each reading, the top-level changes of the current
package before OFFSET that may affect NAME.
:MAYBE is an answer that a guarded form may turn into yes."
  (flet ((added (answer)
           (if (member answer '(:yes :maybe)) answer :unknown)))
    (cond
      ((mutated-p resolver offset :removal nil name) (list :unknown))
      (t
       (when (mutated-p resolver offset :removal t name)
         (setf answers (cons :unknown answers)))
       (cond
         ((mutated-p resolver offset :addition nil name) (mapcar #'added answers))
         ((mutated-p resolver offset :addition t name)
          (append answers (mapcar (lambda (answer) (if (eq answer :no) :maybe (added answer)))
                                  answers)))
         (t answers))))))

(defun names-symbol-p (resolver node package-names name)
  "Resolve a source symbol.  A name is yes or no only when every reading of the
guarded package forms agrees."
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
            (raw-prefix (symbol-prefix node))
            (readings (readings resolver offset))
            (answers (mapcar (lambda (reading)
                               (reading-answer resolver reading raw-prefix package-names name))
                             readings)))
       (cond
         ((null readings) :unknown)
         (t
          (unless raw-prefix
            (setf answers (changed-answers resolver offset name answers)))
          (let ((answer (merge-answers answers)))
            (cond
              ((eq answer :maybe)
               (setf (gethash offset (resolver-undecided resolver)) t)
               :unknown)
              (t answer)))))))))

(defun undecided-offsets (resolver)
  "Where NAMES-SYMBOL-P could not answer because of a guarded package form."
  (sort (loop for offset being the hash-keys of (resolver-undecided resolver)
              collect offset)
        #'<))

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
                              (resolver-switches resolver) (resolver-mutations resolver)))
            resolvers)))

(defun source-package-name (resolver name)
  (when name
    (let ((aliases (gethash name (resolver-nicknames resolver))))
      (cond
        ((null aliases) name)
        ((and (null (rest aliases)) (first aliases)
              (or (equal name (first aliases))
                  (not (gethash name (resolver-definitions resolver)))))
         (first aliases))))))

(defun package-identity (package)
  (if (cl-export-package-p package) "COMMON-LISP" (canonical-package-name package)))

(defun source-export-p (resolver package name known-exporters &optional visited strict-p)
  (let* ((definitions (gethash package (resolver-definitions resolver)))
         (definition (first definitions))
         (exported-p (not (null (member (and package (package-identity package))
                                       known-exporters :test #'equal)))))
    (cond
      ((or (null package) (member package visited :test #'equal) (rest definitions)
           (and definition (conditional-definition-p definition)))
       :unknown)
      ((cl-export-package-p package) (gethash name *common-lisp-externals*))
      ((and strict-p (null definition) (not exported-p)) :unknown)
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
                (let* ((target (source-package-name resolver (designator entry)))
                       (answer (source-export-p resolver target name known-exporters
                                                (cons package visited) strict-p)))
                  (cond
                    ((eq answer :unknown) (return-from source-export-p :unknown))
                    (answer (setf exported-p t)))))))))
       exported-p))))

(defun package-symbol-origin (resolver name package known-exporters visited)
  (when (and package (not (member package visited :test #'equal)))
    (let* ((definitions (gethash package (resolver-definitions resolver)))
           (definition (first definitions)))
      (cond
        ((cl-export-package-p package) "COMMON-LISP")
        ((null definition) (package-identity package))
        ((and (null (rest definitions)) (not (conditional-definition-p definition)))
         (unqualified-package resolver name package definition known-exporters
                              (cons package visited)))))))

(defun mixed-package-origin (resolver name mixes known-exporters visited)
  (dolist (mix mixes)
    (let* ((package (source-package-name resolver mix))
           (exported-p (source-export-p resolver package name known-exporters nil
                                        (gethash name *common-lisp-externals*))))
      (cond
        ((eq exported-p :unknown) (return (values nil t)))
        (exported-p
         (return (values (package-symbol-origin resolver name package known-exporters visited) t)))))))

(defun used-package-origin (resolver name current uses known-exporters visited)
  (let ((inherited nil))
    (dolist (use uses)
      (let* ((package (source-package-name resolver use))
             (exported-p (source-export-p resolver package name known-exporters)))
        (cond
          ((eq exported-p :unknown) (return-from used-package-origin nil))
          (exported-p
           (let ((origin (package-symbol-origin resolver name package known-exporters visited)))
             (unless origin (return-from used-package-origin nil))
             (pushnew origin inherited :test #'equal))))))
    (cond
      ((null inherited) (and current (package-identity current)))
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
            (unqualified-option option name (package-definition-uiop-p definition))
          (when guarded-p (setf uncertain-inheritance-p t))
          (case effect
            (:use
             (setf explicit-use-p t
                   uses (revappend entries uses)))
            ((:mix :mix-reexport)
             (when (eq effect :mix-reexport) (setf explicit-use-p t))
             (setf mixes (revappend entries mixes)))
            (:shadow (setf shadowed-p t))
            (:import (pushnew (source-package-name resolver (first entries)) imports :test #'equal))
            (:unknown (return-from unqualified-package nil))))))
    (unless (or explicit-use-p (and definition (not (package-definition-uiop-p definition))))
      (setf uses '("CL")))
    (cond
      (imports
       (when (and (null (rest imports)) (not shadowed-p))
         (package-symbol-origin resolver name (first imports) known-exporters visited)))
      (shadowed-p (and current (package-identity current)))
      (uncertain-inheritance-p nil)
      (t
       (multiple-value-bind (origin handled-p)
           (mixed-package-origin resolver name (nreverse mixes) known-exporters visited)
         (when handled-p (return-from unqualified-package origin)))
       (used-package-origin resolver name current uses known-exporters visited)))))

(defun reading-operator-package (resolver reading node known-exporters)
  (destructuring-bind (current . definition) reading
    (let ((name (node:node-name node))
          (package (source-package-name resolver current))
          (prefix (symbol-prefix node)))
      (if prefix
          (package-symbol-origin
           resolver name
           (source-package-name resolver (if definition
                                             (local-prefix-package prefix definition)
                                             prefix))
           known-exporters nil)
          (unqualified-package resolver name package definition known-exporters
                               (list package))))))

(defun operator-package (resolver node offset known-exporters)
  "Resolve a source operator using known exporters of its name."
  (when (and (operator-name node)
             (not (mutated-p resolver offset :removal nil (node:node-name node)))
             (not (mutated-p resolver offset :removal t (node:node-name node))))
    (let* ((readings (readings resolver offset))
           (origins (mapcar (lambda (reading)
                              (reading-operator-package resolver reading node known-exporters))
                            readings))
           (origin (first origins)))
      (when (and origin
                 (every (lambda (other) (equal other origin)) origins)
                 (not (and (not (symbol-prefix node))
                           (or (mutated-p resolver offset :addition nil (node:node-name node))
                               (mutated-p resolver offset :addition t (node:node-name node)))
                           (some (lambda (reading)
                                   (equal origin (package-identity (car reading))))
                                 readings))))
        origin))))
