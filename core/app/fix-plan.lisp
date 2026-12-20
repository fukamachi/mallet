(defpackage #:mallet/core/app/fix-plan
  (:use #:cl)
  (:local-nicknames (#:layout #:mallet/core/analysis/layout)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:uses #:mallet/core/analysis/symbol-use)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:apply-fixes))
(in-package #:mallet/core/app/fix-plan)

(defun edit-before-p (left right)
  (if (= (rule:edit-start left) (rule:edit-start right))
      (< (rule:edit-end right) (rule:edit-end left))
      (< (rule:edit-start left) (rule:edit-start right))))

(defun layout-replacement (edit source tree length-limit lookup column line-break)
  (let ((replacement (rule:edit-replacement edit))
        (captures (rule:edit-template-captures edit)))
    (if captures
        (multiple-value-bind (replacement-tree problems) (reader:read-source replacement)
          (unless problems
            (third (first (layout:layout-edits
                           source
                           (list (list (rule:edit-start edit) (rule:edit-end edit)
                                       :replacement-tree replacement-tree :captures captures
                                       :line-length length-limit :column column
                                       :line-break line-break))
                           tree (lambda (head)
                                  (funcall lookup head (rule:edit-start edit))))))))
        replacement)))

(defun column-after (text start end column)
  (loop for index from start below end
        do (setf column
                 (case (char text index)
                   (#\Newline 0)
                   (#\Tab (+ column (- 8 (mod column 8))))
                   (otherwise (1+ column)))))
  column)

(defun make-shape-lookup (tree run-trees shape-lookup)
  (cond
    (shape-lookup
     (lambda (head offset)
       (declare (ignore offset))
       (let ((name (node:node-name head)))
         (values (funcall shape-lookup name) name))))
    (t
     (let* ((trees (cons tree run-trees))
            (resolvers (resolve:share-package-context
                        (mapcar (lambda (tree) (resolve:make-resolver tree "CL-USER")) trees)))
            (macros (make-hash-table :test #'equal)))
       (mapc (lambda (tree resolver) (shapes:record-macro-shapes tree resolver macros))
             trees resolvers)
       (lambda (head offset) (shapes:layout-hint (first resolvers) head offset macros))))))

(defun protected-nodes (source tree)
  (labels ((visit (node)
             (case (node:node-kind node)
               ((:feature :opaque) (list node))
               ((:string :symbol :character)
                (when (find-if #'trivia:whitespace-p source
                               :start (node:node-start node) :end (node:node-end node))
                  (list node)))
               (otherwise (mapcan #'visit (node:node-children node))))))
    (nconc (visit tree) (copy-list (node:tree-comments tree)))))

(defun preserves-node-p (edit node)
  (let ((start (rule:edit-start edit))
        (end (rule:edit-end edit))
        (from (node:node-start node))
        (to (node:node-end node))
        (captures (rule:edit-template-captures edit)))
    (or (<= to start) (<= end from)
        (and (member (node:node-kind node) '(:string :symbol :character))
             (<= start from to end))
        (and captures
             (some (lambda (capture)
                     (destructuring-bind (offset limit origin) capture
                       (<= origin from to (+ origin (- limit offset)))))
                   captures))
        (and (eq :comment (node:node-kind node))
             (not (eq :block (node:node-marker node)))
             (< from start) (<= end to)
             (string= "" (rule:edit-replacement edit))
             (let ((text (node:node-text node)))
               (loop for index from (- start from) below (- end from)
                     always (member (char text index) '(#\Space #\Tab))))))))

(defun token-constituent-p (character)
  (and character (not (trivia:whitespace-p character))
       (not (find character "()\"';`,"))))

(defun symbol-ends-at-p (node end)
  (and (< (node:node-start node) end)
       (<= end (node:node-end node))
       (if (eq :symbol (node:node-kind node))
           (= end (node:node-end node))
           (some (lambda (child) (symbol-ends-at-p child end)) (node:node-children node)))))

(defun token-tail (text end &optional tree)
  (let ((last (char text (1- end))))
    (if (and (not (token-constituent-p last))
             (< 1 end)
             (char= #\\ (char text (- end 2)))
             (symbol-ends-at-p (or tree (reader:read-source text)) end))
        #\\
        last)))

(defun joins-token-p (left right)
  (or (and (token-constituent-p left) (token-constituent-p right))
      (and (eql left #\#) right (find right "(\"'"))
      (and (eql left #\,) (eql right #\@))))

(defun separate-tokens (replacement left right)
  (if (zerop (length replacement))
      (if (joins-token-p left right) " " "")
      (concatenate 'string
                   (when (joins-token-p left (char replacement 0)) " ")
                   replacement
                   (when (joins-token-p (token-tail replacement (length replacement)) right)
                     " "))))

(defun separate-edit-tokens (edit source replacement left right)
  (let ((start (rule:edit-start edit))
        (end (rule:edit-end edit)))
    (if (or (rule:edit-template-captures edit) (zerop (length replacement)) (= start end))
        (separate-tokens replacement left right)
        (separate-tokens replacement
                         (unless (and (plusp start)
                                      (joins-token-p (char source (1- start)) (char source start)))
                           left)
                         (unless (joins-token-p (char source (1- end)) right)
                           right)))))

(defun crlf-source-p (source)
  (let ((newline (position #\Newline source)))
    (and newline
         (loop for index = newline then (position #\Newline source :start (1+ index))
               while index
               always (and (plusp index) (char= #\Return (char source (1- index))))))))

(defun preserve-crlf (edit source)
  (let ((start (rule:edit-start edit))
        (end (rule:edit-end edit))
        (replacement (rule:edit-replacement edit)))
    (if (and (< start end (length source))
             (char= (char source (1- end)) #\Return)
             (char= (char source end) #\Newline)
             (or (zerop (length replacement))
                 (char/= (char replacement (1- (length replacement))) #\Return)))
        (rule:make-edit :start start :end (1- end) :replacement replacement
                        :template-captures (rule:edit-template-captures edit)
                        :package-entry (rule:edit-package-entry edit))
        edit)))

(defun package-entry-use-p (tree resolver entry other-file-p)
  (destructuring-bind (kind package name spelling) entry
    (labels ((owner-p (node)
               (let* ((current (resolve:current-package resolver (node:node-start node)))
                      (owner (resolve:source-package-name resolver current)))
                 (or (null owner) (string-equal package owner))))
             (names-entry-p (node)
               (flet ((matches (token)
                        (and token (or (string-equal token name) (string-equal token spelling)))))
                 (ecase kind
                   (:import (and (member (node:node-marker node) '(:none :internal :external))
                                 (matches (node:node-name node))))
                   (:nickname (matches (resolve:symbol-prefix node))))))
             (visit (node)
               (case (node:node-kind node)
                 ((:vector :dispatch :read-eval :pathname :opaque)
                  (or (and (or (not other-file-p) (owner-p node))
                           (uses:hidden-package-entry-use-p node kind name spelling))
                      (some #'visit (node:node-children node))))
                 (:symbol
                  (and other-file-p
                       (names-entry-p node)
                       (or (owner-p node)
                           (and (eq kind :import)
                                (let* ((prefix (resolve:symbol-prefix node))
                                       (target (resolve:source-package-name resolver prefix)))
                                  (and target (string-equal package target)))))))
                 (otherwise (some #'visit (node:node-children node))))))
      (or (null package) (visit tree)))))

(defun package-edit-allowed-p (edit trees resolvers)
  (let ((entry (rule:edit-package-entry edit)))
    (or (null entry)
        (not (loop for tree in trees
                   for resolver = (when tree (pop resolvers))
                   for other-file-p = nil then t
                   thereis (or (null tree) (package-entry-use-p tree resolver entry other-file-p)))))))

(defun make-package-edit-check (edits tree run-trees project-trees)
  (if (some #'rule:edit-package-entry edits)
      (let* ((trees (cons tree (append run-trees (when project-trees (funcall project-trees)))))
             (resolvers (resolve:share-package-context
                         (loop for source-tree in trees
                               when source-tree collect (resolve:make-resolver source-tree "CL-USER")))))
        (lambda (edit) (package-edit-allowed-p edit trees resolvers)))
      (constantly t)))

(defun apply-fixes (source diagnostics &key (line-length 100) shape-lookup run-trees project-trees)
  "Apply one round of safe, nonoverlapping edits.
RUN-TREES holds the other inputs' trees. PROJECT-TREES supplies the remaining project trees
when a package entry is removed. A missing tree prevents package entry removal."
  (check-type source string)
  (check-type diagnostics list)
  (check-type line-length (integer 1))
  (let ((edits (stable-sort (loop for diagnostic in diagnostics
                                 append (mapcar (lambda (edit) (preserve-crlf edit source))
                                                (rule:diagnostic-edits diagnostic)))
                            #'edit-before-p)))
    (unless edits (return-from apply-fixes source))
    (let* ((tree (reader:read-source source))
           (protected (protected-nodes source tree))
           (package-edit-check (make-package-edit-check edits tree run-trees project-trees))
           (lookup (when (some #'rule:edit-template-captures edits)
                     (make-shape-lookup tree (remove nil run-trees) shape-lookup)))
           (crlf (crlf-source-p source))
           (line-break (if crlf (format nil "~C~%" #\Return) (string #\Newline))))
      (with-output-to-string (output)
        (loop with position = 0
              with column = 0
              with previous-start = nil
              with previous-character = nil
              for edit in edits
              for start = (rule:edit-start edit)
              for end = (rule:edit-end edit)
              when (and (<= position start end (length source))
                        (not (eql start previous-start))
                        (funcall package-edit-check edit)
                        (every (lambda (node) (preserves-node-p edit node)) protected))
                do (let* ((left (if (< position start) (token-tail source start tree) previous-character))
                          (right (when (< end (length source)) (char source end)))
                          (start-column (column-after source position start column))
                          (replacement (layout-replacement edit source tree line-length lookup start-column line-break)))
                     (when (and replacement
                                (not (string= source replacement :start1 start :end1 end)))
                       (when (and crlf (= start end (length source))
                                  (string= replacement (string #\Newline))
                                  (not (eql left #\Return)))
                         (setf replacement line-break))
                       (setf replacement (separate-edit-tokens edit source replacement left right))
                       (write-string source output :start position :end start)
                       (write-string replacement output)
                       (setf position end
                             previous-start start
                             previous-character (if (plusp (length replacement))
                                                    (token-tail replacement (length replacement))
                                                    left)
                             column (column-after replacement 0 (length replacement) start-column))))
              finally (write-string source output :start position))))))
