(defpackage #:mallet/core/app/fix-plan
  (:use #:cl)
  (:local-nicknames (#:layout #:mallet/core/analysis/layout)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:node #:mallet/core/syntax/node)
                    (#:trivia #:mallet/core/syntax/trivia)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:apply-fixes))
(in-package #:mallet/core/app/fix-plan)

(defun edit-before-p (left right)
  (if (= (rule:edit-start left) (rule:edit-start right))
      (< (rule:edit-end right) (rule:edit-end left))
      (< (rule:edit-start left) (rule:edit-start right))))

(defun layout-replacement (edit source tree syntax length-limit lookup column line-break)
  (let ((replacement (rule:edit-replacement edit))
        (captures (rule:edit-template-captures edit)))
    (if captures
        (multiple-value-bind (replacement-tree problems) (reader:read-source replacement :syntax syntax)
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

(defun make-shape-lookup (tree run-trees original-tree shape-lookup)
  (cond
    (shape-lookup
     (lambda (head offset)
       (declare (ignore offset))
       (let ((name (node:node-name head)))
         (values (funcall shape-lookup name) name))))
    (t
     (flet ((other-tree-p (other) (and other (not (eq other original-tree)))))
       (let* ((resolvers (resolve:share-package-context
                          (cons (resolve:make-resolver tree "CL-USER")
                                (loop for other in run-trees
                                      when (other-tree-p other)
                                        collect (resolve:make-resolver other "CL-USER")))))
              (resolver (first resolvers))
              (others (rest resolvers))
              (macros (make-hash-table :test #'equal)))
         (shapes:record-macro-shapes tree resolver macros)
         (dolist (other run-trees)
           (when (other-tree-p other)
             (shapes:record-macro-shapes other (pop others) macros)))
         (lambda (head offset) (shapes:layout-hint resolver head offset macros)))))))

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

(defun token-constituent-p (character syntax)
  (and character (not (trivia:whitespace-p character))
       (not (find character "()\"';`,"))
       (not (and (member :curry-compose syntax)
                 (some (lambda (pair) (member character (rest pair))) node:*brackets*)))))

(defun symbol-ends-at-p (node end)
  (and (< (node:node-start node) end)
       (<= end (node:node-end node))
       (if (eq :symbol (node:node-kind node))
           (= end (node:node-end node))
           (some (lambda (child) (symbol-ends-at-p child end)) (node:node-children node)))))

(defun token-tail (text end &key tree syntax)
  (let ((last (char text (1- end))))
    (if (and (not (token-constituent-p last syntax))
             (< 1 end)
             (char= #\\ (char text (- end 2)))
             (symbol-ends-at-p (or tree (reader:read-source text :syntax syntax)) end))
        #\\
        last)))

(defun joins-token-p (left right syntax)
  (or (and (token-constituent-p left syntax) (token-constituent-p right syntax))
      (and (eql left #\#) right (find right "(\"'"))
      (and (eql left #\,) (eql right #\@))))

(defun separate-tokens (replacement left right syntax)
  (if (zerop (length replacement))
      (if (joins-token-p left right syntax) " " "")
      (concatenate 'string
                   (when (joins-token-p left (char replacement 0) syntax) " ")
                   replacement
                   (when (joins-token-p (token-tail replacement (length replacement) :syntax syntax)
                                    right syntax)
                     " "))))

(defun separate-edit-tokens (edit source replacement left right syntax)
  (let ((start (rule:edit-start edit))
        (end (rule:edit-end edit)))
    (if (or (rule:edit-template-captures edit) (zerop (length replacement)) (= start end))
        (separate-tokens replacement left right syntax)
        (separate-tokens replacement
                         (unless (and (plusp start)
                                      (joins-token-p (char source (1- start)) (char source start) syntax))
                           left)
                         (unless (joins-token-p (char source (1- end)) right syntax)
                           right)
                         syntax))))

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

(defun apply-fixes (source diagnostics &key (line-length 100) shape-lookup run-trees original-tree
                                             (edit-allowed-p (complement #'rule:edit-package-entry))
                                             syntax)
  "Apply one round of safe, nonoverlapping edits allowed by EDIT-ALLOWED-P.
Also return the applied ranges and replacement lengths in source order."
  (check-type source string)
  (check-type diagnostics list)
  (check-type line-length (integer 1))
  (check-type syntax list)
  (let ((edits (stable-sort (loop for diagnostic in diagnostics
                                 append (loop for edit in (rule:diagnostic-edits diagnostic)
                                              when (funcall edit-allowed-p edit)
                                                collect (preserve-crlf edit source)))
                            #'edit-before-p)))
    (unless edits (return-from apply-fixes source))
    (multiple-value-bind (tree problems changes) (reader:read-source source :syntax syntax)
     (declare (ignore problems))
     (let* ((protected (protected-nodes source tree))
           (lookup (when (some #'rule:edit-template-captures edits)
                     (make-shape-lookup tree run-trees original-tree shape-lookup)))
           (crlf (crlf-source-p source))
           (line-break (if crlf (format nil "~C~%" #\Return) (string #\Newline)))
           (applied nil)
           (package-names nil))
      (values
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
                         (every (lambda (node) (preserves-node-p edit node)) protected))
                 do (let* ((left (if (< position start) (token-tail source start :tree tree
                                                                                   :syntax (reader:syntax-at changes start))
                                     previous-character))
                           (syntax (reader:syntax-at changes start))
                           (right (when (< end (length source)) (char source end)))
                           (start-column (column-after source position start column))
                           (replacement (layout-replacement edit source tree syntax line-length lookup
                                                            start-column line-break)))
                      (when (and replacement
                                 (not (string= source replacement :start1 start :end1 end)))
                        (when (and crlf (= start end (length source))
                                   (string= replacement (string #\Newline))
                                   (not (eql left #\Return)))
                          (setf replacement line-break))
                        (setf replacement (separate-edit-tokens edit source replacement left right syntax))
                        (write-string source output :start position :end start)
                        (write-string replacement output)
                        (push (list start end (length replacement)) applied)
                        (when (rule:edit-package-entry edit)
                          (push (first (rule:edit-package-entry edit)) package-names))
                        (setf position end
                              previous-start start
                              previous-character (if (plusp (length replacement))
                                                     (token-tail replacement (length replacement)
                                                                 :syntax syntax)
                                                     left)
                              column (column-after replacement 0 (length replacement) start-column))))
               finally (write-string source output :start position)))
       (nreverse applied)
       package-names)))))
