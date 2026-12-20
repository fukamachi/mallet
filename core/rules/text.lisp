(defpackage #:mallet/core/rules/text
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*text-rules*))
(in-package #:mallet/core/rules/text)

(defun line-diagnostics (source check-line)
  (loop for start = 0 then (1+ end)
        while (< start (length source))
        for end = (or (position #\Newline source :start start) (length source))
        for finding = (funcall check-line start end)
        when finding collect finding))

(defun horizontal-space-p (char)
  (member char '(#\Space #\Tab)))

(defun finding (rule offset message &key reported-line edits)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start offset :end offset
                        :reported-line reported-line :edits edits))

(defun trailing-whitespace (rule source)
  (line-diagnostics
   source
   (lambda (start end)
     (let* ((last-content (position-if-not #'horizontal-space-p source
                                           :start start :end end :from-end t))
            (trailing (if last-content (1+ last-content) start)))
       (when (< trailing end)
         (finding rule trailing "Line has trailing whitespace"
                  :edits (list (rule:make-edit :start trailing :end end))))))))

(defun no-tabs (rule source)
  (line-diagnostics
   source
   (lambda (start end)
     (let ((tab (position #\Tab source :start start :end end)))
       (when tab
         (finding rule tab "Tab character found (use spaces instead)"))))))

(defun missing-final-newline (rule source)
  (let ((end (length source)))
    (when (and (plusp end) (char/= #\Newline (char source (1- end))))
      (list (finding rule end "File must end with a newline"
                     :reported-line (count #\Newline source)
                     :edits (list (rule:make-edit :start end :end end
                                                 :replacement (string #\Newline))))))))

(defun line-length (rule source)
  (let ((max (rule:rule-option rule :max)))
    (line-diagnostics
     source
     (lambda (start end)
       (let ((length (- end start)))
         (when (< max length)
           (finding rule start (format nil "Line exceeds maximum length of ~A (~A characters)"
                                       max length))))))))

(defun consecutive-blank-lines (rule source)
  (let ((max (rule:rule-option rule :max))
        (blank-count 0)
        (excess-start nil))
    (line-diagnostics
     source
     (lambda (start end)
       (cond
         ((position-if-not #'horizontal-space-p source :start start :end end)
          (prog1 (when excess-start
                   (finding rule excess-start
                            (format nil "More than ~A consecutive blank lines" max)
                            :edits (list (rule:make-edit :start excess-start :end start))))
            (setf blank-count 0 excess-start nil)))
         ((= (incf blank-count) (1+ max))
          (setf excess-start start)
          nil))))))

(defun closing-paren-offsets (tree)
  (let ((offsets (make-hash-table)))
    (labels ((visit (node)
               (when (rule:node-close-start node)
                 (setf (gethash (rule:node-close-start node) offsets) t))
               (mapc #'visit (rule:node-children node))))
      (visit tree))
    offsets))

(defun closing-paren-on-own-line (rule tree path)
  (let ((type (pathname-type (if (pathnamep path) path (uiop:parse-native-namestring path)))))
    (when (or (null type) (string-equal type "lisp"))
      (let ((source (rule:node-text tree))
            (closing-parens (closing-paren-offsets tree))
            (comments (remove :block (rule:tree-comments tree) :key #'rule:node-marker))
            (previous-comment-p nil))
        (line-diagnostics
         source
         (lambda (start end)
           (let* ((first (position-if-not #'horizontal-space-p source :start start :end end))
                  (last (when first
                          (position-if-not #'horizontal-space-p source :start first :end end
                                           :from-end t))))
             (when first
               (prog1
                   (when (and (not previous-comment-p)
                              (loop for offset from first to last
                                    always (gethash offset closing-parens)))
                     (rule:make-diagnostic
                      :rule-name (rule:rule-name rule) :severity (rule:rule-severity rule)
                      :start first :end (1+ first)
                      :message "Closing parenthesis on its own line; move to end of previous expression"))
                 (loop while (and comments (< (rule:node-start (first comments)) start))
                       do (pop comments))
                 (setf previous-comment-p
                       (and comments (< (rule:node-start (first comments)) end))))))))))))

(defparameter *text-rules*
  (list (rule:make-tree-rule "closing-paren-on-own-line" :warning :format nil
                             #'closing-paren-on-own-line)
        (rule:make-text-rule "trailing-whitespace" :warning #'trailing-whitespace)
        (rule:make-text-rule "no-tabs" :warning #'no-tabs)
        (rule:make-text-rule "missing-final-newline" :warning #'missing-final-newline)
        (rule:make-text-rule "line-length" :info #'line-length :options '((:max (integer 0) 100)))
        (rule:make-text-rule "consecutive-blank-lines" :info #'consecutive-blank-lines
                             :options '((:max (integer 0) 2)))))
