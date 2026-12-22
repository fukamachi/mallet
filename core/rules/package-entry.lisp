(defpackage #:mallet/core/rules/package-entry
  (:use #:cl)
  (:local-nicknames (#:rule #:mallet/rule))
  (:export #:*package-entry-rule*))
(in-package #:mallet/core/rules/package-entry)

(defparameter *line-forms*
  "(\"a/b/*\" :private :entry \"a/b\") or (\"a/b/*\" :public :reason \"why\")")

(defstruct (line (:constructor make-line (name visibility entry)))
  name
  visibility
  entry)

(defun line-prefix (line)
  (subseq (line-name line) 0 (- (length (line-name line)) 2)))

(defun below-p (name prefix)
  "True when NAME is a package below PREFIX, at any depth."
  (let ((length (length prefix)))
    (and (< (1+ length) (length name))
         (string-equal prefix name :end2 length)
         (char= #\/ (char name length)))))

(defun inside-p (name prefix)
  (or (string-equal name prefix) (below-p name prefix)))

(defun proper-list-p (value)
  (and (listp value)
       (handler-case (not (null (list-length value)))
         (type-error () nil))))

(defun line-problem (line)
  "What is wrong with LINE by itself, or NIL."
  (unless (and (proper-list-p line) (stringp (first line)) (member (second line) '(:private :public))
               (evenp (length (cddr line)))
               (loop for (key) on (cddr line) by #'cddr
                     for seen = (list key) then (cons key seen)
                     always (and (member key '(:entry :reason))
                                 (not (member key (rest seen))))))
    (return-from line-problem
      (format nil "~S is not a line; write each as ~A" line *line-forms*)))
  (destructuring-bind (name visibility &rest options) line
    (cond
      ((not (and (< 2 (length name)) (uiop:string-suffix-p name "/*")))
       (format nil "~S does not name a group; write the group's name followed by /*, such as \"a/b/*\""
               name))
      (t
       (let ((prefix (subseq name 0 (- (length name) 2)))
             (entry (getf options :entry))
             (reason (getf options :reason))
             (absent '#:absent))
         (ecase visibility
           (:private
            (cond
              ((not (eq absent (getf options :reason absent)))
               (format nil "Remove :reason from the :private line ~S; only a :public line takes it" name))
              ((not (and (stringp entry) (inside-p entry prefix)
                         (not (uiop:string-suffix-p entry "/*"))))
               (format nil "The :private line ~S needs the one package outside code names, ~A or a ~
                            package below it: write (~S :private :entry ~S)"
                       name prefix name prefix))))
           (:public
            (cond
              ((not (eq absent (getf options :entry absent)))
               (format nil "Remove :entry from the :public line ~S; only a :private line takes it" name))
              ((not (and (stringp reason) (plusp (length reason))))
               (format nil "The :public line ~S needs a non-empty reason string: write ~
                            (~S :public :reason \"why outside code names its packages\")"
                       name name))))))))))

(defun parse-lines (value)
  (loop for (name visibility . options) in value
        collect (make-line name visibility (getf options :entry))))

(defun entry-problem (line lines)
  "Why a private line below LINE forbids naming the entry of LINE, or NIL."
  (when (eq :private (line-visibility line))
    (let ((entry (line-entry line))
          (prefix (line-prefix line)))
      (dolist (inner lines)
        (when (and (eq :private (line-visibility inner))
                   (below-p (line-prefix inner) prefix)
                   (below-p entry (line-prefix inner))
                   (not (string-equal entry (line-entry inner))))
          (return (format nil "The entry ~S of ~S is private to the line ~S; write an entry that ~
                               outside code may name, such as ~S"
                          entry (line-name line) (line-name inner) (line-entry inner))))))))

(defun packages-problem (value)
  "What is wrong with VALUE as :packages and what to write instead, or NIL."
  (unless (proper-list-p value)
    (return-from packages-problem
      (format nil "~S is not a list; write a list of lines, each ~A" value *line-forms*)))
  (or (some #'line-problem value)
      (let ((lines (parse-lines value)))
        (loop for (line . rest) on lines
              thereis (cond
                        ((member (line-name line) rest :key #'line-name :test #'string-equal)
                         (format nil "~S has two lines; write it once" (line-name line)))
                        (t (entry-problem line lines)))))))

(defun finding (rule node message)
  (rule:make-diagnostic :rule-name (rule:rule-name rule)
                        :severity (rule:rule-severity rule)
                        :message message :start (rule:node-start node) :end (rule:node-end node)))

(defun forbidding-line (lines referrer target)
  "The outermost private line of LINES that forbids REFERRER to name TARGET, or NIL."
  (let ((outermost nil))
    (dolist (line lines outermost)
      (let ((prefix (line-prefix line)))
        (when (and (eq :private (line-visibility line))
                   (below-p target prefix)
                   (not (string-equal target (line-entry line)))
                   (not (and referrer (inside-p referrer prefix)))
                   (or (null outermost) (< (length prefix) (length (line-prefix outermost)))))
          (setf outermost line))))))

(defun reference-findings (rule lines references)
  (let ((seen (make-hash-table :test #'equalp)))
    (loop for (referrer target node) in references
          for line = (forbidding-line lines referrer target)
          for pair = (cons referrer target)
          when (and line (not (gethash pair seen)))
            do (setf (gethash pair seen) t)
            and collect (finding rule node
                                 (format nil "~A is below the private ~A. Use ~A, and export from it ~
                                              what outside code needs."
                                         target (line-name line) (line-entry line))))))

(defun declarable-group (name)
  "The group NAME is directly below, when :packages needs a line for it."
  (let ((slash (position #\/ name :from-end t)))
    (when (and slash (find #\/ name :end slash))
      (subseq name 0 slash))))

(defun undeclared-findings (rule lines definitions)
  (let ((seen (make-hash-table :test #'equalp)))
    (loop for (name node) in definitions
          for group = (declarable-group name)
          when (and group (not (gethash group seen))
                    (not (member group lines :key #'line-prefix :test #'string-equal)))
            do (setf (gethash group seen) t)
            and collect (let ((line-name (format nil "~A/*" group)))
                          (finding rule node
                                   (format nil "Package ~A is below ~A, which :package-entry does not ~
                                                declare. Add one of these lines to :packages: ~
                                                (~S :private :entry ~S) (change the entry if it is ~
                                                another package) or (~S :public :reason \"...\")"
                                           name group line-name group line-name))))))

(defun package-entry (rule tree path)
  (declare (ignore path))
  (let ((lines (parse-lines (rule:rule-option rule :packages))))
    (multiple-value-bind (definitions references)
        (rule:package-references tree #'rule:disabled-conditional-p)
      (nconc (reference-findings rule lines references)
             (undeclared-findings rule lines definitions)))))

(defparameter *package-entry-rule*
  (rule:make-tree-rule "package-entry" :error :practice nil #'package-entry
                       :options '((:packages (:check packages-problem) nil))))
