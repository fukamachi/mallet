(defpackage #:mallet/core/app/project
  (:use #:cl)
  (:local-nicknames (#:project #:mallet/core/analysis/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:build-project-index #:project-index-for-file #:excluded-directory-p))
(in-package #:mallet/core/app/project)

(defparameter *excluded-directories*
  '(".qlot" ".bundle-libs" ".git" ".svn" ".hg" "node_modules" "_build" ".claude" ".cache" ".zig-cache"))

(defun excluded-directory-p (directory)
  (member (first (last (pathname-directory directory))) *excluded-directories* :test #'equal))

(defun project-root (file)
  (let ((start (uiop:pathname-directory-pathname file)))
    (loop for directory = start then parent
          for parent = (uiop:pathname-parent-directory-pathname directory)
          when (or (some (lambda (marker)
                           (uiop:directory-exists-p (merge-pathnames marker directory)))
                         '(".git/" ".hg/" ".qlot/"))
                   (uiop:file-exists-p (merge-pathnames "qlfile" directory)))
            return directory
          when (or (null parent) (equal parent directory))
            return start)))

(defun listed-files (command)
  (multiple-value-bind (output errors status)
      (uiop:run-program command :output :string :force-shell t
                                :error-output nil :ignore-error-status t)
    (declare (ignore errors))
    (when (member status '(0 1))
      (loop for line in (uiop:split-string output :separator '(#\Newline))
            unless (zerop (length line))
              collect (uiop:parse-native-namestring line)))))

(defun directory-lisp-files (directory)
  (handler-case
      (nconc (uiop:directory-files directory "*.lisp")
             (loop for child in (uiop:subdirectories directory)
                   unless (excluded-directory-p child)
                     nconc (directory-lisp-files child)))
    (file-error () nil)))

(defun project-lisp-files (root)
  (let ((path (uiop:native-namestring root)))
    (or (listed-files
         `("rg" "--files" "--no-ignore" "--glob" "*.lisp"
                ,@(loop for name in *excluded-directories*
                        append (list "--glob" (concatenate 'string "!" name)))
                ,path))
        (listed-files
         `("grep" "-rl" "--include=*.lisp"
                  ,@(loop for name in *excluded-directories* append (list "--exclude-dir" name))
                  "" ,path))
        (directory-lisp-files root))))

(defun build-project-index (root)
  (check-type root pathname)
  (let ((index (project:make-project-index)))
    (dolist (file (project-lisp-files root))
      (let ((source (handler-case (uiop:read-file-string file)
                      ((or file-error stream-error) () nil))))
        (when source
          (project:index-packages index (reader:read-source source)))))
    index))

(defun project-index-for-file (file path rules indexes)
  (check-type file pathname)
  (check-type path string)
  (check-type rules list)
  (check-type indexes hash-table)
  (when (some (lambda (rule)
                (and (rule:rule-needs-project-index-p rule) (rule:eligible-file-p rule path)))
              rules)
    (let ((root (project-root file)))
      (or (gethash root indexes)
          (setf (gethash root indexes) (build-project-index root))))))
