(defpackage #:mallet/core/app/project
  (:use #:cl)
  (:local-nicknames (#:project #:mallet/core/analysis/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:build-project-index #:project-index-for-file #:excluded-directory-p
           #:project-root #:project-source-files #:package-scan-files))
(in-package #:mallet/core/app/project)

(defparameter *excluded-directories*
  '(".qlot" ".bundle-libs" ".git" ".svn" ".hg" "node_modules" "_build" ".claude" ".cache" ".zig-cache"))

(defun excluded-directory-p (directory)
  (member (first (last (pathname-directory directory))) *excluded-directories* :test #'equal))

(defun project-root (file &optional (file-markers '("qlfile")) asdf-marker-p)
  (let ((start (uiop:pathname-directory-pathname file)))
    (loop for directory = start then parent
          for parent = (uiop:pathname-parent-directory-pathname directory)
          when (or (some (lambda (marker)
                           (uiop:directory-exists-p (merge-pathnames marker directory)))
                         '(".git/" ".hg/" ".qlot/"))
                   (some (lambda (marker) (uiop:file-exists-p (merge-pathnames marker directory)))
                         file-markers)
                     (and asdf-marker-p (uiop:directory-files directory "*.asd")))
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

(defun directory-source-files (directory patterns)
  (handler-case
      (nconc (mapcan (lambda (pattern) (uiop:directory-files directory pattern)) patterns)
             (loop for child in (uiop:subdirectories directory)
                   unless (excluded-directory-p child)
                     nconc (directory-source-files child patterns)))
    (file-error () nil)))

(defun project-source-files (root &optional (patterns '("*.lisp" "*.asd" "*.ct")))
  (let ((path (uiop:native-namestring root)))
    (or (listed-files
         `("rg" "--files" "--no-ignore"
                ,@(loop for pattern in patterns append (list "--glob" pattern))
                ,@(loop for name in *excluded-directories*
                        append (list "--glob" (concatenate 'string "!" name)))
                ,path))
        (listed-files
         `("grep" "-rl"
                  ,@(loop for pattern in patterns collect (concatenate 'string "--include=" pattern))
                  ,@(loop for name in *excluded-directories* append (list "--exclude-dir" name))
                  "" ,path))
        (directory-source-files root patterns))))

(defconstant +package-scan-entry-limit+ 100000)

(defun package-scan-files (root)
  "Return the Lisp paths under ROOT, completeness, and the limit hit, if any."
  (check-type root pathname)
  (let ((files nil)
        (count 0)
        (limit nil))
    (labels ((walk (directory)
               (let ((entries (sb-posix:opendir directory)))
                 (unwind-protect
                      (loop for entry = (sb-posix:readdir entries)
                            for name = (unless (sb-alien:null-alien entry) (sb-posix:dirent-name entry))
                            while name
                            unless (member name '("." "..") :test #'string=)
                              do (when (< +package-scan-entry-limit+ (incf count))
                                   (setf limit "100,000 directory entries")
                                   (return nil))
                                 (let* ((path (merge-pathnames (uiop:parse-native-namestring name)
                                                                  directory))
                                         (mode (sb-posix:stat-mode (sb-posix:lstat path))))
                                   (cond
                                     ((sb-posix:s-isdir mode)
                                      (let ((child (uiop:ensure-directory-pathname path)))
                                        (unless (or (excluded-directory-p child)
                                                    (and (plusp (logand mode #o444))
                                                         (walk child)))
                                          (return nil))))
                                     ((member (pathname-type path) '("lisp" "asd" "cl" "lsp")
                                              :test #'equalp)
                                      (push path files))))
                            finally (return t))
                   (sb-posix:closedir entries)))))
      (handler-case
          (let ((complete-p (walk root)))
            (values (when complete-p files) complete-p limit))
        ((or file-error sb-posix:syscall-error) () (values nil nil limit))))))

(defun build-project-index (root &optional (syntax-for (constantly nil)))
  "Index the package definitions under ROOT.  SYNTAX-FOR, called with a file, gives
the reader syntaxes to read it with."
  (check-type root pathname)
  (let ((index (project:make-project-index)))
    (dolist (file (project-source-files root '("*.lisp")))
      (let ((source (handler-case (uiop:read-file-string file)
                      ((or file-error stream-error) () nil))))
        (when source
          (project:index-packages
           index (reader:read-source source :syntax (funcall syntax-for file))))))
    index))

(defun project-index-for-file (file path rules indexes &optional (syntax-for (constantly nil)))
  (check-type file pathname)
  (check-type path string)
  (check-type rules list)
  (check-type indexes hash-table)
  (when (some (lambda (rule)
                (and (rule:rule-needs-project-index-p rule) (rule:eligible-file-p rule path)))
              rules)
    (let ((root (project-root file)))
      (or (gethash root indexes)
          (setf (gethash root indexes) (build-project-index root syntax-for))))))
