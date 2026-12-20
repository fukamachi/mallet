(defpackage #:mallet/core/app/project
  (:use #:cl)
  (:local-nicknames (#:project #:mallet/core/analysis/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:build-project-index #:project-index-for-file #:excluded-directory-p
           #:project-root #:project-source-files #:package-scan-root #:package-scan-files))
(in-package #:mallet/core/app/project)

(defparameter *excluded-directories*
  '(".qlot" ".bundle-libs" ".git" ".svn" ".hg" "node_modules" "_build" ".claude" ".cache" ".zig-cache"))

(defun excluded-directory-p (directory)
  (member (first (last (pathname-directory directory))) *excluded-directories* :test #'equal))

(defun project-root (file &optional (file-markers '("qlfile")) additional-marker-p)
  (let ((start (uiop:pathname-directory-pathname file)))
    (loop for directory = start then parent
          for parent = (uiop:pathname-parent-directory-pathname directory)
          when (or (some (lambda (marker)
                           (uiop:directory-exists-p (merge-pathnames marker directory)))
                         '(".git/" ".hg/" ".qlot/"))
                   (some (lambda (marker)
                           (uiop:file-exists-p (merge-pathnames marker directory)))
                         file-markers)
                   (and additional-marker-p (funcall additional-marker-p directory)))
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

(defun map-directory-entries (function directory)
  (let ((entries (sb-posix:opendir directory)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir entries)
               for name = (unless (sb-alien:null-alien entry) (sb-posix:dirent-name entry))
               while name
               unless (member name '("." "..") :test #'string=)
                 do (funcall function name))
      (sb-posix:closedir entries))))

(defun directory-entry-path (directory name)
  (merge-pathnames (uiop:parse-native-namestring name) directory))

(defun asdf-marker-p (directory name)
  (let ((path (directory-entry-path directory name)))
    (when (equal (pathname-type path) "asd")
      (handler-case
          (not (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:stat path))))
        (sb-posix:syscall-error (condition)
          (unless (member (sb-posix:syscall-errno condition)
                          (list sb-posix:enoent sb-posix:enotdir sb-posix:eloop))
            (error condition)))))))

(defun package-scan-root (file)
  "Return the root, directory entries already read, and any discovery limit hit."
  (check-type file pathname)
  (let ((listings (make-hash-table :test #'equal))
        (count 0))
    (values
     (project-root
      file '("qlfile" ".git" ".mallet.lisp")
      (lambda (directory)
        (let ((names nil))
          (map-directory-entries
           (lambda (name)
             (when (< +package-scan-entry-limit+ (incf count))
               (return-from package-scan-root
                 (values directory nil "100,000 directory entries")))
             (push name names))
           directory)
          (setf names (nreverse names)
                (gethash directory listings) names)
          (some (lambda (name) (asdf-marker-p directory name)) names))))
     listings)))

(defun package-scan-files (root listings)
  "Return the Lisp paths under ROOT, completeness, and the limit hit, if any."
  (check-type root pathname)
  (check-type listings hash-table)
  (let ((files nil)
        (count 0))
    (labels ((walk (directory)
               (flet ((visit (name)
                        (when (< +package-scan-entry-limit+ (incf count))
                          (return-from package-scan-files
                            (values nil nil "100,000 directory entries")))
                        (let* ((path (directory-entry-path directory name))
                               (mode (sb-posix:stat-mode (sb-posix:lstat path))))
                          (cond
                            ((sb-posix:s-isdir mode)
                             (let ((child (uiop:ensure-directory-pathname path)))
                               (unless (excluded-directory-p child)
                                 (unless (plusp (logand mode #o444))
                                   (return-from package-scan-files (values nil nil)))
                                 (walk child))))
                            ((member (pathname-type path) '("lisp" "asd" "cl" "lsp")
                                     :test #'equalp)
                             (push path files))))))
                 (multiple-value-bind (names present-p) (gethash directory listings)
                   (if present-p
                       (mapc #'visit names)
                       (map-directory-entries #'visit directory))))))
      (handler-case
          (progn
            (walk root)
            (values files t))
        ((or file-error sb-posix:syscall-error) () (values nil nil))))))

(defun build-project-index (root)
  (check-type root pathname)
  (let ((index (project:make-project-index)))
    (dolist (file (project-source-files root '("*.lisp")))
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
