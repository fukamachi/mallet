(defpackage #:mallet/core/app/project
  (:use #:cl)
  (:local-nicknames (#:platform #:mallet/core/source/platform)
                    (#:project #:mallet/core/analysis/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:build-project-index #:project-index-for-file #:excluded-directory-p
           #:project-root #:project-source-files #:package-scan-root #:package-scan-files
           #:package-scan-byte-limit #:+package-scan-file-limit+ #:+package-scan-byte-limit+
           #:*reported-limit-roots*))
(in-package #:mallet/core/app/project)

(defparameter *excluded-directories*
  '(".qlot" ".bundle-libs" ".git" ".svn" ".hg" "node_modules" "_build" ".claude" ".cache" ".zig-cache"))

(defun excluded-directory-p (directory)
  (member (first (last (pathname-directory directory))) *excluded-directories* :test #'equal))

(defun nearest-directory (file predicate)
  "Return the first directory, from that of FILE upwards, that PREDICATE is true of."
  (loop for directory = (uiop:pathname-directory-pathname file) then parent
        for parent = (uiop:pathname-parent-directory-pathname directory)
        when (funcall predicate directory)
          return directory
        when (or (null parent) (equal parent directory))
          return nil))

(defun marked-directory-p (directory file-markers)
  (or (some (lambda (marker)
              (uiop:directory-exists-p (merge-pathnames marker directory)))
            '(".git/" ".hg/" ".qlot/"))
      (some (lambda (marker) (uiop:file-exists-p (merge-pathnames marker directory)))
            file-markers)))

(defun project-root (file &optional (file-markers '("qlfile")))
  (or (nearest-directory file
                         (lambda (directory)
                           (marked-directory-p directory file-markers)))
      (uiop:pathname-directory-pathname file)))

(defun home-directory-p (directory)
  (let ((truename (probe-file directory)))
    (and truename (equal truename (probe-file (user-homedir-pathname))))))

(defun repository-directory-p (directory)
  (or (uiop:directory-exists-p (merge-pathnames ".git/" directory))
      (uiop:file-exists-p (merge-pathnames ".git" directory))
      (uiop:directory-exists-p (merge-pathnames ".hg/" directory))))

(defun package-scan-root (file)
  (or (nearest-directory file
                         (lambda (directory)
                           (and (repository-directory-p directory)
                                (not (home-directory-p directory)))))
      (let ((outermost nil)
            (home nil))
        (loop for directory = (uiop:pathname-directory-pathname file) then parent
              for parent = (uiop:pathname-parent-directory-pathname directory)
              when (or (marked-directory-p directory '("qlfile" ".git" ".mallet.lisp"))
                       (uiop:directory-files directory "*.asd"))
                do (if (home-directory-p directory)
                       (setf home directory)
                       (setf outermost directory))
              when (or (null parent) (equal parent directory))
                return (or outermost home (uiop:pathname-directory-pathname file))))))

(defun lint-project-root (file)
  "Return the root of the project that holds FILE, or nil when FILE is in none.
A .mallet.lisp marks a root only when no directory at or above FILE holds another
marker. The one of the home directory is the user's own and marks none."
  (or (nearest-directory file
                         (lambda (directory)
                           (marked-directory-p directory '("qlfile"))))
      (nearest-directory file
                         (lambda (directory)
                           (and (uiop:file-exists-p (merge-pathnames ".mallet.lisp" directory))
                                (not (home-directory-p directory)))))))

;;; The limits of the --fix package scan and of the project read for an index.
(defconstant +package-scan-entry-limit+ 100000)
(defconstant +package-scan-file-limit+ (* 4 1024 1024))
(defconstant +package-scan-byte-limit+ (* 64 1024 1024))

(defun package-scan-byte-limit (size remaining)
  "Return the limit that reading SIZE bytes of REMAINING would exceed, if any."
  (cond
    ((< +package-scan-file-limit+ size) "4 MiB per file")
    ((< remaining size) "64 MiB total source")))

(defun hidden-name-p (name)
  (uiop:string-prefix-p "." name))

(defun walk-project (root function &key skip-unreadable-p skip-hidden-p flat-p)
  "Call FUNCTION with the path and lstat of each non-directory under ROOT.
Symbolic links and excluded directories are not followed. An unreadable
directory ends the walk, unless SKIP-UNREADABLE-P is true. Hidden files and
directories are passed over when SKIP-HIDDEN-P is true. No directory below ROOT
is entered when FLAT-P is true. Return completeness and the limit hit, if any."
  (let ((count 0)
        (limit nil))
    ;; Paths are built from the names as strings: a name such as "a*b" or "q?"
    ;; must not be read as a pattern.
    (labels ((walk (directory)
               (platform:map-directory-names
                (lambda (name)
                  (cond
                    ((< +package-scan-entry-limit+ (incf count))
                     (setf limit "100,000 directory entries")
                     nil)
                    ((and skip-hidden-p (hidden-name-p name)) t)
                    (t (visit (concatenate 'string directory name)))))
                directory
                :skip-undecodable-p skip-unreadable-p))
             (visit (name)
               (handler-case
                   (let ((stat (platform:file-status name :follow-links-p nil)))
                     (cond
                       ((platform:status-directory-p stat)
                        (let ((child (concatenate 'string name "/")))
                          (or flat-p
                              (excluded-directory-p
                               (uiop:parse-native-namestring child))
                              (if (platform:status-readable-p stat)
                                  (walk child)
                                  skip-unreadable-p))))
                       (t (funcall function (uiop:parse-native-namestring name) stat)
                          t)))
                 ((or file-error platform:system-error) (condition)
                   (if skip-unreadable-p t (error condition))))))
      (handler-case
          (values (walk (uiop:native-namestring root)) limit)
        ((or file-error platform:system-error) () (values (and skip-unreadable-p (not limit)) limit))))))

(defun package-scan-files (root)
  "Return the Lisp paths under ROOT, completeness, and the limit hit, if any."
  (check-type root pathname)
  (let ((files nil))
    (multiple-value-bind (complete-p limit)
        (walk-project root (lambda (path stat)
                             (declare (ignore stat))
                             (when (member (pathname-type path) '("lisp" "asd" "ct" "cl" "lsp")
                                           :test #'equalp)
                               (push path files))))
      (values (when complete-p files) complete-p limit))))

(defun source-file-p (path stat &optional (types '("lisp")))
  (and (member (pathname-type path) types :test #'equal)
       (platform:status-regular-p stat)))

(defun project-source-files (root)
  "Return the source files under ROOT, leaving out hidden ones."
  (let ((files nil))
    (walk-project root
                  (lambda (path stat)
                    (when (source-file-p path stat '("lisp" "asd" "ct"))
                      (push path files)))
                  :skip-unreadable-p t
                  :skip-hidden-p t)
    files))

(defun index-source-file (index file syntax-for)
  (let ((source (handler-case (platform:read-file-text file)
                  ((or file-error stream-error platform:decoding-error) () nil))))
    (when source
      (project:index-packages
       index (reader:read-source source :syntax (funcall syntax-for file))))))

(defun project-files-within-limits (root flat-p)
  "Return the files under ROOT to index and, when a limit is hit, its name."
  (let ((files nil)
        (remaining +package-scan-byte-limit+))
    (multiple-value-bind (complete-p limit)
        (walk-project root
                      (lambda (path stat)
                        (when (source-file-p path stat)
                          (push (cons path (platform:status-size stat)) files)))
                      :skip-unreadable-p t
                      :skip-hidden-p t
                      :flat-p flat-p)
      (declare (ignore complete-p))
      ;; Check every size before reading, so that nothing is parsed in vain.
      (loop for (nil . size) in files
            until limit
            do (setf limit (package-scan-byte-limit size remaining))
               (decf remaining size))
      (values (mapcar #'car files) limit))))

(defun walked-directory-p (directory root)
  "True when the walk of ROOT reads the files of DIRECTORY."
  (handler-case
      (let ((relative (uiop:subpathp (truename directory) (truename root))))
        (and relative
             (notany (lambda (name)
                       (or (hidden-name-p name)
                           (member name *excluded-directories* :test #'equal)))
                     (rest (pathname-directory relative)))))
    (file-error () nil)))

(defun build-directory-index (directory root syntax-for)
  "Index only the files directly in DIRECTORY, as far as the size limits allow."
  (let ((index (project:make-project-index :complete-p nil))
        (remaining +package-scan-byte-limit+))
    (when (walked-directory-p directory root)
      (handler-case
          (let ((native (uiop:native-namestring directory)))
            (platform:map-directory-names
             (lambda (entry)
               (handler-case
                   (let* ((name (concatenate 'string native entry))
                          (file (uiop:parse-native-namestring name))
                          (stat (platform:file-status name :follow-links-p nil)))
                     (when (and (not (hidden-name-p entry))
                                (source-file-p file stat)
                                (not (package-scan-byte-limit (platform:status-size stat) remaining)))
                       (decf remaining (platform:status-size stat))
                       (index-source-file index file syntax-for)))
                 (platform:system-error () nil))
               t)
             native
             :skip-undecodable-p t))
        ((or file-error platform:system-error) () nil)))
    index))

(defun build-project-index (root &optional (syntax-for (constantly nil)) flat-p)
  "Index the package definitions under ROOT, or only those of the files directly in
ROOT when FLAT-P is true. SYNTAX-FOR, called with a file, gives the reader
syntaxes to read it with. When a limit is hit, return nil and its name."
  (check-type root pathname)
  (multiple-value-bind (files limit) (project-files-within-limits root flat-p)
    (if limit
        (values nil limit)
        (let ((index (project:make-project-index)))
          (dolist (file files index)
            (index-source-file index file syntax-for))))))

(defvar *reported-limit-roots* nil
  "A table of the roots whose project read limit has been reported in this run.")

(defun report-project-read-limit (root limit)
  (unless (and *reported-limit-roots* (gethash root *reported-limit-roots*))
    (when *reported-limit-roots*
      (setf (gethash root *reported-limit-roots*) t))
    (format *error-output*
            "~&Project read for ~A exceeded the limit of ~A; only the linted file's directory is read.~%"
            (uiop:native-namestring root) limit)))

(defun index-or-limit (root syntax-for flat-p)
  (multiple-value-bind (index limit) (build-project-index root syntax-for flat-p)
    (when limit
      (report-project-read-limit root limit))
    (or index :limited)))

(defun project-index-for-file (file path rules indexes &optional (syntax-for (constantly nil)))
  (check-type file pathname)
  (check-type path string)
  (check-type rules list)
  (check-type indexes hash-table)
  (when (some (lambda (rule)
                (and (rule:rule-needs-project-index-p rule) (rule:eligible-file-p rule path)))
              rules)
    (let* ((project (lint-project-root file))
           (root (or project (uiop:pathname-directory-pathname file)))
           (index (or (gethash root indexes)
                      (setf (gethash root indexes)
                            (index-or-limit root syntax-for (null project))))))
      (if (eq index :limited)
          (let ((directory (uiop:pathname-directory-pathname file)))
            (or (gethash (list root directory) indexes)
                (setf (gethash (list root directory) indexes)
                      (build-directory-index directory root syntax-for))))
          index))))
