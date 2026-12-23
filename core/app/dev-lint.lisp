(defpackage #:mallet/core/app/dev-lint
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:preset #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule)
                    (#:text #:mallet/core/app/text-format)
                    (#:project #:mallet/core/app/project))
  (:export #:dev-lint #:lint-project-source))
(in-package #:mallet/core/app/dev-lint)

(defun directory-sources (directory)
  (nconc (loop for file in (uiop:directory-files directory)
               when (member (pathname-type file) '("lisp" "asd") :test #'equal)
                 collect file)
         (loop for child in (uiop:subdirectories directory)
               unless (project:excluded-directory-p child)
                 nconc (directory-sources child))))

(defun display-path (file directory)
  (uiop:native-namestring (uiop:enough-pathname file directory)))

(defun read-source-file (file path)
  (handler-case (uiop:read-file-string file :external-format :utf-8)
    ((or file-error stream-error) (condition)
      (declare (ignore condition))
      (format *error-output* "Cannot read file: ~A~%" path)
      nil)))

(defun lint-project-source (source path file rules indexes &optional (syntax-for (constantly nil)))
  "Lint SOURCE, the contents of FILE.  SYNTAX-FOR, called with a file of the project,
gives the reader syntaxes to read it with."
  (lint:lint source path rules
             :project-index (project:project-index-for-file file path rules indexes syntax-for)
             :syntax (funcall syntax-for file)))

(defun lint-files (files directory)
  (let ((rules (preset:built-in-rules))
        (indexes (make-hash-table :test #'equal))
        (errors 0)
        (warnings 0)
        (infos 0)
        (read-failed nil))
    (dolist (file files)
      (let* ((path (display-path file directory))
             (source (read-source-file file path)))
        (cond
          (source
           (let ((diagnostics (lint-project-source source path file rules indexes)))
             (write-string (text:format-text-file path source diagnostics))
             (dolist (diagnostic diagnostics)
               (ecase (rule:diagnostic-severity diagnostic)
                 (:error (incf errors))
                 (:warning (incf warnings))
                 (:info (incf infos))))))
          (t (setf read-failed t)))))
    (write-string (text:format-text-summary errors warnings infos))
    (cond
      (read-failed 2)
      ((or (plusp errors) (plusp warnings)) 1)
      (t 0))))

(defun dev-lint (arguments directory)
  (check-type arguments list)
  (check-type directory pathname)
  (unless arguments
    (format *error-output* "Usage: core-lint.sh PATH...~%")
    (return-from dev-lint 3))
  (let ((paths (loop for argument in arguments
                     for found = (unless (zerop (length argument))
                                   (probe-file (merge-pathnames (uiop:parse-native-namestring argument)
                                                                directory)))
                     unless found
                       do (format *error-output* "Path does not exist: ~A~%" argument)
                     collect found)))
    (if (member nil paths)
        3
        (lint-files (sort (loop for path in paths
                                if (uiop:directory-pathname-p path)
                                  nconc (directory-sources path)
                                else collect path)
                          #'string< :key #'uiop:native-namestring)
                    directory))))
