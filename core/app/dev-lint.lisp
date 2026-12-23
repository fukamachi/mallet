(defpackage #:mallet/core/app/dev-lint
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:project #:mallet/core/app/project))
  (:export #:lint-project-source))
(in-package #:mallet/core/app/dev-lint)

(defun lint-project-source (source path file rules indexes &optional (syntax-for (constantly nil)))
  "Lint SOURCE, the contents of FILE.  SYNTAX-FOR, called with a file of the project,
gives the reader syntaxes to read it with."
  (lint:lint source path rules
             :project-index (project:project-index-for-file file path rules indexes syntax-for)
             :syntax (funcall syntax-for file)))
