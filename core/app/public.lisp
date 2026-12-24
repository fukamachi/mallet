(defpackage #:mallet
  (:use #:cl)
  (:local-nicknames (#:cli #:mallet/core/app/cli)
                    (#:config #:mallet/core/app/config)
                    (#:platform #:mallet/core/source/platform))
  (:import-from #:mallet/core/app/cli #:main #:*debug-mode*)
  (:import-from #:mallet/core/app/cli #:expand-file-args #:should-fail-p)
  (:import-from #:mallet/core/app/violation
                #:violation #:violation-rule #:violation-file #:violation-line
                #:violation-column #:violation-severity #:violation-message
                #:violation-category #:violation-fix)
  (:export #:main #:*debug-mode* #:expand-file-args #:should-fail-p
           #:lint-file #:lint-files #:load-config #:make-config
           #:violation #:violation-rule #:violation-file #:violation-line
           #:violation-column #:violation-severity #:violation-message
           #:violation-category #:violation-fix
           #:disable #:enable #:suppress #:suppress-next #:suppress-function))
(in-package #:mallet)

(defstruct (lint-config (:constructor make-lint-config (core)))
  core)

(defun load-config (path &key preset-override)
  "Load a Mallet config from PATH, optionally overriding the file's preset."
  (check-type path (or string pathname))
  (check-type preset-override (or null keyword))
  (let ((pathname (merge-pathnames (merge-pathnames path) (uiop:getcwd))))
    (make-lint-config (cli:resolve-configuration pathname preset-override nil nil))))

(defun make-config (&key rules disabled-rules path-rules ignore root-dir set-severity-overrides)
  "Make a config from rule keywords or lists of (rule-keyword &rest options).
PATH-RULES are :FOR-PATHS directives. IGNORE holds glob patterns relative to
ROOT-DIR, which defaults to the current directory. SET-SEVERITY-OVERRIDES
is an alist mapping categories to severities."
  (check-type rules list)
  (check-type disabled-rules list)
  (check-type path-rules list)
  (check-type ignore list)
  (check-type root-dir (or null pathname))
  (check-type set-severity-overrides list)
  (let ((directory (if root-dir
                       (uiop:ensure-directory-pathname
                        (merge-pathnames (merge-pathnames root-dir) (uiop:getcwd)))
                       (uiop:getcwd))))
    (make-lint-config
     (config:parse-config
      (list* :mallet-config
             ;; Only the rules given run, so there is no preset to start from.
             '(:extends :none)
             (cons :ignore ignore)
             (append (loop for (category . severity) in set-severity-overrides
                           collect (list :set-severity category severity))
                     (loop for rule in rules
                           collect (cons :enable (if (consp rule) rule (list rule))))
                     (loop for name in disabled-rules collect (list :disable name))
                     path-rules))
      directory nil nil nil nil))))

(defun lint-configured-file (file config indexes)
  "INDEXES holds one table of project indexes per way of reading the project's files."
  (check-type file pathname)
  (check-type config (or null lint-config))
  (unless (platform:existing-file file)
    (error 'mallet/core/app/errors:file-not-found :path file))
  (let* ((path (merge-pathnames (merge-pathnames file) (uiop:getcwd)))
         (config (or config
                     (make-lint-config (cli:resolve-configuration nil nil nil path))))
         (core (lint-config-core config)))
    (if (config:file-ignored-p core path)
        (values nil t)
        (let ((settings (config:syntax-settings core)))
          (values (cli:lint-file file core
                                 (or (gethash settings indexes)
                                     (setf (gethash settings indexes) (make-hash-table :test #'equal))))
                  nil)))))

(defun lint-file (file &key config)
  "Return FILE's violations and a second value indicating whether FILE is ignored.
VIOLATION-FIX yields the first character-range edit, or NIL when there is no fix."
  (lint-configured-file file config (make-hash-table :test #'equal)))

(defun lint-files (files &key config)
  "Return an alist of (file . violations), excluding ignored files."
  (check-type files list)
  (check-type config (or null lint-config))
  (let ((indexes (make-hash-table :test #'equal)))
    (loop for file in files
          for (violations ignored-p) = (multiple-value-list (lint-configured-file file config indexes))
          unless ignored-p collect (cons file violations))))
