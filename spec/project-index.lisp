(defpackage #:mallet/spec/project-index
  (:use #:cl #:rove)
  (:local-nicknames (#:cases #:mallet/spec/file-cases)
                    (#:app #:mallet/core/app/dev-lint)
                    (#:project #:mallet/core/analysis/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/rule)))
(in-package #:mallet/spec/project-index)

(rule:define-rule fixture-exports
  (:project-index t)
  (:files "consumer.lisp")
  (:match (cl:print ?name))
  (:severity :info)
  (:message "?name")
  (:when (rule:exported-symbol-p match "sample" (rule:node-name ?name))))

(defun fixture-test-packages ()
  (rule:with-rule-options
   (rule:make-rule :name "fixture-test-packages" :project-index t
                   :match (rule:pattern '(cl:print ?name)) :severity :info
                   :options '((:active boolean t))
                   :message "?name"
                   :when (lambda (match)
                           (rule:test-package-p match (rule:node-name (rule:capture match '?name)))))
   :active t))

(defun check-project-index (root)
  (let ((source "(print first) (print second) (print third) (print fourth)
                 (print conditional) (print negative) (print positive) (print skipped)
                 (print runtime-only) (print nested) (print before-error) (print ignored)
                 (print mallet-guarded) (print from-escaped-head) (print from-string-option)
                 (print sample/tests) (print sample/import-tests) (print sample/ordinary)")
         (file (merge-pathnames "src/consumer.lisp" root))
         (indexes (make-hash-table :test #'equal))
         (rules (list fixture-exports (fixture-test-packages))))
    (flet ((messages (enabled cache input-file)
             (mapcar #'rule:diagnostic-message
                     (app:lint-project-source source "consumer.lisp" input-file enabled cache))))
      (ok (equal (messages rules indexes file)
                 '("first" "fourth" "conditional" "positive" "before-error"
                   "mallet-guarded" "from-escaped-head" "sample/import-tests")))
      (delete-file (merge-pathnames "packages.lisp" root))
      (let ((sibling (merge-pathnames "other/consumer.lisp" root)))
        (ok (member "first" (messages rules indexes sibling) :test #'equal)
            "Files under the same root share an index"))
      (ok (equal (messages rules (make-hash-table :test #'equal) file)
                 '("sample/import-tests"))
          "A new run re-reads the project"))))

(defun check-unrequested-index (root)
  (let ((file (merge-pathnames "src/consumer.lisp" root))
        (indexes (make-hash-table :test #'equal))
        (reads nil)
        (read-file (fdefinition 'uiop:read-file-string)))
    (unwind-protect
         (progn
           (setf (fdefinition 'uiop:read-file-string)
                 (lambda (path &rest options)
                   (push path reads)
                   (apply read-file path options)))
           (app:lint-project-source "(print first)" "src/consumer.lisp" file nil indexes)
           (app:lint-project-source "(print first)" "src/consumer.asd" file (list fixture-exports) indexes))
      (setf (fdefinition 'uiop:read-file-string) read-file))
    (ok (null reads) "Skip file reads when no eligible enabled rule declares the index")))

(deftest project-index
  (cases:call-timed "project-index"
    (lambda ()
      (uiop:with-temporary-file (:pathname unique :prefix "mallet-project-")
        (let ((root (uiop:ensure-directory-pathname (concatenate 'string (namestring unique) "-root")))
               (fixture (merge-pathnames "spec/project-index/" (asdf:system-source-directory "mallet/spec"))))
          (unwind-protect
               (progn
                 (ensure-directories-exist (merge-pathnames "src/" root))
                 (ensure-directories-exist (merge-pathnames "other/" root))
                 (dolist (pair '(("qlfile" . "qlfile") ("packages.source" . "packages.lisp")
                                 ("tests.source" . "tests.lisp") ("ignored.source" . "ignored.asd")
                                 ("ignored.source" . "node_modules/ignored.lisp")))
                   (let ((target (merge-pathnames (cdr pair) root)))
                     (ensure-directories-exist target)
                     (uiop:copy-file (merge-pathnames (car pair) fixture) target)))
                 ;; Below a qlfile, a .mallet.lisp must not narrow the index.
                 (with-open-file (out (merge-pathnames "src/.mallet.lisp" root)
                                      :direction :output))
                 (check-unrequested-index root)
                 (check-project-index root))
            (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))))

(defun call-without-markers-above (tree function)
  "Call FUNCTION as if no project marker existed outside TREE, which may sit below one."
  (let ((file-exists (fdefinition 'uiop:file-exists-p))
        (directory-exists (fdefinition 'uiop:directory-exists-p)))
    (flet ((only-inside (exists)
             (lambda (path)
               (and (uiop:subpathp path tree) (funcall exists path)))))
      (unwind-protect
           (sb-ext:without-package-locks
             (setf (fdefinition 'uiop:file-exists-p) (only-inside file-exists)
                   (fdefinition 'uiop:directory-exists-p) (only-inside directory-exists))
             (funcall function))
        (sb-ext:without-package-locks
          (setf (fdefinition 'uiop:file-exists-p) file-exists
                (fdefinition 'uiop:directory-exists-p) directory-exists))))))

(deftest project-index-outside-a-project
  (uiop:with-temporary-file (:pathname unique :prefix "mallet-outside-")
    (let ((root (uiop:ensure-directory-pathname (concatenate 'string (namestring unique) "-root")))
          (fixture (merge-pathnames "spec/project-index/" (asdf:system-source-directory "mallet/spec"))))
      (ensure-directories-exist (merge-pathnames "sub/" root))
      (unwind-protect
           (let ((tree (truename root)))
             (uiop:copy-file (merge-pathnames "packages.source" fixture)
                             (merge-pathnames "packages.lisp" tree))
             (uiop:copy-file (merge-pathnames "tests.source" fixture)
                             (merge-pathnames "sub/tests.lisp" tree))
             (ok (equal (call-without-markers-above
                         tree
                         (lambda ()
                           (mapcar #'rule:diagnostic-message
                                   (app:lint-project-source
                                    "(print first) (print sample/import-tests)"
                                    "consumer.lisp" (merge-pathnames "consumer.lisp" tree)
                                    (list fixture-exports (fixture-test-packages))
                                    (make-hash-table :test #'equal)))))
                        '("first"))
                 "The directory's own files are indexed, its subdirectories are not"))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(deftest colon-designators-in-project-index
  (let ((index (project:make-project-index)))
    (project:index-packages index
                            (reader:read-source "(defpackage \"prefix:sample\" (:export \":name\" \"ns:name\"))
                                                 (defpackage \"sample\" (:export \"different\"))"))
    (ok (project:exported-symbol-p index "prefix:sample" ":name"))
    (ok (project:exported-symbol-p index "prefix:sample" "ns:name"))
    (ok (not (project:exported-symbol-p index "prefix:sample" "name")))
    (ok (not (project:exported-symbol-p index "sample" ":name")))
    (ok (not (project:exported-symbol-p index "other:sample" "different")))))
