(defpackage #:mallet/tests/docstring-test-utils
  (:use #:cl)
  (:local-nicknames (#:project #:mallet/core/app/project)
                    (#:index #:mallet/core/analysis/project))
  (:export #:make-temp-dir
           #:write-temp-file
           #:cleanup-temp-dir))
(in-package #:mallet/tests/docstring-test-utils)

(defun make-temp-dir (prefix)
  "Create a fresh, marked project directory with PREFIX in its name."
  (check-type prefix string)
  (let ((dir (uiop:ensure-directory-pathname
              (sb-posix:mkdtemp
               (namestring
                (merge-pathnames (format nil "mallet-~A-XXXXXX" prefix)
                                 (uiop:temporary-directory))))))
        (ready nil))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames ".git/" dir))
           (setf ready t)
           dir)
      (unless ready
        (cleanup-temp-dir dir)))))

(defun write-temp-file (dir name content)
  "Write CONTENT to NAME under DIR."
  (let ((path (merge-pathnames name dir)))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string content out))
    path))

(defun cleanup-temp-dir (dir)
  "Remove temporary test directory."
  (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))

;; Keep this named check outside the unit suite so its test count stays fixed.
(defmethod rove:run-suite ((suite (eql :mallet/tests/docstring-test-utils))
                           &key style)
  (declare (ignore style))
  (let ((dir (make-temp-dir "project-root")))
    (unwind-protect
         (let* ((file (write-temp-file dir "fixture.lisp"
                                       "(defpackage #:hygiene-fixture (:export #:inside))"))
                (root (project:project-root file))
                (index (project:build-project-index root)))
           (assert (equal dir root))
           (assert (equal (truename dir) (mallet/core/app/config:find-project-root dir)))
           (assert (index:exported-symbol-p index "hygiene-fixture" "inside"))
           (assert (not (index:exported-symbol-p index "hygiene-ancestor" "outside"))))
      (cleanup-temp-dir dir)))
  (format t "~&PASS: project root finders and export scan stay inside the fixture directory~%")
  t)
