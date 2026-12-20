(defpackage #:mallet/core/app/fix-files
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:plan #:mallet/core/app/fix-plan)
                    (#:project #:mallet/core/app/project)
                    (#:reader #:mallet/core/syntax/reader))
  (:export #:fix-files #:fix-result-path #:fix-result-status #:fix-result-diagnostics
           #:fix-result-detail))
(in-package #:mallet/core/app/fix-files)

(defstruct fix-result
  path status diagnostics detail)

(defstruct source-file
  path text tree problems stat failure)

(defun read-text (path)
  (uiop:read-file-string path :external-format :utf-8))

(defun permission-bits (stat)
  (logand #o7777 (sb-posix:stat-mode stat)))

(defun read-source-file (path)
  (handler-case
      (let ((stat (sb-posix:lstat path)))
        (cond
          ((not (sb-posix:s-isreg (sb-posix:stat-mode stat)))
           (make-source-file :path path :failure "Source path is not a regular file"))
          ((zerop (logand #o444 (permission-bits stat)))
           (make-source-file :path path :failure "Source file has no read permission"))
          (t
           (let ((text (read-text path)))
             (multiple-value-bind (tree problems) (reader:read-source text)
               (make-source-file :path path :text text :stat stat :tree tree :problems problems))))))
    ((or file-error stream-error sb-posix:syscall-error sb-int:stream-decoding-error) (condition)
      (make-source-file :path path :failure condition))))

(defun same-file-p (left right)
  (and (= (sb-posix:stat-dev left) (sb-posix:stat-dev right))
       (= (sb-posix:stat-ino left) (sb-posix:stat-ino right))
       (= (sb-posix:stat-mode left) (sb-posix:stat-mode right))))

(defun write-fixed-text (stream text)
  (write-string text stream))

(defun atomic-replace (file text)
  (let* ((path (source-file-path file))
         (stat (source-file-stat file))
         (name (uiop:native-namestring path))
         (mode (permission-bits stat)))
    (unless (and (plusp (logand #o222 mode)) (sb-posix:access name sb-posix:w-ok))
      (return-from atomic-replace "Source file is read-only"))
    (multiple-value-bind (fd temporary)
        (sb-posix:mkstemp
         (uiop:native-namestring
          (merge-pathnames ".mallet-XXXXXX" (uiop:pathname-directory-pathname path))))
      (unwind-protect
           (let ((stream (sb-sys:make-fd-stream fd :output t :element-type 'character
                                               :external-format :utf-8)))
             (setf fd nil)
             (with-open-stream (output stream)
               (write-fixed-text output text)
               (finish-output output))
             (sb-posix:chmod temporary mode)
             (unless (= mode (permission-bits (sb-posix:stat temporary)))
               (return-from atomic-replace "Could not preserve file permissions"))
             (unless (and (same-file-p stat (sb-posix:lstat name))
                          (string= (source-file-text file) (read-text path))
                          (same-file-p stat (sb-posix:lstat name)))
               (return-from atomic-replace "Source file changed during the fix run"))
             (sb-posix:rename temporary name)
             (setf temporary nil))
        (when fd (sb-posix:close fd))
        (when temporary (sb-posix:unlink temporary))))))

(defun fix-source-file (file rules run-trees line-length indexes project-trees)
  (let* ((path (source-file-path file))
         (original (source-file-text file))
         (name (uiop:native-namestring path))
         (first-diagnostics nil))
    (flet ((result (status diagnostics &optional detail)
             (make-fix-result :path path :status status :diagnostics diagnostics :detail detail)))
      (when (source-file-failure file)
        (return-from fix-source-file (result :read-error nil (source-file-failure file))))
      (let ((index (project:project-index-for-file path name rules indexes))
            (seen (make-hash-table :test #'equal)))
        (loop for source = original then fixed
              for round from 0
              for diagnostics = (lint:lint source name rules :project-index index)
              for problems = (if (zerop round)
                                 (source-file-problems file)
                                 (nth-value 1 (reader:read-source source)))
              for fixed = (unless problems
                            (plan:apply-fixes source diagnostics :run-trees run-trees
                                               :line-length line-length :project-trees project-trees))
              do (when (zerop round) (setf first-diagnostics diagnostics))
                 (when problems
                   (return (result :read-error first-diagnostics problems)))
                 (when (string= source fixed)
                   (return
                     (if (zerop round)
                         (result :unchanged diagnostics)
                         (let ((failure
                                 (handler-case (atomic-replace file fixed)
                                   ((or file-error stream-error sb-posix:syscall-error) (condition)
                                     condition))))
                           (if failure
                               (result :write-error first-diagnostics failure)
                               (result :fixed diagnostics))))))
                 (setf (gethash source seen) t)
                 (when (gethash fixed seen)
                   (return (result :unstable first-diagnostics
                                   "Fixes repeat a previous source state"))))))))

(defun source-path (path)
  (let* ((path (merge-pathnames (etypecase path
                                  (pathname path)
                                  (string (uiop:parse-native-namestring path)))
                                (uiop:getcwd)))
         (directory (uiop:pathname-directory-pathname path)))
    (make-pathname :directory (pathname-directory (or (uiop:directory-exists-p directory) directory))
                   :defaults path)))

(defun other-project-trees (path inputs projects)
  (let ((root (project:project-root path '("qlfile" ".git" ".mallet.lisp"))))
    (multiple-value-bind (trees present-p) (gethash root projects)
      (if present-p
          trees
          (setf (gethash root projects)
                (loop for candidate in (project:project-source-files root)
                      for file = (source-path candidate)
                      unless (gethash file inputs)
                        collect (source-file-tree (read-source-file file))))))))

(defun fix-files (paths rules &key (line-length 100))
  "Fix PATHS and return one result per distinct path, in input order.
Each result carries the remaining diagnostics and, on failure, the reason."
  (check-type paths list)
  (check-type rules list)
  (check-type line-length (integer 1))
  (let ((files (mapcar #'read-source-file
                       (remove-duplicates
                        (mapcar #'source-path paths)
                        :test #'equal :from-end t)))
        (inputs (make-hash-table :test #'equal))
        (projects (make-hash-table :test #'equal))
        (indexes (make-hash-table :test #'equal)))
    (dolist (file files)
      (setf (gethash (source-file-path file) inputs) t))
    (loop for file in files
          collect (fix-source-file
                   file rules
                   (loop for other in files
                         unless (eq file other)
                           collect (unless (source-file-problems other) (source-file-tree other)))
                   line-length indexes
                   (lambda () (other-project-trees (source-file-path file) inputs projects))))))
