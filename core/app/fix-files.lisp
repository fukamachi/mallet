(defpackage #:mallet/core/app/fix-files
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:plan #:mallet/core/app/fix-plan)
                    (#:project #:mallet/core/app/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:trivia #:mallet/core/syntax/trivia))
  (:export #:fix-files #:fix-result-path #:fix-result-status #:fix-result-diagnostics
           #:fix-result-detail #:fix-result-text #:fix-result-edit-rounds))
(in-package #:mallet/core/app/fix-files)

(defstruct fix-result
  path status diagnostics detail text edit-rounds)

(defstruct source-file
  path text tree problems stat failure)

(defun read-text (path)
  (uiop:read-file-string path :external-format :utf-8))

(defun permission-bits (stat)
  (logand #o7777 (sb-posix:stat-mode stat)))

(defun read-source-file (path &optional preview-texts)
  (handler-case
      (let ((stat (sb-posix:lstat path)))
        (cond
          ((not (sb-posix:s-isreg (sb-posix:stat-mode stat)))
           (make-source-file :path path :failure "Source path is not a regular file"))
          ((zerop (logand #o444 (permission-bits stat)))
           (make-source-file :path path :failure "Source file has no read permission"))
          (t
           (let ((text (or (when preview-texts (gethash path preview-texts))
                           (read-text path))))
             (multiple-value-bind (tree problems) (reader:read-source text)
               (make-source-file :path path :text text :stat stat :tree tree :problems problems))))))
    ((or file-error stream-error sb-posix:syscall-error) (condition)
      (make-source-file :path path :failure condition))))

(defun same-file-p (left right)
  (and (= (sb-posix:stat-dev left) (sb-posix:stat-dev right))
       (= (sb-posix:stat-ino left) (sb-posix:stat-ino right))
       (= (sb-posix:stat-mode left) (sb-posix:stat-mode right))
       (= (sb-posix:stat-size left) (sb-posix:stat-size right))
       (= (sb-posix:stat-mtime left) (sb-posix:stat-mtime right))
       (= (sb-posix:stat-uid left) (sb-posix:stat-uid right))
       (= (sb-posix:stat-gid left) (sb-posix:stat-gid right))
       ;; Replacing an earlier hard link also changes ctime on the original inode.
       (or (= (sb-posix:stat-ctime left) (sb-posix:stat-ctime right))
           (< (sb-posix:stat-nlink right) (sb-posix:stat-nlink left)))))

(defun write-fixed-text (stream text)
  (write-string text stream))

(defun save-fixed-text (file text preview-texts)
  (declare (notinline sb-posix:chmod))
  (let* ((path (source-file-path file))
         (stat (source-file-stat file))
         (name (uiop:native-namestring path))
         (parent (uiop:native-namestring (uiop:pathname-directory-pathname path)))
         (mode (permission-bits stat)))
    (unless (and (plusp (logand #o222 mode)) (sb-posix:access name sb-posix:w-ok))
      (return-from save-fixed-text "Source file is read-only"))
    (unless (and (plusp (logand #o222 (permission-bits (sb-posix:stat parent))))
                 (sb-posix:access parent (logior sb-posix:w-ok sb-posix:x-ok)))
      (return-from save-fixed-text "Source directory is not writable or searchable"))
    (when preview-texts
      (setf (gethash path preview-texts) text)
      (return-from save-fixed-text nil))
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
               (return-from save-fixed-text "Could not preserve file permissions"))
             (unless (and (same-file-p stat (sb-posix:lstat name))
                          (let ((current (read-text path)))
                            (and (same-file-p stat (sb-posix:lstat name))
                                 (string= (source-file-text file) current))))
               (return-from save-fixed-text "Source file changed during the fix run"))
             (sb-posix:rename temporary name)
             (setf temporary nil))
        (when fd (sb-posix:close fd))
        (when temporary (sb-posix:unlink temporary))))))

(defun fix-source-file (file rules run-trees line-length indexes preview-texts &optional package-check)
  (let* ((path (source-file-path file))
         (original (source-file-text file))
         (name (uiop:native-namestring path))
         (first-diagnostics nil)
         (edit-rounds nil))
    (flet ((result (status diagnostics &optional detail text)
             (make-fix-result :path path :status status :diagnostics diagnostics :detail detail
                              :text text :edit-rounds (when (eq status :fixed)
                                                       (nreverse edit-rounds)))))
      (when (source-file-failure file)
        (return-from fix-source-file (result :read-error nil (source-file-failure file))))
      (let ((index (project:project-index-for-file path name rules indexes))
            (seen (make-hash-table :test #'equal)))
        (loop with fixed
              for source = original then fixed
              for round from 0
              for diagnostics = (lint:lint source name rules :project-index index)
              for problems = (if (zerop round)
                                 (source-file-problems file)
                                 (nth-value 1 (reader:read-source source)))
              do (when (zerop round) (setf first-diagnostics diagnostics))
                 (when problems
                   (return (result :read-error first-diagnostics problems)))
                 (multiple-value-bind (updated applied)
                     (if package-check
                         (plan:apply-fixes source diagnostics :line-length line-length
                                           :edit-allowed-p (lambda (edit)
                                                             (funcall package-check source edit)))
                         (plan:apply-fixes source diagnostics :run-trees run-trees
                                           :line-length line-length))
                   (setf fixed updated)
                   (when applied (push applied edit-rounds)))
                 (when (string= source fixed)
                   (return
                     (if (zerop round)
                         (result :unchanged diagnostics)
                         (let ((failure
                                 (handler-case (save-fixed-text file fixed preview-texts)
                                   ((or file-error stream-error sb-posix:syscall-error) (condition)
                                     condition))))
                           (if failure
                               (result :write-error first-diagnostics failure)
                               (result :fixed diagnostics nil fixed))))))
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

(defun read-package-scan-text (path)
  (handler-case
      (let ((mode (sb-posix:stat-mode (sb-posix:stat path))))
        (when (and (sb-posix:s-isreg mode) (plusp (logand #o444 mode)))
          (read-text path)))
    ((or file-error stream-error sb-posix:syscall-error) () nil)))

(defun package-scan-texts (path inputs preview-texts)
  (handler-case
      (let ((root (project:project-root path '("qlfile" ".git" ".mallet.lisp") t)))
        (multiple-value-bind (paths complete-p) (project:package-scan-files root)
          (when complete-p
            (let ((texts (loop for other in (union inputs paths :test #'equal)
                               unless (equal path other)
                                 collect (or (when preview-texts (gethash other preview-texts))
                                             (read-package-scan-text other)))))
              (values texts (not (member nil texts)))))))
    ((or file-error sb-posix:syscall-error) () nil)))

(defun package-edit-check (path inputs preview-texts)
  (let ((scanned-p nil)
        (complete-p nil)
        (texts nil))
    (lambda (source edit)
      (let ((entry (rule:edit-package-entry edit)))
        (when entry
          (unless scanned-p
            (multiple-value-setq (texts complete-p) (package-scan-texts path inputs preview-texts))
            (setf scanned-p t))
          (destructuring-bind (name start end) entry
            (and complete-p name
                 (not (or (trivia:source-name-occurs-p name source :end start)
                          (trivia:source-name-occurs-p name source :start end)
                          (some (lambda (text) (trivia:source-name-occurs-p name text))
                                texts))))))))))

(defun pending-package-edits-p (result)
  (and (member (fix-result-status result) '(:unchanged :fixed))
       (some (lambda (diagnostic)
               (some #'rule:edit-package-entry (rule:diagnostic-edits diagnostic)))
             (fix-result-diagnostics result))))

(defun fix-files (paths rules &key (line-length 100) preview-texts)
  "Fix PATHS and return one result per distinct path, in input order.
Each result carries the remaining diagnostics and either the rewritten text or the failure reason, when applicable.
When PREVIEW-TEXTS is supplied, record rewrites in that hash table instead of on disk."
  (check-type paths list)
  (check-type rules list)
  (check-type line-length (integer 1))
  (check-type preview-texts (or null hash-table))
  (let* ((inputs (remove-duplicates (mapcar #'source-path paths) :test #'equal :from-end t))
         (files (loop for path in inputs collect (read-source-file path preview-texts)))
         (indexes (make-hash-table :test #'equal))
         (results (loop for file in files
                        collect (fix-source-file
                                 file rules
                                 (loop for other in files
                                       unless (or (eq file other) (source-file-problems other))
                                         collect (source-file-tree other))
                                 line-length indexes preview-texts))))
    (loop for file in files
          for path in inputs
          for result in results
          collect (cond
                    ((pending-package-edits-p result)
                     (let ((package-result
                             (fix-source-file
                              (if (eq :fixed (fix-result-status result))
                                  (read-source-file path preview-texts)
                                  file)
                              rules nil line-length indexes preview-texts
                              (package-edit-check path inputs preview-texts))))
                       (case (fix-result-status package-result)
                         (:unchanged result)
                         (:fixed
                          (setf (fix-result-edit-rounds package-result)
                                (append (fix-result-edit-rounds result)
                                        (fix-result-edit-rounds package-result)))
                          package-result)
                         (otherwise package-result))))
                    (t result)))))
