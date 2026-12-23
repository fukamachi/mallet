(defpackage #:mallet/core/app/fix-files
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:node #:mallet/core/syntax/node)
                    (#:plan #:mallet/core/app/fix-plan)
                    (#:project #:mallet/core/app/project)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:rule #:mallet/core/rule/rule)
                    (#:trivia #:mallet/core/syntax/trivia))
  (:export #:fix-files #:fix-file-groups #:fix-result-path #:fix-result-status #:fix-result-diagnostics
           #:fix-result-detail #:fix-result-text #:fix-result-edit-rounds))
(in-package #:mallet/core/app/fix-files)

(defstruct fix-result
  path status diagnostics detail text edit-rounds original-diagnostics package-names)

(defstruct source-file
  path text tree problems stat failure)

(defvar *syntax-for* (constantly nil)
  "Called with a file, gives the reader syntaxes to read it with.")

(defun file-syntax (path)
  (funcall *syntax-for* path))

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
             (multiple-value-bind (tree problems) (reader:read-source text :syntax (file-syntax path))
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
        (unwind-protect
             (when fd (sb-posix:close fd))
          (when temporary (sb-posix:unlink temporary)))))))

(defun blocking-problems (problems)
  "The PROBLEMS that keep a file from being fixed."
  (remove nil problems :key #'reader:read-problem-effect))

(defun fix-source-file (file rules run-trees line-length indexes &optional package-check start-text)
  (let* ((path (source-file-path file))
         (original (or start-text (source-file-text file)))
         (name (uiop:native-namestring path))
         (first-diagnostics nil)
         (edit-rounds nil)
         (package-names nil))
    (flet ((result (status diagnostics &optional detail text)
             (make-fix-result :path path :status status :diagnostics diagnostics :detail detail
                              :text text :original-diagnostics first-diagnostics
                              :package-names (when (eq status :fixed) package-names)
                              :edit-rounds (when (eq status :fixed) (nreverse edit-rounds)))))
      (when (source-file-failure file)
        (return-from fix-source-file (result :read-error nil (source-file-failure file))))
      (let ((index (project:project-index-for-file path name rules indexes *syntax-for*))
            (syntax (file-syntax path))
            (seen (make-hash-table :test #'equal)))
        (loop with fixed
              for source = original then fixed
              for round from 0
              for diagnostics = (lint:lint source name rules :project-index index :syntax syntax)
              for problems = (blocking-problems
                              (if (and (zerop round) (null start-text))
                                  (source-file-problems file)
                                  (nth-value 1 (reader:read-source source :syntax syntax))))
              do (when (zerop round) (setf first-diagnostics diagnostics))
                 (when problems
                   (return (result :read-error first-diagnostics problems)))
                 (multiple-value-bind (updated applied names)
                     (if package-check
                         (plan:apply-fixes source diagnostics :line-length line-length
                                           :edit-allowed-p (lambda (edit)
                                                             (funcall package-check source edit))
                                           :syntax syntax)
                         (plan:apply-fixes source diagnostics :run-trees run-trees
                                           :original-tree (source-file-tree file)
                                           :line-length line-length :syntax syntax))
                   (setf fixed updated)
                   (setf package-names (nconc names package-names))
                   (when applied (push applied edit-rounds)))
                 (when (string= source fixed)
                   (return
                     (if (zerop round)
                         (result :unchanged diagnostics)
                         (result :fixed diagnostics nil fixed))))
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

(defun readable-package-source-p (stat)
  (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
       (plusp (logand #o444 (permission-bits stat)))))

(defun read-package-scan-text (path)
  (handler-case
      (when (readable-package-source-p (sb-posix:stat path))
        (read-text path))
    ((or file-error stream-error sb-posix:syscall-error) () nil)))

(defstruct fix-job
  file rules ordinary result names external (state :pending))

(defstruct package-uses
  (paths-by-name (make-hash-table :test #'equalp))
  (unreadable 0))

(defun map-occurring-names (function text candidates)
  "Call FUNCTION with the names TEXT holds, strings and comments included.
A name of CANDIDATES with a border character in it has to be searched for."
  (trivia:map-source-names function text)
  (trivia:map-adjacent-names function text
                             (loop for (nil open close) in node:*brackets*
                                   collect open collect close))
  (trivia:map-bounded-words function text)
  (loop for name being the hash-keys of candidates
        when (and (not (trivia:bounded-word-p name)) (trivia:name-bounded-p name text))
          do (funcall function name)))

(defun source-names (text candidates)
  (when text
    (let ((names (make-hash-table :test #'equalp)))
      (map-occurring-names (lambda (name) (setf (gethash name names) t)) text candidates)
      names)))

(defun name-paths (uses name)
  (gethash name (package-uses-paths-by-name uses)))

(defun update-package-uses (uses path old-names new-names &optional notify)
  (when old-names
    (maphash (lambda (name present)
               (declare (ignore present))
               (unless (and new-names (gethash name new-names))
                 (let ((paths (name-paths uses name)))
                   (remhash path paths)
                   (when (and notify (<= (hash-table-count paths) 1))
                     (funcall notify name)))))
             old-names))
  (when new-names
    (maphash (lambda (name present)
               (declare (ignore present))
               (let ((paths (or (name-paths uses name)
                                (setf (gethash name (package-uses-paths-by-name uses))
                                      (make-hash-table :test #'equal)))))
                 (setf (gethash path paths) t)))
             new-names))
  (cond
    ((and old-names (null new-names)) (incf (package-uses-unreadable uses)))
    ((and (null old-names) new-names) (decf (package-uses-unreadable uses)))))

(defun add-package-uses (uses path names)
  (incf (package-uses-unreadable uses))
  (update-package-uses uses path nil names))

(defun other-package-uses-p (uses name path)
  (let ((paths (name-paths uses name)))
    (or (plusp (package-uses-unreadable uses))
        (and paths (< (if (gethash path paths) 1 0) (hash-table-count paths))))))

(defconstant +package-scan-file-limit+ (* 4 1024 1024))
(defconstant +package-scan-byte-limit+ (* 64 1024 1024))

(defun package-scan-byte-limit (size remaining)
  (cond
    ((< +package-scan-file-limit+ size) "4 MiB per file")
    ((< remaining size) "64 MiB total source")))

(defun preview-package-source-size (text remaining)
  (let ((size (length text))
        (limit (min remaining +package-scan-file-limit+)))
    (when (<= size limit)
      (setf size 0)
      (loop for character across text
            for code = (char-code character)
            do (incf size (cond ((< code #x80) 1)
                                ((< code #x800) 2)
                                ((< code #x10000) 3)
                                (t 4)))
            when (< limit size)
              do (return)))
    size))

(defun read-package-source-bytes (path stat remaining)
  (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
    (unwind-protect
         (when (same-file-p stat (sb-posix:fstat fd))
           (let* ((descriptor fd)
                  (capacity (1+ (min remaining +package-scan-file-limit+)))
                  (size (min capacity (sb-posix:stat-size stat)))
                  (bytes (make-array size :element-type '(unsigned-byte 8)))
                  (stream (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8))))
             (setf fd nil)
             (with-open-stream (input stream)
               (loop with start = 0
                     for count = (read-sequence bytes input :start start)
                     for extra = (when (and (= (length bytes) count) (< count capacity))
                                   (read-byte input nil nil))
                     unless extra
                       return (when (same-file-p stat (sb-posix:fstat descriptor))
                                (values bytes count))
                     do (let ((buffer (make-array (min capacity (max 4096 (* 2 count)))
                                                  :element-type '(unsigned-byte 8))))
                          (replace buffer bytes)
                          (setf (aref buffer count) extra
                                bytes buffer
                                start (1+ count)))))))
      (when fd (sb-posix:close fd)))))

(defun note-package-source-names (text candidates used-names)
  (map-occurring-names
   (lambda (name)
     (let ((candidate (gethash name candidates)))
       (when candidate (setf (gethash candidate used-names) t))))
   text candidates))

(defun attached-name-p (name text)
  "Find NAME in TEXT, ignoring case, with no ASCII letter or digit beside it."
  (flet ((word-at-p (index)
           (and (< -1 index (length text))
                (< (char-code (char text index)) 128)
                (alphanumericp (char text index)))))
    (loop for start = (search name text :test #'char-equal)
            then (search name text :test #'char-equal :start2 (1+ start))
          while start
          thereis (not (or (word-at-p (1- start)) (word-at-p (+ start (length name))))))))

(defun unread-text (path text)
  "TEXT when it holds unread code.  Only such a text is kept: the scan's texts are large."
  (when (blocking-problems (nth-value 1 (reader:read-source text :syntax (file-syntax path))))
    text))

(defun report-package-scan-limit (root limit)
  (format *error-output* "~&Package scan for ~A exceeded the limit of ~A.~%"
          (uiop:native-namestring root) limit))

(defun scan-package-project (root jobs candidates preview-texts)
  (multiple-value-bind (paths complete-p limit) (project:package-scan-files root)
    (when limit (report-package-scan-limit root limit))
    (when complete-p
      (let ((used-names (make-hash-table :test #'equalp))
            (unread-texts nil)
            (remaining +package-scan-byte-limit+))
        (flet ((check-byte-limit (size)
                 (let ((read-limit (package-scan-byte-limit size remaining)))
                   (when read-limit
                     (report-package-scan-limit root read-limit)
                     (return-from scan-package-project nil)))))
          (dolist (path paths (lambda (name)
                                (or (gethash name used-names)
                                    (some (lambda (text) (and text (attached-name-p name text))) unread-texts))))
            (let* ((job (gethash path jobs))
                   (preview (when (and (null job) preview-texts) (gethash path preview-texts))))
              (cond
                (preview
                 (let ((size (preview-package-source-size preview remaining)))
                   (check-byte-limit size)
                   (decf remaining size)
                   (push (unread-text path preview) unread-texts)
                   (note-package-source-names preview candidates used-names)))
                (t
                 (let ((stat (sb-posix:stat path)))
                   (unless (readable-package-source-p stat)
                     (return-from scan-package-project nil))
                   (check-byte-limit (sb-posix:stat-size stat))
                   (cond
                     (job
                      (decf remaining (sb-posix:stat-size stat))
                      (let ((file (fix-job-file job)))
                        (when (blocking-problems (source-file-problems file))
                          (push (source-file-text file) unread-texts))))
                     (t
                      (multiple-value-bind (bytes count)
                          (read-package-source-bytes path stat remaining)
                        (unless bytes (return-from scan-package-project nil))
                        (check-byte-limit count)
                        (decf remaining count)
                        (let ((text (sb-ext:octets-to-string bytes :end count
                                                             :external-format :utf-8)))
                          (push (unread-text path text) unread-texts)
                          (note-package-source-names text candidates used-names)))))))))))))))

(defun package-project-uses (path jobs projects candidates preview-texts)
  (handler-case
      (let ((root (project:project-root path '("qlfile" ".git" ".mallet.lisp") t)))
        (multiple-value-bind (uses scanned-p) (gethash root projects)
          (if scanned-p
              uses
              (setf (gethash root projects)
                    (handler-case
                        (scan-package-project root jobs candidates preview-texts)
                      ((or file-error stream-error sb-posix:syscall-error
                           sb-int:character-decoding-error) () nil))))))
    ((or file-error sb-posix:syscall-error sb-int:character-decoding-error) () nil)))

(defun pending-package-edits-p (result)
  (and (member (fix-result-status result) '(:unchanged :fixed))
       (some (lambda (diagnostic)
               (some #'rule:edit-package-entry (rule:diagnostic-edits diagnostic)))
             (fix-result-diagnostics result))))

(defun original-fix-result (job status &optional detail)
  (make-fix-result :path (source-file-path (fix-job-file job))
                   :status status :detail detail
                   :diagnostics (fix-result-original-diagnostics (fix-job-ordinary job))))

(defun package-fix-result (job base projected candidates line-length indexes &optional wait-for-name)
  (let* ((file (fix-job-file job))
         (path (source-file-path file))
         (external (fix-job-external job)))
    (if (and external (pending-package-edits-p base))
        (let ((result
                (fix-source-file
                 file (fix-job-rules job) nil line-length indexes
                 (lambda (source edit)
                   (let ((entry (rule:edit-package-entry edit)))
                     (when entry
                       (destructuring-bind (name &rest own-ranges) entry
                         (when (and name
                                    (gethash name candidates)
                                    (not (funcall external name))
                                    (not (trivia:source-name-occurs-p
                                          name (trivia:blank-ranges source own-ranges))))
                           (cond
                             ((not (other-package-uses-p projected name path)) t)
                             (wait-for-name (funcall wait-for-name name) nil)))))))
                 (fix-result-text base))))
          (case (fix-result-status result)
            (:unchanged base)
            (:fixed
             (setf (fix-result-edit-rounds result)
                   (append (fix-result-edit-rounds base) (fix-result-edit-rounds result))
                   (fix-result-package-names result)
                   (append (fix-result-package-names base) (fix-result-package-names result)))
             result)
            (t (original-fix-result job (fix-result-status result) (fix-result-detail result)))))
        base)))

(defun job-source-text (job preview-texts)
  (let ((file (fix-job-file job)))
    (or (source-file-text file)
        (when preview-texts (gethash (source-file-path file) preview-texts))
        (read-package-scan-text (source-file-path file)))))

(defun set-job-names (job projected candidates text &optional notify)
  (let ((names (source-names text candidates)))
    (update-package-uses projected (source-file-path (fix-job-file job))
                         (fix-job-names job) names notify)
    (setf (fix-job-names job) names)))

(defun plan-package-fixes (jobs by-path projected candidates line-length indexes preview-texts)
  (let ((projects (make-hash-table :test #'equal))
        (waiting (make-hash-table :test #'equalp))
        (queued (make-hash-table :test #'eq))
        (queue nil))
    (dolist (job jobs)
      (when (pending-package-edits-p (fix-job-result job))
        (setf (fix-job-external job)
              (package-project-uses (source-file-path (fix-job-file job))
                                    by-path projects candidates preview-texts))
        (when (fix-job-external job)
          (setf (gethash job queued) t)
          (push job queue))))
    (setf queue (nreverse queue))
    (loop while queue
          for job = (pop queue)
          for base = (fix-job-result job)
          do (remhash job queued)
             (let ((result (package-fix-result
                            job base projected candidates line-length indexes
                            (lambda (name)
                              (let ((waiters (or (gethash name waiting)
                                                 (setf (gethash name waiting)
                                                       (make-hash-table :test #'eq)))))
                                (setf (gethash job waiters) t))))))
               (unless (eq base result)
                 (setf (fix-job-result job) result)
                 (set-job-names
                  job projected candidates
                  (or (fix-result-text result) (job-source-text job preview-texts))
                  (lambda (name)
                    (let ((waiters (gethash name waiting)))
                      (when waiters
                        (remhash name waiting)
                        (maphash (lambda (waiting-job present)
                                   (declare (ignore present))
                                   (unless (gethash waiting-job queued)
                                     (setf (gethash waiting-job queued) t)
                                     (push waiting-job queue)))
                                 waiters))))))))))

(defun save-fix-result (job preview-texts)
  (let ((result (fix-job-result job)))
    (when (eq :fixed (fix-result-status result))
      (let ((failure (handler-case
                         (save-fixed-text (fix-job-file job) (fix-result-text result) preview-texts)
                       ((or file-error stream-error sb-posix:syscall-error) (condition) condition))))
        (when failure
          (setf (fix-job-result job) (original-fix-result job :write-error failure)))))))

(defun save-fix-jobs (jobs by-path possible-uses projected candidates line-length indexes preview-texts)
  (labels ((save-job (job stack)
             (when (eq :pending (fix-job-state job))
               (setf (fix-job-state job) :saving)
               (let ((path (source-file-path (fix-job-file job)))
                     (planned (fix-job-result job)))
                 (loop
                   for names = (fix-result-package-names (fix-job-result job))
                   do (dolist (name names)
                        (let ((paths (name-paths possible-uses name)))
                          (when paths
                            (loop for other being the hash-keys of paths
                                  while (eq :saving (fix-job-state job))
                                  unless (equal path other)
                                    do (save-dependency (gethash other by-path) (cons job stack))))))
                   while (and (eq :saving (fix-job-state job))
                              (some (lambda (name) (other-package-uses-p projected name path))
                                    names))
                   do (setf (fix-job-result job)
                            (package-fix-result job (fix-job-ordinary job) projected
                                                candidates line-length indexes)))
                 (save-fix-result job preview-texts)
                 (when (and projected (not (eq planned (fix-job-result job))))
                   (let ((result (fix-job-result job)))
                     (set-job-names job projected candidates
                                    (or (fix-result-text result)
                                        (if (eq :write-error (fix-result-status result))
                                            (or (when preview-texts (gethash path preview-texts))
                                                (read-package-scan-text path))
                                            (job-source-text job preview-texts))))))
                 (setf (fix-job-state job) :saved))))
           (save-dependency (job stack)
             (if (eq :saving (fix-job-state job))
                 (loop for dependent in stack
                       do (setf (fix-job-state dependent) :blocked
                                (fix-job-result dependent) (fix-job-ordinary dependent))
                       until (eq job dependent))
                 (save-job job stack))))
    (dolist (job jobs)
      (save-job job nil))))

(defun fix-files (paths rules &key (line-length 100) preview-texts (syntax-for (constantly nil)))
  "Fix PATHS and return one result per distinct path, in input order.
Each result carries the remaining diagnostics and either the rewritten text or the failure reason, when applicable.
When PREVIEW-TEXTS is supplied, record rewrites in that hash table instead of on disk.
SYNTAX-FOR, called with a file, gives the reader syntaxes to read it with."
  (check-type paths list)
  (check-type rules list)
  (fix-file-groups (list (cons rules paths)) :line-length line-length :preview-texts preview-texts
                   :syntax-for syntax-for))

(defun plan-fix-group (paths rules seen line-length indexes preview-texts)
  (let* ((files (loop for argument in paths
                      for path = (source-path argument)
                      unless (gethash path seen)
                        collect (read-source-file path preview-texts)
                        and do (setf (gethash path seen) t)))
         (run-trees (loop for file in files
                          when (and (not (blocking-problems (source-file-problems file)))
                                    (source-file-tree file))
                            collect it)))
    (loop for file in files
          for result = (fix-source-file file rules run-trees line-length indexes)
          collect (make-fix-job :file file :rules rules :ordinary result :result result))))

(defun fix-file-groups (groups &key (line-length 100) preview-texts (syntax-for (constantly nil)))
  "Fix groups of (RULES . PATHS) with shared package-use checks."
  (check-type groups list)
  (check-type line-length (integer 1))
  (check-type preview-texts (or null hash-table))
  (check-type syntax-for function)
  (let* ((*syntax-for* syntax-for)
         (seen (make-hash-table :test #'equal))
         (indexes (make-hash-table :test #'equal))
         (jobs (loop for (rules . paths) in groups
                     nconc (plan-fix-group paths rules seen line-length indexes preview-texts)))
         (by-path (make-hash-table :test #'equal))
         (possible-uses nil)
         (projected nil)
         (candidates (make-hash-table :test #'equalp)))
    (when (some (lambda (job) (pending-package-edits-p (fix-job-result job))) jobs)
      (setf possible-uses (make-package-uses)
            projected (make-package-uses))
      (dolist (job jobs)
        (dolist (diagnostic (fix-result-diagnostics (fix-job-result job)))
          (dolist (edit (rule:diagnostic-edits diagnostic))
            (let ((name (first (rule:edit-package-entry edit))))
              (when name (setf (gethash name candidates) name))))))
      (dolist (job jobs)
        (let* ((path (source-file-path (fix-job-file job)))
               (names (source-names (job-source-text job preview-texts) candidates))
               (text (fix-result-text (fix-job-result job)))
               (planned (if text (source-names text candidates) names)))
          (setf (gethash path by-path) job
                (fix-job-names job) planned)
          (add-package-uses possible-uses path names)
          (add-package-uses possible-uses path planned)
          (add-package-uses projected path planned)))
      (maphash (lambda (name paths)
                 (declare (ignore paths))
                 (setf (gethash name candidates) name))
               (package-uses-paths-by-name possible-uses))
      (plan-package-fixes jobs by-path projected candidates line-length indexes preview-texts))
    (save-fix-jobs jobs by-path possible-uses projected candidates line-length indexes preview-texts)
    (mapcar #'fix-job-result jobs)))
