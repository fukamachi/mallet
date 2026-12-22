(defpackage #:mallet/core/app/glob
  (:use #:cl)
  (:local-nicknames (#:project #:mallet/core/app/project))
  (:export #:glob-argument-p #:expand-glob))
(in-package #:mallet/core/app/glob)

(defun wildcard-string-p (string)
  (or (find #\* string) (find #\? string)))

(defun glob-argument-p (argument)
  "True when ARGUMENT has * or ? and does not name an existing file or directory."
  (check-type argument string)
  (and (wildcard-string-p argument)
       (let ((path (uiop:parse-native-namestring argument)))
         (not (or (uiop:directory-exists-p path)
                  (uiop:probe-file* path :truename nil))))))

(defun name-matches-p (pattern name)
  "Match NAME, one path segment, against PATTERN with * and ? wildcards."
  (and (or (char/= (char name 0) #\.)
           (char= (char pattern 0) #\.))
       (let ((p 0)
             (n 0)
             (star nil)
             (resume 0))
         (loop while (< n (length name))
               do (cond
                    ((and (< p (length pattern)) (char= (char pattern p) #\*))
                     (setf star p
                           resume n)
                     (incf p))
                    ((and (< p (length pattern))
                          (member (char pattern p) (list #\? (char name n))))
                     (incf p)
                     (incf n))
                    (star
                     (setf p (1+ star)
                           n (incf resume)))
                    (t (return-from name-matches-p nil))))
         (every (lambda (character) (char= character #\*)) (subseq pattern p)))))

(defun file-status (path)
  "Return the status of the native PATH, following symbolic links, or NIL."
  (handler-case (sb-posix:stat path)
    (sb-posix:syscall-error () nil)))

(defun directory-path-p (path)
  (let ((status (file-status path)))
    (and status (sb-posix:s-isdir (sb-posix:stat-mode status)))))

(defun entry-names (directory)
  "Names in the native DIRECTORY, a string ending in a slash or empty for the current one."
  (handler-case
      (let ((entries (sb-posix:opendir (merge-pathnames
                                        (uiop:parse-native-namestring
                                         (if (string= directory "") "./" directory)
                                         :ensure-directory t)
                                        (uiop:getcwd)))))
        (unwind-protect
             (loop for entry = (sb-posix:readdir entries)
                   until (sb-alien:null-alien entry)
                   for name = (sb-posix:dirent-name entry)
                   unless (member name '("." "..") :test #'string=)
                     collect name)
          (sb-posix:closedir entries)))
    (sb-posix:syscall-error () nil)))

(defun skipped-directory-p (path)
  (and (directory-path-p path)
       (project:excluded-directory-p
        (uiop:parse-native-namestring path :ensure-directory t))))

(defun directory-tree (directory ancestors)
  "DIRECTORY and the directories under it that **/ enters."
  (let* ((status (file-status (if (string= directory "") "." directory)))
         (identity (when status
                     (cons (sb-posix:stat-dev status) (sb-posix:stat-ino status)))))
    ;; A symbolic link to an ancestor would otherwise be walked forever.
    (unless (member identity ancestors :test #'equal)
      (cons directory
            (loop for name in (entry-names directory)
                  for path = (concatenate 'string directory name)
                  when (and (char/= (char name 0) #\.)
                            (directory-path-p path)
                            (not (skipped-directory-p path)))
                    nconc (directory-tree (concatenate 'string path "/")
                                          (cons identity ancestors)))))))

(defun match-segments (directory segments recursive)
  "Paths under DIRECTORY that match SEGMENTS. RECURSIVE is true after **/."
  (destructuring-bind (segment &rest more) segments
    (flet ((descend (name)
             (let ((path (concatenate 'string directory name)))
               (cond
                 ((null more) (when (file-status path) (list path)))
                 ((directory-path-p path)
                  (match-segments (concatenate 'string path "/") more recursive))))))
      (cond
        ;; A trailing slash: only directories matched the segments before it.
        ((string= segment "")
         (if more
             (match-segments directory more recursive)
             (list (if (string= directory "") "./" directory))))
        ((and more (string= segment "**"))
         (loop for found in (directory-tree directory nil)
               nconc (match-segments found more t)))
        ((wildcard-string-p segment)
         (loop for name in (entry-names directory)
               when (and (name-matches-p segment name)
                         (not (and recursive
                                   (skipped-directory-p (concatenate 'string directory name)))))
                 nconc (descend name)))
        (t (descend segment))))))

(defun expand-glob (pattern)
  "Return the existing paths that match PATTERN, sorted and without duplicates."
  (check-type pattern string)
  (let* ((segments (uiop:split-string pattern :separator "/"))
         (absolute (string= (first segments) "")))
    (sort (remove-duplicates
           (match-segments (if absolute "/" "") (if absolute (rest segments) segments) nil)
           :test #'string=)
          #'string<)))
