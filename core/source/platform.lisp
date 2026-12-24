(defpackage #:mallet/core/source/platform
  (:use #:cl)
  (:export #:system-error #:decoding-error #:interrupt #:unsupported-lisp
           #:require-write-support #:unknown-character #:source-features
           #:file-status #:status-directory-p #:status-regular-p #:status-readable-p
           #:status-size #:status-identity #:status-permissions #:same-status-p
           #:existing-file #:map-directory-names #:directory-files #:subdirectories
           #:read-file-text #:call-with-text-file
           #:read-file-octets #:decode-octets #:path-writable-p #:call-with-replacement-file))
(in-package #:mallet/core/source/platform)

;;; Everything that depends on the Lisp implementation is in this file.  On SBCL files are
;;; read and written through sb-posix.  Other Lisps only read: what writes a file refuses.

;;; Conditions

#+sbcl
(deftype system-error () 'sb-posix:syscall-error)

#-sbcl
(define-condition system-error (error)
  ((path :initarg :path :reader system-error-path))
  (:report (lambda (condition stream)
             (format stream "Cannot access ~A" (system-error-path condition)))))

#+sbcl
(deftype decoding-error () 'sb-int:character-decoding-error)

#-sbcl
(define-condition decoding-error (stream-error)
  ()
  (:report "The file is not valid UTF-8"))

(deftype interrupt ()
  "The condition signaled when the user interrupts the program."
  #+sbcl 'sb-sys:interactive-interrupt
  #+miser 'miser-sys:interactive-interrupt
  #-(or sbcl miser) nil)

(define-condition unsupported-lisp (error)
  ((operation :initarg :operation :reader unsupported-lisp-operation))
  (:report (lambda (condition stream)
             (format stream "~A is not supported on this Lisp (~A).~%~
                             --fix, --fix-dry-run and --init need Mallet on SBCL."
                     (unsupported-lisp-operation condition) (lisp-implementation-type)))))

(defun require-write-support (operation)
  "Signal UNSUPPORTED-LISP on a Lisp where Mallet writes no files.
OPERATION, a string, names what was asked for."
  (check-type operation string)
  #-sbcl (error 'unsupported-lisp :operation operation)
  nil)

(defun unknown-character ()
  "What to read for a character whose name this Lisp does not know, or NIL to reject it.
Only SBCL knows every name that SBCL accepts."
  #+sbcl nil
  #-sbcl (code-char #xFFFD))

;;; The features that a file is read for

#-sbcl
(defparameter *sbcl-features*
  '(:sbcl :ansi-cl :common-lisp :ieee-floating-point :package-local-nicknames
    :gencgc :sb-ldb :sb-package-locks :sb-thread :sb-unicode)
  "The features that name SBCL and what it has.")

#-sbcl
(defparameter *system-features*
  '(:asdf :asdf2 :asdf3 :asdf3.1 :asdf3.2 :asdf3.3 :asdf-unicode
    :os-unix :os-macosx :os-windows :unix :linux :darwin :bsd :freebsd :win32
    :x86-64 :arm64 :64-bit :little-endian :big-endian)
  "The features that name something other than the Lisp implementation.")

(defun source-features ()
  "The features that decide which branch of a reader conditional a rule sees.
They are those of SBCL on every Lisp, so that each reports the same."
  #+sbcl *features*
  #-sbcl (append *sbcl-features* (intersection *system-features* *features*)))

;;; The status of a file

#-sbcl
(defun native-path (path)
  "PATH, a pathname or a native namestring, as an absolute native namestring."
  (let ((name (if (pathnamep path) (uiop:native-namestring path) path)))
    (if (uiop:string-prefix-p "/" name)
        name
        (concatenate 'string (uiop:native-namestring (uiop:getcwd)) name))))

#-sbcl
(defun native-kind (name)
  "The kind of the file NAME, following links: :REGULAR, :DIRECTORY, :OTHER or NIL for none.
Opening a file to find out would wait forever on a named pipe."
  ;; mallet:suppress double-colon-access -- Miser exports no way to tell a special file.
  #+miser
  (let ((status (miser-internal/kernel/primitives::%primitive 'os-stat name)))
    (when (vectorp status)
      (case (svref status 0) (0 :regular) (1 :directory) (otherwise :other))))
  ;; mallet:suppress double-colon-access -- Nor does Clysm, in a native program
  #+clysm-native
  (case (system::%native-file-kind name) (0 nil) (1 :regular) (2 :directory) (otherwise :other))
  ;; mallet:suppress double-colon-access -- or on Node.js.
  #+(and clysm (not clysm-native))
  (let ((status (ignore-errors (js:call (system::%host-fs) "statSync" name))))
    (cond ((null status) nil)
          ((js:call status "isFile") :regular)
          ((js:call status "isDirectory") :directory)
          (t :other)))
  #-(or miser clysm)
  (let ((path (uiop:parse-native-namestring name)))
    (cond ((uiop:directory-exists-p path) :directory)
          ((probe-file path) :regular))))

#-sbcl
(defun native-truename (name)
  (string-right-trim "/" (uiop:native-namestring (truename (uiop:parse-native-namestring name)))))

#-sbcl
(defun symbolic-link-p (name)
  "True when the last part of the absolute native NAME is a symbolic link."
  (let* ((name (string-right-trim "/" name))
         (start (1+ (or (position #\/ name :from-end t) -1))))
    (handler-case
        (string/= (native-truename name)
                  (concatenate 'string (native-truename (subseq name 0 start))
                               "/" (subseq name start)))
      ;; Clysm takes no truename of a name with an asterisk.
      (file-error () nil))))

#-sbcl
(defun listed-p (name)
  "True when its directory lists the absolute native NAME, as it does a link to nothing."
  (let ((start (1+ (position #\/ name :from-end t))))
    (and (eq :directory (native-kind (subseq name 0 start)))
         (member (subseq name start) (directory-names (subseq name 0 start)) :test #'string=))))

#-sbcl
(defstruct status
  name kind)

(defun file-status (path &key (follow-links-p t))
  "The status of the file PATH, a pathname or a native namestring.
That of a symbolic link itself when FOLLOW-LINKS-P is false. Signal SYSTEM-ERROR
when there is no such file."
  #+sbcl (if follow-links-p (sb-posix:stat path) (sb-posix:lstat path))
  #-sbcl
  (let* ((name (native-path path))
         (kind (or (native-kind name)
                   (when (and (not follow-links-p) (listed-p name)) :link))))
    (unless kind
      (error 'system-error :path path))
    (make-status :name name
                 :kind (if (and (not follow-links-p) (symbolic-link-p name)) :link kind))))

(defun status-directory-p (status)
  #+sbcl (sb-posix:s-isdir (sb-posix:stat-mode status))
  #-sbcl (eq :directory (status-kind status)))

(defun status-regular-p (status)
  #+sbcl (sb-posix:s-isreg (sb-posix:stat-mode status))
  #-sbcl (eq :regular (status-kind status)))

(defun status-readable-p (status)
  "False when nobody has the permission to read the file. Other Lisps do not tell."
  #+sbcl (plusp (logand #o444 (sb-posix:stat-mode status)))
  #-sbcl (progn status t))

(defun status-size (status)
  "The size in bytes of a regular file."
  #+sbcl (sb-posix:stat-size status)
  #-sbcl (with-open-file (stream (uiop:parse-native-namestring (status-name status))
                                 :element-type '(unsigned-byte 8))
           (file-length stream)))

(defun status-identity (status)
  "A value that is EQUAL for two statuses of the same directory only."
  #+sbcl (cons (sb-posix:stat-dev status) (sb-posix:stat-ino status))
  #-sbcl (native-truename (status-name status)))

;;; Directories

(defun map-directory-names (function directory &key skip-undecodable-p)
  "Call FUNCTION with the name of each entry of DIRECTORY, as the system spells it.
Stop and return false when FUNCTION returns false. A name that cannot be decoded
signals an error, unless SKIP-UNDECODABLE-P is true: then it is passed over."
  #+sbcl
  (let ((entries (sb-posix:opendir directory)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir entries)
               until (sb-alien:null-alien entry)
               for name = (handler-case (sb-posix:dirent-name entry)
                            (decoding-error (condition)
                              (unless skip-undecodable-p (error condition))))
               unless (or (null name) (member name '("." "..") :test #'string=))
                 do (unless (funcall function name)
                      (return nil))
               finally (return t))
      (sb-posix:closedir entries)))
  #-sbcl
  (progn
    skip-undecodable-p
    (every function (directory-names (concatenate 'string
                                                  (string-right-trim "/" (native-path directory))
                                                  "/")))))

#-sbcl
(defun directory-names (directory)
  "The names in DIRECTORY, an absolute native namestring that ends in a slash."
  (unless (eq :directory (native-kind directory))
    (error 'system-error :path directory))
  ;; mallet:suppress double-colon-access -- DIRECTORY on Clysm gives no name of a symbolic link.
  #+clysm
  (mapcar #'car (system::%dir-entries (system::%host-fs) directory))
  ;; mallet:suppress double-colon-access -- DIRECTORY on Miser leaves out a link to nothing.
  #+miser
  (let ((names (miser-internal/kernel/primitives::%primitive 'os-list-directory directory)))
    ;; An error number when the directory cannot be read.
    (unless (vectorp names)
      (error 'system-error :path directory))
    (coerce names 'list))
  #-(or clysm miser)
  (loop for path in (uiop:directory* (merge-pathnames uiop:*wild-file*
                                                      (uiop:parse-native-namestring directory)))
        for name = (string-right-trim "/" (uiop:native-namestring path))
        collect (subseq name (1+ (position #\/ name :from-end t)))))

#-sbcl
(defun directory-paths (directory kind-p)
  "The native names of the entries of DIRECTORY, a pathname, whose kind KIND-P is true of."
  (handler-case
      (let ((directory (native-path directory)))
        (loop for name in (directory-names directory)
              for path = (concatenate 'string directory name)
              for kind = (native-kind path)
              when (and kind (funcall kind-p kind))
                collect path))
    (system-error () nil)))

(defun existing-file (path)
  "The absolute pathname of PATH, or NIL when nothing has that name.
A symbolic link to nothing is there: it is a file that cannot be read."
  #+sbcl (probe-file path)
  #-sbcl
  (handler-case
      (or (probe-file path)
          (let* ((name (native-path path))
                 (start (1+ (position #\/ name :from-end t))))
            (when (listed-p name)
              (uiop:parse-native-namestring
               (concatenate 'string (native-truename (subseq name 0 start))
                            "/" (subseq name start))))))
    ;; SBCL finds nothing in a directory that it may not search.
    ((or file-error system-error) () nil)))

(defun directory-files (directory type)
  "The files directly in DIRECTORY that have the pathname type TYPE."
  #+sbcl (uiop:directory-files directory (concatenate 'string "*." type))
  #-sbcl (remove type (mapcar #'uiop:parse-native-namestring
                              (directory-paths directory (lambda (kind) (not (eq :directory kind)))))
                 :key #'pathname-type :test-not #'equal))

(defun subdirectories (directory)
  "The directories directly in DIRECTORY, symbolic links to directories included."
  #+sbcl (uiop:subdirectories directory)
  #-sbcl (loop for name in (directory-paths directory (lambda (kind) (eq :directory kind)))
               ;; Without the slash, Miser would escape an asterisk in the name twice.
               collect (uiop:parse-native-namestring (concatenate 'string name "/")
                                                     :ensure-directory t)))

;;; Reading text

#-sbcl
(defun sequence-length (octets index end)
  "How many octets the UTF-8 sequence at INDEX has, or NIL when it is not valid."
  (flet ((octet-in-p (offset low high)
           (and (< (+ index offset) end)
                (<= low (aref octets (+ index offset)) high))))
    (let ((first (aref octets index)))
      (cond
        ((< first #x80) 1)
        ((<= #xC2 first #xDF) (when (octet-in-p 1 #x80 #xBF) 2))
        ((<= #xE0 first #xEF)
         ;; Neither an overlong sequence nor a surrogate.
         (when (and (octet-in-p 1 (if (= first #xE0) #xA0 #x80) (if (= first #xED) #x9F #xBF))
                    (octet-in-p 2 #x80 #xBF))
           3))
        ((<= #xF0 first #xF4)
         (when (and (octet-in-p 1 (if (= first #xF0) #x90 #x80) (if (= first #xF4) #x8F #xBF))
                    (octet-in-p 2 #x80 #xBF)
                    (octet-in-p 3 #x80 #xBF))
           4))))))

#-sbcl
(defun decode-utf-8 (octets end stream)
  "The text of the first END of OCTETS, which were read from STREAM."
  (let ((text (make-string (count-if-not (lambda (octet) (= #x80 (logand #xC0 octet)))
                                         octets :end end)))
        (index 0)
        (position 0))
    (loop while (< index end)
          do (let ((size (or (sequence-length octets index end)
                             (error 'decoding-error :stream stream)))
                   (first (aref octets index)))
               (setf (char text position)
                     (code-char
                      (if (= size 1)
                          first
                          (loop with code = (logand first (ash #x7F (- size)))
                                for offset from 1 below size
                                do (setf code (logior (ash code 6)
                                                      (logand #x3F (aref octets (+ index offset)))))
                                finally (return code)))))
               (incf position)
               (incf index size)))
    text))

(defun read-file-text (path)
  "The contents of the UTF-8 file PATH. Signal DECODING-ERROR when it is not valid UTF-8."
  #+sbcl (uiop:read-file-string path :external-format :utf-8)
  #-sbcl
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let* ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8)))
           (end (read-sequence octets stream)))
      (decode-utf-8 octets end stream))))

(defun call-with-text-file (function path)
  "Call FUNCTION with a character stream that reads the file PATH."
  #+sbcl (with-open-file (stream path) (funcall function stream))
  #-sbcl (with-input-from-string (stream (read-file-text path)) (funcall function stream)))

;;; What only writing needs

#-sbcl
(macrolet ((define-refusals (&rest names)
             `(progn
                ,@(loop for name in names
                        collect `(defun ,name (&rest arguments)
                                   (declare (ignore arguments))
                                   (require-write-support "Writing files"))))))
  (define-refusals status-permissions same-status-p read-file-octets decode-octets
    path-writable-p call-with-replacement-file))

#+sbcl
(defun status-permissions (status)
  (logand #o7777 (sb-posix:stat-mode status)))

#+sbcl
(defun same-status-p (left right)
  "True when LEFT and RIGHT are of one file that nobody changed in between."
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

#+sbcl
(defun read-file-octets (path status limit)
  "Return the octets of PATH and their count, reading one octet more than LIMIT at most.
Return NIL when STATUS is no longer the status of PATH."
  (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
    (unwind-protect
         (when (same-status-p status (sb-posix:fstat fd))
           (let* ((descriptor fd)
                  (capacity (1+ limit))
                  (size (min capacity (sb-posix:stat-size status)))
                  (bytes (make-array size :element-type '(unsigned-byte 8)))
                  (stream (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8))))
             (setf fd nil)
             (with-open-stream (input stream)
               (loop with start = 0
                     for count = (read-sequence bytes input :start start)
                     for extra = (when (and (= (length bytes) count) (< count capacity))
                                   (read-byte input nil nil))
                     unless extra
                       return (when (same-status-p status (sb-posix:fstat descriptor))
                                (values bytes count))
                     do (let ((buffer (make-array (min capacity (max 4096 (* 2 count)))
                                                  :element-type '(unsigned-byte 8))))
                          (replace buffer bytes)
                          (setf (aref buffer count) extra
                                bytes buffer
                                start (1+ count)))))))
      (when fd (sb-posix:close fd)))))

#+sbcl
(defun decode-octets (octets end)
  "The text of the first END of OCTETS, which are UTF-8."
  (sb-ext:octets-to-string octets :end end :external-format :utf-8))

#+sbcl
(defun path-writable-p (name &key search-p)
  "True when the user may write the file with the native NAME, and search it if SEARCH-P."
  (sb-posix:access name (if search-p (logior sb-posix:w-ok sb-posix:x-ok) sb-posix:w-ok)))

#+sbcl
(defun call-with-replacement-file (path permissions write check)
  "Replace the file PATH with a new one that has PERMISSIONS and what WRITE writes.
WRITE is called with a character stream. Then CHECK is called; when it returns a
string, PATH is left alone. Return a string that says why PATH was not replaced, or NIL."
  (declare (notinline sb-posix:chmod))
  (multiple-value-bind (fd temporary)
      (sb-posix:mkstemp
       (uiop:native-namestring
        (merge-pathnames ".mallet-XXXXXX" (uiop:pathname-directory-pathname path))))
    (unwind-protect
         (let ((stream (sb-sys:make-fd-stream fd :output t :element-type 'character
                                                           :external-format :utf-8)))
           (setf fd nil)
           (with-open-stream (output stream)
             (funcall write output)
             (finish-output output))
           (sb-posix:chmod temporary permissions)
           (unless (= permissions (status-permissions (sb-posix:stat temporary)))
             (return-from call-with-replacement-file "Could not preserve file permissions"))
           (let ((failure (funcall check)))
             (when failure
               (return-from call-with-replacement-file failure)))
           (sb-posix:rename temporary (uiop:native-namestring path))
           (setf temporary nil))
      (unwind-protect
           (when fd (sb-posix:close fd))
        (when temporary (sb-posix:unlink temporary))))))
