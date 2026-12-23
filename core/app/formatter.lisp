(defpackage #:mallet/core/app/formatter
  (:use #:cl)
  (:local-nicknames
   (#:violation #:mallet/core/app/violation))
  (:export #:format-text-file
           #:format-json-file
           #:format-line-file
           #:format-text-summary
           #:format-json-start
           #:format-json-end
           #:*no-color*
           #:use-colors-p))
(in-package #:mallet/core/app/formatter)

;;; ANSI color codes

(defparameter *color-reset* (format nil "~C[0m" #\Escape))
(defparameter *color-red* (format nil "~C[31m" #\Escape))
(defparameter *color-yellow* (format nil "~C[33m" #\Escape))
(defparameter *color-gray* (format nil "~C[90m" #\Escape))
(defparameter *color-green* (format nil "~C[32m" #\Escape))

(defvar *no-color* nil
  "When T, disable all ANSI color output regardless of terminal type.")

;;; Path utilities

(defun relative-pathname (file)
  "FILE as a pathname relative to the current working directory, or absolute when
it is not under it."
  (let* ((file-path (uiop:ensure-absolute-pathname file))
         (cwd (uiop:getcwd))
         (file-dir (pathname-directory file-path))
         (cwd-dir (pathname-directory cwd)))
    (if (and file-dir cwd-dir
             (equal (subseq file-dir 0 (min (length file-dir) (length cwd-dir)))
                    cwd-dir))
        ;; File is under CWD, make it relative
        (let ((relative-dir (subseq file-dir (length cwd-dir))))
          (make-pathname :directory (if relative-dir
                                        (cons :relative relative-dir)
                                        '(:relative))
                         :name (pathname-name file-path)
                         :type (pathname-type file-path)))
        ;; File is outside CWD, use absolute path
        file-path)))

(defun make-relative-path (file)
  "The namestring of FILE relative to the current working directory."
  (namestring (relative-pathname file)))

(defun use-colors-p (stream)
  "Check if we should use colors for STREAM (only if it's a TTY and *no-color* is nil)."
  (and (not *no-color*)
       (member stream (list *standard-output* *error-output*))
       (interactive-stream-p stream)))

(defun colorize (text color stream)
  "Wrap TEXT in COLOR if STREAM supports colors."
  (if (use-colors-p stream)
      (format nil "~A~A~A" color text *color-reset*)
      text))

;;; Streaming formatters (output per-file as processed)

(defun format-text-file (file violations &key (stream *standard-output*) fixed-violations)
  "Format VIOLATIONS for a single FILE to STREAM immediately.
FIXED-VIOLATIONS is an optional list of violations that were auto-fixed.
Returns a plist of severity counts (:error N :warning M ...)."
  (check-type file pathname)
  (check-type violations list)

  (let ((severity-counts (make-hash-table :test 'eq))
        (fixed-set (when fixed-violations
                     (let ((ht (make-hash-table :test 'eq)))
                       (dolist (v fixed-violations)
                         (setf (gethash v ht) t))
                       ht))))
    (when violations
      (format stream "~%~A~%" (make-relative-path file))
      (dolist (v violations)
        ;; Count this violation
        (let ((severity (violation:violation-severity v)))
          (setf (gethash severity severity-counts 0)
                (1+ (gethash severity severity-counts 0))))

        ;; Format and print violation
        (let* ((line (violation:violation-line v))
               (col (violation:violation-column v))
               (severity (violation:violation-severity v))
               (message (violation:violation-message v))
               (rule (violation:violation-rule v))
               (fixed-p (and fixed-set (gethash v fixed-set)))
               ;; Format location (line:col)
               (location (format nil "~A:~A" line col))
               ;; Format severity or [FIXED]
               (severity-str (if fixed-p
                                 "[FIXED]"
                                 (string-downcase (symbol-name severity))))
               (colored-severity (cond
                                   (fixed-p (colorize severity-str *color-green* stream))
                                   ((eq severity :error) (colorize severity-str *color-red* stream))
                                   ((eq severity :warning) (colorize severity-str *color-yellow* stream))
                                   (t severity-str)))
               ;; Format rule name with color
               (rule-str (string-downcase (symbol-name rule)))
               (colored-rule (colorize rule-str *color-gray* stream)))
          (format stream "  ~8A ~A~A  ~A  ~A~%"
                  location colored-severity
                  (make-string (max 0 (- 10 (length severity-str)))
                               :initial-element #\Space)
                  message colored-rule))))

    ;; Return counts as plist
    (loop for severity being the hash-keys of severity-counts
            using (hash-value count)
          nconc (list severity count))))

(defun format-text-summary (severity-counts &key (stream *standard-output*))
  "Print summary line based on accumulated SEVERITY-COUNTS plist.
SEVERITY-COUNTS should be a plist like (:error 2 :warning 5 :info 3)."
  (let* ((error-count (or (getf severity-counts :error) 0))
         (warning-count (or (getf severity-counts :warning) 0))
         (info-count (or (getf severity-counts :info) 0))
         (total-violations (+ error-count warning-count info-count)))

    (format stream "~%")
    (if (zerop total-violations)
        (format stream "~A~%"
                (colorize "✓ No problems found." *color-green* stream))
        (let ((problem-word (if (= total-violations 1) "problem" "problems"))
              (parts '()))
          ;; Build severity breakdown
          (when (plusp error-count)
            (push (format nil "~A error~:P" error-count) parts))
          (when (plusp warning-count)
            (push (format nil "~A warning~:P" warning-count) parts))
          (when (plusp info-count)
            (push (format nil "~A info" info-count) parts))

          (let ((summary (format nil "✗ ~A ~A (~{~A~^, ~})"
                                 total-violations
                                 problem-word
                                 (nreverse parts))))
            (format stream "~A~%"
                    (colorize summary *color-red* stream)))))

    total-violations))

(defun format-line-file (file violations &key (stream *standard-output*) fixed-violations)
  "Format VIOLATIONS for a single FILE in GCC/GNU one-line-per-violation format.
Format: path/to/file.lisp:10:5: warning: message [rule-name]
FIXED-VIOLATIONS is an optional list of violations that were auto-fixed.
Returns a plist of severity counts (:error N :warning M ...)."
  (check-type file pathname)
  (check-type violations list)

  (let ((severity-counts (make-hash-table :test 'eq))
        (fixed-set (when fixed-violations
                     (let ((ht (make-hash-table :test 'eq)))
                       (dolist (v fixed-violations)
                         (setf (gethash v ht) t))
                       ht))))
    (dolist (v violations)
      ;; Count this violation
      (let ((severity (violation:violation-severity v)))
        (setf (gethash severity severity-counts 0)
              (1+ (gethash severity severity-counts 0))))

      ;; Format and print violation in GCC/GNU format
      (let* ((line (violation:violation-line v))
             (col (violation:violation-column v))
             (severity (violation:violation-severity v))
             (message (violation:violation-message v))
             (rule (violation:violation-rule v))
             (fixed-p (and fixed-set (gethash v fixed-set)))
             ;; Format severity or [FIXED]
             (severity-str (if fixed-p
                               "[FIXED]"
                               (string-downcase (symbol-name severity))))
             (colored-severity (cond
                                 (fixed-p (colorize severity-str *color-green* stream))
                                 ((eq severity :error) (colorize severity-str *color-red* stream))
                                 ((eq severity :warning) (colorize severity-str *color-yellow* stream))
                                 (t severity-str)))
             ;; Format rule name
             (rule-str (format nil "[~A]" (string-downcase (symbol-name rule))))
             (colored-rule (colorize rule-str *color-gray* stream)))
        (format stream "~A:~A:~A: ~A: ~A ~A~%"
                (make-relative-path file) line col colored-severity message colored-rule)))

    ;; Return counts as plist
    (loop for severity being the hash-keys of severity-counts
            using (hash-value count)
          nconc (list severity count))))

(defun format-json-start (&key (stream *standard-output*))
  "Print JSON array opening bracket."
  (format stream "[~%"))

(defun format-json-end (&key (stream *standard-output*))
  "Print JSON array closing bracket."
  (format stream "~%]~%"))

(defun write-json-string (string stream)
  "Write STRING to STREAM as a JSON string literal."
  (write-char #\" stream)
  (loop for char across string
        do (case char
             ((#\" #\\) (write-char #\\ stream) (write-char char stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return (write-string "\\r" stream))
             (#\Tab (write-string "\\t" stream))
             (t (if (< (char-code char) 32)
                    (format stream "\\u~4,'0X" (char-code char))
                    (write-char char stream)))))
  (write-char #\" stream))

(defun format-json-file (file violations first-file-p &key (stream *standard-output*))
  "Format VIOLATIONS for a single FILE as JSON to STREAM.
FIRST-FILE-P should be T for the first file, NIL otherwise (controls comma placement).
Returns T if this file had violations, NIL otherwise."
  (check-type file pathname)
  (check-type violations list)

  (when violations
    (unless first-file-p (format stream ",~%"))
    (format stream "  {~%")
    (format stream "    \"file\": ")
    ;; The native namestring has no Lisp escapes, so it is the name of the file.
    (write-json-string (uiop:native-namestring (relative-pathname file)) stream)
    (format stream ",~%")
    (format stream "    \"violations\": [~%")
    (loop for v in violations
          for first-v = t then nil
          do (unless first-v (format stream ",~%"))
             (format stream "      {~%")
             (format stream "        \"rule\": ~S,~%"
                     (string-downcase (symbol-name (violation:violation-rule v))))
             (format stream "        \"severity\": ~S,~%"
                     (string-downcase (symbol-name (violation:violation-severity v))))
             (format stream "        \"line\": ~A,~%"
                     (violation:violation-line v))
             (format stream "        \"column\": ~A,~%"
                     (violation:violation-column v))
             (format stream "        \"message\": ")
             (write-json-string (violation:violation-message v) stream)
             (format stream ",~%")
             (let ((cat (violation:violation-category v)))
               (if cat
                   (format stream "        \"category\": ~S~%"
                           (string-downcase (symbol-name cat)))
                   ;; null is emitted as a JSON literal (not a quoted string)
                   (format stream "        \"category\": null~%")))
             (format stream "      }"))
    (format stream "~%    ]~%")
    (format stream "  }")
    t))  ; Return T if violations exist, NIL otherwise
