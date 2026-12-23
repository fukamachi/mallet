(defpackage #:mallet/tools/bench
  (:use #:cl)
  (:local-nicknames (#:lint #:mallet/core/engine/lint)
                    (#:reader #:mallet/core/syntax/reader)
                    (#:resolve #:mallet/core/analysis/symbol-resolve)
                    (#:region #:mallet/core/analysis/region)
                    (#:suppression #:mallet/core/engine/suppression)
                    (#:traverse #:mallet/core/engine/traverse)
                    (#:preset #:mallet/core/rules/preset)
                    (#:rule #:mallet/core/rule/rule))
  (:export #:main))
(in-package #:mallet/tools/bench)

(defstruct pass
  (wall 0)
  (read 0)
  (analysis 0)
  (walk 0)
  (suppression 0)
  (suppressions 0)
  (nodes 0))

(defun monotonic-time ()
  #+linux
  (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000000) nanoseconds))
  #-linux
  (* (get-internal-real-time) (/ 1000000000 internal-time-units-per-second)))

(defun seconds (ticks)
  (/ ticks 1000000000))

(defun call-with-replacement (name replacement function)
  (let ((original (fdefinition name)))
    (unwind-protect
         (progn
           (setf (fdefinition name) replacement)
           (funcall function))
      (setf (fdefinition name) original))))

(defun call-with-phase-timers (phases totals function)
  (if phases
      (destructuring-bind (name phase) (first phases)
        (let ((original (fdefinition name)))
          (call-with-replacement
           name
           (lambda (&rest arguments)
             (let ((start (monotonic-time)))
               (multiple-value-prog1 (apply original arguments)
                 (incf (aref totals phase) (- (monotonic-time) start)))))
           (lambda () (call-with-phase-timers (rest phases) totals function)))))
      (funcall function)))

(defun lint-files (files rules &optional totals)
  (loop with suppression-count = 0
        for file in files
        for path = (uiop:native-namestring file)
        for start = (monotonic-time)
        for source = (uiop:read-file-string file :external-format :utf-8)
        when totals do (incf (aref totals 0) (- (monotonic-time) start))
        sum (multiple-value-bind (diagnostics nodes suppressions) (lint:lint source path rules)
              (declare (ignore diagnostics))
              (incf suppression-count (length suppressions))
              nodes)
          into node-count
        finally (return (values node-count suppression-count))))

(defun timed-pass (files rules)
  (let ((totals (make-array 4 :initial-element 0)))
    (call-with-phase-timers
     '((reader:read-source 0) (resolve:make-resolver 1) (region:analyze-regions 1)
       (traverse:walk-rules 2) (suppression:apply-suppressions 3))
     totals
     (lambda ()
       (let ((start (monotonic-time)))
         (multiple-value-bind (nodes suppressions) (lint-files files rules totals)
           (make-pass :wall (- (monotonic-time) start)
                      :read (aref totals 0) :analysis (aref totals 1) :walk (aref totals 2)
                      :suppression (aref totals 3) :nodes nodes :suppressions suppressions)))))))

(defun time-rules (files rules)
  (let ((totals (make-hash-table :test #'equal)))
    (call-with-replacement
     'traverse:walk-rules
     (lambda (tree source resolver analysis enabled path &optional project-index)
       (declare (ignore source enabled))
       (loop for rule in rules
             for start = (monotonic-time)
             do (rule:run-rule rule tree resolver analysis path :project-index project-index)
                (incf (gethash (rule:rule-name rule) totals 0) (- (monotonic-time) start)))
       (values nil 0))
     (lambda ()
       (dolist (file files)
         (lint:lint (uiop:read-file-string file :external-format :utf-8)
                    (uiop:native-namestring file) rules))))
    (dolist (name (remove-duplicates (mapcar #'rule:rule-name rules) :test #'equal :from-end t))
      (format t "Rule seconds: ~A ~,6F~%" name (seconds (gethash name totals))))))

(defun command-output (&rest command)
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (uiop:run-program command :output :string)))

(defun cpu-model ()
  #+darwin (command-output "sysctl" "-n" "machdep.cpu.brand_string")
  #-darwin (with-open-file (stream #p"/proc/cpuinfo")
             (loop for line = (read-line stream nil)
                   while line
                   for colon = (position #\: line)
                   when (and colon (string= (string-right-trim '(#\Space #\Tab)
                                                              (subseq line 0 colon))
                                            "model name"))
                     return (string-left-trim '(#\Space #\Tab) (subseq line (1+ colon)))
                   finally (return (machine-type)))))

(defun cpu-threads ()
  #+darwin (command-output "sysctl" "-n" "hw.logicalcpu")
  #-darwin (command-output "getconf" "_NPROCESSORS_ONLN"))

(defun load-average ()
  (let* ((text #+darwin (command-output "sysctl" "-n" "vm.loadavg")
               #-darwin (with-open-file (stream #p"/proc/loadavg") (read-line stream)))
         (start (position-if #'digit-char-p text))
         (dot (position #\. text :start start))
         (end (position-if-not #'digit-char-p text :start (1+ dot))))
    (+ (parse-integer text :start start :end dot)
       (/ (parse-integer text :start (1+ dot) :end end)
          (expt 10 (- (or end (length text)) (1+ dot)))))))

(defun wait-for-quiet ()
  (let ((deadline (+ (monotonic-time) (* 600 1000000000))))
    (loop for load = (load-average)
          for left = (seconds (- deadline (monotonic-time)))
          when (< load 1.5d0) return load
          when (<= left 0)
            do (format t "Gave up waiting for 1-minute load average below 1.5 after 10 minutes.~%")
            and return load
          do (sleep (min 5 left)))))

(defun print-conditions ()
  (format t "CPU: ~A~%CPU threads: ~A~%SBCL: ~A~%Commit: ~A~%Date: ~A~%"
          (cpu-model) (cpu-threads) (lisp-implementation-version)
          (command-output "git" "rev-parse" "HEAD")
          (command-output "date" "-u" "+%Y-%m-%dT%H:%M:%SZ")))

(defun median-pass (passes)
  (multiple-value-bind (index remainder) (floor (1- (length passes)) 2)
    (let* ((middle (nthcdr index passes))
           (lower (first middle)))
      (if (zerop remainder)
          lower
          (let ((upper (second middle)))
            (make-pass :wall (/ (+ (pass-wall lower) (pass-wall upper)) 2)
                       :read (/ (+ (pass-read lower) (pass-read upper)) 2)
                       :analysis (/ (+ (pass-analysis lower) (pass-analysis upper)) 2)
                       :walk (/ (+ (pass-walk lower) (pass-walk upper)) 2)
                       :suppression (/ (+ (pass-suppression lower) (pass-suppression upper)) 2)
                       :suppressions (pass-suppressions lower)
                       :nodes (pass-nodes lower)))))))

(defun print-passes (passes files lines rule-count)
  (let* ((median (median-pass passes))
         (wall (seconds (pass-wall median))))
    (format t "Wall seconds: median ~,6F min ~,6F max ~,6F~%"
            wall (seconds (pass-wall (first passes))) (seconds (pass-wall (car (last passes)))))
    (format t "Files: ~D Lines: ~D~%" (length files) lines)
    (cond
      ((and (plusp lines) (plusp wall))
       (let ((scaled (* (/ wall lines) 100000)))
         (format t "Lines per second: ~,2F Scaled to 100,000 lines: ~,6F seconds~%"
                 (/ lines wall) scaled)
         (format t "Verdict: ~A 1 second for 100,000 lines~%"
                 (if (<= scaled 1) "within" "over"))))
      (t
       (format t "Lines per second: ~A Scaled to 100,000 lines: unavailable~%"
               (if (zerop lines) "0.00" "unavailable"))
       (format t "Verdict: unavailable against 1 second for 100,000 lines (~A)~%"
               (if (zerop lines) "zero lines" "elapsed time below clock resolution"))))
    (format t "Median pass seconds: read ~,6F analysis ~,6F rule walk ~,6F~%"
            (seconds (pass-read median)) (seconds (pass-analysis median)) (seconds (pass-walk median)))
    (format t "Nodes: ~D~%Rules: ~D~%" (pass-nodes median) rule-count)
    (format t "Suppression seconds: ~,6F share: ~,2F%~%Suppressions: ~D~%"
            (seconds (pass-suppression median))
            (if (plusp wall) (* 100 (/ (pass-suppression median) (pass-wall median))) 0)
            (pass-suppressions median))))

(defun benchmark (files runs no-wait)
  (let ((rules (append (preset:built-in-rules)
                       (preset:find-built-in-rules "stale-suppression"))))
    (print-conditions)
    (lint-files files rules)
    (let ((before (if no-wait (load-average) (wait-for-quiet)))
          (passes (sort (loop repeat runs collect (timed-pass files rules)) #'< :key #'pass-wall))
          (after (load-average))
          (lines (loop for file in files
                       sum (count #\Newline (uiop:read-file-string file :external-format :utf-8)))))
      (print-passes passes files lines (length rules))
      (time-rules files rules)
      (format t "Load average (1 minute): before ~,2F after ~,2F~%" before after))))

(defun parse-options (options)
  (loop with runs = 7
        with no-wait
        for option = (pop options)
        while option
        do (cond
             ((string= option "--no-wait") (setf no-wait t))
             ((string= option "--runs")
              (let ((value (pop options)))
                (unless (and value (plusp (length value)) (every #'digit-char-p value))
                  (return (values nil nil)))
                (setf runs (parse-integer value))))
             (t (return (values nil nil))))
        finally (return (values (and (plusp runs) runs) no-wait))))

(defun main (arguments cwd)
  (multiple-value-bind (runs no-wait) (parse-options (rest arguments))
    (unless (and (first arguments) runs)
      (format *error-output* "Usage: scripts/core-bench.sh LIST [--runs N] [--no-wait]~%")
      (return-from main 1))
    (let* ((list-file (merge-pathnames (uiop:parse-native-namestring (first arguments)) cwd))
           (files (loop for path in (uiop:read-file-lines list-file :external-format :utf-8)
                        collect (merge-pathnames (uiop:parse-native-namestring path) cwd))))
      (benchmark files runs no-wait))
    0))
