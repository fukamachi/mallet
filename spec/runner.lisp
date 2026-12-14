(defpackage #:mallet/spec/runner
  (:use #:cl)
  (:export #:run))
(in-package #:mallet/spec/runner)

(defun run ()
  (let ((start (get-internal-real-time))
        (root (asdf:system-source-directory "mallet/spec"))
        (passed 0)
        (failed 0))
    (flet ((report (name expected actual)
             (cond
               ((equal expected actual) (incf passed))
               (t
                (incf failed)
                (format t "ERROR ~A expected ~S~%ERROR ~A actual   ~S~%"
                        name expected name actual)))))
      (mallet/spec/syntax:check-syntax root #'report)
      (mallet/spec/source:check-source #'report))
    (format t "~D passed, ~D failed in ~,3F seconds~%" passed failed
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))
    (zerop failed)))
