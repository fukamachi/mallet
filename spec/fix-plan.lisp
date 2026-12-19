(defpackage #:mallet/spec/fix-plan
  (:use #:cl #:rove)
  (:local-nicknames (#:plan #:mallet/core/app/fix-plan)
                    (#:lint #:mallet/core/engine/lint)
                    (#:rule #:mallet/core/rule/rule)
                    (#:shapes #:mallet/core/analysis/cl-shapes)
                    (#:reader #:mallet/core/syntax/reader))
  (:import-from #:mallet/spec/file-cases #:do-file-cases))
(in-package #:mallet/spec/fix-plan)

(defun apply-round (source diagnostics limit &optional lookup run-trees)
  (plan:apply-fixes source diagnostics :line-length limit :shape-lookup lookup :run-trees run-trees))

(deftest template-fix-layout
  (let ((directory (asdf:system-relative-pathname "mallet/spec" "spec/fix-plan/")))
    (do-file-cases (file directory (merge-pathnames "*.source" directory))
      (flet ((sidecar (type)
               (uiop:read-file-string (make-pathname :type type :defaults file))))
        (destructuring-bind (limit &optional hints other-sources) (read-from-string (sidecar "options"))
          (let* ((rules (rule:read-rules (sidecar "rules")))
                 (source (uiop:read-file-string file))
                 (diagnostics (lint:lint source "fixture.lisp" rules))
                 (lookup (when hints
                           (lambda (name) (cdr (assoc name hints :test #'equal)))))
                 (fixed (apply-round source diagnostics limit lookup (mapcar #'reader:read-source
                                                                             other-sources))))
            (ok diagnostics)
            (ok (string= fixed (sidecar "expected")))))))))

(deftest final-edits-and-rounds
  (let ((source (format nil "  (foo)~%    (bar)~%"))
        (diagnostic (rule:make-diagnostic
                     :edits (list (rule:make-edit :start 2 :end 7 :replacement "(x    y)")
                                  (rule:make-edit :start 12 :end 17 :replacement "")))))
    (ok (string= (apply-round source (list diagnostic) 3)
                 (format nil "  (x    y)~%    ~%"))))
  (let* ((rules (rule:read-rules "(define-rule unwrap (:match (cl:progn ?x)) (:message \"unwrap\") (:severity :info) (:fix ?x))"))
         (source "(progn (progn (work)))")
         (first (apply-round source (lint:lint source "fixture.lisp" rules) 100))
         (second (apply-round first (lint:lint first "fixture.lisp" rules) 100)))
    (ok (string= first "(progn (work))"))
    (ok (string= second "(work)"))
    (ok (string= second (apply-round second (lint:lint second "fixture.lisp" rules) 100)))))

(deftest declared-layout
  (let ((shapes::*declared-layouts* (make-hash-table :test #'equal)))
    (dolist (spec (list '(&rest 4) '(&whole 4) '(&lambda) '((4) &body) #'identity
                        '(4 &body 2)))
      (ok (signals (shapes:define-form-shape "ALEXANDRIA" "WHEN-LET" spec :per-body))))
    (shapes:define-form-shape "ALEXANDRIA" "WHEN-LET" '(7 &body) :per-body)
    (shapes:define-form-shape "DEMO" "CHOOSE" 1 :per-clause)
    (let* ((source (format nil "(cl:defmacro alexandria:when-let (&body body) body)~%(progn~%  1)~%"))
           (rules (rule:read-rules "(define-rule probe (:match (cl:progn ?x))
                 (:message \"probe\") (:severity :info)
                 (:fix (progn (alexandria:when-let ;; binding
                                 ready ?x)
                              (demo:choose key (one 1) (two 2)))))"))
           (diagnostics (lint:lint source "fixture.lisp" rules)))
      (ok (string= (apply-round source diagnostics 22)
                   (format nil "(cl:defmacro alexandria:when-let (&body body) body)~%~
                                (progn~%  (alexandria:when-let ;; binding~%         ready~%    1)~%~
                                ~A~%    (one 1)~%    (two 2)))~%" "  (demo:choose key"))))))
