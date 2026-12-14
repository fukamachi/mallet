(defpackage #:mallet/tests/engine-parse-once
  (:use #:cl #:rove)
  (:local-nicknames
   (#:config #:mallet/config)
   (#:parser #:mallet/parser)
   (#:rules #:mallet/rules)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/engine-parse-once)

(defmacro with-project-file ((file) &body body)
  (let ((dir (gensym)))
    `(let* ((,dir (uiop:ensure-directory-pathname
                   (sb-posix:mkdtemp
                    (namestring (merge-pathnames "mallet-parse-once-XXXXXX"
                                                 (uiop:temporary-directory))))))
            (,file (merge-pathnames "demo.lisp" ,dir)))
       (unwind-protect
           (progn
             (ensure-directories-exist (merge-pathnames ".git/" ,dir))
             ,@body)
         (uiop:delete-directory-tree ,dir :validate t)))))

(defun write-source (file text)
  (with-open-file (out file :direction :output :if-exists :supersede)
    (write-string text out)))

(defun package-source (body)
  (format nil "(defpackage #:demo
  (:use #:cl)
  (:local-nicknames
   (#:a #:alexandria))
  (:import-from #:foo #:strcat))

(in-package #:demo)

(defun demo () ~A)
" body))

(defun lint-with-preset (file preset)
  (mallet:lint-file file :config (config:get-built-in-config preset)))

(defun find-rule-violation (name violations)
  (find name violations :key #'violation:violation-rule))

(defun count-lint-parses (file preset)
  (let ((parse (symbol-function 'parser:parse-forms))
        (count 0))
    (unwind-protect
        (progn
          (setf (symbol-function 'parser:parse-forms)
                (lambda (text path)
                  (incf count)
                  (funcall parse text path)))
          (let ((violations (lint-with-preset file preset)))
            (values count violations)))
      (setf (symbol-function 'parser:parse-forms) parse))))

(deftest lint-file-parses-once
  (dolist (preset '(:default :all))
    (dolist (with-code '(nil t))
      (with-project-file (file)
        (write-source file (if with-code
                               (package-source "nil")
                               (format nil "(defpackage #:demo (:use #:cl))~%")))
        (lint-with-preset file preset)
        (multiple-value-bind (count violations) (count-lint-parses file preset)
          (ok (= 1 count)
              (format nil "~A, code after defpackage: ~A, parse calls: ~D"
                      preset with-code count))
          (when with-code
            (dolist (name '(:unused-local-nicknames :unused-imported-symbols))
              (let ((found (find-rule-violation name violations)))
                (ok (and found (violation:violation-fix found)))))))))))

(defun nickname-fix (file text problem)
  (rules:make-fix (rules:make-rule :unused-local-nicknames) text file problem))

(deftest lint-file-reuses-only-current-source
  (with-project-file (file)
    (let ((unused (package-source "nil"))
          (used (package-source "(strcat (a:make-keyword \"demo\"))"))
          (rule (rules:make-rule :unused-local-nicknames)))
      (write-source file unused)
      (let* ((form (first (parser:parse-forms unused file)))
             (problem (first (rules:check-form rule form file)))
             (standalone-fix (nickname-fix file unused problem))
             (first-run (lint-with-preset file :default)))
        (ok standalone-fix)
        (dolist (name '(:unused-local-nicknames :unused-imported-symbols))
          (let ((found (find-rule-violation name first-run)))
            (ok (and found (violation:violation-fix found)))))
        (write-source file used)
        (let ((second-run (lint-with-preset file :default)))
          (dolist (name '(:unused-local-nicknames :unused-imported-symbols))
            (ng (find-rule-violation name second-run))))
        (ok (equalp standalone-fix (nickname-fix file unused problem)))))))
