(defpackage #:mallet/tests/errors
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:errors #:mallet/core/app/errors)))
(in-package #:mallet/tests/errors)

(defun condition-text (condition)
  (format nil "~A" condition))

(defun message-contains-p (condition token)
  (search token (string-downcase (condition-text condition))))

(defun message= (condition expected)
  (string= expected (condition-text condition)))

(deftest error-condition-hierarchy
  (testing "CLI errors are of type cli-error"
    (ok (typep (make-condition 'errors:unknown-option :option "--foo")
               'errors:cli-error))
    (ok (typep (make-condition 'errors:missing-option-value :option "--foo")
               'errors:cli-error))
    (ok (typep (make-condition 'errors:invalid-option-value
                               :option "--foo"
                               :value "bar"
                               :expected "baz")
               'errors:cli-error))
    (ok (typep (make-condition 'errors:file-not-found :path "foo.lisp")
               'errors:cli-error)))

  (testing "CLI errors are of type mallet-error"
    (ok (typep (make-condition 'errors:unknown-option :option "--foo")
               'errors:mallet-error)))

  (testing "All CLI errors are of type error"
    (ok (typep (make-condition 'errors:unknown-option :option "--foo")
               'error))))

(deftest unknown-rule-error-reporting
  (testing "unknown-rule message identifies the bad rule name"
    (let ((err (make-condition 'errors:unknown-rule :value "no-such-rule")))
      (ok (typep err 'errors:unknown-rule))
      (ok (equal (errors:unknown-rule-value err) "no-such-rule"))
      (ok (message-contains-p err "no-such-rule")
          "error message must include the unrecognized rule name")))

  (testing "unknown-rule recovery hint names the --list-rules command"
    (let ((err (make-condition 'errors:unknown-rule :value "no-such-rule")))
      (ok (message= err
                    (format nil "Unknown rule: no-such-rule~%Run 'mallet --list-rules' to see available rules.")))
      (ok (message-contains-p err "--list-rules")
          "recovery hint must reference --list-rules so the hint actually works"))))

(deftest error-reporting
  (testing "unknown-option has helpful message"
    (let ((err (make-condition 'errors:unknown-option :option "--foo")))
      (ok (typep err 'errors:unknown-option))
      (ok (equal (errors:unknown-option-option err) "--foo"))
      (ok (message= err
                    (format nil "Unknown option: --foo~%Run 'mallet --help' to see available options.")))
      (ok (message-contains-p err "--foo"))
      (ok (message-contains-p err "mallet --help"))))

  (testing "missing-option-value has clear message"
    (let ((err (make-condition 'errors:missing-option-value :option "--format")))
      (ok (typep err 'errors:missing-option-value))
      (ok (equal (errors:missing-option-value-option err) "--format"))
      (ok (message= err "Missing value for option: --format"))
      (ok (message-contains-p err "--format"))))

  (testing "invalid-format has specific message"
    (let ((err (make-condition 'errors:invalid-format
                               :option "--format"
                               :value "xml"
                               :expected "text, line, or json")))
      (ok (typep err 'errors:invalid-format))
      (ok (equal (errors:invalid-option-value-option err) "--format"))
      (ok (equal (errors:invalid-option-value-value err) "xml"))
      (ok (equal (errors:invalid-option-value-expected err) "text, line, or json"))
      (ok (message= err
                    (format nil "Invalid format: xml~%Expected: text, line, or json")))
      (ok (message-contains-p err "xml"))
      (ok (message-contains-p err "text, line, or json")
          "accepted formats must be listed as structured expected values")))

  (testing "invalid-preset has specific message"
    (let ((err (make-condition 'errors:invalid-preset
                               :option "--preset"
                               :value "bad"
                               :expected "default, strict, all, or none")))
      (ok (typep err 'errors:invalid-preset))
      (ok (equal (errors:invalid-option-value-option err) "--preset"))
      (ok (equal (errors:invalid-option-value-value err) "bad"))
      (ok (equal (errors:invalid-option-value-expected err) "default, strict, all, or none"))
      (ok (message= err
                    (format nil "Invalid value 'bad' for option --preset~%Expected: default, strict, all, or none")))
      (ok (message-contains-p err "bad"))
      (ok (message-contains-p err "default, strict, all, or none"))))

  (testing "file-not-found has clear message"
    (let ((err (make-condition 'errors:file-not-found :path "missing.lisp")))
      (ok (typep err 'errors:file-not-found))
      (ok (equal (errors:file-not-found-path err) "missing.lisp"))
      (ok (message= err "File not found: missing.lisp"))
      (ok (message-contains-p err "missing.lisp"))))

  (testing "file-already-exists has clear message"
    (let ((err (make-condition 'errors:file-already-exists :path "existing.lisp")))
      (ok (typep err 'errors:file-already-exists))
      (ok (equal (errors:file-already-exists-path err) "existing.lisp"))
      (ok (message= err
                    (format nil "File already exists: existing.lisp~%Use --force to overwrite.")))
      (ok (message-contains-p err "existing.lisp"))))

  (testing "invalid-rule-option reports offending value"
    (let ((err (make-condition 'errors:invalid-rule-option :value "max")))
      (ok (typep err 'errors:invalid-rule-option))
      (ok (equal (errors:invalid-rule-option-value err) "max"))
      (ok (message= err
                    (format nil "Invalid rule option syntax: max~%Expected format: key=value (e.g., max=15)")))
      (ok (message-contains-p err "max")))))

(deftest error-accessors
  (testing "unknown-option has option accessor"
    (let ((err (make-condition 'errors:unknown-option :option "--test")))
      (ok (equal (errors:unknown-option-option err) "--test"))))

  (testing "missing-option-value has option accessor"
    (let ((err (make-condition 'errors:missing-option-value :option "--config")))
      (ok (equal (errors:missing-option-value-option err) "--config"))))

  (testing "invalid-option-value has accessors"
    (let ((err (make-condition 'errors:invalid-option-value
                               :option "--format"
                               :value "bad"
                               :expected "good")))
      (ok (equal (errors:invalid-option-value-option err) "--format"))
      (ok (equal (errors:invalid-option-value-value err) "bad"))
      (ok (equal (errors:invalid-option-value-expected err) "good"))))

  (testing "file-not-found has path accessor"
    (let ((err (make-condition 'errors:file-not-found :path "test.lisp")))
      (ok (equal (errors:file-not-found-path err) "test.lisp"))))

  (testing "unknown-preset has name and available-names accessors"
    (let ((err (make-condition 'errors:unknown-preset
                               :name :missing-preset
                               :available-names '(:default :strict))))
      (ok (eq (errors:unknown-preset-name err) :missing-preset))
      (ok (equal (errors:unknown-preset-available-names err) '(:default :strict))))))

(deftest preset-error-exports
  (testing "unknown-preset is exported"
    (ok (find-symbol "UNKNOWN-PRESET" :mallet/core/app/errors)))
  (testing "unknown-preset-name is exported"
    (ok (find-symbol "UNKNOWN-PRESET-NAME" :mallet/core/app/errors)))
  (testing "unknown-preset-available-names is exported"
    (ok (find-symbol "UNKNOWN-PRESET-AVAILABLE-NAMES" :mallet/core/app/errors)))
  (testing "exported symbols are :external"
    (ok (eq :external (nth-value 1 (find-symbol "UNKNOWN-PRESET" :mallet/core/app/errors))))))

(deftest preset-error-hierarchy
  (testing "unknown-preset is a cli-error"
    (ok (typep (make-condition 'errors:unknown-preset :name :missing-preset :available-names '())
               'errors:cli-error))
    (ok (typep (make-condition 'errors:unknown-preset :name :missing-preset :available-names '())
               'errors:mallet-error))))

(deftest preset-error-reporting
  (testing "unknown-preset reports requested name and available names"
    (let* ((err (make-condition 'errors:unknown-preset
                                :name :no-such-preset
                                :available-names '(:default :strict)))
           (msg (format nil "~A" err)))
      (ok (typep err 'errors:unknown-preset))
      (ok (eq (errors:unknown-preset-name err) :no-such-preset))
      (ok (equal (errors:unknown-preset-available-names err) '(:default :strict)))
      (ok (message= err
                    (format nil "Unknown preset: no-such-preset~%Available presets: default, strict")))
      (ok (search "no-such-preset" (string-downcase msg)))
      (ok (search "default" (string-downcase msg)))
      (ok (search "strict" (string-downcase msg)))))

  (testing "unknown-preset with empty available-names still reports name"
    (let* ((err (make-condition 'errors:unknown-preset
                                :name :ghost
                                :available-names nil))
           (msg (format nil "~A" err)))
      (ok (typep err 'errors:unknown-preset))
      (ok (eq (errors:unknown-preset-name err) :ghost))
      (ok (null (errors:unknown-preset-available-names err)))
      (ok (message= err "Unknown preset: ghost"))
      (ok (search "ghost" (string-downcase msg))))))

(deftest preset-error-slot-edge-cases
  (testing "unknown-preset with nil available-names"
    (let ((err (make-condition 'errors:unknown-preset
                               :name :missing
                               :available-names nil)))
      (ok (eq (errors:unknown-preset-name err) :missing))
      (ok (null (errors:unknown-preset-available-names err)))))

  (testing "unknown-preset with many available names preserves all"
    (let* ((names '(:default :strict :ci :security :performance))
           (err (make-condition 'errors:unknown-preset
                                :name :typo
                                :available-names names)))
      (ok (equal (errors:unknown-preset-available-names err) names)))))

(deftest preset-error-signaling
  (testing "unknown-preset can be caught as cli-error"
    (ok (handler-case
            (error 'errors:unknown-preset :name :bad :available-names nil)
          (errors:cli-error () t))))

  (testing "unknown-preset caught as cli-error exposes name and available-names"
    (multiple-value-bind (name avail)
        (handler-case
            (error 'errors:unknown-preset :name :missing :available-names '(:default :strict))
          (errors:unknown-preset (c)
            (values (errors:unknown-preset-name c)
                    (errors:unknown-preset-available-names c))))
      (ok (eq name :missing))
      (ok (equal avail '(:default :strict))))))
