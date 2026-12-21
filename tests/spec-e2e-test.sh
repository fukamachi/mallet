#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

./bin/mallet --fail-on info core spec

./bin/mallet --fail-on info .

work=$(mktemp -d)
# On macOS the temporary directory is a symlink; the API probe needs the real path.
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -r "$work"' EXIT
printf '(error "Failed: ~A" 1)\n' >"$work/colon.lisp"
status=0
./bin/mallet --none --enable error-without-custom-condition --format line "$work/colon.lisp" \
    >"$work/colon.out" || status=$?
test "$status" -eq 1
grep -F '[error-without-custom-condition]' "$work/colon.out"

printf '(list 1)  \n' >"$work/edit.lisp"
printf '(eval nil)\n' >"$work/metadata.lisp"
printf '%s\n' '(:mallet-config (:enable :trailing-whitespace) (:ignore "/ignored.lisp")
                                (:enable :no-eval :category :style) (:set-severity :style :error))' >"$work/.mallet.lisp"
: >"$work/ignored.lisp"
export MALLET_PUBLIC_API_TEST_DIR="$work/"
sbcl --noinform --no-sysinit --no-userinit --non-interactive --load .qlot/setup.lisp \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "mallet"))' \
    --eval '(let* ((dir (pathname (uiop:getenv "MALLET_PUBLIC_API_TEST_DIR")))
                   (file (merge-pathnames "edit.lisp" dir))
                   (ignored (merge-pathnames "ignored.lisp" dir))
                   (config (mallet:load-config (merge-pathnames ".mallet.lisp" dir)))
                   (explicit (mallet:make-config :rules (list :trailing-whitespace)))
                   (exports
                     (quote (main *debug-mode* expand-file-args should-fail-p lint-file lint-files
                             load-config make-config violation violation-rule violation-file
                             violation-line violation-column violation-severity violation-message
                             violation-category violation-fix disable enable suppress suppress-next
                             suppress-function))))
              (assert (equal (sort (mapcar (function symbol-name) exports) (function string<))
                             (sort (loop for symbol being the external-symbols of "MALLET"
                                         collect (symbol-name symbol))
                                   (function string<))))
              (assert (boundp (quote mallet:*debug-mode*)))
              (assert (string= "api-probe"
                               (mallet/rule:rule-name
                                (mallet/rule:make-rule :name "api-probe" :message "probe"
                                                       :severity :info :match (mallet/rule:pattern (quote _))))))
              (let ((*default-pathname-defaults* dir))
                (assert (equal (list nil t) (multiple-value-list (mallet:lint-file #p"ignored.lisp"))))
                (assert (equal (list nil t)
                               (multiple-value-list
                                (mallet:lint-file #p"ignored.lisp"
                                                  :config (mallet:load-config #p".mallet.lisp"))))))
              (assert (fboundp (quote mallet:main)))
              (assert (mallet:should-fail-p :info nil nil t))
              (assert (equal (list file) (mallet:expand-file-args (list (namestring file)))))
              (assert (null (mallet:lint-files nil :config config)))
              (dolist (settings (list config nil))
                (let* ((input (merge-pathnames "metadata.lisp" dir))
                       (violation (first (mallet:lint-file input :config settings))))
                  (assert (eq :style (mallet:violation-category violation)))
                  (assert (eq :error (mallet:violation-severity violation)))))
              (assert (equal (list nil t) (multiple-value-list (mallet:lint-file ignored))))
              (assert (equal (list file file)
                             (mapcar (function car)
                                     (mallet:lint-files (list ignored file file) :config config))))
              (dolist (settings (list config explicit nil))
                (multiple-value-bind (violations ignored-p) (mallet:lint-file file :config settings)
                  (assert (not ignored-p))
                  (assert (= 1 (length violations)))
                  (let* ((violation (first violations))
                         (edit (mallet:violation-fix violation)))
                    (assert (typep violation (quote mallet:violation)))
                    (assert (eq :trailing-whitespace (mallet:violation-rule violation)))
                    (assert (equal file (mallet:violation-file violation)))
                    (assert (= 1 (mallet:violation-line violation)))
                    (assert (typep (mallet:violation-column violation) (quote (integer 0))))
                    (assert (mallet:violation-severity violation))
                    (assert (mallet:violation-category violation))
                    (assert (plusp (length (mallet:violation-message violation))))
                    (assert (= 8 (mallet/rule:edit-start edit)))
                    (assert (= 10 (mallet/rule:edit-end edit)))
                    (assert (string= "" (mallet/rule:edit-replacement edit))))))
              (assert (handler-case (progn (mallet:lint-file "edit.lisp") nil)
                        (type-error () t)))
              (assert (handler-case (progn (mallet:make-config :rules (list :unknown-rule)) nil)
                        (error () t))))' \
    --eval '(mallet:main)' -- --version >"$work/version.out"
grep -Eq "^Mallet version [0-9]+\." "$work/version.out"

sh tests/core-lint-test.sh
sh tests/core-corpus-diff-test.sh
sh tests/core-cli-test.sh
sh tests/core-bench-test.sh

sh tests/core-fix-scan-test.sh
