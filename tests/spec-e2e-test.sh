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

# A form that removes or shadows names changes what is read for those names only.
removal_report() {
    printf '%s\n' "$1" '(if x 1)' '(defmacro m () (cl:intern "A"))' \
        '(eval-when (:compile-toplevel) (cl:intern "A"))' '(defun f () (cl:intern "A"))' \
        >"$work/removal.lisp"
    status=0
    ./bin/mallet --none --enable missing-else --enable runtime-intern --format line "$work/removal.lisp" \
        >"$work/removal.out" || status=$?
    test "$status" -le 1
    sed -n 's/^[^:]*:\([0-9]*\):.*\[\([a-z-]*\)\].*/\1 \2/p' "$work/removal.out" | tr '\n' ,
}
expect_removal() {
    actual=$(removal_report "$1")
    test "$actual" = "$2" || { echo "After $1: expected $2 got $actual" >&2; exit 1; }
}
all='2 missing-else,5 runtime-intern,'
unknown='3 runtime-intern,4 runtime-intern,5 runtime-intern,'
expect_removal '' "$all"
for form in "(unintern 'a)" "(shadow 'a)" '(shadow "A")' "(shadow '(a b))" \
    "(shadowing-import 'p:a)" "(progn (unintern 'a))" \
    "(eval-when (:compile-toplevel :load-toplevel) (shadow 'a))" \
    "(unintern (quote a) *package*)" "(shadow :a)" "(shadow '(\"A\" #:b :c))" \
    "(shadowing-import '(p:a q:b))" "(shadow '())"; do
    expect_removal "$form" "$all"
done
expect_removal "(shadow 'if)" '5 runtime-intern,'
expect_removal "(shadow \"IF\")" '5 runtime-intern,'
expect_removal "(shadow '(a if))" '5 runtime-intern,'
expect_removal "(progn (shadowing-import 'p:if))" '5 runtime-intern,'
expect_removal "(shadow 'defmacro)" '2 missing-else,3 runtime-intern,5 runtime-intern,'
for form in '(unintern s)' '(shadow (names))' "(shadow (list 'a))" "(shadow '(a (b)))" \
    '(shadowing-import s)' "(unintern #+sbcl 'a #-sbcl 'if)" '(unuse-package :p)' \
    "(progn (shadow 'a) (unintern s))"; do
    expect_removal "$form" "$unknown"
done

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
                    (assert (= 9 (mallet:violation-column violation)))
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
sh tests/core-cli-test.sh
sh tests/core-bench-test.sh

sh tests/core-fix-scan-test.sh
