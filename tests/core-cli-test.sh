#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
root=$(pwd -P)
work=$(mktemp -d)
trap 'chmod 755 "$work/readonly" 2>/dev/null || true; rm -rf "$work"' EXIT
resolved_work=$(CDPATH= cd "$work" && pwd -P)
work=$resolved_work
old="$work/legacy-mallet"
MALLET_LEGACY_TEST_IMAGE="$old" sbcl --noinform --non-interactive --load .qlot/setup.lisp \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(let ((*standard-output* (make-broadcast-stream))
                  (*error-output* (make-broadcast-stream))
                  (*trace-output* (make-broadcast-stream)))
              (asdf:load-system "mallet/legacy"))' \
    --eval '(setf uiop:*image-entry-point* (function mallet/legacy:main))' \
    --eval '(uiop:dump-image (uiop:getenv "MALLET_LEGACY_TEST_IMAGE") :executable t)' >/dev/null
new="$root/scripts/core-cli.sh"

# Quicklisp prints this warning when a runner loads the new command; the old
# image is dumped and never loads it, so leave it out of the comparison.
strip_quicklisp_warning() {
    sed '/^WARNING:$/{N;/redefining QL-DIST:/d;}' "$1" >"$1.stripped"
    command mv "$1.stripped" "$1"
}

compare() {
    old_status=0
    new_status=0
    "$old" "$@" >"$work/old.out" 2>"$work/old.err" || old_status=$?
    "$new" "$@" >"$work/new.out" 2>"$work/new.err" || new_status=$?
    if [ "$old_status" -ne "$new_status" ]; then
        cat "$work/old.err" "$work/new.err" >&2
        echo "Different statuses ($old_status and $new_status) for $*" >&2
        return 1
    fi
    strip_quicklisp_warning "$work/new.err"
    diff -u "$work/old.out" "$work/new.out" || return 1
    diff -u "$work/old.err" "$work/new.err"
}

test -x "$new"
for file in tests/fixtures/violations/parse-error-*.lisp; do
    command cp "$file" "$work/source.lisp"
    compare --no-color --format line "$work/source.lisp"
done
mkdir "$work/discovery"
printf '(eval nil)\n' > "$work/discovery/example.lisp"
for name in .qlot .bundle-libs .git .svn .hg node_modules _build .claude .cache .zig-cache; do
    mkdir "$work/discovery/$name"
    command cp "$work/discovery/example.lisp" "$work/discovery/$name/hidden.lisp"
done
command cp "$work/discovery/example.lisp" "$work/discovery/odd.Lisp"
compare --no-color --format line "$work/discovery"
compare --no-color --format line "$work/discovery/*.lisp"
compare --no-color --format line "$work/discovery/example.lisp" "$work/discovery/example.lisp"

printf '(in-package :cl-user)\n' > "$work/source.lisp"
for directives in \
    '(:enable :unknown-one) (:enable :unknown-two) (:enable :no-eval :category :style) (:enable :no-eval :severity :legacy)' \
    '(:enable :unknown-one)' \
    '(:enable :no-eval :category :style)' \
    '(:enable :no-eval :severity :legacy)'
do
    printf '(:mallet-config %s)\n' "$directives" > "$work/config.lisp"
    compare --no-color --config "$work/config.lisp" "$work/source.lisp"
done

printf '(eval nil)\n' > "$work/source.lisp"
for directives in \
    '(:enable :no-eval :category :style)' \
    '(:enable :no-eval :category :style) (:set-severity :style :error) (:set-severity :suspicious :info)' \
    '(:enable :no-eval :category :style :severity :warning) (:set-severity :style :error)' \
    '(:enable :no-eval :severity :legacy)'
do
    printf '(:mallet-config %s)\n' "$directives" > "$work/config.lisp"
    for format in text line json; do
        compare --no-color --format "$format" --config "$work/config.lisp" "$work/source.lisp"
    done
    compare --no-color --fail-on info --config "$work/config.lisp" "$work/source.lisp"
done

printf '(:mallet-config (:enable :no-eval :category :style) (:set-severity :style :info))\n' >"$work/config.lisp"
compare --no-color --format json --config "$work/config.lisp" --enable no-eval "$work/source.lisp"

command cp tests/fixtures/fix/final-newline.lisp "$work/source.lisp"
command cp "$work/source.lisp" "$work/original.lisp"
compare --no-color --fix-dry-run "$work/source.lisp"
cmp "$work/source.lisp" "$work/original.lisp"
compare --no-color --force "$work/source.lisp"
compare --no-color --list-rules

mkdir "$work/init" "$work/init/.git"
check_init() (
    cd "$work/init"
    status=0
    "$old" --init "$@" >"$work/old.out" 2>"$work/old.err" || status=$?
    command cp .mallet.lisp "$work/old-config"
    command cp "$work/init-before" .mallet.lisp
    if [ "$fresh" = yes ]; then
        unlink .mallet.lisp
    fi
    new_status=0
    "$new" --init "$@" >"$work/new.out" 2>"$work/new.err" || new_status=$?
    test "$status" -eq "$new_status"
    strip_quicklisp_warning "$work/new.err"
    diff -u "$work/old.out" "$work/new.out"
    diff -u "$work/old.err" "$work/new.err"
    cmp "$work/old-config" .mallet.lisp
)
printf '(:mallet-config (:extends :none))\n' >"$work/init-before"
fresh=yes
check_init
fresh=no
command cp "$work/init-before" "$work/init/.mallet.lisp"
check_init
check_init --force
printf '(eval nil)\n' >"$work/init/example.lisp"
check_init --force example.lisp
for ignored in '--config absent.lisp' '--enable no-eval' '--disable no-eval' '--fix' '--fix-dry-run'; do
    command cp "$work/init-before" "$work/init/.mallet.lisp"
    check_init --force $ignored
done

mkdir "$work/fix"
printf '(list "日本語")' >"$work/fix/source.lisp"
printf '(list "日本語")\n' >"$work/fix/expected"
ln -s source.lisp "$work/fix/link.lisp"
status=0
"$new" --no-color --none --enable missing-final-newline --fix "$work/fix/link.lisp" \
    >"$work/new.out" 2>"$work/new.err" || status=$?
test "$status" -eq 1
test -L "$work/fix/link.lisp"
test -s "$work/new.err"
printf '(list "日本語")' >"$work/original.lisp"
cmp "$work/fix/source.lisp" "$work/original.lisp"
(
    cd "$work/fix"
    "$new" --no-color --none --enable missing-final-newline --fix source.lisp ./source.lisp \
        >"$work/new.out"
    grep -Fx 'Fixed 1 violation.' "$work/new.out"
    cmp source.lisp expected
    "$new" --no-color --none --enable missing-final-newline --fix source.lisp >"$work/new.out"
    grep -Fx 'No auto-fixable violations found.' "$work/new.out"
    cmp source.lisp expected
)

mkdir "$work/definition" "$work/consumer"
touch "$work/definition/qlfile" "$work/consumer/qlfile"
cat >"$work/config.lisp" <<'CONFIG'
(:mallet-config
 (:extends :none)
 (:enable :unused-imported-symbols)
 (:for-paths ("/consumer/*") (:disable :unused-imported-symbols)))
CONFIG
cat >"$work/definition/package.lisp" <<'SOURCE'
(defpackage #:probe
  (:use #:cl)
  (:import-from #:alexandria #:when-let))
(in-package #:probe)
(defun marker () nil)
SOURCE
cat >"$work/consumer/use.lisp" <<'SOURCE'
(in-package #:probe)
(when-let ((x nil)) x)
SOURCE
command cp "$work/definition/package.lisp" "$work/original.lisp"
status=0
"$new" --no-color --config "$work/config.lisp" --fix \
    "$work/definition/package.lisp" "$work/consumer/use.lisp" >"$work/new.out" || status=$?
test "$status" -eq 1
grep -F 'unused-imported-symbols' "$work/new.out"
cmp "$work/definition/package.lisp" "$work/original.lisp"

mkdir "$work/package-fix"
touch "$work/package-fix/qlfile"
cat >"$work/package-fix/package.lisp" <<'SOURCE'
(defpackage #:probe
  (:use #:cl)
  (:import-from #:alexandria #:when-let)
  (:local-nicknames (#:ext #:sb-ext)))
(in-package #:probe)
(defun marker () nil)
SOURCE
command cp "$work/package-fix/package.lisp" "$work/original.lisp"
(
    cd "$work/package-fix"
    run_package_fix() {
        "$new" --no-color --none --enable unused-imported-symbols \
            --enable unused-local-nicknames "$1" package.lisp
    }
    run_package_fix --fix-dry-run >"$work/preview.out"
    grep -Fx 'Would fix 2 violations (dry run - no files changed).' "$work/preview.out"
    cmp package.lisp "$work/original.lisp"
    run_package_fix --fix >"$work/fix.out"
    grep -Fx 'Fixed 2 violations.' "$work/fix.out"
    for rule in unused-imported-symbols unused-local-nicknames; do
        grep -F "$rule" "$work/preview.out" >"$work/preview-rule.out"
        grep -F "$rule" "$work/fix.out" >"$work/fix-rule.out"
        cmp "$work/preview-rule.out" "$work/fix-rule.out"
    done
    ! grep -E 'when-let|local-nicknames' package.lisp
)

PATH="$root/scripts:$PATH" MALLET_TEST_CORE=core-cli.sh bash tests/cli-src-zero-violations-test.sh

cat >"$work/record-cli" <<'SCRIPT'
#!/bin/sh
printf '%s\n' "$*" >>"$CLI_CALLS"
exec "$CLI_TARGET" "$@"
SCRIPT
chmod +x "$work/record-cli"
printf '%s\n' '-- -dash.lisp' '-- --fix f.lisp' >"$work/separator.expected"
for cli in ./record-cli record-cli; do
    : >"$work/separator.calls"
    (
        cd "$work"
        PATH=".:$PATH" CLI_CALLS="$work/separator.calls" CLI_TARGET="$new" MALLET_TEST_CORE="$cli" \
            bash "$root/tests/cli-end-of-options-separator-test.sh"
    )
    cmp "$work/separator.expected" "$work/separator.calls"
done

CLI_CALLS="$work/exit.calls" CLI_TARGET="$new" MALLET_TEST_CORE="$work/record-cli" \
    bash tests/cli-exit-code-test.sh
printf '%s\n' '' --help --version --bogus-flag >"$work/startup.expected"
head -n 4 "$work/exit.calls" >"$work/startup.calls"
cmp "$work/startup.expected" "$work/startup.calls"
case "$(sed -n '5p' "$work/exit.calls")" in
    '--all --fix '*/readonly.lisp) ;;
    *) echo "The exit-code suite did not invoke the selected CLI for the read-only file" >&2
       exit 1 ;;
esac

cat >"$work/core-cli.sh" <<'SCRIPT'
#!/bin/sh
for arg do
    case "$arg" in
        src/|*/src/)
            printf '%s\n' 'src/engine.lisp:419:0: warning: injected warning [runtime-intern]'
            exit 1
            ;;
    esac
done
exec "$CLI_TARGET" "$@"
SCRIPT
chmod +x "$work/core-cli.sh"
if PATH="$work:$PATH" CLI_TARGET="$old" MALLET_TEST_CORE=core-cli.sh \
    bash tests/cli-src-zero-violations-test.sh >"$work/source-gate.out"; then
    echo "An unrelated core-cli.sh received the source gate exceptions" >&2
    exit 1
fi
grep -qF 'injected warning' "$work/source-gate.out"

ln -s "$new" "$work/core-link"
"$new" --version >"$work/new.out"
"$work/core-link" --version >"$work/link.out"
cmp "$work/new.out" "$work/link.out"

printf '(eval nil)  \n' >"$work/init/example.lisp"
check_init --force --fix-dry-run example.lisp
printf '(defun foo () (eval nil) (if t nil))\n' >"$work/init/example.lisp"
check_init --force example.lisp

printf '(list 1)  \n(list "keep these spaces  \ninside string")\n' >"$work/fix/source.lisp"
command cp "$work/fix/source.lisp" "$work/original.lisp"
for mode in --fix-dry-run --fix; do
    status=0
    "$new" --no-color --none --enable trailing-whitespace "$mode" "$work/fix/source.lisp" \
        >"$work/new.out" || status=$?
    test "$status" -eq 1
    test "$(awk '/\[FIXED\]/ {print $1}' "$work/new.out")" = '1:8'
    if [ "$mode" = --fix-dry-run ]; then
        cmp "$work/fix/source.lisp" "$work/original.lisp"
    fi
done
printf '(list 1)\n(list "keep these spaces  \ninside string")\n' >"$work/fix/expected"
cmp "$work/fix/source.lisp" "$work/fix/expected"

printf '(list 1)' >"$work/fix/first.lisp"
ln "$work/fix/first.lisp" "$work/fix/second.lisp"
printf '(list 1)\n' >"$work/fix/expected"
for run in first repeat; do
    "$new" --no-color --none --enable missing-final-newline --fix \
        "$work/fix/first.lisp" "$work/fix/second.lisp" >"$work/new.out"
    cmp "$work/fix/first.lisp" "$work/fix/expected"
    cmp "$work/fix/second.lisp" "$work/fix/expected"
    if [ "$run" = repeat ]; then
        grep -Fx 'No auto-fixable violations found.' "$work/new.out"
    fi
done

mkdir "$work/readonly"
printf '(list 1)' >"$work/readonly/source.lisp"
command cp "$work/readonly/source.lisp" "$work/original.lisp"
chmod 555 "$work/readonly"
for mode in --fix-dry-run --fix; do
    status=0
    "$new" --no-color --none --enable missing-final-newline "$mode" "$work/readonly/source.lisp" \
        >"$work/new.out" 2>"$work/new.err" || status=$?
    test "$status" -eq 2
    test -s "$work/new.err"
    if grep -F '[FIXED]' "$work/new.out"; then
        exit 1
    fi
    cmp "$work/readonly/source.lisp" "$work/original.lisp"
done
chmod 755 "$work/readonly"

mkdir "$work/cycle"
(
    cd "$work/cycle"
    touch qlfile
    printf '%s\n%s\n%s' \
        '(defpackage #:first-probe (:use #:cl) (:local-nicknames (#:trash-a #:sb-alien) (#:sb-kernel #:sb-ext)))' \
        '(in-package #:first-probe)' '(defun marker () nil)' > first.lisp
    printf '%s\n%s\n%s' \
        '(defpackage #:second-probe (:use #:cl) (:local-nicknames (#:trash-b #:sb-kernel) (#:sb-alien #:sb-ext)))' \
        '(in-package #:second-probe)' '(defun marker () nil)' > second.lisp
    for file in first.lisp second.lisp; do
        command cp "$file" "$file.original"
        { cat "$file"; printf '\n'; } >"$file.expected"
    done
    run_cycle_fix() {
        status=0
        "$new" --no-color --none --enable unused-local-nicknames \
            --enable missing-final-newline "$1" first.lisp second.lisp >"$work/new.out" || status=$?
        test "$status" -eq 1
    }
    run_cycle_fix --fix-dry-run
    grep -Fx 'Would fix 2 violations (dry run - no files changed).' "$work/new.out"
    for file in first.lisp second.lisp; do
        cmp "$file" "$file.original"
    done
    run_cycle_fix --fix
    grep -Fx 'Fixed 2 violations.' "$work/new.out"
    run_cycle_fix --fix
    grep -Fx 'No auto-fixable violations found.' "$work/new.out"
    for file in first.lisp second.lisp; do
        cmp "$file" "$file.expected"
    done
)

mkdir "$work/ignore"
printf '(:mallet-config (:extends :none) (:enable :trailing-whitespace) (:ignore "ignored.lisp"))\n' >"$work/ignore/.mallet.lisp"
printf '(list 1)  \n' >"$work/ignore/ignored.lisp"
command cp "$work/ignore/ignored.lisp" "$work/ignore/visible.lisp"
command cp "$work/ignore/ignored.lisp" "$work/ignore-original"
for mode in lint --fix; do
    set --
    if [ "$mode" != lint ]; then set -- "$mode"; fi
    status=0
    "$new" --no-color "$@" "$work/ignore" >"$work/ignore.out" 2>&1 || status=$?
    if [ "$mode" = lint ]; then
        test "$status" -eq 1
    else
        test "$status" -eq 0
    fi
    grep -qF 'visible.lisp' "$work/ignore.out"
    if grep -F 'ignored.lisp' "$work/ignore.out"; then exit 1; fi
    if [ "$mode" = lint ]; then
        cmp "$work/ignore/visible.lisp" "$work/ignore-original"
    fi
    cmp "$work/ignore/ignored.lisp" "$work/ignore-original"
done
printf '(list 1)\n' >"$work/ignore-expected"
cmp "$work/ignore/visible.lisp" "$work/ignore-expected"

mkdir "$work/rule-options"
printf '(list 1)  \n' >"$work/rule-options/selected.asd"
command cp "$work/rule-options/selected.asd" "$work/rule-options/excluded.lisp"
printf '(:mallet-config (:extends :none) (:enable :trailing-whitespace :file-types (:asd) :description "Custom description"))\n' >"$work/rule-options/.mallet.lisp"
compare --no-color --format line "$work/rule-options"
grep -F 'selected.asd' "$work/new.out"
if grep -F 'excluded.lisp' "$work/new.out"; then exit 1; fi

mkdir "$work/asdf-file-types"
printf '(asdf:defsystem "example" :depends-on (#+sbcl "foo"))\n' >"$work/asdf-file-types/example.lisp"
command cp "$work/asdf-file-types/example.lisp" "$work/asdf-file-types/example.asd"
printf '(:mallet-config (:extends :none) (:enable :asdf-reader-conditional :file-types (:lisp) :description "Custom description"))\n' >"$work/asdf-file-types/.mallet.lisp"
compare --no-color --format line --fail-on info "$work/asdf-file-types"
grep -F 'No problems found.' "$work/new.err"
printf '(:mallet-config (:extends :none) (:enable :asdf-reader-conditional :file-types (:lisp :asd) :description "Custom description"))\n' >"$work/asdf-file-types/.mallet.lisp"
compare --no-color --format line --fail-on info "$work/asdf-file-types"
grep -F 'example.asd:' "$work/new.out"
if grep -F 'example.lisp:' "$work/new.out"; then exit 1; fi

mkdir "$work/metric-options"
printf '(defun measured ()\n  ;; Comment\n  1)\n' >"$work/metric-options/source.lisp"
printf '(:mallet-config (:extends :none) (:enable :function-length :max 0) (:enable :cyclomatic-complexity :max 0) (:enable :comment-ratio :max 0 :min-lines 0))\n' >"$work/metric-options/.mallet.lisp"
compare --no-color --format line --fail-on info "$work/metric-options/source.lisp"
for rule in function-length cyclomatic-complexity comment-ratio; do
    grep -F "$rule" "$work/new.out"
done

check_invalid_rule_option() {
    directory=$1
    rule=$2
    option=$3
    value=$4
    printf '(:mallet-config (:extends :none) (:enable :%s :%s %s))\n' "$rule" "$option" "$value" >"$directory/.mallet.lisp"
    status=0
    "$new" --no-color "$directory" >"$work/new.out" 2>"$work/new.err" || status=$?
    test "$status" -eq "$5"
    grep -iF ":$option" "$work/new.err"
}
check_invalid_rule_option "$work/rule-options" trailing-whitespace unknown-rule-option t 2
check_invalid_rule_option "$work/metric-options" function-length max -1 3
check_invalid_rule_option "$work/metric-options" cyclomatic-complexity max -1 3
check_invalid_rule_option "$work/metric-options" comment-ratio min-lines -1 3
check_invalid_rule_option "$work/metric-options" cyclomatic-complexity variant :other 3
check_invalid_rule_option "$work/metric-options" comment-ratio include-docstrings :other 3
