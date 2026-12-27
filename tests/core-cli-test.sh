#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
root=$(pwd -P)
work=$(mktemp -d)
trap 'chmod 755 "$work/readonly" 2>/dev/null || true; rm -rf "$work"' EXIT
resolved_work=$(CDPATH= cd "$work" && pwd -P)
work=$resolved_work
new="$root/scripts/core-cli.sh"

# Quicklisp warnings belong to the runner, not the command's captured output.
strip_quicklisp_warning() {
    sed '/^WARNING:$/{N;/redefining QL-DIST:/d;}' "$1" >"$1.stripped"
    command mv "$1.stripped" "$1"
}

# Numbered baselines follow the calls to check_baseline. Their first line is the
# exit status, and an optional .err file records stderr.
baseline="$root/tests/cli-baseline"
check_output() {
    status=0
    "$new" "$@" >"$work/new.out" 2>"$work/new.err" || status=$?
    strip_quicklisp_warning "$work/new.err"
    { printf '%s\n' "$status"; sed "s|$work|<work>|g" "$work/new.out"; } >"$work/actual.out"
    sed "s|$work|<work>|g" "$work/new.err" >"$work/actual.err"
    diff -u "$baseline/$case_name.out" "$work/actual.out"
    expected_err="$baseline/$case_name.err"
    test -f "$expected_err" || expected_err=/dev/null
    diff -u "$expected_err" "$work/actual.err"
}

case_number=0
check_baseline() {
    case_number=$((case_number + 1))
    case_name="case-$case_number"
    check_output "$@"
}

test -x "$new"
for file in tests/fixtures/violations/parse-error-*.lisp; do
    command cp "$file" "$work/source.lisp"
    case "$file" in
        *-unmatched.lisp)
            case_name=parse-unmatched
            check_output --no-color --format line "$work/source.lisp"
            ;;
        *) check_baseline --no-color --format line "$work/source.lisp" ;;
    esac
done
mkdir "$work/discovery"
printf '(eval nil)\n' > "$work/discovery/example.lisp"
for name in .qlot .bundle-libs .git .svn .hg node_modules _build .claude .cache .zig-cache; do
    mkdir "$work/discovery/$name"
    command cp "$work/discovery/example.lisp" "$work/discovery/$name/hidden.lisp"
done
command cp "$work/discovery/example.lisp" "$work/discovery/odd.Lisp"
check_baseline --no-color --format line "$work/discovery"
check_baseline --no-color --format line "$work/discovery/*.lisp"
check_baseline --no-color --format line "$work/discovery/example.lisp" "$work/discovery/example.lisp"

printf '(in-package :cl-user)\n' > "$work/source.lisp"
for directives in \
    '(:enable :unknown-one) (:enable :unknown-two) (:enable :no-eval :category :style) (:enable :no-eval :severity :legacy)' \
    '(:enable :unknown-one)' \
    '(:enable :no-eval :category :style)' \
    '(:enable :no-eval :severity :legacy)'
do
    printf '(:mallet-config %s)\n' "$directives" > "$work/config.lisp"
    check_baseline --no-color --config "$work/config.lisp" "$work/source.lisp"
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
        check_baseline --no-color --format "$format" --config "$work/config.lisp" "$work/source.lisp"
    done
    check_baseline --no-color --fail-on info --config "$work/config.lisp" "$work/source.lisp"
done

printf '(:mallet-config (:enable :no-eval :category :style) (:set-severity :style :info))\n' >"$work/config.lisp"
check_baseline --no-color --format json --config "$work/config.lisp" --enable no-eval "$work/source.lisp"

command cp tests/fixtures/fix/final-newline.lisp "$work/source.lisp"
command cp "$work/source.lisp" "$work/original.lisp"
check_baseline --no-color --fix-dry-run "$work/source.lisp"
cmp "$work/source.lisp" "$work/original.lisp"
check_baseline --no-color --force "$work/source.lisp"
check_baseline --no-color --list-rules

mkdir "$work/init" "$work/init/.git"
check_init() (
    cd "$work/init"
    case_name=$1
    shift
    check_output --init "$@"
    cmp "$baseline/$case_name.config" .mallet.lisp
)
printf '(:mallet-config (:extends :none))\n' >"$work/init-before"
check_init init-fresh
command cp "$work/init-before" "$work/init/.mallet.lisp"
check_init init-existing
check_init init-force --force
mkdir "$work/broken-init"
touch "$work/broken-init/qlfile"
printf '(list 1)\n)\n' >"$work/broken-init/example.lisp"
status=0
"$new" --init "$work/broken-init" >"$work/new.out" 2>"$work/new.err" || status=$?
if [ "$status" -ne 1 ]; then
    cat "$work/new.out" "$work/new.err"
    printf 'Expected --init to exit 1 on a read error, got %s\n' "$status" >&2
    exit 1
fi
grep -F '[parse-error]' "$work/new.err"
test ! -e "$work/broken-init/.mallet.lisp"

printf '(eval nil)\n' >"$work/init/example.lisp"
check_init init-with-file --force example.lisp
for mode in config enable disable fix dry-run; do
    command cp "$work/init-before" "$work/init/.mallet.lisp"
    case "$mode" in
        config) check_init init-ignored-config --force --config absent.lisp ;;
        enable|disable) check_init "init-ignored-$mode" --force "--$mode" no-eval ;;
        fix) check_init init-ignored-fix --force --fix ;;
        dry-run) check_init init-ignored-dry-run --force --fix-dry-run ;;
    esac
done

mkdir "$work/unreadable"
mkfifo "$work/unreadable/a-fifo.lisp"
printf '\300\200' >"$work/unreadable/b-invalid.lisp"
printf '(if x 1)\n' >"$work/unreadable/c-valid.lisp"
status=0
perl -e 'alarm shift; exec @ARGV or die "exec: $!"' 30 "$new" --no-color --format line --none --enable missing-else "$work/unreadable" \
    >"$work/new.out" 2>"$work/new.err" || status=$?
test "$status" -eq 2
grep -F 'a-fifo.lisp:1:1: error:' "$work/new.out" | grep -F '[file-read-error]'
grep -F 'b-invalid.lisp:1:1: error:' "$work/new.out" | grep -F '[file-read-error]'
grep -F 'c-valid.lisp:1:1: warning:' "$work/new.out" | grep -F '[missing-else]'
if grep -E '#P"|#<SB-|Backtrace' "$work/new.out" "$work/new.err"; then
    exit 1
fi
rm "$work/unreadable/a-fifo.lisp"

awk 'BEGIN { for (i=0; i<2000; ++i) printf "("; for (i=0; i<2000; ++i) printf ")"; print "" }' >"$work/deep.lisp"
status=0
"$new" --no-color --format line --none --enable stale-suppression "$work/deep.lisp" \
    >"$work/new.out" 2>"$work/new.err" || status=$?
test "$status" -eq 1
test "$(grep -c 'error: Expression too deeply nested \[parse-error\]' "$work/new.out")" -eq 1
if grep -E 'Backtrace|CONTROL-STACK-EXHAUSTED' "$work/new.err"; then
    exit 1
fi

mkdir "$work/fix"
printf '(list "日本語")' >"$work/fix/source.lisp"
printf '(list "日本語")\n' >"$work/fix/expected"
ln -s source.lisp "$work/fix/link.lisp"
status=0
"$new" --no-color --none --enable missing-final-newline --fix "$work/fix/link.lisp" \
    >"$work/new.out" 2>"$work/new.err" || status=$?
test "$status" -eq 2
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
mkdir "$work/package-fix/.git"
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
            printf '%s\n' 'src/main.lisp:1:0: warning: injected warning [runtime-intern]'
            exit 1
            ;;
    esac
done
exec "$CLI_TARGET" "$@"
SCRIPT
chmod +x "$work/core-cli.sh"
if PATH="$work:$PATH" CLI_TARGET="$new" MALLET_TEST_CORE=core-cli.sh \
    bash tests/cli-src-zero-violations-test.sh >"$work/source-gate.out"; then
    echo "The source gate accepted an injected runtime-intern warning" >&2
    exit 1
fi
grep -qF 'injected warning' "$work/source-gate.out"

ln -s "$new" "$work/core-link"
"$new" --version >"$work/new.out"
"$work/core-link" --version >"$work/link.out"
cmp "$work/new.out" "$work/link.out"

printf '(eval nil)  \n' >"$work/init/example.lisp"
check_init init-with-ignored-dry-run --force --fix-dry-run example.lisp
printf '(defun foo () (eval nil) (if t nil))\n' >"$work/init/example.lisp"
check_init init-with-multiple-findings --force example.lisp

printf '(list 1)  \n(list "keep these spaces  \ninside string")\n' >"$work/fix/source.lisp"
command cp "$work/fix/source.lisp" "$work/original.lisp"
for mode in --fix-dry-run --fix; do
    status=0
    "$new" --no-color --none --enable trailing-whitespace "$mode" "$work/fix/source.lisp" \
        >"$work/new.out" || status=$?
    test "$status" -eq 1
    test "$(awk '/\[FIXED\]/ {print $1}' "$work/new.out")" = '1:9'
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
    mkdir .git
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
check_baseline --no-color --format line "$work/rule-options"
grep -F 'selected.asd' "$work/new.out"
if grep -F 'excluded.lisp' "$work/new.out"; then exit 1; fi

mkdir "$work/asdf-file-types"
printf '(asdf:defsystem "example" :depends-on (#+sbcl "foo"))\n' >"$work/asdf-file-types/example.lisp"
command cp "$work/asdf-file-types/example.lisp" "$work/asdf-file-types/example.asd"
printf '(:mallet-config (:extends :none) (:enable :asdf-reader-conditional :file-types (:lisp) :description "Custom description"))\n' >"$work/asdf-file-types/.mallet.lisp"
check_baseline --no-color --format line --fail-on info "$work/asdf-file-types"
grep -F 'No problems found.' "$work/new.err"
printf '(:mallet-config (:extends :none) (:enable :asdf-reader-conditional :file-types (:lisp :asd) :description "Custom description"))\n' >"$work/asdf-file-types/.mallet.lisp"
check_baseline --no-color --format line --fail-on info "$work/asdf-file-types"
grep -F 'example.asd:' "$work/new.out"
if grep -F 'example.lisp:' "$work/new.out"; then exit 1; fi

mkdir "$work/metric-options"
printf '(defun measured ()\n  ;; Comment\n  1)\n' >"$work/metric-options/source.lisp"
printf '(:mallet-config (:extends :none) (:enable :function-length :max 0) (:enable :cyclomatic-complexity :max 0) (:enable :comment-ratio :max 0 :min-lines 0))\n' >"$work/metric-options/.mallet.lisp"
check_baseline --no-color --format line --fail-on info "$work/metric-options/source.lisp"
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
check_invalid_rule_option "$work/rule-options" trailing-whitespace unknown-rule-option t 3
check_invalid_rule_option "$work/metric-options" function-length max -1 3
check_invalid_rule_option "$work/metric-options" cyclomatic-complexity max -1 3
check_invalid_rule_option "$work/metric-options" comment-ratio min-lines -1 3
check_invalid_rule_option "$work/metric-options" cyclomatic-complexity variant :other 3
check_invalid_rule_option "$work/metric-options" comment-ratio include-docstrings :other 3
