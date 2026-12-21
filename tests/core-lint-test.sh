#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

scratch=$(mktemp -d)
trap 'rm -r "$scratch"' EXIT
scratch=$(cd "$scratch" && pwd -P)
checkout=$(pwd -P)
command_path="$checkout/scripts/core-lint.sh"
display_scratch=${scratch#"$checkout"/}

fail() {
    echo "core-lint: $*" >&2
    exit 1
}

run_core() {
    status=0
    "$command_path" "$@" >"$scratch/out" 2>"$scratch/err" || status=$?
}

expect_status() {
    if [ "$status" -ne "$1" ]; then
        cat "$scratch/out" "$scratch/err" >&2
        fail "expected exit $1, got $status"
    fi
}

expect_no_stderr() {
    if [ -s "$scratch/err" ]; then
        cat "$scratch/err" >&2
        fail "unexpected stderr"
    fi
}

old_stderr_has_only_redefinition_warnings() {
    LC_ALL=C awk '
        continuation {
            if ($0 !~ /^[[:blank:]]*redefining[[:blank:]]+[^[:blank:]]/) exit 1
            continuation = 0
            next
        }
        /^WARNING:[[:blank:]]+redefining[[:blank:]]+[^[:blank:]]/ { next }
        /^WARNING:[[:blank:]]*$/ { continuation = 1; next }
        { exit 1 }
        END { if (continuation) exit 1 }
    ' "$scratch/old-err"
}

run_legacy() {
    sbcl --noinform --non-interactive --load .qlot/setup.lisp \
        --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
                  (when package
                    (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
        --eval '(let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "mallet/legacy"))' \
        --eval '(mallet/legacy:main)' -- "$@"
}

compare_fixture() {
    fixture="tests/fixtures/violations/$1.lisp"
    old_status=0
    run_legacy --no-color --preset none \
        --enable no-eval --enable runtime-intern --enable runtime-unintern \
        --enable no-ignore-errors --enable asdf-operate-in-perform \
        --enable missing-else --enable progn-in-conditional --enable redundant-progn \
        --enable missing-otherwise --enable wrong-otherwise "$fixture" \
        >"$scratch/old" 2>"$scratch/old-err" || old_status=$?
    [ "$old_status" -eq 1 ] && old_stderr_has_only_redefinition_warnings ||
        { cat "$scratch/old-err" >&2; fail "old CLI failed on $fixture"; }
    [ "$(grep -Ec '^  [0-9]+:[0-9]+' "$scratch/old")" = "$2" ] ||
        fail "expected $2 diagnostics from the old CLI on $fixture"
    LC_ALL=C awk '
        match($0, /^  [0-9]+:[0-9]+ /) {
            width = RLENGTH - 3
            split(substr($0, 3, width), location, ":")
            printf "  %-8s%s\n", location[1] ":" (location[2] + 1),
                substr($0, 3 + (width < 8 ? 8 : width))
            next
        }
        { print }
    ' "$scratch/old" >"$scratch/expected"
    run_core "$fixture"
    diff -u "$scratch/expected" "$scratch/out" || fail "stdout differs on $fixture"
    expect_status 1
    expect_no_stderr
}

expect_summary() {
    [ "$(tail -n 1 "$scratch/out")" = "$1" ] ||
        { cat "$scratch/out" >&2; fail "expected summary $1"; }
}

expect_rule() {
    grep -Eq "^  [0-9]+:[0-9]+ .*  $1\$" "$scratch/out" ||
        { cat "$scratch/out" >&2; fail "expected diagnostic from $1"; }
}

expect_path_error() {
    expect_status "$1"
    grep -Fq -- "$2" "$scratch/err" || fail "stderr did not name $2"
    [ "$(wc -l <"$scratch/err")" -eq 1 ] ||
        { cat "$scratch/err" >&2; fail "unexpected stderr"; }
}

printf '\n(if a b)\n  (if a b)\n"é"      (if a b) (if c d)\n' >"$scratch/columns.lisp"
run_core "$scratch/columns.lisp"
expect_status 1
expect_no_stderr
sed -n 's/^  \([0-9][0-9]*:[0-9][0-9]*\) .*/\1/p' "$scratch/out" >"$scratch/locations"
printf '%s\n' 2:1 3:3 4:10 4:19 >"$scratch/expected-locations"
diff -u "$scratch/expected-locations" "$scratch/locations" || fail "unexpected diagnostic locations"

compare_fixture form-rules 9
compare_fixture no-ignore-errors 3

tree="$scratch/tree"
mkdir -p "$tree/sub" "$tree/.git"
printf '(if a b)\n' >"$tree/a.lisp"
printf '(ecase x (otherwise y))\n' >"$tree/b.asd"
printf '(if a (progn b c) d)\n' >"$tree/sub/d.lisp"
command cp "$tree/a.lisp" "$tree/c.txt"
command cp "$tree/a.lisp" "$tree/.git/e.lisp"

run_core "$tree/a.lisp"
expect_status 1
expect_no_stderr
expect_rule missing-else
expect_summary '✗ 1 problem (1 warning)'

run_core "$tree"
expect_status 1
expect_no_stderr
display_tree="$display_scratch/tree"
printf '%s\n' "$display_tree/a.lisp" "$display_tree/b.asd" "$display_tree/sub/d.lisp" >"$scratch/paths"
grep -F -- "$display_tree/" "$scratch/out" >"$scratch/actual-paths"
diff -u "$scratch/paths" "$scratch/actual-paths"
expect_rule missing-else
expect_rule wrong-otherwise
expect_rule progn-in-conditional
expect_summary '✗ 3 problems (1 error, 1 warning, 1 info)'

run_core "$tree/sub/d.lisp"
expect_status 0
expect_no_stderr
expect_rule progn-in-conditional
expect_summary '✗ 1 problem (1 info)'

: >"$scratch/empty.lisp"
run_core "$scratch/empty.lisp"
expect_status 0
expect_no_stderr
printf '\n✓ No problems found.\n' >"$scratch/clean"
diff -u "$scratch/clean" "$scratch/out"

run_core "$tree/a.lisp" "$scratch/missing.lisp"
expect_path_error 3 "$scratch/missing.lisp"
[ ! -s "$scratch/out" ] || fail "stdout must be empty when a path is missing"

mkdir "$scratch/unreadable"
command cp "$tree/a.lisp" "$scratch/unreadable/warning.lisp"
printf '\377' >"$scratch/invalid.lisp"
run_core "$scratch/invalid.lisp" "$scratch/unreadable/warning.lisp"
expect_path_error 2 "$scratch/invalid.lisp"
expect_rule missing-else
expect_summary '✗ 1 problem (1 warning)'

touch "$scratch/unreadable/mode-000.lisp"
chmod 000 "$scratch/unreadable/mode-000.lisp"
if [ -r "$scratch/unreadable/mode-000.lisp" ]; then
    echo "core-lint: skipping mode-000 check because the file is readable"
else
    run_core "$scratch/unreadable"
    expect_path_error 2 "$scratch/unreadable/mode-000.lisp"
    expect_rule missing-else
    expect_summary '✗ 1 problem (1 warning)'
fi

printf '(if a b)\n(defun incomplete (\n' >"$scratch/unclosed.lisp"
run_core "$scratch/unclosed.lisp"
expect_status 1
expect_no_stderr
expect_rule missing-else
expect_summary '✗ 1 problem (1 warning)'

printf '(progn (f x))\n' >"$scratch/single.ct"
run_core "$scratch/single.ct"
expect_status 1
expect_no_stderr
expect_rule redundant-progn
expect_summary '✗ 1 problem (1 warning)'
grep -Fxq -- "$display_scratch/single.ct" "$scratch/out"
sed '2s|.*|single.ct|' "$scratch/out" >"$scratch/from-root"
(
    cd "$scratch"
    run_core "$scratch/single.ct"
    expect_status 1
    expect_no_stderr
    diff -u "$scratch/from-root" "$scratch/out"

    run_core ./single.ct
    expect_status 1
    expect_no_stderr
    diff -u "$scratch/from-root" "$scratch/out"
)

mkdir "$scratch/literal*["
command cp "$tree/a.lisp" "$scratch/literal*[/a*[.lisp"
run_core "$scratch/literal*["
expect_status 1
expect_no_stderr
expect_rule missing-else
grep -Fxq -- "$display_scratch/literal*[/a*[.lisp" "$scratch/out"
command cp "$scratch/out" "$scratch/literal-out"
run_core "$scratch/literal*[/a*[.lisp"
expect_status 1
expect_no_stderr
diff -u "$scratch/literal-out" "$scratch/out"

echo "PASS: core lint command"
