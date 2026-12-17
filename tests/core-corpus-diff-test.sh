#!/bin/sh
set -eu

checkout=$(CDPATH= cd "$(dirname "$0")/.." && pwd -P)
scratch=$(mktemp -d)
trap 'rm -r "$scratch"' EXIT
cd "$scratch"

printf '(eval x)\n' > agree.lisp
printf '(funcall eval x)\n' > var.lisp
printf "(mapcar #'eval xs)\n" > map.lisp
printf '(:disable (:no-eval))\n' > .mallet.lisp

run_diff() {
    status=0
    "$checkout/scripts/core-corpus-diff.sh" list . accepted > out 2> err || status=$?
    if [ "$status" -ne "$1" ] || [ -s err ]; then
        cat out err >&2
        printf 'Expected exit %s with empty stderr, got %s\n' "$1" "$status" >&2
        exit 1
    fi
}

expect_line() {
    grep -Fx -- "$1" out || { cat out >&2; exit 1; }
}

printf '%s\n' agree.lisp var.lisp map.lisp absent.lisp > list
printf 'var.lisp 1:0 no-eval warning old eval-variable-designator\n' > accepted
run_diff 1
if grep -q '^agree\.lisp ' out; then
    cat out >&2
    exit 1
fi
expect_line 'var.lisp 1:0 no-eval warning old eval-variable-designator'
expect_line 'map.lisp 1:8 no-eval warning new unclassified'
expect_line 'missing absent.lisp'
expect_line 'files 3'
expect_line 'lines 3'
expect_line 'old diagnostics 2'
expect_line 'new diagnostics 2'
expect_line '  eval-variable-designator 1'
expect_line '  unclassified 1'

printf '%s\n' agree.lisp var.lisp map.lisp > list
printf 'map.lisp 1:8 no-eval warning new eval-function-reference\n' >> accepted
run_diff 0
expect_line 'map.lisp 1:8 no-eval warning new eval-function-reference'
expect_line '  eval-function-reference 1'

printf 'stale.lisp 1:0 no-eval warning old eval-variable-designator\n' >> accepted
run_diff 1
expect_line 'stale stale.lisp 1:0 no-eval warning old eval-variable-designator'

printf '(progn #1=(funcall eval x) #1#)\n' > twice.lisp
printf 'twice.lisp\n' > list
printf 'twice.lisp 1:10 no-eval warning old eval-variable-designator\n' > accepted
run_diff 1
expect_line 'twice.lisp 1:10 no-eval warning old eval-variable-designator'
expect_line 'twice.lisp 1:10 no-eval warning old unclassified'
printf 'twice.lisp 1:10 no-eval warning old eval-variable-designator\n' >> accepted
run_diff 0
expect_line '  eval-variable-designator 2'

ln -s var.lisp 'linked var.lisp'
printf '%s\n' './linked var.lisp' './linked var.lisp' > list
printf 'linked var.lisp\t1:0  no-eval warning old eval-variable-designator\n' > accepted
run_diff 1
expect_line 'files 2'
expect_line 'linked var.lisp 1:0 no-eval warning old eval-variable-designator'
expect_line 'linked var.lisp 1:0 no-eval warning old unclassified'

printf 'var.lisp\n' > list
printf 'var.lisp 1:0 no-eval warning old unknown-test-class\n' > accepted
run_diff 1
expect_line 'unknown class var.lisp 1:0 no-eval warning old unknown-test-class'

: > list
: > accepted
run_diff 0
expect_line 'files 0'

printf '%s\n' '(asdf:defsystem "message"' \
    '  :perform (asdf:test-op (o c) (asdf::operate o c)))' > message.asd
printf 'message.asd\n' > list
run_diff 0
expect_line 'message differences 1'

printf '%s\n' ';; mallet:disable :no-eval' '(eval x)' > suppressed.lisp
printf 'suppressed.lisp\n' > list
printf 'suppressed.lisp 2:0 no-eval warning new suppression\n' > accepted
run_diff 0
expect_line 'suppressed.lisp 2:0 no-eval warning new suppression'

echo 'PASS: core corpus diff command'
