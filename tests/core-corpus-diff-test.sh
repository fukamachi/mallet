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
    expected_status=$1
    shift
    status=0
    if [ "$#" -eq 0 ]; then
        set -- no-eval asdf-operate-in-perform
    fi
    "$checkout/scripts/core-corpus-diff.sh" list . accepted "$@" > out 2> err || status=$?
    if [ "$status" -ne "$expected_status" ] || [ -s err ]; then
        cat out err >&2
        printf 'Expected exit %s with empty stderr, got %s\n' "$expected_status" "$status" >&2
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

printf '%s\n' '(declaim (mallet:disable :all))' '(asdf:defsystem "form-suppressed"' \
    '  :perform (asdf:test-op (o c) (asdf::operate o c)))' > form-suppressed.asd
form_difference='form-suppressed.asd 3:32 asdf-operate-in-perform warning old'
printf '%s\n' agree.lisp var.lisp map.lisp form-suppressed.asd > list
printf 'map.lisp 1:8 no-eval warning new eval-function-reference\n' >> accepted
printf '%s\n' "$form_difference form-suppression" >> accepted
run_diff 0
expect_line "$form_difference form-suppression"
expect_line 'map.lisp 1:8 no-eval warning new eval-function-reference'
expect_line '  eval-function-reference 1'
expect_line '  form-suppression 1'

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
printf '%s\n' message.asd > list
run_diff 1
expect_line 'message.asd 2:32 asdf-operate-in-perform warning message unclassified'
expect_line 'message differences 1'

printf '%s\n' message.asd form-suppressed.asd > list
run_diff 1
expect_line "$form_difference unclassified"
expect_line 'message differences 1'

printf '%s\n' ';; mallet:disable :no-eval' '(eval x)' \
    ';; mallet:enable :no-eval' ';; mallet:suppress :no-eval' '(eval x)' > suppressed.lisp
command cp "$checkout/tests/fixtures/violations/parse-error-eof.lisp" .
printf '%s\n' suppressed.lisp parse-error-eof.lisp message.asd > list
printf '%s\n' 'parse-error-eof.lisp 1:0 no-eval warning old eval-variable-designator' \
    'message.asd 2:0 asdf-operate-in-perform warning new suppression' > accepted
run_diff 0 no-eval
expect_line 'skipped parse-error-eof.lisp'
expect_line 'files 2'
expect_line 'old diagnostics 2'
expect_line 'new diagnostics 2'

printf 'suppressed.lisp 2:0 no-eval warning new suppression\n' > accepted
run_diff 1 no-eval
expect_line 'stale suppressed.lisp 2:0 no-eval warning new suppression'

command cp "$checkout/tests/fixtures/violations/suppress-next.lisp" .
printf 'suppress-next.lisp\n' > list
printf 'suppress-next.lisp 11:2 missing-else warning new suppression\n' > accepted
run_diff 1 missing-else
expect_line 'stale suppress-next.lisp 11:2 missing-else warning new suppression'
expect_line 'old diagnostics 1'
expect_line 'new diagnostics 1'
: > accepted
run_diff 0 missing-else
expect_line 'old diagnostics 1'
expect_line 'new diagnostics 1'

status=0
"$checkout/scripts/core-corpus-diff.sh" list . accepted no-eval unknown-test-rule > out 2> err || status=$?
if [ "$status" -ne 1 ] || ! grep -F 'unknown-test-rule' err; then
    cat out err >&2
    exit 1
fi

command cp "$checkout/tests/fixtures/violations/progn-in-conditional.lisp" .
printf 'progn-in-conditional.lisp\n' > list
: > accepted
run_diff 0 progn-in-conditional
expect_line 'old diagnostics 5'
expect_line 'new diagnostics 5'

printf '%s\n' '(error "Failed: ~A" x)' '(error "Failed ~A" x)' > colon-error.lisp
printf '%s\n' colon-error.lisp > list
: > accepted
run_diff 0 error-without-custom-condition
expect_line 'Accepted error calls with colon in string literal 1'
expect_line 'old diagnostics 1'
expect_line 'new diagnostics 2'

echo 'PASS: core corpus diff command'
