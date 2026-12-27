#!/bin/bash
# Exit status, positions, order and JSON escaping of the CLI output.

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
source "$PROJECT_DIR/tests/cli-test-command.sh"
CLI=$(resolve_test_cli "${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}") || exit $?
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
# A project root here keeps the project index inside the work directory.
mkdir .git
failed=0

fail() {
    echo "FAIL: $1"
    cat out 2>/dev/null
    failed=1
}

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    "$CLI" --no-color "$@" >out 2>err || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected"
}

# expect NAME EXPECTED ACTUAL
expect() {
    [ "$2" = "$3" ] || fail "$1: expected
$2
got
$3"
}

# "line:column rule" of each report in out, in output order.
line_positions() {
    sed -n 's|^[^:]*:\([0-9]*:[0-9]*\): .*\[\(.*\)\]$|\1 \2|p' out
}
text_positions() {
    awk '/^  [0-9]+:[0-9]+ / { print $1, $NF }' out
}
json_positions() {
    python3 -I -c 'import json,sys
for f in json.load(sys.stdin):
    for v in f["violations"]:
        print("%d:%d %s" % (v["line"], v["column"], v["rule"]))' <out
}

# Only --fail-on sets the exit threshold.
printf '(list "%0120d")\n' 0 >info.lisp
for flags in "--all" "-a" "--preset all"; do
    run 0 $flags info.lisp
    grep -q line-length out || fail "$flags: line-length was not reported"
    run 0 $flags --fix info.lisp
    run 0 $flags --fix-dry-run info.lisp
    run 1 $flags --fail-on info info.lisp
    run 1 $flags --fail-on info --fix info.lisp
done
printf '(eval nil)\n' >warning.lisp
run 1 --all warning.lisp
run 1 --all --fix-dry-run warning.lisp

# Positions are 1-based and reports are in line, then column order, whatever the rule kind.
printf '(eval (if t 1)) \n(list 2.0)\n\t(eval nil)  \n' >order.lisp
rules="--none --enable no-eval --enable missing-else --enable trailing-whitespace --enable no-tabs --enable bare-float-literal"
ordered='1:1 no-eval
1:7 missing-else
1:16 trailing-whitespace
2:7 bare-float-literal
3:1 no-tabs
3:2 no-eval
3:12 trailing-whitespace'
run 1 $rules --format line order.lisp
expect "line order" "$ordered" "$(line_positions)"
run 1 $rules order.lisp
expect "text order" "$ordered" "$(text_positions)"
run 1 $rules --format json order.lisp
expect "json order" "$ordered" "$(json_positions)"
run 1 $rules --fix-dry-run order.lisp
expect "fix-dry-run order" "$ordered" "$(text_positions)"
command cp order.lisp fixed.lisp
run 1 $rules --fix fixed.lisp
expect "fix order" "$ordered" "$(text_positions)"

printf '(list 1)' >one.lisp
printf '(list 1)\n\n(list 2)' >three.lisp
final="--none --enable missing-final-newline --enable stale-suppression --format line"
run 1 $final one.lisp
expect "one line" "1:1 missing-final-newline" "$(line_positions)"
run 1 $final three.lisp
expect "three lines" "3:1 missing-final-newline" "$(line_positions)"
run 0 --none --enable missing-final-newline --fix-dry-run three.lisp
expect "final newline fix" "3:1 missing-final-newline" "$(text_positions)"

# Every directive that hid missing-final-newline still hides it, and so does one on the last line.
# hidden NAME CONTENT
hidden() {
    printf "$2" >hidden.lisp
    run 0 $final hidden.lisp
}
hidden "suppress on the last line" '(list 1) ; mallet:suppress missing-final-newline'
hidden "suppress before the only line" '; mallet:suppress missing-final-newline\n(list 1)'
hidden "suppress on the line before" '(list 1) ; mallet:suppress missing-final-newline\n(list 2)'
hidden "suppressed form before the last line" '; mallet:suppress missing-final-newline\n(list 1)\n; end'
hidden "region open to the end" '; mallet:disable missing-final-newline\n(list 1)'
hidden "region closed on the last line" '; mallet:disable missing-final-newline\n(list 1)\n; mallet:enable missing-final-newline'
hidden "suppress-next" '(declaim (mallet:suppress-next :missing-final-newline))\n(list 1)'
hidden "multi-line form" '; mallet:suppress :missing-final-newline\n(list\n 1)'
hidden "declaim region open to the end" '(declaim (mallet:disable :missing-final-newline))\n(list 1)'
hidden "declaim region closed on the last line" '(declaim (mallet:disable :all))\n(list 1)\n(declaim (mallet:enable :all))'

stale() {
    printf "$2" >stale.lisp
    run 1 $final stale.lisp
    expect "$1" "1:1 stale-suppression
4:1 missing-final-newline" "$(line_positions)"
}
stale "suppress far from the end" '; mallet:suppress missing-final-newline\n(list 1)\n\n(list 2)'
stale "region closed before the last line" '; mallet:disable missing-final-newline\n(list 1)\n; mallet:enable missing-final-newline\n(list 2)'
stale "declaim region closed before the last line" '(declaim (mallet:disable :missing-final-newline))\n(list 1)\n(declaim (mallet:enable :missing-final-newline))\n(list 2)'

printf '(list 1)\n' >unreadable.lisp
printf '\300\200' >>unreadable.lisp
run 2 --format line unreadable.lisp
expect "read error position" "1:1 file-read-error" "$(line_positions)"
printf '(eval nil)\n' >readable.lisp
for flags in '--fail-on error' '--fail-on info' '--fix' '--fix-dry-run'; do
    run 2 $flags unreadable.lisp
    run 2 $flags unreadable.lisp readable.lisp
done
awk 'BEGIN { for (i=0; i<2000; ++i) printf "("; for (i=0; i<2000; ++i) printf ")"; print "" }' >deep.lisp
run 1 --none --enable stale-suppression --format line deep.lisp
line_positions | grep -q '^1:[1-9][0-9]* parse-error$' || fail "depth error column"

# JSON strings survive a parser.
mkdir json
name=$(printf 'a\tb\001c\nd"e\\f*g?h[i]\303\251')
printf '(defun f (|x\ty\001z\bw\fv\ru\\"t\\\\s\303\251\360\237\230\200|) 1)\n' >"json/$name.lisp"
run 1 --none --enable unused-variables --format json json
NAME="$name" python3 -I -c 'import json,os,sys
report, = json.load(sys.stdin)
expected_file = "json/" + os.environ["NAME"] + ".lisp"
assert report["file"] == expected_file, repr(report["file"])
message = report["violations"][0]["message"]
expected = "x\ty\x01z\bw\fv\ru\"t\\s\u00e9\U0001f600"
assert expected in message, repr(message)' <out || fail "json strings"

[ "$failed" -eq 0 ] && echo "PASS: CLI output tests"
exit "$failed"
