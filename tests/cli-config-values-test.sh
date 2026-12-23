#!/bin/bash
# Configuration mistakes and conflicting preset flags are rejected.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
source "$PROJECT_DIR/tests/cli-test-command.sh"
CLI=$(resolve_test_cli "${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}")
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir .git sub
printf '(eval nil)\n' >a.lisp
printf '(eval nil)\n' >sub/b.lisp

failures=0
fail() {
    echo "FAIL: $1"
    cat out err 2>/dev/null | head -5
    failures=$((failures + 1))
}

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    "$CLI" "$@" >out 2>err || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected ($(cat .mallet.lisp 2>/dev/null))"
}

# rejects CONFIG TEXT...: the config exits 3 and the message contains each TEXT.
rejects() {
    printf '%s\n' "$1" >.mallet.lisp
    shift
    run 3 a.lisp
    local text
    for text in "$@"; do
        grep -Fq -- "$text" err || fail "$(cat .mallet.lisp): message lacks '$text'"
    done
    rm .mallet.lisp
}

three=':error, :warning or :info'
rejects '(:mallet-config (:enable :no-eval :severity :fatal))' ':FATAL' "$three"
rejects '(:mallet-config (:enable :no-eval :severity "info"))' '"info"' "$three"
rejects '(:mallet-config (:enable :no-eval :severity :info :severity :fatal))' ':FATAL' "$three"
rejects '(:mallet-config (:for-paths ("sub") (:enable :no-eval :severity nil)))' 'NIL' "$three"
rejects '(:mallet-preset :unused (:enable :no-eval :severity :fatal)) (:mallet-config)' ':FATAL' "$three"
rejects '(:mallet-config (:set-severity :style "info"))' '"info"' "$three"
rejects '(:mallet-config (:for-paths ("sub") (:set-severity :style :fatal)))' ':FATAL' "$three"
rejects '(:mallet-config (:enable :no-eval :bogus 1))' ':BOGUS'
rejects '(:mallet-preset :unused (:enable :no-eval :bogus 1)) (:mallet-config)' ':BOGUS' ':mallet-preset :UNUSED' 'remove'
rejects '(:mallet-preset :unused (:enable :no-such-rule)) (:mallet-config)' ':mallet-preset :UNUSED' 'remove'
rejects '(:mallet-config (:set-severity . 1))' 'Failed to parse config file'
rejects '(:mallet-config (:ignore "a" . 1))' 'Failed to parse config file'

rejects '(:mallet-config (:disable :no-such-rule))' ':NO-SUCH-RULE' '--list-rules'
rejects '(:mallet-config (:disable "no-eval"))' '(:disable :no-eval)'
rejects '(:mallet-config (:disable :all))' '(:extends :none)'
rejects '(:mallet-config (:for-paths ("sub") (:disable :no-such-rule)))' ':NO-SUCH-RULE' '--list-rules'
rejects '(:mallet-preset :unused (:disable :no-such-rule)) (:mallet-config)' ':NO-SUCH-RULE'
rejects '(:mallet-config (:disable :no-eval :no-tabs))' '(:disable :no-eval) (:disable :no-tabs)'
rejects '(:mallet-config (:disable :no-eval :max 1))' '(:disable :no-eval)'
rejects '(:mallet-config (:disable))' '(:disable :rule-name)'
rejects '(:mallet-config (:for-paths ("sub") (:disable)))' '(:disable :rule-name)'
rejects '(:mallet-preset :unused (:disable)) (:mallet-config)' '(:disable :rule-name)'
rejects '(:mallet-config (:for-paths ("sub") (:ignore "x")))' 'move (:ignore' ':mallet-config'
rejects '(:mallet-config (:for-paths ("sub") (:extends :strict)))' 'move (:extends' ':mallet-config'
rejects '(:mallet-config (:for-paths ("sub") (:for-paths ("x"))))' ':enable, :disable or :set-severity'
rejects '(:mallet-config (:for-paths ("sub") (:enabel :no-eval)))' ':enable, :disable or :set-severity'
for directive in '(:ignore "x")' '(:for-paths ("x"))' '(:set-severity :style :info)' '(:enabel :no-eval)'; do
    rejects "(:mallet-preset :unused $directive) (:mallet-config)" ':extends, :enable or :disable'
done
rejects '(:mallet-config :disable)' 'as a list' '(:disable'
rejects '(:mallet-config ())' 'as a list'
rejects '(:mallet-config (:for-paths ("sub") "no-eval"))' 'as a list'
rejects '(:mallet-preset :unused :no-eval) (:mallet-config)' 'as a list'

# Deprecated aliases keep working.
printf '(:mallet-config (:disable :eval-usage))\n' >.mallet.lisp
run 0 a.lisp
rm .mallet.lisp

# Decimal and boolean option values on the command line.
printf '(defun f ()\n  ;; a\n  ;; b\n  ;; c\n  ;; d\n  ;; e\n  (list 1))\n' >ratio.lisp
for value in 0.3 .3; do
    run 0 --none --enable "comment-ratio:max=$value" --format line ratio.lisp
    grep -q '(max: 0.30' out || fail "comment-ratio:max=$value did not report"
done
run 0 --none --enable comment-ratio:max=0.9 --format line ratio.lisp
[ ! -s out ] || fail "comment-ratio:max=0.9 reported"
for value in true false t nil TRUE; do
    run 0 --none --enable "comment-ratio:include-docstrings=$value" ratio.lisp
    run 0 --none --enable "double-colon-access:include-tests=$value" ratio.lisp
done
run 3 --none --enable comment-ratio:max=0.3.1 ratio.lisp
run 3 --none --enable line-length:max=1.5 ratio.lisp
run 3 --none --enable "comment-ratio:max=$(printf '9%.0s' $(seq 400)).5" ratio.lisp
run 3 --none --enable no-eval:severity=fatal a.lisp
grep -Fq ':FATAL' err && grep -Fq "$three" err || fail "--enable severity=fatal message"

# Preset choices.
printf '(:mallet-preset :mine (:enable :no-eval))\n' >.mallet.lisp
for pair in '--strict --all' '--all --strict' '--strict --none' '--none --strict' \
            '--preset default --strict' '--all --preset default' '--preset mine --none' \
            '--preset default --preset strict'; do
    run 3 $pair a.lisp
    grep -q 'mutually exclusive' err || fail "$pair: wrong message"
done
for pair in '--strict --preset strict' '-a --all' '--preset none --none' '--preset mine --preset mine'; do
    status=0
    "$CLI" $pair a.lisp >out 2>err || status=$?
    [ "$status" -ne 3 ] || fail "$pair rejected"
done

# --none runs only what the command line enables, with what the config gives those rules.
cat >.mallet.lisp <<'CONFIG'
(:mallet-preset :base (:enable :no-tabs))
(:mallet-config
 (:extends :base)
 (:ignore "ignored.lisp")
 (:enable :trailing-whitespace)
 (:enable :line-length :max 5 :severity :error)
 (:enable :consecutive-blank-lines :max 0)
 (:set-severity :style :warning)
 (:for-paths ("sub")
   (:enable :line-length :max 7)
   (:disable :consecutive-blank-lines)))
CONFIG
printf '(list 1)  \n\n(list 23456)\n' >c.lisp
cp c.lisp sub/c.lisp
cp c.lisp ignored.lisp
reports() {
    sed -e "s|^$work/||" -e 's|^\([^:]*\):\([0-9]*\):[0-9]*: *\([a-z]*\):.*|\1:\2:\3|' out | tr '\n' ' '
}
for flags in "--none" "--preset none" "--config .mallet.lisp --none" "--config .mallet.lisp --preset none"; do
    run 0 $flags --format line c.lisp sub/c.lisp ignored.lisp
    [ ! -s out ] || fail "$flags alone reported"
    # Options and severity from the config, per path.
    run 1 $flags --enable line-length --format line c.lisp ignored.lisp
    [ "$(reports)" = 'c.lisp:1:error c.lisp:3:error ' ] || fail "$flags line-length: $(reports)"
    # The :for-paths enable states no severity, so the rule keeps that of :mallet-config there.
    run 1 $flags --enable line-length --format line sub/c.lisp
    [ "$(reports)" = 'sub/c.lisp:1:error sub/c.lisp:3:error ' ] || fail "$flags sub line-length: $(reports)"
done
grep -q 'length of 7' out || fail "for-paths option lost"
# The command line states its own options and severity.
run 0 --none --enable line-length:severity=info --format line c.lisp
grep -q 'length of 5' out && [ "$(reports)" = 'c.lisp:1:info c.lisp:3:info ' ] || fail "stated severity: $(reports)"
run 1 --none --enable line-length:max=9 --format line c.lisp
[ "$(reports)" = 'c.lisp:1:error c.lisp:3:error ' ] && grep -q 'length of 9' out || fail "stated option: $(reports)"
# A rule disabled for a path keeps the options the config enables it with.
run 0 --none --enable consecutive-blank-lines --format line c.lisp sub/c.lisp
[ "$(grep -c 'More than 0' out)" -eq 2 ] || fail "consecutive-blank-lines options: $(reports)"
rm .mallet.lisp

# Enabling and disabling one rule at one level is rejected.
for body in '(:enable :no-eval) (:disable :no-eval)' '(:disable :no-eval) (:enable :no-eval :severity :info)' \
            '(:disable :eval-usage) (:enable :no-eval)'; do
    rejects "(:mallet-config $body)" 'no-eval' 'remove one of the two'
    rejects "(:mallet-config (:for-paths (\"sub\") $body))" 'no-eval' 'remove one of the two'
    rejects "(:mallet-preset :unused $body) (:mallet-config)" 'no-eval' 'remove one of the two'
done
for flags in '--enable no-eval --disable no-eval' '--disable eval-usage --enable no-eval:severity=info' \
             '--none --enable no-eval --disable no-eval' \
             '--enable no-eval --enable line-length --disable no-eval' \
             '--enable no-eval --disable no-eval --disable line-length' \
             '--enable line-length --enable no-eval --disable no-eval --disable trailing-whitespace'; do
    run 3 $flags a.lisp
    grep -Fq no-eval err && grep -Fq 'remove one of the two' err || fail "$flags: wrong message"
    printf '(:mallet-config)\n' >.mallet.lisp
    run 3 $flags a.lisp
    grep -Fq no-eval err && grep -Fq 'remove one of the two' err || fail "$flags with a config: wrong message"
    rm .mallet.lisp
done
# Different levels do not conflict.
printf '(:mallet-preset :base (:enable :no-eval))\n(:mallet-config (:extends :base) (:disable :no-eval)\n (:for-paths ("sub") (:enable :no-eval)))\n' >.mallet.lisp
run 0 a.lisp
run 1 sub/b.lisp
run 1 --enable no-eval a.lisp
run 0 --disable no-eval sub/b.lisp
rm .mallet.lisp

# --init writes a config the next run accepts, with an unreadable file present.
printf '\377\376' >unreadable.lisp
run 0 --init .
! grep -q 'file-read-error' .mallet.lisp || fail "--init disabled file-read-error"
run 0 a.lisp
rm .mallet.lisp unreadable.lisp

[ "$failures" -eq 0 ] || { echo "$failures failures"; exit 1; }
echo "All config value tests passed."
