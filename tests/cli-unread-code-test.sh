#!/bin/bash
# A broken file fails; code Mallet cannot read is silent unless --verbose is given.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir .git

fail() {
    echo "FAIL: $1"
    cat out err 2>/dev/null || true
    exit 1
}

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    "$CLI" --no-color "$@" >out 2>err || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected"
}

source_file() {
    printf '%s' "$1" >f.lisp
}

# broken LINE:COLUMN SOURCE
broken() {
    source_file "$2"
    run 1 --none --enable stale-suppression --format line f.lisp
    [ "$(grep -c 'parse-error\|error:' out)" -eq 1 ] || fail "$2: expected one parse error"
    grep -q "f.lisp:$1: error:" out || fail "$2: expected the parse error at $1"
    run 1 --none --enable stale-suppression f.lisp
    grep -q 'parse-error' out || fail "$2: no parse-error in text output"
    run 1 --none --enable stale-suppression --format json f.lisp
    grep -q '"parse-error"' out || fail "$2: no parse-error in JSON output"
}

broken 1:1 '(a'
broken 2:1 $'(ok)\n(defun f (x)\n  (list x)\n'
broken 3:3 $'; c\n\n  (a'
broken 1:1 '#(1'
broken 1:1 '(a "b'
broken 1:1 '|ab'
broken 1:1 'a\'
broken 1:1 "'"
broken 1:1 '`(a ,'
broken 1:1 '#+x'
broken 1:1 '#+x (a'
broken 1:1 '#+'
broken 1:1 '#.'
broken 1:1 '#'
broken 1:1 '#x'
broken 1:4 '(a #+x)'
broken 1:4 '(a #-x)'
broken 1:1 '#| c'
broken 2:4 $'(a\n   #| c'
broken 1:5 '(a) )'
# The sign of unknown syntax comes after the broken place.
broken 1:1 $')\n#{a}'
broken 1:4 $'(a #+x)\n"""x"""'
# Three double quotes inside a comment are no sign.
broken 2:1 $'; """\n(a'
broken 2:1 $'#| """ |#\n(a'

# unread SOURCE LINE:COLUMN...
unread() {
    source_file "$1"
    shift
    local format
    for format in text line json; do
        run 0 --none --enable stale-suppression --format "$format" f.lisp
        [ ! -s err ] || [ "$format" != text ] || fail "$(cat f.lisp): wrote to stderr"
        ! grep -q 'parse-error\|did not check' out err || fail "$(cat f.lisp): reported by default"
        cp out out.quiet
        run 0 --none --enable stale-suppression --verbose --format "$format" f.lisp
        cmp -s out out.quiet || fail "$(cat f.lisp): --verbose changed stdout"
        local places
        places=$(sed -n 's/^.*f\.lisp:\([0-9]*:[0-9]*\): Mallet did not check this code$/\1/p' err | tr '\n' ' ')
        [ "$places" = "$* " ] || [ "$places$*" = "" ] || fail "$(cat f.lisp): listed '$places', expected '$*'"
    done
}

unread '(defun f () #{a ( b})' 1:1 1:13
unread '#{a}' 1:1
unread $'(a ,b)\n(c)' 1:1
unread $'(a ,b)\n(c' 1:1 2:1
unread $'#<x>\n)' 1:1 2:1
unread $'#_"a"\n(a #+x)' 1:1 2:4
unread '(f """Say "hi)" to it.""")' 1:26
unread $'"""doc"""\n(a' 2:1
unread $'"""doc"""\n#| c' 2:1
unread $'#!/usr/bin/env sbcl\n(a)'
unread '#+(foo x) (a)'
unread '(progn #+(foo 7) (a) #-(foo 7) (b) #+#.(c) (d))'
unread '(a . #+(foo 7) b #+(foo 8) c)'
unread '#+(foo x) (a #+sbcl b:c:d)'
unread '(a)'
unread ''

# Other forms are still checked, and the exit code follows their violations.
source_file $'#<x>\n(if x 1)\n(list #_"a")\n'
run 1 --none --enable missing-else --format line f.lisp
grep -q 'f.lisp:2:1: warning' out || fail "the other forms are not checked"
run 1 --none --enable missing-else --format line --verbose f.lisp
[ "$(grep -c 'did not check' err)" -eq 2 ] || fail "--verbose should list two places"

# --fix leaves such files alone.
# kept STDERR-LINES SOURCE: the exit status is that of plain lint.
kept() {
    local mode status=0
    source_file "$2"
    "$CLI" f.lisp >/dev/null 2>&1 || status=$?
    for mode in --fix --fix-dry-run; do
        source_file "$2"
        cp f.lisp before
        run "$status" "$mode" f.lisp
        cmp -s f.lisp before || fail "$mode changed: $2"
        [ "$(grep -c . err || true)" -eq "$1" ] || fail "$mode $2: expected $1 stderr lines"
        ! grep -q 'did not check' err || fail "$mode $2: listed places without --verbose"
    done
}
kept 1 $'(a)  \n(b'
grep -q 'parse-error' out || fail "--fix did not list the parse error"
kept 1 $'(if x 1)  \n)\n'
kept 1 $'(a)  \n#{b}\n'
grep -q 'not fixed' err || fail "--fix did not say why"
kept 1 $'(defpackage #:p\n  (:use #:cl)\n  (:import-from #:q #:foo))\n(in-package #:p)\n#{b}\n'
grep -q "'foo' from q is unused" out || fail "--fix did not list the unused import"
kept 0 $'(a)\n#{b}\n'
kept 0 $'(if x 1)\n#<b>\n'
grep -q 'missing-else' out || fail "--fix did not list the violations"
run 1 --fix --verbose f.lisp
grep -q 'f.lisp:2:1: Mallet did not check' err || fail "--fix --verbose did not list the place"
awk 'BEGIN { for (i=0; i<200; ++i) printf "("; for (i=0; i<200; ++i) printf ")"; print "  " }' >f.lisp
run 1 --fix f.lisp
grep -q 'too deeply nested' out || fail "--fix did not list the depth error"

source_file $'#+(foo x) (a)  \n'
run 0 --fix f.lisp
[ "$(cat f.lisp)" = '#+(foo x) (a)' ] || fail "--fix should fix a file with only feature problems"

# What a feature expression Mallet cannot evaluate guards is checked, not unread.
source_file $'(progn #+(foo 7) (a) #-(foo 7) (b))  \n'
for mode in --verbose --fix; do
    run 1 --none --enable redundant-progn --enable trailing-whitespace "$mode" f.lisp
    grep -q 'redundant-progn' out || fail "$mode did not report the pair"
    ! grep -q 'did not check' err || fail "$mode listed a feature expression"
done
[ "$(cat f.lisp)" = '(progn #+(foo 7) (a) #-(foo 7) (b))' ] || fail "--fix should only trim the pair"

guarded_case() {
    source_file "$2"$'\n(defun f (x) (eval x) (if x 1))\n'
    run "$1" --none --enable no-eval --enable missing-else --format line f.lisp
    ! grep -q 'did not check' err || fail "$2: listed places without --verbose"
}
undecided() {
    guarded_case 0 "$2"
    ! grep -q 'no-eval\|missing-else' out || fail "$2: expected silence"
    local mode
    for mode in --verbose '--fix --verbose'; do
        run 0 --none --enable no-eval --enable missing-else $mode f.lisp
        grep -q "f.lisp:$1:1: Mallet did not check this code" err || fail "$2: $mode did not list line $1"
    done
}
for sign in + -; do
    other=-
    [ "$sign" = + ] || other=+
    for head in "(defpackage :p (:use :cl)) #${sign}sbcl (in-package :p)" \
                "(defpackage :p (:use :cl)) #${sign}sbcl (in-package :p) #${other}sbcl (in-package :p)" \
                "#${sign}sbcl (defpackage :p (:use :cl)) (in-package :p)" \
                "#${sign}sbcl (use-package :x)"; do
        guarded_case 1 "$head"
        [ "$(grep -c 'no-eval\|missing-else' out)" -eq 2 ] || fail "$head: expected both reports"
        run 1 --none --enable no-eval --enable missing-else --verbose f.lisp
        ! grep -q 'did not check' err || fail "$head: listed a place"
    done
    undecided 2 "(defpackage :p (:use)) #${sign}sbcl (in-package :p)"
    undecided 2 "(defpackage :p (:use :cl)) (defpackage :q (:use)) #${sign}sbcl (in-package :p) #${other}sbcl (in-package :q)"
    undecided 2 "#${sign}sbcl (defpackage :p (:use)) (in-package :p)"
    undecided 2 "(defpackage :p (:use)) (in-package :p) #${sign}sbcl (cl:use-package :cl)"
done
undecided 2 '(defpackage :p (:use #-foo :cl #+foo :bar)) (in-package :p)'

# --init
source_file $'#{a}\n(if x 1)\n'
run 0 --init f.lisp
grep -q 'missing-else' .mallet.lisp || fail "--init did not write the config"
rm .mallet.lisp
source_file '(a'
run 1 --init f.lisp
[ ! -e .mallet.lisp ] || fail "--init wrote a config for a broken file"

"$CLI" --help | grep -q -- '--verbose' || fail "--help does not list --verbose"

echo "All unread code tests passed."
