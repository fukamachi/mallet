#!/bin/bash
# Pythonic strings are read as one string after an in-readtable form that names them.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir .git

IN='(in-readtable :pythonic-string-syntax)'

fail() {
    echo "FAIL: $1"
    cat f.lisp out err 2>/dev/null || true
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
    printf '%s\n' "$@" >f.lisp
}

# listed SOURCE-LINE... : the places --verbose lists, as "LINE:COLUMN ...".
listed() {
    run "${STATUS:-0}" --none --enable stale-suppression --verbose --format line f.lisp
    sed -n 's/^.*f\.lisp:\([0-9]*:[0-9]*\): Mallet did not check this code$/\1/p' err | tr '\n' ' '
}

# clean LINE... : read completely, with no parse-error.
clean() {
    source_file "$@"
    [ "$(listed)" = "" ] || fail "expected everything to be read"
    ! grep -q 'error' out || fail "expected no parse-error"
}

# broken LINE:COLUMN LINE...
broken() {
    local at=$1
    shift
    source_file "$@"
    run 1 --none --enable stale-suppression --format line f.lisp
    grep -q "f.lisp:$at: error:" out || fail "expected a parse-error at $at"
    [ "$(grep -c 'error:' out)" -eq 1 ] || fail "expected one parse-error"
}

# One string holding quotes and parentheses, in every spelling of the form.
for form in "$IN" \
    '(named-readtables:in-readtable :pythonic-string-syntax)' \
    "(in-readtable pythonic-string:pythonic-string-syntax)" \
    '(IN-READTABLE "Pythonic-String-Syntax")' \
    '(named-readtables::in-readtable #:PYTHONIC-STRING-SYNTAX)'; do
    clean "$form" '(f """Say "hi)" ( ; #| to it.""")'
done
clean "$IN" '(f """""")" ( """""")'
clean "$IN" '(f """" a """ ) """")'
clean "$IN" '(f """a\""" "b" "")'
clean "$IN" '(f "a""""b)""")'

# Without the form, before it, or after another readtable, the quotes are read as before.
for lines in '(f """a "b)" c""")' \
    "(f \"\"\"a \"b)\" c\"\"\")|$IN" \
    "$IN|(in-readtable :standard)|(f \"\"\"a \"b)\" c\"\"\")" \
    "(progn $IN)|(f \"\"\"a \"b)\" c\"\"\")" \
    "(in-readtable :other)|(f \"\"\"a \"b)\" c\"\"\")"; do
    IFS='|' read -r -a parts <<<"$lines"
    source_file "${parts[@]}"
    [ -n "$(listed)" ] || fail "expected the quotes to stay unknown syntax"
done

# The docstring rules see it.
source_file "$IN" '(defun f () """Doc "x" (.""" 1)' '(defun g () 1)'
run 0 --none --enable missing-docstring:exported-only=false --format line f.lisp
[ "$(grep -c 'missing' out)" -eq 1 ] && grep -q 'f.lisp:3:' out || fail "docstring rules"

# Parse errors outside the strings.
broken 2:1 "$IN" '(a """x)"""'
broken 2:13 "$IN" '(a """(""") )'
broken 2:1 "$IN" '(a """x""" "y'
# Another sign before the broken place still counts.
STATUS=0
source_file "$IN" '#{a}' '(a """x"""'
run 0 --none --enable stale-suppression --format line f.lisp
# Three quotes in a comment or before the form are still a sign.
source_file '; """' "$IN" '(a """x"""'
run 1 --none --enable stale-suppression --format line f.lisp
source_file '(f """a""")' "$IN" '(a """x"""'
run 0 --none --enable stale-suppression --format line f.lisp

# --fix fixes violations in and after the strings and changes nothing else.
printf '%s\n' "$IN" '(defun f ()  ' '  """A "doc" ( ' '  trailing inside  ' '  """  ' '  1)   ' >f.lisp
printf '%s\n' "$IN" '(defun f ()' '  """A "doc" ( ' '  trailing inside  ' '  """' '  1)' >expected
cp f.lisp before
run 1 --none --enable trailing-whitespace --fix-dry-run f.lisp
cmp -s f.lisp before || fail "--fix-dry-run wrote"
run 1 --none --enable trailing-whitespace --fix f.lisp
# Whitespace inside a multi-line string is kept, as in an ordinary string.
cmp -s f.lisp expected || fail "--fix result"
run 0 --none --enable stale-suppression --verbose --format line f.lisp
! grep -q 'error\|did not check' out err || fail "the fixed file has a new problem"

# An import that only a pythonic string names is reported and left.
source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:foo))' '(in-package #:p)' \
    "$IN" '(defun f () """Calls "foo" (.""" 1)'
cp f.lisp before
run 1 --none --enable unused-imported-symbols --format line f.lisp
grep -q "'foo' from q is unused" out || fail "the import is not reported"
for mode in --fix --fix-dry-run; do
    run 1 --none --enable unused-imported-symbols "$mode" f.lisp
    cmp -s f.lisp before || fail "$mode removed the import"
    grep -q "'foo' from q is unused" out || fail "$mode does not show it as not fixed"
done

# An import nothing names is removed from a file with such strings.
source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:foo #:bar))' '(in-package #:p)' \
    "$IN" '(defun f () """Says "hi" (.""" (bar))'
run 0 --none --enable unused-imported-symbols --fix f.lisp
! grep -q 'foo' f.lisp && grep -q '(bar))' f.lisp || fail "--fix did not remove the unused import"

# A local nickname that only a string names.
source_file '(defpackage #:p' '  (:use #:cl)' '  (:local-nicknames (#:br #:q)))' '(in-package #:p)' \
    "$IN" '(defun f () """Calls br:x "(.""" 1)'
cp f.lisp before
run 1 --none --enable unused-local-nicknames --format line f.lisp
grep -q 'br' out || fail "the nickname is not reported"
run 1 --none --enable unused-local-nicknames --fix f.lisp
cmp -s f.lisp before || fail "--fix removed the nickname"

# A string that is never closed: no parse-error, listed by --verbose, not fixed.
# unclosed LINE:COLUMN LINE...
unclosed() {
    local at=$1
    shift
    source_file "$@"
    run 0 --none --enable stale-suppression --format line f.lisp
    ! grep -q 'error\|did not check' out err || fail "unclosed: reported by default"
    listed | grep -q "$at " || fail "unclosed: $at not listed"
    printf '(b)  \n' >>f.lisp
    cp f.lisp before
    run 1 --enable trailing-whitespace --fix f.lisp
    cmp -s f.lisp before || fail "unclosed: --fix changed the file"
}
unclosed 2:4 "$IN" '(f """abc") (g)'
unclosed 2:4 "$IN" '(f """abc)'
unclosed 2:4 "$IN" '(f """"abc""")'
unclosed 3:4 "$IN" '(f """a""")' '(g """abc)'

echo "All pythonic string tests passed."
