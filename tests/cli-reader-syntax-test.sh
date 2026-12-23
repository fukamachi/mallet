#!/bin/bash
# (:reader-syntax ID) applies a bundled syntax from the start of the files it covers.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir .git

PY='(:reader-syntax :pythonic-string)'
CC='(:reader-syntax :curry-compose)'
Q='"""'

fail() {
    echo "FAIL: $1"
    head -n 40 .mallet.lisp f.lisp out err 2>/dev/null || true
    exit 1
}

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    "$CLI" --no-color "$@" >out 2>err || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected"
}

config() { printf '(:mallet-config %s)\n' "$*" >.mallet.lisp; }
source_file() { printf '%s\n' "$@" >f.lisp; }
quiet() { ! grep -q 'error\|warning\|did not check' out err || fail "$1"; }

# AC1: lint and --fix read the file from its start as after in-readtable.
ONLY='--none --enable trailing-whitespace --enable unused-imported-symbols'
source_file '(defpackage #:p (:use #:cl) (:import-from #:q #:a #:unused))' '(in-package #:p)' \
    "(defun g () ${Q}Say \"hi\" ( ,${Q} {a [a]})   " '(in-readtable :standard)' \
    "(defun h () ${Q}a \" (${Q} {a «a»})"
cp f.lisp before
for directives in "$PY $CC" "$CC $PY"; do
    config "$directives"
    cp before f.lisp
    run 1 $ONLY --verbose --format line f.lisp
    ! grep -q 'error:\|did not check' out err || fail "lint: $directives"
    grep -q "'unused'" out && ! grep -q "'a'" out || fail "lint uses: $directives"
    run 0 $ONLY --fix-dry-run f.lisp
    cmp -s f.lisp before || fail "--fix-dry-run wrote"
    run 0 $ONLY --fix f.lisp
    grep -q '#:a *))$' f.lisp && ! grep -q 'unused\| $' f.lisp || fail "--fix: $directives"
done
# Each ID alone.
config "$PY"
source_file "(defun g () ${Q}a \" ( ${Q} 1)"
run 0 --none --enable stale-suppression --verbose f.lisp
quiet "$PY alone"
config "$CC"
source_file '(f {g a})' '(f [a] «b» ‹c›)'
run 0 --none --enable stale-suppression --verbose f.lisp
quiet "$CC alone"
# Without the directive nothing changes.
rm .mallet.lisp
source_file '(f {a)' '(g ])'
run 0 --none --enable stale-suppression --verbose f.lisp
quiet "brackets without the directive"
source_file "(defun g () ${Q}a \" ( ${Q} 1)"
run 0 --none --enable stale-suppression --verbose --format line f.lisp
grep -q 'did not check' err || fail "pythonic read without the directive"

# AC2: top level covers every file; :for-paths adds to it, first match only.
mkdir -p sub/inner other
for f in f.lisp sub/f.lisp sub/inner/f.lisp other/f.lisp; do
    printf '%s\n' "(defun g () ${Q}a \" ( ${Q} 1)" '(f {a ] )' >"$f"
done
# read_as FILE PYTHONIC-CURRY [ARGS...]
read_as() {
    local file=$1 expected=$2 py=n cc=n
    shift 2
    printf '%s\n' "(defun g () ${Q}a \" ( ${Q} (let ((u 1)) 2))" >"$file"
    "$CLI" --no-color --none --enable unused-variables --format line "$@" "$file" >out 2>err \
        || grep -q "'u'" out || fail "$file $*: lint failed"
    grep -q "'u'" out && py=y
    printf '%s\n' '(let ((u 1)) (f [u]))' >"$file"
    "$CLI" --no-color --none --enable unused-variables --format line "$@" "$file" >out 2>err \
        || grep -q "'u'" out || fail "$file $*: lint failed"
    grep -q "'u'" out || cc=y
    [ "$py$cc" = "$expected" ] || fail "$file $*: read as $py$cc, expected $expected"
}
config "$PY (:for-paths (\"sub\") $CC) (:for-paths (\"sub/inner/*.lisp\" \"other\") (:disable :no-tabs))"
read_as f.lisp yn
read_as sub/f.lisp yy
read_as sub/inner/f.lisp yy
read_as other/f.lisp yn
config "(:for-paths (\"sub/inner/*.lisp\") (:disable :no-tabs)) (:for-paths (\"sub\") $PY $CC)"
read_as f.lisp nn
read_as sub/f.lisp yy
read_as sub/inner/f.lisp nn
config "$PY $CC"
source_file "(defun g () ${Q}a \" ( ${Q} (let ((u 1)) (f [u])))"
run 0 --preset default --verbose f.lisp
quiet "--preset"
cp .mallet.lisp given.lisp
rm .mallet.lisp
read_as f.lisp yy --config "$work/given.lisp"
read_as f.lisp nn
rm -r sub other given.lisp

# AC3: another file's package definitions are read with that file's syntax.
mkdir lib
printf '%s\n' '(defpackage #:lib' "  (:documentation ${Q}Say \" and ( , here.${Q})" \
    '  (:use #:cl #:rove)' '  (:export #:foo))' >lib/package.lisp
source_file '(in-package #:lib)' '(defun foo () 1)' '(f a::b)'
config "(:for-paths (\"lib\") $PY)"
for mode in '--format line' '--fix'; do
    run 0 --none --enable missing-docstring --enable double-colon-access $mode f.lisp
    grep -q 'foo' out || fail "export not found ($mode)"
    ! grep -q '::' out || fail "test package not found ($mode)"
done
rm -r lib

# What a guarded package form leaves unchecked is found with the file's syntax, also after --fix.
config "$PY"
source_file '(defpackage :p (:use)) #+sbcl (in-package :p)' \
    "(defun f (x) ${Q}a \" (${Q} (eval x) (if x 1))"
for mode in --verbose '--fix --verbose'; do
    run 0 --none --enable no-eval --enable missing-else $mode f.lisp
    grep -q 'f.lisp:2:1: Mallet did not check this code' err || fail "unchecked form not listed ($mode)"
done

# AC4: config errors.
for bad in '(:reader-syntax :other)' '(:reader-syntax)' '(:reader-syntax "pythonic-string")' \
    '(:reader-syntax :pythonic-string :curry-compose)' '(:for-paths ("x") (:reader-syntax :other))'; do
    config "$bad"
    run 3 f.lisp
    grep -q ':pythonic-string' err && grep -q ':curry-compose' err || fail "IDs not listed for $bad"
done
printf '(:mallet-preset :x %s)\n' "$PY" >.mallet.lisp
run 3 f.lisp
grep -q 'top level' err && grep -q ':for-paths' err || fail "preset message"

# AC5: a name next to a bracket in another file keeps the import and the nickname.
touch qlfile
config ""
keeps() {
    source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:a #:unused)' \
        '  (:local-nicknames (#:n #:q)))' '(in-package #:p)' '(defun marker () nil)'
    printf '%s\n' '(in-package #:p)' "$1" >g.lisp
    cp f.lisp before
    local options='--none --enable unused-imported-symbols --enable unused-local-nicknames'
    run 1 $options --fix-dry-run f.lisp g.lisp
    cmp -s f.lisp before || fail "--fix-dry-run wrote"
    run 1 $options --fix f.lisp g.lisp
    ! grep -q 'unused' f.lisp || fail "unused import kept with $1"
    grep -q "$2" f.lisp || fail "--fix deleted $2 used by $1"
    grep -q 'cannot be auto-fixed' out || fail "not shown as not fixed: $1"
}
for use in '(f {\A 1)' '(f {\A 1})' '[x \a]' '«\A»' '‹x \A›' '(f \A} 1)' '{a}' '; {\A' '"[\A"' '(f {|A| 1)' '{q:\A}'; do
    keeps "$use" '#:a'
done
for use in '{\N:x 1}' '[\n::x]' '(f {x \N}'; do
    keeps "$use" '(#:n #:q)'
done

# A name between bars may hold whitespace and an escaped bar; it is read whole from either side.
for name in '|b a\|c|' '|b a\\\|c|' '|\| a|'; do
    for use in "(f x $name})" "{$name x)"; do
        source_file '(defpackage #:p' '  (:use #:cl)' "  (:import-from #:q #:$name))" \
            '(in-package #:p)' '(defun marker () nil)'
        printf '%s\n' '(in-package #:p)' "$use" >g.lisp
        cp f.lisp before
        run 1 --none --enable unused-imported-symbols --fix f.lisp g.lisp
        cmp -s f.lisp before || fail "--fix deleted $name used by $use"
    done
done

echo "All reader-syntax tests passed."
