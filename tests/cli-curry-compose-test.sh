#!/bin/bash
# curry-compose brackets hold forms after an in-readtable form that names them.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir .git

IN='(in-readtable :curry-compose-reader-macros)'

fail() {
    echo "FAIL: $1"
    cat f.lisp g.lisp out err 2>/dev/null || true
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

# listed : the places --verbose lists, as "LINE:COLUMN ...".
listed() {
    run "${STATUS:-0}" --none --enable stale-suppression --verbose --format line f.lisp
    sed -n 's/^.*f\.lisp:\([0-9]*:[0-9]*\): Mallet did not check this code$/\1/p' err | tr '\n' ' '
}

# AC3: an import used only directly inside each pair stays; unused ones are removed.
for use in '{a 1}' '[a]' '«a g»' '‹a›' '{1 a 2}' '(g{a}h)' '{g a}' '‹cond (a 1)›'; do
    source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:a #:unused))' \
        '(in-package #:p)' "$IN" "(f $use)   " '(g{h 1})'
    cp f.lisp before
    run 0 --none --enable unused-imported-symbols --enable trailing-whitespace --fix-dry-run f.lisp
    cmp -s f.lisp before || fail "--fix-dry-run wrote"
    run 0 --none --enable unused-imported-symbols --enable trailing-whitespace --fix f.lisp
    printf '%s\n' '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:a))' \
        '(in-package #:p)' "$IN" "(f $use)" '(g{h 1})' >expected
    sed 's/ ))$/))/' f.lisp | cmp -s - expected || fail "--fix result for $use"
    run 0 --none --enable unused-imported-symbols --enable trailing-whitespace --verbose f.lisp
    ! grep -q 'error\|did not check' out err || fail "the fixed file has a new problem"
done

# The same in unread code, where an escaped name follows a bracket.
source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:a #:unused))' \
    '(in-package #:p)' "$IN" '(f {\a 1)'
run 1 --none --enable unused-imported-symbols --format line f.lisp
grep -q "'unused'" out && ! grep -q "'a'" out || fail "an import that unread code uses is reported"

# The same when the use is in another file of the package.
touch qlfile
for use in '{a 1}' '[a]' '«a»' '‹a›'; do
    source_file '(defpackage #:p' '  (:use #:cl)' '  (:import-from #:q #:a #:unused))' \
        '(in-package #:p)' '(defun marker () nil)'
    printf '%s\n' '(in-package #:p)' "$IN" "(f $use)" >g.lisp
    run 1 --none --enable unused-imported-symbols --fix .
    grep -q '#:a *))' f.lisp && ! grep -q unused f.lisp || fail "--fix with the use $use in g.lisp"
done
rm g.lisp qlfile

# A fix inside and after bracket forms.
source_file "$IN" '(f {g a  ' '   b})  ' '(f «g [a   ' '      ‹cond (x y)›]»)  '
printf '%s\n' "$IN" '(f {g a' '   b})' '(f «g [a' '      ‹cond (x y)›]»)' >expected
run 0 --none --enable trailing-whitespace --fix f.lisp
cmp -s f.lisp expected || fail "fix inside brackets"
run 0 --none --enable trailing-whitespace --verbose f.lisp
! grep -q 'error\|did not check' out err || fail "the fixed file has a new problem"

# AC4: unbalanced brackets are unread code, not a parse-error.
# unread LINE...
unread() {
    source_file "$IN" "$@"
    run 0 --none --enable stale-suppression --format line f.lisp
    ! grep -q 'error\|did not check' out err || fail "reported by default"
    [ -n "$(listed)" ] || fail "not listed"
    printf '(b)  \n' >>f.lisp
    cp f.lisp before
    run 1 --enable trailing-whitespace --fix f.lisp
    ! grep -q 'parse-error\| error:' out || fail "parse-error"
    cmp -s f.lisp before || fail "--fix changed the file"
}
for open_close in '{ ] }' '[ } ]' '« ] »' '‹ } ›'; do
    read -r open wrong close <<<"$open_close"
    unread "(f ${open}a 1)"
    unread "(f ${open}a 1)" '(g)'
    unread "${open}a"
    unread "(f ${open}foo 1))"
    unread "(f ${open}foo 1${wrong})"
    unread "(f foo 1${close})"
    unread "${close}"
    unread "  ${close}" '(g)'
    unread "(f ${close}))" '(g))'
    unread "(f #+nil ${close})"
    unread "#+nil ${close}"
done
unread '(defun f () (g {a)) (h))'
unread '{[a}]'
unread '(f {a) b)'

# A parenthesis problem where the brackets match stays a parse-error.
# broken LINE...
broken() {
    source_file "$IN" "$@"
    run 1 --none --enable stale-suppression --format line f.lisp
    grep -q 'error:' out || fail "expected a parse-error"
}
broken '(f {a 1}'
broken '(f {a 1}))'
broken '(f {a (b})'
broken '(f {a 1)})'
broken '{a (b}'
broken '(f [«a» (b])'
broken '(f "}" #\{ ; ]' '  |»| #| ‹ |#'
# Brackets in comments, strings and character literals do not count.
for quiet in '; {' '#| [ |#' '"«"' '#\‹' '|}|' '(f #\( "]")'; do
    source_file "$IN" "$quiet" '(f a))'
    run 1 --none --enable stale-suppression --format line f.lisp
    grep -q 'error:' out || fail "expected a parse-error after $quiet"
done

# Without the form a file is read as today.
source_file '(f {a)' '(g ])'
run 0 --none --enable stale-suppression --verbose --format line f.lisp
! grep -q 'error\|did not check' out err || fail "a file without the form changed"

echo "All curry-compose tests passed."
