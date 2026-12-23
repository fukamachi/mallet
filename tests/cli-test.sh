#!/bin/bash
# The project read behind a one-file lint stays inside the root and within limits.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'chmod -R u+rwx "$work" 2>/dev/null; rm -rf "$work"' EXIT

fail() {
    echo "FAIL: $1"
    head -c 4000 "$work/out" "$work/err" 2>/dev/null || true
    exit 1
}

# resize BYTES FILE: a sparse file of that length (macOS has no truncate command).
resize() { dd if=/dev/null of="$2" bs=1 seek="$1" 2>/dev/null; }

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    # perl, as macOS has no timeout command.
    perl -e 'alarm shift; exec @ARGV' 120 "$CLI" --no-color "$@" >"$work/out" 2>"$work/err" || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected"
}

has() { grep -qF -- "$1" "$work/out" || fail "missing from the report: $1"; }
lacks() { if grep -qF -- "$1" "$work/out"; then fail "unexpected in the report: $1"; fi; }
limited() {
    [ "$(grep -c 'exceeded the limit of' "$work/err")" -eq 1 ] || fail "expected one limit line"
    grep -qF -- "$1" "$work/err" || fail "expected the limit: $1"
}
unlimited() { if grep -q 'exceeded the limit of' "$work/err"; then fail "unexpected limit line"; fi; }

docstring='--none --enable missing-docstring'
colon='--none --enable double-colon-access'

# A project with an unreadable directory, links to the parent, a loop of links
# and links that leave the root.
mkdir -p "$work/links/.git" "$work/links/src" "$work/links/private" "$work/outside"
cd "$work/links"
printf '(defpackage #:p (:use #:cl) (:export #:inside))\n' >src/package.lisp
printf '(defpackage #:p (:export #:far))\n' >"$work/outside/dir.lisp"
printf '(defpackage #:p (:export #:linked))\n' >"$work/outside.lisp"
printf '(in-package #:p)\n(defun inside () nil)\n(defun far () nil)\n(defun linked () nil)\n' >src/a.lisp
ln -s "$work/outside" away
ln -s "$work/outside.lisp" src/linked.lisp
ln -s .. src/up1
ln -s .. src/up2
ln -s loop-b loop-a
ln -s loop-a loop-b
# A name that is not UTF-8 is passed over. Some file systems refuse to make one.
touch "$(printf 'bad\376name.lisp')" 2>/dev/null || true
mkdir "$(printf 'd\376')" 2>/dev/null || true
chmod 000 private
for flags in "$docstring" -a; do
    # The findings here are all info, which does not fail the run.
    run 0 $flags src/a.lisp
    has 'inside'
    unlimited
    if [ "$flags" = "$docstring" ]; then
        lacks 'far'
        lacks 'linked'
    fi
done
chmod 700 private

# Directory names are literal, wildcard characters included.
mkdir -p "$work/names/.git" "$work/names/a*b" "$work/names/c[1]" "$work/names/q?" "$work/names/src*"
cd "$work/names"
printf '(defpackage #:p (:export #:star))\n' >'a*b/p.lisp'
printf '(defpackage #:p (:export #:bracket))\n' >'c[1]/p.lisp'
printf '(defpackage #:p (:export #:question))\n' >'q?/p.lisp'
printf '(in-package #:p)\n(defun star () nil)\n(defun bracket () nil)\n(defun question () nil)\n' >a.lisp
run 0 $docstring a.lisp
has 'star'
has 'bracket'
has 'question'
# Also for the linted file's directory when a limit is hit.
printf '(defpackage #:p (:export #:star))\n' >'src*/p.lisp'
printf '(in-package #:p)\n(defun star () nil)\n' >'src*/a.lisp'
resize 4194305 big.lisp
run 0 $docstring "$work/names/src*/a.lisp"
has 'star'
limited '4 MiB per file'

# Hidden files and folders are not indexed, and neither rg nor grep is run.
# Files named in .gitignore are read.
mkdir -p "$work/hidden/.git" "$work/hidden/.dir" "$work/hidden/node_modules" "$work/fake"
cd "$work/hidden"
printf 'ignored.lisp\n' >.gitignore
printf '(defpackage #:p (:export #:ignored))\n' >ignored.lisp
printf '(defpackage #:p (:export #:dotfile))\n' >.dotfile.lisp
printf '(defpackage #:p (:export #:dotdir))\n' >.dir/p.lisp
printf '(defpackage #:p (:export #:vendored))\n' >node_modules/p.lisp
printf '(in-package #:p)\n' >a.lisp
for name in ignored dotfile dotdir vendored; do printf '(defun %s () nil)\n' "$name" >>a.lisp; done
for tool in rg grep; do
    printf '#!/bin/sh\ntouch %s/ran\nexit 2\n' "$work/fake" >"$work/fake/$tool"
    chmod +x "$work/fake/$tool"
done
PATH="$work/fake:$PATH" run 0 $docstring a.lisp
has 'ignored'
lacks 'dotfile'
lacks 'dotdir'
lacks 'vendored'
# The listing behind --fix uses the same walk.
printf '(in-package #:p)  \n' >b.lisp
PATH="$work/fake:$PATH" run 0 --none --enable unused-local-nicknames --enable trailing-whitespace --fix b.lisp a.lisp .gitignore
[ ! -e "$work/fake/ran" ] || fail "rg or grep was run"
# Past a limit, a directory the whole read skips is still not indexed, and
# neither is a hidden file.
for dir in .dir node_modules; do cp a.lisp "$dir/a.lisp"; done
ln -s node_modules linked
resize 4194305 big.lisp
for dir in .dir node_modules linked; do
    run 0 $docstring "$dir/a.lisp"
    lacks 'dotdir'
    lacks 'vendored'
    limited '4 MiB per file'
done
run 0 $docstring a.lisp
lacks 'dotfile'
limited '4 MiB per file'

# Limits. src/a.lisp belongs to a package that only tests/ declares a test package.
project() {
    mkdir -p "$work/$1/.git" "$work/$1/src" "$work/$1/other"
    cd "$work/$1"
    printf '(defpackage #:t1 (:use #:cl #:rove))\n' >other/test-package.lisp
    printf '(defpackage #:p (:export #:far))\n' >other/exports.lisp
    printf '(defpackage #:p (:export #:near))\n' >src/package.lisp
    printf '(in-package #:t1)\n(foo::bar)\n' >src/a.lisp
    printf '(in-package #:p)\n(defun near () nil)\n(defun far () nil)\n' >src/b.lisp
}

# expect_limited LIMIT: only src/ is read, so double-colon-access is silent.
expect_limited() {
    run 0 $colon src/a.lisp
    lacks '::'
    limited "$1"
    run 0 $docstring src/b.lisp
    has 'near'
    lacks 'far'
    limited "$1"
}

project whole
run 0 $colon src/a.lisp
lacks '::'
unlimited
run 0 $docstring src/b.lisp
has 'near'
has 'far'
unlimited
# Without the framework the whole read does report.
printf '(defpackage #:t1 (:use #:cl))\n' >other/test-package.lisp
run 1 $colon src/a.lisp
has '::'

project file-size
resize 4194304 other/big.lisp
run 0 $colon src/a.lisp
unlimited
resize 4194305 other/big.lisp
expect_limited '4 MiB per file'
# Two files of one run share the root: one line.
run 0 $colon --enable missing-docstring src/a.lisp src/b.lisp
limited '4 MiB per file'
lacks '::'
# The size limits also hold for the linted file's directory.
printf '(defpackage #:p (:export #:huge))\n' >src/huge.lisp
resize 4194305 src/huge.lisp
printf '(defun huge () nil)\n' >>src/b.lisp
run 0 $docstring src/b.lisp
has 'near'
lacks 'huge'
# The line does not change the status of a --fix run either.
printf '(in-package #:t1)\n(foo::bar)  \n' >src/a.lisp
run 0 $colon --enable trailing-whitespace --fix src/a.lisp
limited '4 MiB per file'

project total
for i in $(seq 17); do resize 4194304 "other/big$i.lisp"; done
expect_limited '64 MiB total source'

project entries
mkdir other/many
(cd other/many && seq 100000 | xargs touch)
expect_limited '100,000 directory entries'

echo "All project read tests passed."
