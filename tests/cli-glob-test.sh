#!/bin/bash
# Quoted glob arguments are expanded by Mallet itself.
set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
CLI="${MALLET_TEST_CORE:-$PROJECT_DIR/bin/mallet}"
work=$(mktemp -d)
work=$(CDPATH= cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"

fail() {
    echo "FAIL: $1"
    cat out err 2>/dev/null || true
    exit 1
}

# run STATUS ARGS...
run() {
    local expected=$1 status=0
    shift
    "$CLI" "$@" >out 2>err || status=$?
    [ "$status" -eq "$expected" ] || fail "mallet $* exited $status, expected $expected"
}

# The files with a report, relative to the work directory, one per report.
reported() {
    sed -n -e "s|^$work/||" -e 's|^\([^:]*\):[0-9].*|\1|p' out | sort | tr '\n' ' '
}

# expect FILES PATTERN...
expect() {
    local files=$1
    shift
    run 1 --format line "$@"
    [ "$(reported)" = "$files" ] || fail "$*: reported '$(reported)', expected '$files'"
}

mkdir -p src/sub/deep src/.hidden src/node_modules src/sub/_build src/dir.lisp
for file in src/a.lisp src/b.asd src/sub/c.lisp src/sub/deep/d.lisp src/.dot.lisp \
            src/.hidden/h.lisp src/node_modules/n.lisp src/sub/_build/o.lisp \
            src/note.txt src/x.ct src/dir.lisp/e.lisp; do
    printf '(eval nil)\n' >"$file"
done

expect 'src/a.lisp src/dir.lisp/e.lisp ' 'src/*.lisp'
expect 'src/a.lisp ' 'src/?.lisp'
# A matched directory is linted as an argument, even one a directory walk would skip.
expect 'src/a.lisp src/b.asd src/dir.lisp/e.lisp src/node_modules/n.lisp src/sub/c.lisp src/sub/deep/d.lisp ' 'src/*'
expect 'src/a.lisp src/dir.lisp/e.lisp src/sub/c.lisp src/sub/deep/d.lisp ' 'src/**/*.lisp'
expect 'src/a.lisp src/b.asd src/dir.lisp/e.lisp src/sub/c.lisp src/sub/deep/d.lisp ' 'src/**/*'
expect 'src/a.lisp src/dir.lisp/e.lisp src/sub/c.lisp src/sub/deep/d.lisp ' "$work/**/*.lisp"
expect 'src/dir.lisp/e.lisp src/node_modules/n.lisp src/sub/c.lisp ' 'src/*/*.lisp'
expect 'src/.dot.lisp ' 'src/.*.lisp'
expect 'src/.hidden/h.lisp ' 'src/.h*/*.lisp'
expect 'src/node_modules/n.lisp ' 'src/**/node_modules/*.lisp'
expect 'src/a.lisp src/a.lisp ' 'src/a.*' src/a.lisp

# An existing name is read literally.
printf '(eval nil)\n' >'src/sub/q?.lisp'
printf '(eval nil)\n' >'src/sub/qz.lisp'
# SBCL namestrings escape the wildcard character in the report.
expect 'src/sub/q\?.lisp ' 'src/sub/q?.lisp'
rm 'src/sub/q?.lisp' src/sub/qz.lisp

for pattern in 'src/*.none' 'absent/*.lisp' 'src/**/absent*' 'src/a.lisp/*'; do
    for mode in '' --fix --fix-dry-run --init; do
        run 3 $mode "$pattern"
        grep -Fq "File not found: $pattern" err || fail "$mode $pattern: wrong message"
    done
done
[ ! -e .mallet.lisp ] || fail "--init wrote a config for a pattern that matches nothing"

# A match that is not a Lisp source is not linted.
run 0 'src/*.txt'
run 0 'src/*.ct'

printf '(list 1)  \n' >src/sub/deep/fix.lisp
run 0 --fix-dry-run 'src/**/fix.*'
grep -q 'Would fix 1 violation' out || fail "--fix-dry-run did not expand"
run 0 --fix 'src/**/fix.*'
grep -q 'Fixed 1 violation' out || fail "--fix did not expand"
[ "$(cat src/sub/deep/fix.lisp)" = '(list 1)' ] || fail "--fix left the file"

mkdir .git
run 0 --init 'src/**/*.lisp'
grep -Fq '(:disable :no-eval)' .mallet.lisp || fail "--init did not expand"
run 0 --init --force --preset none 'src/*.lisp'
grep -Fq '(:extends :none)' .mallet.lisp || fail "--init --preset none"

echo "All glob tests passed."
