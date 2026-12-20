#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
root=$(pwd -P)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
old="$root/bin/mallet"
new="$root/scripts/core-cli.sh"

compare() {
    old_status=0
    new_status=0
    "$old" "$@" >"$work/old.out" 2>"$work/old.err" || old_status=$?
    "$new" "$@" >"$work/new.out" 2>"$work/new.err" || new_status=$?
    if [ "$old_status" -ne "$new_status" ]; then
        cat "$work/old.err" "$work/new.err" >&2
        echo "Different statuses ($old_status and $new_status) for $*" >&2
        return 1
    fi
    diff -u "$work/old.out" "$work/new.out"
    diff -u "$work/old.err" "$work/new.err"
}

test -x "$new"
for file in tests/fixtures/violations/parse-error-*.lisp; do
    command cp "$file" "$work/source.lisp"
    compare --no-color --format line "$work/source.lisp"
done
mkdir "$work/discovery"
printf '(eval nil)\n' > "$work/discovery/example.lisp"
for name in .qlot .bundle-libs .git .svn .hg node_modules _build .claude .cache .zig-cache; do
    mkdir "$work/discovery/$name"
    command cp "$work/discovery/example.lisp" "$work/discovery/$name/hidden.lisp"
done
command cp "$work/discovery/example.lisp" "$work/discovery/example.Lisp"
compare --no-color --format line "$work/discovery"
compare --no-color --format line "$work/discovery/*.lisp"
compare --no-color --format line "$work/discovery/example.lisp" "$work/discovery/example.lisp"

printf '(in-package :cl-user)\n' > "$work/source.lisp"
for directives in \
    '(:enable :unknown-one) (:enable :unknown-two) (:enable :no-eval :category :style) (:enable :no-eval :severity :legacy)' \
    '(:enable :unknown-one)' \
    '(:enable :no-eval :category :style)' \
    '(:enable :no-eval :severity :legacy)'
do
    printf '(:mallet-config %s)\n' "$directives" > "$work/config.lisp"
    compare --no-color --config "$work/config.lisp" "$work/source.lisp"
done

printf '(eval nil)\n' > "$work/source.lisp"
for directives in \
    '(:enable :no-eval :category :style)' \
    '(:enable :no-eval :category :style) (:set-severity :style :error) (:set-severity :suspicious :info)' \
    '(:enable :no-eval :category :style :severity :warning) (:set-severity :style :error)' \
    '(:enable :no-eval :severity :legacy)'
do
    printf '(:mallet-config %s)\n' "$directives" > "$work/config.lisp"
    for format in text line json; do
        compare --no-color --format "$format" --config "$work/config.lisp" "$work/source.lisp"
    done
    compare --no-color --fail-on info --config "$work/config.lisp" "$work/source.lisp"
done

printf '(:mallet-config (:enable :no-eval :category :style) (:set-severity :style :info))\n' >"$work/config.lisp"
compare --no-color --format json --config "$work/config.lisp" --enable no-eval "$work/source.lisp"

printf '(defun example () t)   \n' > "$work/source.lisp"
command cp "$work/source.lisp" "$work/original.lisp"
for option in --fix --fix-dry-run --init --force --list-rules; do
    status=0
    (cd "$work" && "$new" "$option" source.lisp) >"$work/new.out" 2>"$work/new.err" || status=$?
    test "$status" -ne 0
    test ! -s "$work/new.out"
    grep -F -- "$option is not available yet" "$work/new.err"
    test ! -e "$work/.mallet.lisp"
    cmp "$work/source.lisp" "$work/original.lisp"
done

MALLET_TEST_CORE="$new" bash tests/cli-src-zero-violations-test.sh
