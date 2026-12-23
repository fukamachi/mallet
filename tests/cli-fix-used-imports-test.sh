#!/bin/sh
# --fix keeps an import or nickname whose name occurs anywhere else in the project.
set -eu
cd "$(dirname "$0")/.."
mallet="${MALLET_TEST_CORE:-$(pwd -P)/bin/mallet}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

run_fix() {
    (cd "$work/$1" && "$mallet" --no-color --none --enable unused-imported-symbols \
        --enable unused-local-nicknames --fix . >"$work/out" 2>&1) || [ $? -eq 1 ]
}

project() {
    mkdir "$work/$1"
    touch "$work/$1/qlfile"
    printf '(defpackage #:p\n  (:use #:cl)\n  %s)\n(in-package #:p)\n%s\n' "$2" "$3" >"$work/$1/main.lisp"
    command cp "$work/$1/main.lisp" "$work/main.orig"
}

kept() {
    run_fix "$1"
    cmp "$work/main.orig" "$work/$1/main.lisp" || { echo "$1: deleted a used name"; exit 1; }
}

project bracket '(:import-from #:q #:foo #:bar)' \
    "(defun f (x) (mapcar [#'identity foo] (mapcar {bar 1} x)))"
kept bracket

for use in '[foo 1]' '{foo 1}' '<foo>' '$foo' '!foo'; do
    project "other-$$-${#use}-$(printf '%s' "$use" | od -An -tx1 | tr -d ' \n')" \
        '(:import-from #:q #:foo)' '(defun marker () nil)'
    name=$(ls -t "$work" | grep '^other-' | head -1)
    printf '(in-package #:p)\n(list %s)\n' "$use" >"$work/$name/use.lisp"
    kept "$name"
done

project nickname '(:local-nicknames (#:br #:q))' '(defun marker () nil)'
printf '(in-package #:p)\n(list {br 1})\n' >"$work/nickname/use.lisp"
kept nickname

# A comment is not a use for the report, but --fix keeps the entry and says so.
project comment '(:import-from #:q #:foo)' '(defun marker () nil) ;; see [foo]'
kept comment
grep -iF "Imported symbol 'foo' from q is unused" "$work/out" >/dev/null
grep -F 'No auto-fixable violations found.' "$work/out" >/dev/null

# A name beside a sign in unread code keeps the entry, in a file of the run or outside it.
n=0
for use in '#$ (f ^foo @br)' '(f #$x ^Foo br:x)' '(f ^foo @br' '(f ^foo @br))'; do
    for target in . main.lisp; do
        n=$((n + 1))
        project "unread$n" '(:local-nicknames (#:br #:q)) (:import-from #:q #:foo)' '(defun marker () nil)'
        printf '%s\n' "$use" >"$work/unread$n/use.lisp"
        (cd "$work/unread$n" && "$mallet" --no-color --none --enable unused-imported-symbols \
            --enable unused-local-nicknames --fix "$target" >"$work/out" 2>&1) || [ $? -eq 1 ]
        cmp "$work/main.orig" "$work/unread$n/main.lisp" || { echo "$use: deleted"; exit 1; }
    done
done
# A letter or digit beside the name, or a file that reads whole, keeps nothing.
for use in '#$ (f ^xfoo foo2)' '(f ^foo)'; do
    n=$((n + 1))
    project "unread$n" '(:import-from #:q #:foo)' '(defun marker () nil)'
    printf '%s\n' "$use" >"$work/unread$n/use.lisp"
    run_fix "unread$n"
    ! grep -q foo "$work/unread$n/main.lisp" || { echo "$use: kept"; exit 1; }
done

# Nothing else names these: they are deleted, in all four spellings.
project unused '(:local-nicknames (:n1 #:q) (n2 #:q) (#:n3 #:q) ("n4" #:q))
  (:import-from #:q :i1 i2 #:i3 "i4" #:q)' '(defun marker () nil)'
run_fix unused
if grep -E 'n[1-4]|i[1-4]|import-from' "$work/unused/main.lisp"; then
    echo "unused: entries were not deleted"; exit 1
fi
echo "PASS: --fix used imports"
