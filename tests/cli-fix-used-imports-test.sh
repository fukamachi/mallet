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
    mkdir "$work/$1/.git"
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

# A marker below the repository root does not narrow the search for other uses.
project nested '(:import-from #:q #:foo)' '(defun marker () nil)'
mkdir "$work/nested/src" "$work/nested/other"
mv "$work/nested/main.lisp" "$work/nested/src/main.lisp"
printf '(:mallet-config (:extends :none))\n' >"$work/nested/src/.mallet.lisp"
printf '(in-package #:p)\n(foo 1)\n' >"$work/nested/other/use.lisp"
(cd "$work/nested" && "$mallet" --no-color --none --enable unused-imported-symbols \
    --fix src/main.lisp >"$work/out" 2>&1) || [ $? -eq 1 ]
cmp "$work/main.orig" "$work/nested/src/main.lisp" || { echo "nested: deleted a used name"; exit 1; }

# A script file that Mallet lints is a use too.
project script '(:import-from #:q #:foo)' '(defun marker () nil)'
rmdir "$work/script/.git"
touch "$work/script/qlfile"
printf '(in-package #:p)\n(foo 1)\n' >"$work/script/use.ct"
(cd "$work/script" && "$mallet" --no-color --none --enable unused-imported-symbols \
    --fix main.lisp >"$work/out" 2>&1) || [ $? -eq 1 ]
cmp "$work/main.orig" "$work/script/main.lisp" || { echo "script: deleted a used name"; exit 1; }

# With no repository, a qlfile below the .asd does not narrow the search either.
project asd '(:import-from #:q #:foo)' '(defun marker () nil)'
rmdir "$work/asd/.git"
mkdir "$work/asd/sub" "$work/asd/other"
touch "$work/asd/app.asd" "$work/asd/sub/qlfile"
mv "$work/asd/main.lisp" "$work/asd/sub/main.lisp"
printf '(in-package #:p)\n(foo 1)\n' >"$work/asd/other/use.lisp"
(cd "$work/asd" && "$mallet" --no-color --none --enable unused-imported-symbols \
    --fix sub/main.lisp >"$work/out" 2>&1) || [ $? -eq 1 ]
cmp "$work/main.orig" "$work/asd/sub/main.lisp" || { echo "asd: deleted a used name"; exit 1; }

# Nothing else names these: they are deleted, in all four spellings.
project unused '(:local-nicknames (:n1 #:q) (n2 #:q) (#:n3 #:q) ("n4" #:q))
  (:import-from #:q :i1 i2 #:i3 "i4" #:q)' '(defun marker () nil)'
run_fix unused
if grep -E 'n[1-4]|i[1-4]|import-from' "$work/unused/main.lisp"; then
    echo "unused: entries were not deleted"; exit 1
fi
echo "PASS: --fix used imports"
