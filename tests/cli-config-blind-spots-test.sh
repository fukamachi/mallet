#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
mallet="${MALLET_TEST_CORE:-$(pwd -P)/bin/mallet}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

run() {
    wanted=$1; shift; status=0
    (cd "$work/$dir" && timeout 60 "$mallet" --no-color "$@" >"$work/out" 2>&1) || status=$?
    [ $status -eq "$wanted" ] || { echo "$dir: $*: exit $status, wanted $wanted"; cat "$work/out"; exit 1; }
}
new() { dir=$1; mkdir -p "$work/$dir/.git"; }

new cycle
mkdir "$work/cycle/sub"
echo '(eval nil)' >"$work/cycle/input.lisp"
echo '(eval nil)' >"$work/cycle/sub/input.lisp"
ln -s . "$work/cycle/loop"
ln -s .. "$work/cycle/sub/up"
for arg in . '**/*.lisp' '**/*' './**/*.lisp' loop; do
    run 1 --none --enable no-eval "$arg"
    [ "$(grep -c 'no-eval$' "$work/out")" -eq 2 ] || { echo "cycle: $arg"; cat "$work/out"; exit 1; }
done

new aliases
mkdir "$work/aliases/walk" "$work/aliases/shared"
echo '(eval nil)' >"$work/aliases/shared/input.lisp"
ln -s ../shared "$work/aliases/walk/one"
ln -s ../shared "$work/aliases/walk/two"
run 1 --none --enable no-eval walk
[ "$(grep -c 'no-eval$' "$work/out")" -eq 2 ] || { echo "aliases: walk"; cat "$work/out"; exit 1; }

new relative
mkdir "$work/relative/settings" "$work/relative/other"
echo '(eval nil)' >"$work/relative/settings/input.lisp"
for body in '(:ignore "/input.lisp")' '(:for-paths ("/input.lisp") (:disable :no-eval))'; do
    printf '(:mallet-config (:extends :none) (:enable :no-eval) %s)\n' "$body" \
        >"$work/relative/settings/.mallet.lisp"
    run 0 --config settings/.mallet.lisp settings/input.lisp
    run 0 --config other/../settings/.mallet.lisp settings/input.lisp
    run 0 --config "$work/relative/settings/.mallet.lisp" settings/input.lisp
    dir=relative/settings
    run 0 --config .mallet.lisp input.lisp
    dir=relative
done

new linked
mkdir "$work/linked/ext" "$work/linked/top" "$work/linked/top/.git"
ln -s ../ext "$work/linked/top/link"
echo '(eval nil)' >"$work/linked/ext/input.lisp"
dir=linked/top
for body in '(:ignore "/input.lisp")' '(:for-paths ("/input.lisp") (:disable :no-eval))'; do
    printf '(:mallet-config (:extends :none) (:enable :no-eval) %s)\n' "$body" \
        >"$work/linked/ext/.mallet.lisp"
    for arg in . link link/input.lisp; do
        run 0 --config link/.mallet.lisp "$arg"
        run 0 --config "$work/linked/top/link/.mallet.lisp" "$arg"
    done
done

new preset
echo '(list 1)' >"$work/preset/input.lisp"
for config in \
    '(:mallet-preset :unused (:extends :does-not-exist)) (:mallet-config (:extends :none))' \
    '(:mallet-preset :a (:extends :b)) (:mallet-preset :b (:extends :a)) (:mallet-config (:extends :none))' \
    '(:mallet-preset :unused (:extends :does-not-exist) (:extends :none)) (:mallet-config (:extends :none))' \
    '(:mallet-config (:extends :does-not-exist))' \
    '(:mallet-config (:extends :default) (:extends :does-not-exist))'; do
    echo "$config" >"$work/preset/.mallet.lisp"
    run 3 input.lisp
    run 3 --preset none input.lisp
    run 3 --preset default input.lisp
done
echo '(:mallet-preset :strict (:extends :strict)) (:mallet-config (:extends :none))' \
    >"$work/preset/.mallet.lisp"
run 0 input.lisp
! grep -q shadowing "$work/out" || { echo 'preset: announced an unused preset'; exit 1; }
run 0 --preset strict input.lisp
grep -q shadowing "$work/out" || { echo 'preset: missing shadowing notice'; exit 1; }
