#!/bin/sh
# Load Mallet on Miser and compare what it reports with what SBCL reports.
#
# Usage: scripts/check-portability.sh [MISER]
#   MISER is the miser executable. Without it, the pinned release for Linux x64
#   is downloaded and checked.
#
#   MISER_DEPS=DIR   directory that holds closer-mop and trivial-gray-streams
#                    already patched for Miser. Without it, they are cloned at
#                    the pinned commits and patched.
#
# The other dependencies, and all those of SBCL, are those of `qlot install`.
# Both Lisps save an executable first, so that nothing printed while loading is
# compared. Everything is written under a new directory in TMPDIR, which is
# removed at the end.
set -eu

miser_version=v0.4.1
miser_url=https://github.com/coalton-lang/miser/releases/download/$miser_version/miser-linux-x64-glibc-$miser_version.zip
miser_sha256=82010b92356197ff62569fd9052fa2393c09b1ebd494b2c0798cdb6a34b3f223
patch_url=https://raw.githubusercontent.com/coalton-lang/miser/$miser_version/tests/bench/deps
closer_mop_url=https://codeberg.org/pcostanza/closer-mop.git
closer_mop_commit=497c94b0a269a94cf1251f3cd3e9b3b51859e170
closer_mop_patch_sha256=8af65c83f3aee8dc38ccdadc8af291553c66884dd8722bd9bc7f74ce8ff3fe49
gray_streams_url=https://github.com/trivial-gray-streams/trivial-gray-streams.git
gray_streams_commit=257d73ec36958beb7d49eba5567d5409827197b7
gray_streams_patch_sha256=e456101baa0fc0688787f518554def9c9b4417d86680ba5968538fa0eeb395f4

root=$(CDPATH= cd "$(dirname "$0")/.." && pwd -P)
tmp_base=$(CDPATH= cd "${TMPDIR:-/tmp}" && pwd -P)
work=$(mktemp -d "$tmp_base/mallet-portability.XXXXXX")
trap 'chmod -f 755 "$work/tree/src/locked" || :; rm -rf "$work"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

die() {
    echo "check-portability: $*" >&2
    exit 1
}

download() {
    curl --fail --silent --show-error --location --retry 3 --output "$2" "$1"
}

check_sha256() {
    actual=$(sha256sum "$1" | cut -d ' ' -f 1)
    [ "$actual" = "$2" ] || die "$1 has the sha256 $actual, expected $2"
}

install_miser() {
    download "$miser_url" "$work/miser.zip"
    check_sha256 "$work/miser.zip" "$miser_sha256"
    mkdir "$work/release"
    unzip -q "$work/miser.zip" -d "$work/release"
    miser=$work/release/miser/miser
}

# patched_dependency NAME URL COMMIT PATCH-SHA256
patched_dependency() {
    git clone --quiet "$2" "$work/deps/$1"
    git -C "$work/deps/$1" -c advice.detachedHead=false checkout --quiet "$3"
    download "$patch_url/$1/miser.patch" "$work/$1.patch"
    check_sha256 "$work/$1.patch" "$4"
    git -C "$work/deps/$1" apply "$work/$1.patch"
}

if [ $# -gt 0 ]; then
    miser=$(CDPATH= cd "$(dirname "$1")" && pwd -P)/$(basename "$1")
else
    install_miser
fi
[ -x "$miser" ] || die "$miser is not an executable"
[ -d "$root/.qlot/dists" ] || die "run 'qlot install' first"

# installed_dependencies DIRECTORY NAME...: link what qlot installed into DIRECTORY.
installed_dependencies() {
    directory=$1
    shift
    for name in "$@"; do
        found=$(find -L "$root/.qlot/local-projects" "$root/.qlot/dists" -maxdepth 5 \
            -name "$name.asd" | head -n 1)
        [ -n "$found" ] || die ".qlot has no $name.asd"
        ln -s "$(dirname "$found")" "$directory/$name"
    done
}

mkdir "$work/deps" "$work/sbcl-deps"
if [ -n "${MISER_DEPS:-}" ]; then
    for name in closer-mop trivial-gray-streams; do
        found=$(find -L "$(CDPATH= cd "$MISER_DEPS" && pwd -P)" -maxdepth 3 -name "$name.asd" | head -n 1)
        [ -n "$found" ] || die "$MISER_DEPS has no $name.asd"
        ln -s "$(dirname "$found")" "$work/deps/$name"
    done
else
    patched_dependency closer-mop "$closer_mop_url" "$closer_mop_commit" "$closer_mop_patch_sha256"
    patched_dependency trivial-gray-streams "$gray_streams_url" "$gray_streams_commit" \
        "$gray_streams_patch_sha256"
fi
installed_dependencies "$work/deps" acclimation alexandria eclector flexi-streams trivial-glob
# trivial-glob needs a newer UIOP than the one in SBCL: that of the ASDF in qlfile.
installed_dependencies "$work/sbcl-deps" acclimation alexandria closer-mop eclector flexi-streams \
    trivial-glob trivial-gray-streams uiop

# A Miser built from source has ASDF beside it; a release loads it as a module.
MISER_ASDF=$(dirname "$miser")/libraries/miser-asdf/asdf.lisp
export MISER_ASDF
export MALLET_ROOT="$root/" MALLET_WORK="$work/"
# For what an sbcl that is a wrapper compiles before it reads build.lisp.
export XDG_CACHE_HOME="$work/cache"
cat >"$work/build.lisp" <<'LISP'
#+miser
(if (probe-file (miser-sys:getenv "MISER_ASDF"))
    (load (miser-sys:getenv "MISER_ASDF"))
    (require "asdf"))
#+sbcl
(progn (require "asdf") (require "sb-posix"))
(let ((work (uiop:getenv "MALLET_WORK"))
      (deps (uiop:getenv "MALLET_DEPS")))
  (asdf:initialize-source-registry
   `(:source-registry
     (:directory ,(uiop:getenv "MALLET_ROOT"))
     ,@(loop for name in '("acclimation" "alexandria" "closer-mop" "eclector" "flexi-streams"
                           "trivial-glob" "trivial-gray-streams" #+sbcl "uiop")
             collect `(:directory ,(concatenate 'string deps name "/")))
     :ignore-inherited-configuration))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(concatenate 'string work "cache/") :implementation))
                          :ignore-inherited-configuration))
  (asdf:load-system "mallet/executable")
  (setf uiop:*image-entry-point* (uiop:find-symbol* '#:main '#:mallet))
  (uiop:dump-image (uiop:getenv "MALLET_IMAGE") :executable t))
LISP
# build LISP DEPS IMAGE COMMAND...: load Mallet with COMMAND and save the executable IMAGE.
build() {
    lisp=$1
    image=$3
    export MALLET_DEPS="$2/" MALLET_IMAGE="$3"
    shift 3
    "$@" "$work/build.lisp" >"$work/build.log" 2>&1 </dev/null || {
        grep -n -A 20 Unhandled "$work/build.log" >&2 || tail -n 40 "$work/build.log" >&2
        die "Mallet does not load on $lisp"
    }
    [ -x "$image" ] || die "$lisp saved no executable"
}

echo "Loading Mallet on Miser ($("$miser" --version))"
build Miser "$work/deps" "$work/mallet" "$miser"
echo "Loading Mallet on SBCL"
build SBCL "$work/sbcl-deps" "$work/mallet-sbcl" \
    sbcl --noinform --non-interactive --no-sysinit --no-userinit --load

# The parts of the tree that Git or an editor would not keep as they are.
tree=$work/tree
cp -R "$root/tests/fixtures/portability" "$tree"
: >"$tree/qlfile"
printf '(defun f (x) (list x "\377\376"))\n' >"$tree/src/not-utf-8.lisp"
printf '(defun f (x) (list x "\355\240\200"))\n' >"$tree/src/surrogate.lisp"
ln -s nowhere "$tree/src/dangling.lisp"
mkdir "$tree/src/st*r"
printf '(defun f (x) (eval x))\n' >"$tree/src/st*r/eval.lisp"
cd "$tree"

failures=0
fail() {
    echo "FAIL: $*" >&2
    failures=$((failures + 1))
}

# run NAME COMMAND ARGS...: keep the output and the exit status under NAME.
run() {
    name=$1
    shift
    status=0
    "$@" >"$work/$name.out" 2>"$work/$name.err" </dev/null || status=$?
    echo "$status" >"$work/$name.status"
}

# compare ARGS...: both Lisps write the same and exit with the same status.
compare() {
    run sbcl "$work/mallet-sbcl" "$@"
    run miser "$work/mallet" "$@"
    echo "mallet $*: exit status $(cat "$work/miser.status"), $(wc -l <"$work/miser.out") lines"
    for part in status out err; do
        diff -u "$work/sbcl.$part" "$work/miser.$part" >&2 || fail "mallet $*: $part differs"
    done
}

# SBCL walks a directory argument through a link to an ancestor until the system
# refuses, so directories are compared before there is such a link.
compare --format line --all .
compare --format line src portability.asd
mkdir "$tree/src/locked"
cp "$tree/src/rules.lisp" "$tree/src/locked"
chmod 000 "$tree/src/locked"
compare --format line --all .
compare --format line src/locked/rules.lisp
chmod 755 "$tree/src/locked"
rm -r "$tree/src/locked"
ln -s .. "$tree/src/deep/ancestor"
for format in text line json; do
    compare --format "$format" --all '**/*.lisp'
done
compare --format line --all src/deep/character-names.lisp src/fixable.lisp portability.asd
compare --format line --strict --verbose 'src/*.lisp'
compare --format line src/package.lisp
compare --format line src/dangling.lisp
compare --format line no-such-file.lisp

# snapshot: every path of the tree with its kind, permissions, size, time, target and contents.
snapshot() {
    find "$tree" -printf '%P %y %m %s %T@ %l\n' | sort
    find "$tree" -type f -exec sha256sum {} + | sort
}

# refuse ARGS...: Mallet on Miser says it cannot do this and writes nothing.
refuse() {
    snapshot >"$work/before"
    run miser "$work/mallet" "$@"
    snapshot >"$work/after"
    echo "mallet $*: exit status $(cat "$work/miser.status")"
    [ "$(cat "$work/miser.status")" = 3 ] || fail "mallet $*: expected exit status 3"
    grep -q 'not supported' "$work/miser.err" || fail "mallet $*: does not say it is not supported"
    diff "$work/before" "$work/after" >&2 || fail "mallet $*: changed the tree"
}

refuse --fix src/fixable.lisp
refuse --fix-dry-run src/fixable.lisp
refuse --init .
printf '(:mallet-config (:extends :none))\n' >.mallet.lisp
refuse --init --force .

[ "$failures" -eq 0 ] || die "$failures checks failed"
echo "Miser reports what SBCL reports."
