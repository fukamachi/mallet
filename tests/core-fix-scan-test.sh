#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
cli="$(pwd -P)/scripts/core-cli.sh"
work=$(mktemp -d)
trap 'chmod 700 "$work/unreadable-directory/private" 2>/dev/null || true; rm -rf "$work"' EXIT
real_sbcl=$(command -v sbcl)
export real_sbcl
mkdir "$work/bin"
cat >"$work/bin/sbcl" <<'SCRIPT'
#!/bin/sh
exec "$real_sbcl" --dynamic-space-size 512 "$@"
SCRIPT
chmod +x "$work/bin/sbcl"

run_fix() {
    (cd "$project" && PATH="$work/bin:$PATH" "$cli" --no-color --fail-on error --none \
        --enable unused-imported-symbols --enable trailing-whitespace "$@" package.lisp)
}

setup_project() {
    project="$work/$1"
    mkdir "$project"
    touch "$project/probe.asd"
    printf '(defpackage #:probe\n  (:use #:cl)\n  (:import-from #:alexandria #:when-let))\n(in-package #:probe)\n(defun marker () nil)  \n' >"$project/package.lisp"
    sed 's/  $//' "$project/package.lisp" >"$work/ordinary.lisp"
}

check_fix() {
    run_fix --fix >"$work/fix.out" 2>"$work/fix.err" || { cat "$work/fix.err" >&2; return 1; }
    if [ "$1" = removed ]; then
        test ! -s "$work/fix.err"
        grep -Fx 'Fixed 2 violations.' "$work/fix.out"
        if grep -F 'when-let' "$project/package.lisp"; then
            return 1
        fi
    else
        cmp "$work/ordinary.lisp" "$project/package.lisp"
    fi
}

check_heap() {
    setup_project heap
    python3 - "$project" <<'PY'
from pathlib import Path
import sys

root = Path(sys.argv[1])
for file_number in range(4000):
    (root / f"{file_number}.lisp").write_text(
        "".join(
            f"name-{file_number * 500 + token:0{25 + token % 2}d}\n"
            for token in range(500)
        ),
        encoding="ascii",
    )
PY
    check_fix removed
}

check_limit() {
    setup_project "$1"
    python3 - "$project" "$1" <<'PYTHON'
from pathlib import Path
import sys

root = Path(sys.argv[1])
limit = sys.argv[2]
if limit == "entries":
    for number in range(99999):
        (root / f"{number}.txt").touch()
else:
    size = 4 * 1024 * 1024
    for number in range(17 if limit == "total" else 1):
        with (root / f"{number}.lisp").open("wb") as file:
            file.write(b";")
            file.truncate(1 if number == 16 else size + (limit == "file"))
PYTHON
    command cp "$project/package.lisp" "$work/original.lisp"
    run_fix --fix-dry-run >"$work/preview.out" 2>"$work/preview.err"
    cmp "$work/original.lisp" "$project/package.lisp"
    grep -Fx 'Would fix 1 violation (dry run - no files changed).' "$work/preview.out"
    check_fix retained
    cmp "$work/preview.err" "$work/fix.err"
    test "$(wc -l <"$work/fix.err")" -eq 1
    grep -F "$project/" "$work/fix.err" | grep -F "$2"
}

check_incomplete_and_ignored() {
    setup_project unreadable-file
    touch "$project/private.lisp"
    chmod 000 "$project/private.lisp"
    check_fix retained
    test ! -s "$work/fix.err"

    setup_project nonregular-file
    mkfifo "$project/pipe.lsp"
    check_fix retained
    test ! -s "$work/fix.err"

    setup_project unreadable-directory
    mkdir "$project/private"
    chmod 000 "$project/private"
    check_fix retained
    test ! -s "$work/fix.err"

    setup_project ignored-directory
    printf '(:mallet-config (:ignore "/ignored/"))\n' >"$project/.mallet.lisp"
    mkdir "$project/ignored"
    printf '(when-let ((value t)) value)\n' >"$project/ignored/consumer.lisp"
    check_fix retained
    test ! -s "$work/fix.err"
}

case "${1:-all}" in
    all)
        check_heap
        check_limit file '4 MiB'
        check_limit total '64 MiB'
        check_limit entries '100,000'
        check_incomplete_and_ignored
        ;;
    heap) check_heap ;;
    file) check_limit file '4 MiB' ;;
    total) check_limit total '64 MiB' ;;
    entries) check_limit entries '100,000' ;;
esac
