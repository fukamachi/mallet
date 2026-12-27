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

# Where sbcl is a `ros run` shim, loading qlot on top of Ros prints redefinition
# warnings. SBCL breaks such a warning after "WARNING:".
drop_redefinition_warnings() {
    awk '
        held { held = 0; if (/^ +redefining /) next; print header }
        /^WARNING: redefining / { next }
        /^WARNING: *$/ { header = $0; held = 1; next }
        { print }
        END { if (held) print header }
    ' "$1" >"$1.kept"
    mv "$1.kept" "$1"
}

setup_project() {
    project="$work/$1"
    mkdir "$project"
    mkdir "$project/.git"
    touch "$project/probe.asd"
    printf '(defpackage #:probe\n  (:use #:cl)\n  (:import-from #:alexandria #:when-let))\n(in-package #:probe)\n(defun marker () nil)  \n' >"$project/package.lisp"
    sed 's/  $//' "$project/package.lisp" >"$work/ordinary.lisp"
}

check_fix() {
    run_fix --fix >"$work/fix.out" 2>"$work/fix.err" || { cat "$work/fix.err" "$work/fix.out" >&2; return 1; }
    drop_redefinition_warnings "$work/fix.err"
    if [ "$1" = removed ]; then
        if [ -s "$work/fix.err" ]; then
            echo "unexpected output on standard error:" >&2
            cat "$work/fix.err" >&2
            return 1
        fi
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
    drop_redefinition_warnings "$work/preview.err"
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

check_virtual_source() {
    if [ -f /proc/self/comm ] && [ ! -s /proc/self/comm ]; then
        setup_project virtual-source
        ln -s /proc/self/comm "$project/virtual.lisp"
        check_fix removed
    fi
}

check_preview_sources() {
    setup_project preview
    project=$(cd "$project" && pwd -P)
    touch "$project/other.lisp"
    chmod 000 "$project/other.lisp"
    export MALLET_FIX_SCAN_PROJECT="$project/"
    if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
        export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$PWD/.cache/\" :implementation)) :ignore-inherited-configuration)"
    fi
    cat >"$work/check-preview.lisp" <<'LISP'
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream))
      (*trace-output* (make-broadcast-stream)))
  (asdf:load-system "mallet/core-cli"))

(let* ((root (uiop:ensure-directory-pathname (uiop:getenv "MALLET_FIX_SCAN_PROJECT")))
       (path (merge-pathnames "package.lisp" root))
       (other (merge-pathnames "other.lisp" root))
       (rules (mallet/core/rules/preset:find-built-in-rules :unused-imported-symbols))
       (preview (make-hash-table :test #'equal))
       (original (uiop:read-file-string path)))
  (flet ((fix-status ()
           (mallet/core/app/fix-files:fix-result-status
            (first (mallet/core/app/fix-files:fix-files (list path) rules :preview-texts preview)))))
    (setf (gethash other preview) "")
    (assert (eq :fixed (fix-status)))
    (assert (not (search "when-let" (gethash path preview))))
    (remhash path preview)
    (let ((comment (make-string (* 2 1024 1024)
                                :initial-element (code-char #xe9))))
      (setf (char comment 0) #\;
            (gethash other preview) (concatenate 'string comment " "))
      (assert (eq :fixed (fix-status)))
      (remhash path preview)
      (setf (gethash other preview) (concatenate 'string comment "  "))
      (let ((warning (with-output-to-string (*error-output*)
                       (assert (eq :unchanged (fix-status))))))
        (assert (search "4 MiB per file" warning)))
      (assert (null (gethash path preview))))
    (let ((comment (make-string (* 245 1024 1024) :element-type 'base-char
                                                  :initial-element #\Space)))
      (setf (char comment 0) #\;
            (gethash other preview) comment))
    (assert (eq :unchanged (fix-status)))
    (assert (null (gethash path preview)))
    (assert (string= original (uiop:read-file-string path)))))
LISP
    PATH="$work/bin:$PATH" sbcl --noinform --no-sysinit --no-userinit --non-interactive \
        --load .qlot/setup.lisp \
        --eval '(setf (symbol-value (find-symbol "*PROJECT-ROOT*" "QLOT/LOCAL-INIT/SETUP")) (uiop:getcwd))' \
        --load "$work/check-preview.lisp" >"$work/preview.out" 2>"$work/preview.err" ||
        { tail -50 "$work/preview.err" >&2; return 1; }
    drop_redefinition_warnings "$work/preview.err"
    test "$(wc -l <"$work/preview.err")" -eq 1
    grep -F "$project/" "$work/preview.err" | grep -F '4 MiB per file'
}

case "${1:-all}" in
    all)
        check_heap
        check_limit file '4 MiB'
        check_limit total '64 MiB'
        check_limit entries '100,000'
        check_incomplete_and_ignored
        check_virtual_source
        check_preview_sources
        ;;
    heap) check_heap ;;
    incomplete) check_incomplete_and_ignored ;;
    virtual) check_virtual_source ;;
    preview) check_preview_sources ;;
    file) check_limit file '4 MiB' ;;
    total) check_limit total '64 MiB' ;;
    entries) check_limit entries '100,000' ;;
esac
