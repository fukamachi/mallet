#!/bin/sh
set -eu

cd "$(dirname "$0")/.."
tmp_base=$(cd "${TMPDIR:-/tmp}" && pwd -P)
core_dir=$(mktemp -d "$tmp_base/mallet-cli.XXXXXX")
trap 'rm -rf "$core_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# Fixtures get a project root of their own, whatever lies above TMPDIR.
: >"$core_dir/qlfile"
export TMPDIR="$core_dir"

export MALLET_TEST_CORE="$core_dir/mallet"
sbcl --noinform --non-interactive \
    --load .qlot/setup.lisp \
    --eval "(when (find-package '#:qlot/local-init/setup) (setf (symbol-value (find-symbol \"*PROJECT-ROOT*\" '#:qlot/local-init/setup)) (uiop:getcwd)))" \
    --eval '(asdf:load-system :mallet)' \
    --eval '(setf uiop:*image-entry-point* (function mallet:main))' \
    --eval '(uiop:dump-image (uiop:getenv "MALLET_TEST_CORE") :executable t)'

./tests/cli-integration-test.sh
./tests/cli-exit-code-test.sh
./tests/cli-config-validation-errors-test.sh
./tests/cli-end-of-options-separator-test.sh
./tests/cli-glob-test.sh
./tests/cli-test.sh
./tests/cli-unread-code-test.sh
./tests/cli-pythonic-string-test.sh
./tests/cli-curry-compose-test.sh
./tests/cli-reader-syntax-test.sh
./tests/cli-fix-used-imports-test.sh
./tests/cli-config-blind-spots-test.sh
./tests/cli-disabled-lines-test.sh
./tests/cli-symbol-reading-test.sh
./tests/cli-output-test.sh
./tests/cli-config-values-test.sh
./tests/cli-format-fix-option-handling-test.sh
./tests/cli-src-zero-violations-test.sh
./tests/test-infrastructure-hygiene-test.sh
