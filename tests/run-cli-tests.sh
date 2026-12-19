#!/bin/sh
set -eu

cd "$(dirname "$0")/.."
tmp_base=$(cd "${TMPDIR:-/tmp}" && pwd -P)
core_dir=$(mktemp -d "$tmp_base/mallet-cli.XXXXXX")
trap 'rm -rf "$core_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

export MALLET_TEST_CORE="$core_dir/mallet"
# mallet:main removes the leading SBCL delimiter that bin/mallet supplies.
sbcl --noinform --non-interactive \
    --load .qlot/setup.lisp \
    --eval "(when (find-package '#:qlot/local-init/setup) (setf (symbol-value (find-symbol \"*PROJECT-ROOT*\" '#:qlot/local-init/setup)) (uiop:getcwd)))" \
    --eval '(asdf:load-system :mallet)' \
    --eval '(setf uiop:*image-entry-point*
                  (lambda ()
                    (destructuring-bind (program &rest arguments) sb-ext:*posix-argv*
                      (let ((sb-ext:*posix-argv* (list* program "--" arguments)))
                        (mallet:main)))))' \
    --eval '(uiop:dump-image (uiop:getenv "MALLET_TEST_CORE") :executable t)'

./tests/cli-integration-test.sh
./tests/cli-exit-code-test.sh
./tests/cli-config-validation-errors-test.sh
./tests/cli-end-of-options-separator-test.sh
./tests/cli-format-fix-option-handling-test.sh
./tests/cli-src-zero-violations-test.sh
./tests/test-infrastructure-hygiene-test.sh
