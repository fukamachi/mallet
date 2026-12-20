#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

./bin/mallet --fail-on info core spec

sh tests/core-lint-test.sh
sh tests/core-corpus-diff-test.sh
sh tests/core-cli-test.sh
sh tests/core-bench-test.sh

sh tests/core-fix-scan-test.sh
