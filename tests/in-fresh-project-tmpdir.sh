#!/bin/sh
set -eu
tmp_base=$(cd "${TMPDIR:-/tmp}" && pwd -P)
project=$(mktemp -d "$tmp_base/mallet-test.XXXXXX")
trap 'rm -rf "$project"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
: >"$project/qlfile"
TMPDIR=$project "$@"
