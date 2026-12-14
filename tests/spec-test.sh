#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

qlot exec sbcl --noinform --non-interactive \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(asdf:load-system "mallet/spec")' \
    --eval '(unless (mallet/spec/runner:run) (uiop:quit 1))'

./bin/mallet --fail-on info core spec
