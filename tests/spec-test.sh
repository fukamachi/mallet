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
    --eval '(setf asdf:*user-cache* (asdf:apply-output-translations #p"/"))' \
    --eval '(asdf:load-system "mallet/spec")' \
    --eval '(let ((start (get-internal-real-time)))
              (multiple-value-bind (passed results) (rove:run :mallet/spec)
                (format t "~&Spec cases ran in ~,3F seconds~%"
                        (/ (- (get-internal-real-time) start) internal-time-units-per-second))
                (unless (or (some (function rove:passed-tests) results)
                            (some (function rove:failed-tests) results))
                  (format *error-output* "~&No spec tests ran.~%")
                  (uiop:quit 1))
                (unless passed (uiop:quit 1))))'

./bin/mallet --fail-on info core spec

sh tests/core-lint-test.sh
sh tests/core-corpus-diff-test.sh
