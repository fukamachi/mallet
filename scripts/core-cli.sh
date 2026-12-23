#!/bin/sh
set -eu
script=$0
while [ -L "$script" ]; do
    directory=$(CDPATH= cd "$(dirname "$script")" && pwd -P)
    script=$(readlink "$script")
    case "$script" in
        /*) ;;
        *) script="$directory/$script" ;;
    esac
done
root=$(CDPATH= cd "$(dirname "$script")/.." && pwd -P)
if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$root/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi
export MALLET_CORE_CLI_ROOT="$root/"
exec sbcl --noinform --no-sysinit --no-userinit --non-interactive \
    --load "$root/.qlot/setup.lisp" \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package))
                      (uiop:parse-native-namestring (uiop:getenv "MALLET_CORE_CLI_ROOT")))))' \
    --eval '(let ((*standard-output* (make-broadcast-stream))
                  (*error-output* (make-broadcast-stream))
                  (*trace-output* (make-broadcast-stream)))
              (asdf:load-system "mallet/core-cli"))' \
    --eval '(mallet/core/app/cli:main)' -- "$@"
