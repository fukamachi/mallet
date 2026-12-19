#!/bin/sh
set -eu

MALLET_CORE_CORPUS_DIFF_CWD=$(pwd -P)
export MALLET_CORE_CORPUS_DIFF_CWD
CDPATH= cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

exec 3>&1 4>&2
status=0
startup_output=$(sbcl --noinform --no-sysinit --no-userinit --non-interactive \
    --load .qlot/setup.lisp \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(asdf:load-asd (uiop:subpathname (uiop:getcwd) "mallet.asd"))' \
    --eval '(asdf:load-system "mallet/core-corpus-diff")' \
    --eval '(let ((*standard-output* (sb-sys:make-fd-stream
                                       3 :output t :buffering :line :external-format :utf-8))
                  (*error-output* (sb-sys:make-fd-stream
                                    4 :output t :buffering :line :external-format :utf-8)))
              (uiop:quit (+ 64 (mallet/tools/corpus-diff:main
                                (rest (uiop:command-line-arguments))
                                (uiop:ensure-directory-pathname
                                 (uiop:parse-native-namestring (uiop:getenv "MALLET_CORE_CORPUS_DIFF_CWD")))))))' \
    -- "$@" 2>&1) || status=$?

case "$status" in
    64|65) exit "$((status - 64))" ;;
    *)
        printf '%s\n' "$startup_output" >&2
        exit "$status"
        ;;
esac
