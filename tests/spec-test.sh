#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

spec_scratch=$(mktemp -d)
trap 'rm -r "$spec_scratch"' EXIT
spec_output=$spec_scratch/out
export MALLET_CORPUS_TEST_DIR="$spec_scratch/"
spec_status=0
# structural-guard: built-in-rule-source-structure in spec/rules.lisp keeps rule text editable as Lisp without escaping or format directives.
sbcl --noinform --no-sysinit --no-userinit --non-interactive \
    --load .qlot/setup.lisp \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(asdf:upgrade-asdf)' \
    --eval '(setf asdf:*user-cache* (asdf:apply-output-translations #p"/"))' \
    --eval '(asdf:load-system "mallet/spec")' \
    --eval '(let ((mallet/spec/file-cases:*case-times* (make-hash-table :test (function equal)))
                  (start (get-internal-real-time)))
              (multiple-value-bind (passed results) (rove:run :mallet/spec)
                (format t "~&Spec cases ran in ~,3F seconds~%"
                        (/ (- (get-internal-real-time) start) internal-time-units-per-second))
                (mallet/spec/file-cases:print-slowest-cases)
                (unless (or (some (function rove:passed-tests) results)
                            (some (function rove:failed-tests) results))
                  (format *error-output* "~&No spec tests ran.~%")
                  (uiop:quit 1))
                (unless passed (uiop:quit 1))))' \
    --eval '(let ((*standard-output* *error-output*))
              (asdf:load-system "mallet/core-corpus-diff")
              (load "tests/corpus-diff-messages.lisp"))' > "$spec_output" || spec_status=$?

cat "$spec_output"
LC_ALL=C awk '
    /^Summary:$/ ||
    /^(;;; Computing Hangul syllable names)?TOTAL [0-9]+ tests: [0-9]+ passed, [0-9]+ failed, [0-9]+ skipped \([0-9]+\.[0-9][0-9]s\)  log: (.*\/)?[^\/[:space:]]+$/ { summary = NR }
    /^Spec cases ran in [0-9]+\.[0-9][0-9][0-9] seconds$/ {
        if (!summary || wall_line) invalid = 1
        wall_line = NR
        wall_ms = $5
        sub(/\./, "", wall_ms)
        wall_ms += 0
        next
    }
    /^Slowest spec cases \([0-9]+ total\):$/ {
        if (heading || !wall_line || NR != wall_line + 1) invalid = 1
        total = substr($4, 2) + 0
        expected = total < 10 ? total : 10
        heading = 1
        next
    }
    heading {
        name = $0
        sub(/^[[:blank:]]*[0-9]+ ms /, "", name)
        if (name == $0 || name !~ /^(spec\/[^\/]+\/.+|[a-z][a-z0-9-]*)$/ || seen[name]++ ||
            $1 + 0 > wall_ms || (count && $1 + 0 > previous)) invalid = 1
        previous = $1 + 0
        count++
    }
    END {
        if (invalid || !heading || !expected || count != expected) {
            print "Invalid spec case timing list" > "/dev/stderr"
            exit 1
        }
    }' "$spec_output"
[ "$spec_status" -eq 0 ] || exit "$spec_status"
