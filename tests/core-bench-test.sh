#!/bin/sh
set -eu
cd "$(dirname "$0")/.."

if [ "${ASDF_OUTPUT_TRANSLATIONS+x}" != x ]; then
    export ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$(pwd -P)/.cache/\" :implementation)) :ignore-inherited-configuration)"
fi

list=$(mktemp)
trap 'unlink "$list"' EXIT
printf '%s\n' tests/fixtures/violations/no-eval.lisp \
    tests/fixtures/violations/runtime-intern.lisp \
    tests/fixtures/violations/asdf-operate-in-perform.asd > "$list"
lines=$(while IFS= read -r file; do cat "$file"; done < "$list" | wc -l)
output=$(scripts/core-bench.sh "$list" --runs 2 --no-wait)
printf '%s\n' "$output"

rules=$(ls core/rules/*.mallet.lisp | wc -l)
definitions=$(qlot exec sbcl --noinform --non-interactive \
    --eval '(let ((package (find-package "QLOT/LOCAL-INIT/SETUP")))
              (when package
                (setf (symbol-value (find-symbol "*PROJECT-ROOT*" package)) (uiop:getcwd))))' \
    --eval '(let ((*standard-output* *error-output*)) (asdf:load-system "mallet/core"))' \
    --eval '(format t "~D~%"
                    (loop for path in (directory #p"core/rules/*.mallet.lisp")
                          sum (length (mallet/rule:read-rules
                                       (uiop:read-file-string path :external-format :utf-8)))))')

printf '%s\n' "$output" | LC_ALL=C awk -v lines="$lines" -v expected_rules="$rules" \
    -v expected_definitions="$definitions" '
    /^Wall seconds: median [0-9]+\.[0-9]+ min [0-9]+\.[0-9]+ max [0-9]+\.[0-9]+$/ {
        seconds = $4
        wall = (0 < $4 && $6 <= $4 && $4 <= $8)
        median_error = $4 - ($6 + $8) / 2
        midpoint = (-0.000001001 <= median_error && median_error <= 0.000001001)
    }
    /^Files: 3 Lines: [0-9]+$/ { size = ($4 == lines) }
    /^Lines per second: [0-9]+\.[0-9]+ Scaled to 100,000 lines: [0-9]+\.[0-9]+ seconds$/ { rate = 1 }
    /^Verdict: (within|over) 1 second for 100,000 lines$/ { verdict = 1 }
    /^Median pass seconds: read [0-9]+\.[0-9]+ analysis [0-9]+\.[0-9]+ rule walk [0-9]+\.[0-9]+$/ { split_pass = 1 }
    /^Nodes: [1-9][0-9]*$/ { nodes = 1 }
    /^Rules: [0-9]+$/ { reported_rules = $2 }
    /^Suppression seconds: [0-9]+\.[0-9]+ share: [0-9]+\.[0-9]+%$/ {
        suppression_time = ($3 <= seconds + 0.000001 && $5 + 0 <= 100)
    }
    /^Suppressions: 0$/ { suppressions = 1 }
    /^Rule seconds: [^ ]+ [0-9]+\.[0-9]+$/ { if (rules[$3]++) duplicate = 1; rule_count++ }
    /^CPU: .+/ { cpu = 1 }
    /^CPU threads: [1-9][0-9]*$/ { threads = 1 }
    /^SBCL: .+/ { sbcl = 1 }
    /^Commit: [0-9a-f]+$/ { commit = (length($2) == 40) }
    /^Date: .+/ { date = 1 }
    /^Load average \(1 minute\): before [0-9]+\.[0-9]+ after [0-9]+\.[0-9]+$/ { load = 1 }
    END {
        if (!(wall && size && rate && verdict && split_pass && nodes && !duplicate && rule_count == expected_rules &&
              reported_rules == expected_definitions && suppression_time && suppressions &&
              cpu && threads && sbcl && commit && date && load)) {
            print "Invalid core benchmark output" > "/dev/stderr"
            exit 1
        }
        if (!midpoint) {
            print "Two-pass median differs from the midpoint of min and max" > "/dev/stderr"
            exit 1
        }
    }'
