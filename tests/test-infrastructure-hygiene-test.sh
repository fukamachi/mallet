#!/bin/bash
# Focused guards for test-infrastructure hygiene regressions.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"

fail() {
    echo "FAIL: $1"
    exit 1
}

assert_not_contains() {
    local file="$1"
    local pattern="$2"
    local description="$3"

    if grep -Fq -- "$pattern" "$PROJECT_DIR/$file"; then
        fail "$description"
    fi
}

assert_contains() {
    local file="$1"
    local pattern="$2"
    local description="$3"

    if ! grep -Fq -- "$pattern" "$PROJECT_DIR/$file"; then
        fail "$description"
    fi
}

assert_no_duplicate_flag_invocation() {
    local file="$1"
    local flag="$2"
    local description="$3"

    if ! FLAG="$flag" perl -0ne '
        s/\\[[:blank:]]*\n/ /g;
        for my $line (split /\n/) {
            my $count = () = $line =~ /(^|\s)\Q$ENV{FLAG}\E(?=\s|$)/g;
            exit 1 if 1 < $count;
        }
    ' "$PROJECT_DIR/$file"; then
        fail "$description"
    fi
}

assert_not_contains "tests/init-test.lisp" "/tmp/claude-1000/" \
    "tests/init-test.lisp must not hardcode the Foundry temp directory"
assert_not_contains "tests/init-test.lisp" "#P\"/tmp/\"" \
    "tests/init-test.lisp must not hardcode /tmp as the temp directory base"
assert_contains "tests/docstring-test-utils.lisp" "(uiop:temporary-directory)" \
    "the fixture helper must derive its temp directory base from UIOP"
assert_no_duplicate_flag_invocation "tests/cli-format-fix-option-handling-test.sh" "--fix" \
    "CLI format/fix option test must not duplicate --fix"
assert_no_duplicate_flag_invocation "tests/cli-format-fix-option-handling-test.sh" "--fix-dry-run" \
    "CLI format/fix option test must not duplicate --fix-dry-run"
assert_not_contains "tests/rules/coalton-base-test.lisp" "(defmethod base:check-form ((rule aware-test-rule)" \
    "coalton-base tests must not redefine aware-test-rule check-form at runtime"
assert_contains "tests/rules/coalton-base-test.lisp" "coalton-form-aware-test-rule" \
    "coalton-base tests must keep a coalton-form-specific throwaway rule class"
assert_contains "tests/rules/coalton-base-test.lisp" "non-coalton-form-aware-test-rule" \
    "coalton-base tests must keep a non-coalton-form-specific throwaway rule class"
assert_contains "tests/rules/coalton-base-test.lisp" "(not (eq (class-of coalton-rule) (class-of non-coalton-rule)))" \
    "coalton-base tests must assert the throwaway rule classes are distinct"

# Allow the helper's directory template and the init test's containment check and rebinding.
if ! find "$SCRIPT_DIR" -type f -name '*.lisp' -exec perl -0777 -ne '
    use feature qw(current_sub);
    my $temp = qr/\(\s*uiop::?temporary-directory\s*\)/i;
    if ($ARGV =~ m{/tests/docstring-test-utils\.lisp$}) {
        s/\(\s*merge-pathnames\s+\(\s*format\s+nil\s+"mallet-~A-XXXXXX"\s+prefix\s*\)\s+$temp\s*\)//i;
    }
    if ($ARGV =~ m{/tests/init-test\.lisp$}) {
        s/\(\s*uiop:subpathp\s+dir\s+$temp\s*\)//i;
        my $definition = qr/\(\s*symbol-function\s+\x27uiop:temporary-directory\s*\)/i;
        s/\(\s*original-temporary-directory\s+$definition\s*\)//i;
        s/\(\s*setf\s+$definition\s+\(lambda\s*\(\)\s+base\s*\)\s*\)//i;
        s/\(\s*setf\s+$definition\s+original-temporary-directory\s*\)//i;
    }
    my $lisp_tokens = qr/
        (?(DEFINE)
            (?<string> "(?:\\.|[^"\\])*" )
            (?<symbol> \|(?:\\.|[^|\\])*\| )
            (?<comment> ;[^\n]* | (?<block> \#\| (?: (?&block) | (?!\#\||\|\#). )* \|\# ) )
            (?<character> \#\\ (?: [^\s()";]+ | . ) )
            (?<list> \( (?: (?&list) | (?&string) | (?&symbol) | (?&comment) |
                            (?&character) | \\. | (?!\#\\|\#\|)[^()";|\\] )* \) )
        )
    /isx;
    my $lisp_literals = q{(?<literal> (?&string) | (?&symbol) | (?&character) ) | (?&comment)};
    my $lisp_data = qr/
        $lisp_tokens
        (?<quoted_list> (?<!\#)\x27(?:\s|(?&comment))*(?&list) |
                        (?=\((?:\s|(?&comment))*(?:cl::?)?quote(?=\s|\())(?&list) )
        | (?<code_form>
              (?=\((?:\s|(?&comment))*(?:cl::?)?
                  (?:eval|defmacro|macrolet|define-compiler-macro|define-symbol-macro|symbol-macrolet)
                  (?=\s|\())
              (?&list)
          )
        | $lisp_literals
    /ix;
    my $literal_data = qr/$lisp_tokens$lisp_literals/x;
    my $evaluated_forms = qr/
        $lisp_tokens
        (?&string) | (?&symbol) | (?&character) | (?&comment) | \\.
        | (?:\#\d*\.|,[.@]?)(?:\s|(?&comment))*(?<expression>(?&list))
    /x;
    my $mask_data = sub {
        my ($source, $scan_quoted_lists) = @_;
        my $data = $scan_quoted_lists ? $literal_data : $lisp_data;
        $source =~ s{$data}{
            if (defined $+{code_form}) {
                __SUB__->($+{code_form}, 1);
            } elsif (defined $+{quoted_list}) {
                my $quoted = $+{quoted_list};
                my @expressions;
                while ($quoted =~ /$evaluated_forms/g) {
                    push @expressions, $+{expression} if defined $+{expression};
                }
                join " ", "0", map { __SUB__->($_) } @expressions;
            } else {
                defined $+{literal} ? "0" : " ";
            }
        }ge;
        return $source;
    };
    $_ = $mask_data->($_);
    my $file_calls = () = /\(\s*uiop::?with-temporary-file\b/ig;
    my $allowed_file_calls = $ARGV =~ m{/tests/config-test\.lisp$}
        && /\(uiop:with-temporary-file\s+\(:directory\s+,directory\b/ ? 1 : 0;
    my $temp_call = qr/\(\s*uiop::?temporary-directory\b/i;
    my $temp_designator = qr/(?:\#\x27|\(\s*(?:funcall|apply|symbol-function)\s+\x27)uiop::?temporary-directory\b/i;
    if (/$temp_call|$temp_designator/ || $file_calls > $allowed_file_calls) {
        print STDERR "$ARGV bypasses the per-test fixture directory\n";
        $failed = 1;
    }
    END { exit 1 if $failed }
' {} +; then
    fail "Lisp fixtures must use a per-test directory"
fi

temp_base=$(CDPATH= cd -- "${TMPDIR:-/tmp}" && pwd -P)
probe=$(mktemp -d "$temp_base/mallet-hygiene-XXXXXX")
trap 'find "$probe" -depth -delete' EXIT
mkdir "$probe/.git" "$probe/tmp" "$probe/unrelated"
printf '%s\n' '(defpackage #:hygiene-ancestor (:export #:outside))' \
    > "$probe/unrelated/package.lisp"
(
    cd "$PROJECT_DIR"
    TMPDIR="$probe/tmp" qlot exec sbcl --noinform --non-interactive \
        --eval "(when (find-package '#:qlot/local-init/setup) (setf (symbol-value (find-symbol \"*PROJECT-ROOT*\" '#:qlot/local-init/setup)) (uiop:getcwd)))" \
        --eval '(asdf:load-system :mallet/tests)' \
        --eval '(unless (rove:run-suite :mallet/tests/docstring-test-utils) (uiop:quit 1))'
)

echo "PASS: test infrastructure hygiene checks"
