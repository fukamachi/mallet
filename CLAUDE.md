# CLAUDE.md

## Project Overview

Mallet is a linter for Common Lisp. It runs on SBCL; other Lisps lint only, without `--fix` and `--init`. Everything that depends on the implementation is in `core/source/platform.lisp`. Key constraint: **file-based analysis only** — does not load/compile systems, just analyzes source text. Do not propose implementations that require system loading.

Rule classification criteria are in `docs/rule-classification.md`.

## Design Philosophy

Rules must report only definite, unambiguous issues. No subjective style preferences.

**Rule acceptance criteria:**
- Prevents runtime errors or bugs
- Enforces CL best practices with clear rationale
- Detects likely mistakes or anti-patterns
- NOT: subjective preferences, "how I like it" rules, or rules prone to false positives

## Development Commands

```bash
./bin/mallet .                                # Lint (must pass with zero violations)
./bin/mallet --fix .                          # Auto-fix violations

command make                                  # Build standalone executable
command make test                             # Unit, CLI and spec tests
command make test-spec                        # Core specs only
scripts/check-portability.sh <miser>          # Compare Miser with SBCL (needs MISER_DEPS or the network)
```

`src/main.lisp` parses command-line arguments. `core/app/` owns configuration,
project discovery, formatting, and CLI and public API integration. The source
reader is in `core/syntax/`, the lint pipeline in `core/engine/`, and built-in
rules in `core/rules/`.

`spec/` tests the core. Use data files for rule and syntax cases that take source
and produce diagnostics. Use `deftest` for other behavior. The core spec case run
has a 10-second wall-time budget after the systems are loaded. `tests/` holds CLI
tests and application unit tests.

## ASDF Gotcha

Module names must be unique. When a file and directory share a name, use `:pathname`:
```lisp
(:module "parser-impl" :pathname "parser" :components ...)
```

## Adding New Rules

1. Implement the rule under `core/rules/`. Add declarative rule files to the
   `core/rules` module in `mallet.asd` and register the rule and preset membership
   in `core/rules/preset.lisp`.
2. Cover the rule with a source case in `spec/rules/`, including an example that
   should produce a diagnostic and one that should stay quiet.
3. Add a CLI fixture under `tests/fixtures/violations/` with a matching
   `.expected` file. The format is `line:column rule-name severity`, both counted from 1.

### CLI Option Precedence (highest to lowest)
1. `--enable RULE:option=value` / `--disable RULE` (both for one rule is an error)
2. `--preset` / `--all` / `--none` (CLI)
3. Config file `:for-paths`
4. Config file `:enable` / `:disable`
5. Config file `:extends`
6. Default preset

A rule enabled again keeps the options and severity it had unless the later level states them.
