# Mallet

[![CI](https://github.com/fukamachi/mallet/actions/workflows/ci.yml/badge.svg)](https://github.com/fukamachi/mallet/actions/workflows/ci.yml)

A Common Lisp linter focused on catching real mistakes without enforcing subjective style preferences.

## Philosophy

Mallet works out of the box. Its default rules detect only clear issues—definite mistakes and widely accepted style problems. This keeps the output useful and free from noise.

Projects differ, and so do their rules. Mallet also provides a growing set of optional checks that you can enable as needed.

A simple start, with room to grow.

## Installation

### From a release (recommended)

Pre-built binaries are published on the [GitHub Releases](https://github.com/fukamachi/mallet/releases) page for `linux-x86_64`, `linux-aarch64`, `darwin-x86_64`, and `darwin-aarch64`.

```bash
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | sh
```

By default this installs into `~/.local/bin/mallet`. Override with environment variables:

```bash
# Pin a version
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | MALLET_VERSION=v0.9.1 sh

# Install system-wide
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | MALLET_INSTALL_DIR=/usr/local/bin sudo sh
```

Or fetch the tarball manually from the Releases page and unpack it; each archive contains `bin/mallet`, the license, and a `VERSION` manifest.

### From source

```bash
git clone https://github.com/fukamachi/mallet.git
cd mallet
make
```

This creates a standalone executable `./mallet`. You can run it directly or move it anywhere you want:

```bash
# Run directly from the build directory
./mallet src

# Or move to a directory in your PATH
mv mallet ~/.local/bin/mallet  # or /usr/local/bin/mallet, ~/bin/mallet, etc.
```

## Usage

Coding agents: see [docs/agent-guide.md](docs/agent-guide.md).

### Basic Linting

```bash
# Lint files
mallet src/main.lisp
mallet src/*.lisp
mallet src  # recursively lints .lisp and .asd files
mallet 'src/**/*.lisp'  # a quoted glob, expanded by Mallet

# Enable every rule that needs no configuration
mallet -a src
mallet --all src
```

An argument containing `*` or `?` that does not name an existing file or directory is a glob.
`*` and `?` match within one path segment and `**/` matches zero or more directories. A name
starting with `.` is matched only by a segment starting with `.`, and `**/` skips the
directories that linting a directory skips. A matched directory is linted like a directory
argument and a matched file only if it is a `.lisp` or `.asd` file. A glob that matches nothing
is an error (exit 3).

### CLI Rule Configuration

Enable or disable rules from the command line without needing a config file:

```bash
# Enable additional specific rules
mallet --enable cyclomatic-complexity src/
mallet --enable cyclomatic-complexity:max=15 src/

# Run only the rules named on the command line
mallet --none --enable cyclomatic-complexity:max=15 src/

# A number option takes a decimal, a boolean option true, false, t or nil
mallet --enable comment-ratio:max=0.3 --enable double-colon-access:include-tests=true src/

# Enable multiple rules with options
mallet --enable line-length:max=80 --enable cyclomatic-complexity:max=10 src/

# Disable specific rules (override config/preset)
mallet --disable unused-variables tests/

# Fail on warnings and above (the default)
mallet --fail-on warning src/

# Use the :all preset and fail on any severity
mallet --all --fail-on info src/

# Use the strict preset (adds opinionated best-practice rules)
mallet --strict src/
```

Only `--fail-on` sets the exit threshold. It is `warning` without the option, whatever the
preset, `--all` included.

Choose at most one preset: two different choices among `--preset <name>`, `--all`, `--strict`
and `--none` are an error.

With `--none` (or `--preset none`) the only rules that run are those `--enable` names, whether
the config file was discovered or given with `--config`: rules the config enables or extends do
not run. The config still gives its `:ignore` patterns and, for each rule you name, the options
and severity of its `:enable`, `:set-severity` and matching `:for-paths` directives, unless the
command line states them. Presets the config extends give nothing.

**Severity levels** (for `--fail-on`):
- `error` - Objectively wrong code
- `warning` - Likely bugs or dangerous patterns (exit 1 by default)
- `info` - Style preferences, metrics, and formatting suggestions

**Output:** lines and columns start at 1. The violations of a file are listed in line order,
then column order.

**Exit codes:**
- `0` - No violations at or above the `--fail-on` threshold
- `1` - One or more violations at or above the threshold
- `2` - Runtime failure (unhandled error or I/O failure, for example permission denied during `--fix`)
- `3` - Usage error (unknown flag, missing argument, invalid file, any mistake in a config file)

### Auto-Fix

Mallet can automatically fix many common violations:

```bash
# Auto-fix violations
mallet --fix src/                 # Fix and write changes
mallet --fix-dry-run src/         # Preview fixes without changing files
mallet -a --fix src/              # Fix with the :all preset
```

**Fixable rules:**
- `:trailing-whitespace` - Remove trailing whitespace from lines
- `:missing-final-newline` - Ensure files end with a newline
- `:consecutive-blank-lines` - Reduce excessive blank lines
- `:unused-local-nicknames` - Remove unused package nicknames from `defpackage`
- `:unused-imported-symbols` - Remove unused imports from `defpackage`

### Docstring rules

`:missing-docstring`, `:missing-variable-docstring` and `:missing-struct-docstring` are off in the default preset. `:exported-only` is on by default for all three, so they report only exported definitions, at `info`. To report every definition:

```bash
mallet --enable missing-docstring:exported-only=nil src/
```

[RULES.md](RULES.md#exported-definitions) describes which definitions count as exported.

## Adopting Mallet on an Existing Project

For an existing project, start by generating a configuration file that captures the current violations as suppressions:

```bash
mallet --init src/
```

The command generates a `.mallet.lisp` in the project root so you can begin linting new changes without fixing the whole codebase at once. Review the generated config, remove suppressions as you clean up the code, and commit the file with the project.

If a config already exists, pass `--force` to overwrite the existing `.mallet.lisp` config:

```bash
mallet --init --force src/
```

## Known limitations

- Mallet limits reader nesting to 128 levels, with the outermost read at level 1.
  If a form exceeds the limit, Mallet reports `Expression too deeply nested` and
  stops form-based linting at that datum.
- A file that is broken for certain (it ends inside a form or block comment, a
  `#+` or `#-` has no form after it, or a closing parenthesis is unmatched) is a
  `parse-error`, and `--fix` leaves it unchanged.
- Mallet does not load your code, so it cannot read project-defined reader syntax.
  It skips a top-level form it cannot read, and drops the code after an unknown `#`
  character, without a report; `--fix` leaves such a file unchanged. Run with
  `--verbose` to list those places on stderr. After unknown syntax, an open or
  unmatched parenthesis is treated as code that was not read, not as an error.
  A bundled syntax is the exception: see [Reader syntax](#reader-syntax).
- In a file that Mallet reads whole, your own reader macro can hide a use: in
  `(f ^a)`, Mallet sees the symbol `^a`, not `a`, so `--fix` can delete an import of
  `a` that is used only this way. Keep it by ending the line that names it in
  `:import-from` with `; mallet:suppress unused-imported-symbols`.
- A `#+` or `#-` on a package form (`in-package`, `defpackage`, `use-package`)
  can change what a name means. Mallet reads the package with and without that
  form. Where the readings disagree, rules are silent, and `--verbose` lists the
  top-level form.

## Reader syntax

Mallet ships two reader syntaxes. Without any configuration, each applies from a
top-level `(in-readtable NAME)` or `(named-readtables:in-readtable NAME)` form to
the end of the file, or to the next `in-readtable` form that names another
readtable. A project readtable that merges one of them under another name is not
recognised, and neither is an `in-readtable` form inside another form such as
`eval-when`.

For files that use a syntax without such a form, name it by its ID in
`.mallet.lisp`:

```lisp
(:mallet-config
 (:reader-syntax :pythonic-string)        ; every file
 (:for-paths ("src")
   (:reader-syntax :curry-compose)))      ; these files, in addition
```

The syntax then applies from the start of each file it covers, and an
`in-readtable` form that names another readtable does not end it. `:for-paths`
adds to the top-level IDs, and only the first `:for-paths` that matches a file
applies. Mallet also reads a file this way when it looks at it for another one,
such as for the exports of its packages. It applies with `--none`, `--preset` and
`--config` too.

With `--fix`, an import or local nickname is also kept when another file of the
project has its name right before or after one of the curry-compose brackets,
whether or not that file uses the syntax.

### `:pythonic-string`, for `pythonic-string-syntax`

Text between three double quotes (or four, when a fourth follows the third) is one
string with no escapes, and the docstring rules count it as a docstring. A string
that is never closed is code that was not read.

### `:curry-compose`, for `curry-compose-reader-macros`

`{ }`, `[ ]`, `«»` and `‹›` hold forms, and each of these characters splits a
token. The forms are checked like the arguments of a function call. The function
of `{ }` (the first element, or the second after a non-negative integer) and the
first element of `«»` and `‹›` is a name, and the lists directly inside `‹›` are
not calls. Rules that check calls do not check a bracket form as a call, such as
`{eval _}`. A bracket that is never closed, closed by another sign or has no
opening is code that was not read, not a `parse-error`.

## Configuration

Create `.mallet.lisp` in your project root:

```lisp
;; Define reusable presets
(:mallet-preset :strict
 (:extends :default)
 (:enable :line-length :max 100)
 (:enable :consecutive-blank-lines :max 2))

(:mallet-preset :ci
 (:extends :strict)
 (:enable :function-length)
 (:enable :cyclomatic-complexity :max 15))

;; Project configuration
(:mallet-config
 (:extends :strict)

 ;; Ignore files/directories (uses glob patterns)
 (:ignore "**/example.lisp"         ; ignore at any level
          "**/*-generated.lisp"     ; ignore generated files
          "vendor/**/*.lisp")       ; ignore vendor directory

 ;; Enable a rule with a custom severity override (wins over :set-severity)
 (:enable :cyclomatic-complexity :severity :warning)

 ;; Disable specific rules
 (:disable :constant-naming)

 ;; Override severity for all rules in a category.
 ;; Per-rule :severity (above) takes precedence over :set-severity.
 (:set-severity :metrics :info)

 ;; Path-specific overrides
 (:for-paths ("tests")
   (:enable :line-length :max 120)
   (:disable :unused-variables)))
```

A `:mallet-config` without `:extends` starts from `:default` (your own `:default` preset if you
define one). Write `(:extends :none)` to start from no rules. A `:mallet-preset` without
`:extends` starts empty.

A severity is `:error`, `:warning` or `:info`. A config file with a mistake is rejected (exit
3), presets that the run does not use included:

- `:mallet-config` takes `:extends`, `:enable`, `:disable`, `:set-severity`, `:ignore`,
  `:for-paths` and `:reader-syntax`
- `:mallet-preset` takes `:extends`, `:enable` and `:disable`
- `:for-paths` takes `:enable`, `:disable`, `:set-severity` and `:reader-syntax`
- `:reader-syntax` takes one ID, `:pythonic-string` or `:curry-compose`
- `:disable` takes exactly one rule name
- one `:mallet-config`, `:mallet-preset` or `:for-paths` cannot both `:enable` and `:disable` a
  rule

**User-defined presets:**

Define named presets with `:mallet-preset` to create reusable rule sets. Presets compose via `:extends`:

```lisp
;; Customize the default by shadowing the built-in
(:mallet-preset :default
 (:extends :default)
 (:enable :line-length :max 120)
 (:enable :consecutive-blank-lines))
```

A user-defined `:default` is picked automatically when no `--preset` flag is given. Use `--preset <name>` on the CLI to select any preset.

**Built-in presets:**

- `:default` - Only universally-accepted rules (catch mistakes, not enforce style)
- `:strict` - `:default` plus opinionated best-practice rules
- `:all` - Every built-in rule except `:package-entry`, which needs configuration (for exploration)
- `:none` - No rules enabled (build up from scratch)

**Path overrides:**

Use `:for-paths` to apply different rules to specific directories or files:
- Directory names: `"tests"` → matches `tests/**/*.{lisp,asd}`
- Glob patterns: `"src/**/*.lisp"` → matches pattern exactly

A `:for-paths` applies over the whole `:mallet-config`, so where you write it among the other
directives does not matter. When a file matches several, the first one written applies.

`:set-severity` inside `:for-paths` applies to the files of those paths, over the severity they
would have otherwise, except for a rule whose severity an `:enable` in the same `:for-paths` or
the command line states.

A run uses one config file. Mallet finds it by walking up from the first linted file in path
order to that file's project root, and applies it to every linted file.

**Configuration precedence:**

Settings apply in levels, each over the ones before it:

1. the presets of the `:extends` chain, the extended one before the one extending it
2. `:mallet-config`
3. the matching `:for-paths`
4. the command line (`--enable`, `--disable`)

The last level that enables or disables a rule decides whether it runs. A rule enabled again,
also after being disabled in between, keeps each option and the severity it had, except those
the later level states (for severity, by `:severity` or `:set-severity`). At one level, enabling
and disabling the same rule is an error (exit 3): remove one of the two.

Example: `mallet --enable line-length:max=80 src/` overrides the `:max` that `.mallet.lisp` gives
`:line-length` and keeps its severity.

## Package entry rule

`:package-entry` keeps code outside a group of packages on the group's entry package. It is off
unless you enable it: `:default`, `:strict` and `:all` do not include it. Write one line in
`:packages` for each group that has packages below it:

```lisp
(:mallet-config
 (:enable :package-entry
  :packages (("app/part/*" :private :entry "app/part")
             ("app/lang/*" :public :reason "app/language names each language's entry")))
 (:for-paths ("tests")
   (:disable :package-entry)))
```

[RULES.md](RULES.md#package-entry) describes the lines and what the rule checks.

`:for-paths` can disable the rule for a path, or give it another list. That list replaces the
whole `:packages` list, so write every line again. Only the first `:for-paths` that matches a file
applies: if you already have one for `tests`, write `(:disable :package-entry)` inside it.

## Suppressing Violations

Use `#+mallet` with `declaim` or `declare` to suppress specific rules. The `#+mallet` flag makes suppressions invisible during normal code loading.

**Suppress next form:**
```lisp
#+mallet
(declaim (mallet:suppress-next :missing-else))
(defun foo () (if x (print "yes")))  ; Suppressed
```

**Suppress region:**
```lisp
#+mallet
(declaim (mallet:disable :line-length))
(defun foo () ...)  ; Rules disabled
(defun bar () ...)  ; Rules disabled
#+mallet
(declaim (mallet:enable :line-length))
```

Whether a rule is off at a place follows the last `disable` or `enable` before it that names the rule or `all`, in this form and in the comment form. After `disable all`, `enable line-length` turns only that rule back on; after `disable line-length`, `enable all` turns every rule back on. Repeated `disable`s do not add up: one `enable` ends them.

**Suppress in scope:**
```lisp
(defun foo ()
  #+mallet
  (declare (mallet:suppress :unused-variables))
  (let ((unused 1)) ...))
```

**Suppress all rules:**
```lisp
#+mallet
(declaim (mallet:suppress-next :all))
(defun generated-code () ...)
```

### Inline Comment Directives

Mallet also supports lightweight inline comment directives as an alternative to `#+mallet` forms.

**Suppress the next form** (trailing same-line or standalone comment):
```lisp
(let* ((x (foo))) x) ; mallet:suppress needless-let*

; mallet:suppress missing-else
(if condition (do-something))
```

**Suppress with a reason** (using `--`):
```lisp
(let* ((x (foo))) x) ; mallet:suppress needless-let* -- legacy API shape
```

**Suppress a region** (disable/enable pair):
```lisp
; mallet:disable line-length
(defun foo () (very-long-expression-that-cannot-be-shortened-for-technical-reasons))
(defun bar () (another-long-expression))
; mallet:enable line-length
```

A `mallet:disable` without a matching `mallet:enable` applies to the end of the file, for every rule it names. Write white space after `suppress`, `disable` or `enable`: a longer word, such as `mallet:disable-next-line`, is not a directive.

**Multiple rules in one directive**:
```lisp
; mallet:suppress needless-let* unused-variables
```

Rule names and the words `mallet:suppress`, `mallet:disable` and `mallet:enable` are case-insensitive. Every directive reads a name written as a keyword, string or symbol, with or without a package prefix. A `; mallet:suppress` on its own line suppresses violations on the immediately following form: above a top-level form, that form; inside a form, only the next element of the list that holds the comment (a binding, a clause, a quoted form, or a whole `#+`/`#-` form). With no element after it, it covers nothing. When placed as a trailing comment on a line inside a form, it suppresses the violations reported on that line and nothing else. Text and token rules work by lines, so a form on the same line as the covered one shares its line for them.

> **Note:** Trailing same-line suppress is reliable only for single-line forms. For multi-line forms, place the `; mallet:suppress` on a standalone line immediately before the form.

> **Note:** Stale suppressions (directives that don't match any actual violation) are flagged by the `:stale-suppression` rule, as is a directive that names a rule that is not loaded. See [RULES.md](RULES.md) for details.

## Rules

See [RULES.md](RULES.md) for the complete list.

## Project layout

The reader, lint engine, built-in rules, and application integration live under
`core/`. The command-line argument parser is `src/main.lisp`. Run `make test`
for core specs in `spec/` and application and CLI tests in `tests/`.

## License

MIT License - see [LICENSE](LICENSE)

## Bundled Libraries

Mallet bundles the following Common Lisp libraries for standalone distribution:

- **acclimation** - Internationalization/localization (BSD 2-Clause)
- **alexandria** - Utility library (Public Domain/MIT)
- **cl-ppcre** - Regular expressions (BSD 2-Clause)
- **closer-mop** - Meta-Object Protocol compatibility (MIT)
- **eclector** - Common Lisp reader (BSD 2-Clause)
- **trivial-glob** - Shell-style glob pattern (MIT)

See [THIRD-PARTY-LICENSES](THIRD-PARTY-LICENSES) for full license texts.
