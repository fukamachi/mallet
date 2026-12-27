# Command line

`mallet --help` lists the options.

## Basic Linting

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

## CLI Rule Configuration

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

### Severity levels

For `--fail-on`:

- `error` - Objectively wrong code
- `warning` - Likely bugs or dangerous patterns (exit 1 by default)
- `info` - Style preferences, metrics, and formatting suggestions

**Output:** lines and columns start at 1. The violations of a file are listed in line order,
then column order.

### Exit codes

- `0` - No violations at or above the `--fail-on` threshold
- `1` - One or more violations at or above the threshold
- `2` - Runtime failure (unhandled error or I/O failure, for example a file that cannot be read or decoded)
- `3` - Usage error (unknown flag, missing argument, invalid file, any mistake in a config file)

`--init` writes a config for an existing project; see [Adopting Mallet](adopting.md).

`--fix`, `--fix-dry-run` and `--init` exit with `3` on [Lisps other than SBCL](installation.md#other-lisps).

## Auto-Fix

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
