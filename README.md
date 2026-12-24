# Mallet

[![CI](https://github.com/fukamachi/mallet/actions/workflows/ci.yml/badge.svg)](https://github.com/fukamachi/mallet/actions/workflows/ci.yml)

A Common Lisp linter focused on catching real mistakes without enforcing subjective style preferences.

## Philosophy

Mallet works out of the box. Its default rules detect only clear issues—definite mistakes and widely accepted style problems. This keeps the output useful and free from noise.

Projects differ, and so do their rules. Mallet also provides a growing set of optional checks that you can enable as needed.

A simple start, with room to grow.

## Installation

```bash
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | sh
```

[Installation](docs/installation.md) covers versions, install locations, building from source and [Lisps other than SBCL](docs/installation.md#other-lisps), which lint but cannot `--fix` or `--init`.

## Usage

Given this `src/greet.lisp`:

```lisp
(defpackage #:greet (:use #:cl))
(in-package #:greet)

(defun greet (name)
  (let ((unused 1))
    (if name
        (format t "Hello, ~A~%" name))))
```

`mallet src` reports:

```console
$ mallet src

src/greet.lisp
  5:10     warning     Variable 'unused' is unused  unused-variables
  6:5      warning     Use 'when' or 'unless' instead of 'if' without else clause  missing-else

✗ 2 problems (2 warnings)
```

[Command line](docs/cli.md) covers targets, options, presets and exit codes.

### Auto-Fix

[Auto-Fix](docs/cli.md#auto-fix) lists what `--fix` changes.

## Configuration

Create `.mallet.lisp` in your project root; [Configuration](docs/configuration.md) covers it. For example:

```lisp
(:mallet-config
 (:extends :default)
 (:enable :line-length :max 100)
 (:for-paths ("tests")
   (:disable :unused-variables)))
```

### Package entry rule

[Package entry rule](docs/configuration.md#package-entry-rule) keeps outside code on a group's entry package.

### Reader syntax

[Reader syntax](docs/reader-syntax.md) covers pythonic strings and curry-compose brackets.

## Suppressing Violations

[Suppressing Violations](docs/suppression.md) covers every form of directive. For example:

```lisp
; mallet:suppress missing-else
(if condition (do-something))
```

## Adopting Mallet on an Existing Project

[Adopting Mallet](docs/adopting.md) starts with `mallet --init` and lists the known limitations.

## Rules

See [RULES.md](RULES.md) for the complete list.

## Documentation

- [Migration](docs/migration.md): moving a 0.9.3 setup to 0.10.
- [Installation](docs/installation.md): releases, source builds and the project layout.
- [Command line](docs/cli.md): targets, options, presets, auto-fix and exit codes.
- [Configuration](docs/configuration.md): `.mallet.lisp`, path overrides, package entry and docstring rules.
- [Suppressing Violations](docs/suppression.md): `#+mallet` forms and comment directives.
- [Reader syntax](docs/reader-syntax.md): the bundled reader syntaxes.
- [Adopting Mallet](docs/adopting.md): an existing project and the known limitations.
- [Using Mallet](docs/agent-guide.md): the guide for coding agents.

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
