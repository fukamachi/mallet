# Using Mallet

This guide is for coding agents and others who run Mallet on code they change.
`mallet --help` lists the options.

## Checking your changes

```sh
mallet --format line src/users.lisp tests/users.lisp   # the files you changed
mallet --format line src tests                         # whole directories
```

Each violation is one line, `file:line:column: severity: message [rule]`;
[RULES.md](../RULES.md) describes the rule it names.

Exit status `0` means no violation at or above the `--fail-on` level (default `warning`),
`1` means there is one, and `2` or `3` mean the run failed. Lower-level violations are still
printed with exit status `0`, so read the output too. [Command line](cli.md) has the options.

**A clean result does not cover code Mallet could not read.** `--verbose` lists on stderr what it
did not check. Before calling a changed file fine, also load it or run its tests. See
[Known limitations](adopting.md#known-limitations), and [Reader syntax](reader-syntax.md) if the
project uses pythonic strings or curry-compose brackets.

## Fixing

Only some violations can be [fixed automatically](cli.md#auto-fix). `--fix-dry-run` shows which:
the lines marked `[FIXED]` are what `--fix` would change. Fix the others by hand.

## Accepting a violation

When the code is right as written, suppress that rule at that place and give the reason:

```lisp
;; mallet:suppress no-eval -- evaluates what the user types at the REPL
(defun evaluate-input (form)
  (eval form))
```

[Suppressing Violations](suppression.md) has the other forms and what each one covers.

## What not to do

Never weaken a config to get a pass. Do not turn a rule off in `.mallet.lisp` to get a clean
run, and do not run `mallet --init` for that. `--init` is for [adopting Mallet](adopting.md) on
existing code: it writes a config that turns off, for the whole project, every rule that reports
something now, so new violations of those rules go unnoticed too.
