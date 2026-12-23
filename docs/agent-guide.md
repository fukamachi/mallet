# Using Mallet

This guide is for coding agents and others who run Mallet on code they change.
`mallet --help` lists the options, and [RULES.md](../RULES.md) describes the rules.

## Checking your changes

```sh
mallet --format line src/users.lisp tests/users.lisp   # the files you changed
mallet --format line src tests                         # whole directories
```

Exit status `0` means no violation at or above the `--fail-on` level (default `warning`),
`1` means there is one, and `2` or `3` mean the run failed. Lower-level violations are still
printed with exit status `0`, so read the output too.

**A clean result does not cover code Mallet could not read.** A file that ends inside a form,
string or `#|` comment is a `parse-error`, but a form using syntax Mallet does not know is skipped
without a report, and so is a break that follows such syntax. `--verbose` lists those places on
stderr, along with forms whose names mean different things with and without a `#+` / `#-`
package form. Before calling a changed file fine, also load it or run its tests.

Mallet reads pythonic strings and curry-compose brackets after an `in-readtable` form that
names their readtable. If a project uses one without that form, add
`(:reader-syntax :pythonic-string)` or `(:reader-syntax :curry-compose)` to `:mallet-config`
in `.mallet.lisp`, or inside a `:for-paths` for only those files.

A `.mallet.lisp` without `:extends` in its `:mallet-config` starts from `:default`;
`(:extends :none)` starts from no rules. A quoted glob such as `'src/**/*.lisp'` is expanded
by Mallet.

## Fixing

Only some violations can be fixed automatically. `--fix-dry-run` shows which: the lines
marked `[FIXED]` are what `--fix` would change. Fix the others by hand.

## Accepting a violation

When the code is right as written, suppress that rule at that place and give the reason:

```lisp
;; mallet:suppress no-eval -- evaluates what the user types at the REPL
(defun evaluate-input (form)
  (eval form))
```

The comment covers the whole form below it. A suppression or `mallet:disable` that hides
nothing is itself reported, unless the rule it names is turned off or is `stale-suppression`.
So is a directive that names no rule or is written where it is not applied; the message says
what to write instead. Rule names and the comment words are read in any case.
`mallet:disable` is different: it turns the
rule off up to the matching `mallet:enable`, or to the end of the file. The last
`disable` or `enable` naming the rule or `all` decides, so `enable x` after `disable all` turns
`x` back on. There is no next-line
directive: `mallet:disable-next-line` does nothing.

Do not turn a rule off in `.mallet.lisp` to get a clean run, and do not run `mallet --init`
for that. `--init` is for adopting Mallet on existing code: it writes a config that turns off,
for the whole project, every rule that reports something now, so new violations of those rules
go unnoticed too.
