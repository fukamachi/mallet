# Migration

## 0.10

From 0.9.3. In the messages below, `<dir>` stands for your project directory.

### The shortest path

1. Before updating, keep what 0.9.3 says, from the project root and with the options your CI
   uses: `mallet --format line . > before.txt; echo $?`
2. Install 0.10.0 ([Installation](installation.md)); `mallet --version` prints
   `Mallet version 0.10.0`.
3. If your `.mallet.lisp` has a `:mallet-config` without `:extends`, add `(:extends :none)`
   to it ([why](#a-config-without-extends-adds-to-the-default-rules)).
4. Run `mallet --format line . > after.txt; echo $?`, with the same options as in step 1. With
   `:strict` or `:all` (as an option or in `:extends`), expect `runtime-intern` reports; step 3 does
   not change them. On exit status 3, fix what the message names and repeat.
5. Compare `after.txt` with `before.txt`. Every column is one higher, so expect every line to differ.
   Look for `parse-error` and `stale-suppression`, then for rules that are new to a file.
6. If CI runs `-a` or `--preset all`, add `--fail-on info`.
7. Run `mallet --fix-dry-run .` before the first `--fix`.

The changes follow, the ones most projects meet first. "Keep" says how to get the 0.9.3
behavior back.

## Most projects will meet these

### Code that was clean gets new reports

Notice: exit status 1 and reports such as these.

```text
warning     Use 'let' instead of 'let*' when bindings don't depend on each other  needless-let*
warning     Avoid using ignore-errors; use handler-case to handle specific conditions  no-ignore-errors
warning     Component name should be string "a", instead of symbol :a  asdf-component-strings
warning     Avoid using cl:intern at runtime  runtime-intern
```

Each of these lines is clean on 0.9.3 and reported by 0.10 (`runtime-intern` under `--strict`
or `-a`):

| Before | After |
|---|---|
| `(defun g (x) (cond ((let* ((y x)) y) 1) (t 2)))` | `(defun g (x) (cond ((let ((y x)) y) 1) (t 2)))` |
| `(defsystem "a" :perform (test-op (o c) (ignore-errors (run))))` in `a.asd` | `(defsystem "a" :perform (test-op (o c) (run)))` |
| `(defsystem "a" :components (#.(identity 1) (:file :a)))` in `a.asd` | `(defsystem "a" :components (#.(identity 1) (:file "a")))` |
| `(defun key (name) (intern name :keyword))` | a `; mallet:suppress runtime-intern` line above it |

Also new: unused parameters of `flet` and `labels` functions (`unused-variables`), `otherwise` in
`ccase` and `ctypecase` (`wrong-otherwise`), error strings that contain a colon
(`error-without-custom-condition`, under `--strict` or `-a`), an unqualified `intern`, and
`symbolicate`, `make-keyword` and `format-symbol` in a package that `:use`s Alexandria
(`runtime-intern`), and more code in backquoted templates, `cond` tests and `.asd` files. Also new
and on by default: a `defgeneric` with both `&optional` and `&key` (`mixed-optional-and-key`, an
error), an import whose name appears elsewhere only as a whole string (`unused-imported-symbols`),
`#'eval` (`no-eval`), and more code in forms that contain `#.`. The forms inside `{ }`, `[ ]`, `«»`
and `‹›` are checked after `(in-readtable :curry-compose-reader-macros)`.

Keep: there is no switch for the old coverage. `(:disable :needless-let*)` in the config, or
`--disable needless-let*`, turns a whole rule off.

### A config without `:extends` adds to the default rules

Notice: reports from rules the config never enabled, and exit status 1.

0.9.3 ran only what this enables; 0.10 runs the `:default` rules too (your own `:default`
preset if you define one):

```lisp
(:mallet-config
 (:enable :line-length))
```

Keep:

```lisp
(:mallet-config
 (:extends :none)
 (:enable :line-length))
```

A config with only `:disable` lines ran no rules on 0.9.3. A `:mallet-preset` without
`:extends` still starts empty.

### A mistake in a config file exits with status 3

Notice: `Error: Failed to parse config file: <dir>/.mallet.lisp` followed by a `Cause:`, and
exit status 3. 0.9.3 accepted the mistakes below (exit 0) or,
for an unknown rule option or a value of the wrong type, stopped with `Fatal error:` and status 2. Presets the run does not use are checked too.

Keep: there is no way. Correct the config.

| Before | `Cause:` | After |
|---|---|---|
| `(:disable :file-read-error)` | `Unknown rule name in :disable: :FILE-READ-ERROR` | remove the line |
| `(:disable :no-such-rule)` | `Unknown rule name in :disable: :NO-SUCH-RULE` | remove the line |
| `(:disable "no-eval")` | `Unknown rule name in :disable: "no-eval"` | `(:disable :no-eval)` |
| `(:disable :no-eval :no-tabs)` | `:disable takes one rule name and nothing else` | `(:disable :no-eval) (:disable :no-tabs)` |
| `(:disable)` | `(:disable) names no rule` | remove the line |
| `:disable` | `Expected a directive as a list, but got: :DISABLE` | remove it |
| `(:enable :line-length :severity :warn)` | `Rule line-length :severity expects :error, :warning or :info, but got: :WARN` | `:severity :warning` |
| `(:enable :line-length :maxx 80)` | `Rule line-length has no option :MAXX` | `:max 80` |
| `(:enable :line-length :max -1)` | `Rule line-length option :MAX expects (INTEGER 0), got -1` | `:max 80` |
| `(:enable :cyclomatic-complexity :variant :foo)` | `Rule cyclomatic-complexity option :VARIANT expects (MEMBER :STANDARD :MODIFIED), got :FOO` | `:variant :modified` |
| `(:for-paths ("x") (:extends :all))` | `:EXTENDS does nothing inside :for-paths` | move it out of `:for-paths` |
| `(:for-paths ("x") (:ignore "y"))` | `:IGNORE does nothing inside :for-paths` | move it out of `:for-paths` |
| `(:enable :no-eval) (:disable :no-eval)` | `Rule no-eval is both enabled and disabled at the same level` | remove one |
| `(:mallet-preset :p (:ignore "x"))` | `A :mallet-preset takes :extends, :enable or :disable, but got: :IGNORE` | move it to `:mallet-config` |
| `(:mallet-preset :p (:enable :nope))` | `Unknown rule name: NOPE` | remove the line |

`--init` of 0.9.3 wrote `(:disable :file-read-error)` when it met a file it could not read;
remove that line. A config without `:extends` also fails now when your own `:default` preset
has a mistake.

### `-a` and `--preset all` no longer fail on `info`

Notice: a run with only `info` reports, such as `✗ 1 problem (1 info)`, exits 0 instead of 1.

```bash
mallet -a src                   # before
mallet -a --fail-on info src    # after, to keep the exit status
```

`package-entry` is new and is in no preset; `-a` does not run it.

### The docstring rules report only exported definitions

Notice: fewer reports, and the message starts with `Exported`, as in
`Exported DEFUN g is missing a docstring`. This covers `missing-docstring`,
`missing-variable-docstring` and `missing-struct-docstring`; all are now `info`. A 0.9.3 config
with `:exported-only t` reported them as `warning` and failed the run; on 0.10 that run exits 0.
Keep that with `(:enable :missing-docstring :severity :warning)`.

```lisp
(:mallet-config                          ; before: every definition
 (:enable :missing-docstring))
```

```lisp
(:mallet-config                          ; after, to keep every definition
 (:enable :missing-docstring :exported-only nil))
```

Write the same option for the other two, or pass
`--enable missing-docstring:exported-only=nil`. Add `:severity :warning` if you want them to
fail a run without `--fail-on info`.

## Config

### A rule enabled again keeps its options and severity

Notice: reports at a limit or severity set in a preset you extend.

```lisp
(:mallet-preset :p (:enable :line-length :max 40))
(:mallet-config (:extends :p) (:enable :line-length))              ; before: max 100
(:mallet-config (:extends :p) (:enable :line-length :max 100))     ; after, to keep it
```

The same holds for `:severity` (write `:severity :info` to reset it) and `:category`, across
presets, `:mallet-config`, `:for-paths` and `--enable`.

### `:for-paths` applies over the whole `:mallet-config`

Notice: in the paths of a `:for-paths`, reports from a rule enabled further down.

```lisp
(:mallet-config
 (:extends :none)
 (:for-paths ("a.lisp") (:enable :line-length :max 30))
 (:enable :missing-else))        ; before: not applied to a.lisp
```

Keep: add `(:disable :missing-else)` inside that `:for-paths`.

### `:set-severity` works inside `:for-paths`

Notice: in those paths the severity changes, and so can the exit status.

```lisp
(:mallet-config
 (:extends :default)
 (:for-paths ("a.lisp") (:set-severity :style :info)))   ; before: no effect
```

Keep: remove the `:set-severity` from the `:for-paths`.

### Suppression comments and declarations

Notice: reports under a directive, or `stale-suppression`:

```text
suppression for because has no effect: no rule of this name is loaded
suppression for :MISSING-ELSE has no effect (no matching violation found)
mallet:suppress in declaim has no effect; write (declaim (mallet:suppress-next ...)) before the form, or (declare (mallet:suppress ...)) in its body
```

| Before | After |
|---|---|
| `; mallet:suppress no-eval because the REPL needs it` | `; mallet:suppress no-eval -- the REPL needs it` |
| `(when t ; mallet:suppress missing-else` covered the form | put the comment on the line of the `if`, or on its own line above it |
| `(declaim (mallet:suppress :missing-else))`, which never covered anything | `(declaim (mallet:suppress-next :missing-else))` before the form |
| `; mallet:disable-next-line missing-else` | `; mallet:suppress missing-else` |
| `(declare (mallet:suppress-function :missing-else))` in a function body | `(declare (mallet:suppress :missing-else))` in the same place |
| `disable`, `disable`, `enable` left the rule off | keep one `disable`, remove the rest |

`(declaim (mallet:suppress-function :missing-else f))` before the definition of `f` now works for
`defun`, `defmacro` and `defmethod`.

Also: `(declaim (mallet:disable :all))` now hides text rules such as `trailing-whitespace`, and
`disable` with no `enable` lasts to the end of the file for every rule. `stale-suppression`
also reports a `disable` that hides nothing.

Keep: there is no way to read directives as 0.9.3 did; `(:disable :stale-suppression)` only
silences the reports about them.

### `runtime-intern` no longer reports `unintern`

Notice: `--enable runtime-intern` alone says nothing about `(cl:unintern 'x)`, and a
suppression of `runtime-intern` for it is reported as stale.

```bash
mallet --enable runtime-intern src                               # before
mallet --enable runtime-intern --enable runtime-unintern src     # after
```

Rename such a suppression to `runtime-unintern`.

### Code that is not compiled is skipped

Notice: reports disappear. Form rules say nothing under `#+nil` or `#+(or)`. `no-eval` skips
`defmacro` bodies, and `no-eval`, `runtime-unintern` and `no-ignore-errors` skip `eval-when` forms
without `:execute` or `eval`. Also gone: a report that holds for some features only, such as
`missing-else` on `(if x 1 #-sbcl 2)`; an import or local nickname reported as unused though written
as a keyword, as in `(:import-from :b :res-cookies)` or `:al`; and a parameter that only a later
`&aux` reads. Keep: there is no way. Remove suppressions that became stale.

```lisp
#+nil (defun h () (if t 1))     ; before: missing-else; after: no report
```

### Other changes in reports

Notice: a run that fails on a line it passed before, or a suppression reported as stale.

More reports:
- `no-eval`: `'eval` where a standard function takes a function.
- `',(...)` inside a backquote is checked.
- `unused-variables`: variables whose names differ only in case, and the unused one of two `let*`
  bindings of the same name, and an outer variable that `loop for x = x` hides.
- Under `--strict` or `-a`: `&allow-other-keys` in `defgeneric` (`no-allow-other-keys`), and unused
  variables of `loop ... using`.

Fewer reports:
- `bare-float-literal` in Coalton code.
- Quoted lists that contain `#.`.
- An outer variable used only to initialize a `do` or parallel `loop` variable.
- An import that `uiop:define-package` re-exports.
- A variable or local function whose name is in code Mallet skipped in its scope.
- An unused local nickname whose name appears elsewhere in code, and an unused import written as
  a keyword, such as `(:import-from :a :split)` next to `(ppcre:split ...)`.
- An unused variable bound by a `let` of another package, such as `serapeum:let`.
- Form rules under `#-` on a form that holds `#.`, such as `#-sbcl (defun f (x) #.(g) (if x 1))`.
- Form rules after `#+x (in-package :p) #-x (in-package :q)` when `p`, `q` or the package in effect before
  them does not use `common-lisp`.
- `double-colon-access` and `bare-float-literal` after a reader syntax Mallet does not know, such
  as `#"length"`: they no longer check the rest of the file.

`--verbose` lists the code Mallet did not check.

Keep: there is no way. Fix or suppress the new ones, and remove the stale suppressions.

JSON output stays valid when a message or path holds a control character. To find exports and test packages,
and before `--fix`, Mallet reads the project up to 100,000 directory entries, 4 MiB per file and
64 MiB of source; it no longer runs `rg` or `grep`. For exports and test packages,
[Configuration](configuration.md#which-files-are-read-for-package-definitions) says which
files that is.

## Command line

### One preset choice, and no rule both enabled and disabled

Notice: exit status 3 and a message like these.

```text
Error: Invalid value '--strict' for option --all
Expected: --all and --strict are mutually exclusive; choose one.
Error: Invalid value 'missing-else' for option --disable
Expected: --enable and --disable both name missing-else; remove one of the two.
```

```bash
mallet --all --strict src                                       # before: ran --strict
mallet --strict src                                             # after
mallet --enable missing-else --disable missing-else src         # before: the rule ran
mallet --enable missing-else src                                # after
```

With `--strict --all`, 0.9.3 ran `--all`; keep that with `--all --fail-on info`.

### A quoted glob is expanded

Notice: a quoted glob linted nothing on 0.9.3 (`✓ No problems found.`, exit 0). 0.10 lints what
it matches, and one that matches nothing is `Error: File not found: nomatch*.lisp`, exit 3.

```bash
mallet 'src/**/*.lisp'      # before: linted nothing
mallet 'src/**/*.lisp'      # after: lints the files
```

Keep: there is no way. Remove a glob that matches nothing from the command.
`mallet:expand-file-args` expands a glob too.

### `--none` runs only what `--enable` names

Notice: with `--config`, the config's rules no longer report.

```bash
mallet --none --config .mallet.lisp src            # before: ran the config's rules
mallet --config .mallet.lisp src                   # after, with (:extends :none) in the config
```

A discovered config now also applies under `--none`: its `:ignore` patterns, and the options
and severity of the rules `--enable` names. Keep that part by passing a `--config` file that
holds only `(:mallet-config)`.

### `--enable` and `--disable` win over the config

Notice: `--enable` or `--disable` now changes files a `:for-paths` matches, and `--enable` runs
a rule that `:mallet-config` disables and its preset enables.

```bash
mallet --disable line-length a.lisp     # before: a :for-paths could still report line-length
mallet a.lisp                           # after, to keep the :for-paths setting
```

With `(:extends :default)` and `(:disable :missing-else)` in the config, `mallet --enable missing-else src` reported
nothing on 0.9.3 and reports on 0.10. Keep: drop the `--enable`.

### `--fix` changes less and fails more

Notice: exit status 1 or 2 where `--fix` or `--fix-dry-run` ended with 0.

| Case | 0.9.3 | 0.10 |
|---|---|---|
| read-only file, `--fix-dry-run` | exit 0 | `Could not write <dir>/a.lisp: Source file is read-only.`, exit 2 |
| symlink named on the command line, `--fix` | fixed the target | `Source path is not a regular file.`, exit 1 |
| broken file | fixed around it | left unchanged, exit 1 |
| import named only inside a longer string | deleted | kept, `cannot be auto-fixed`, exit 1 |

Before: `mallet --fix link.lisp`. After: `mallet --fix real.lisp`. A symlink found in a
directory stops with 1 too (0.9.3 replaced it with a regular file); name the real files or `:ignore` the link. 0.10 also keeps other
imports that may be in use, and no longer deletes the closing parenthesis of a `defpackage`.
Keep: there is no way.

### `--init` refuses a broken file

Notice: `error: File ends before this form is complete [parse-error]`, exit status 1 and no
config written; 0.9.3 wrote one. Fix the file, or leave it out:

```bash
mallet --init src broken.lisp     # before
mallet --init src                 # after
```

`--init` also no longer writes `(:disable :file-read-error)` for an unreadable file.

### New in options

`--verbose` lists the code Mallet did not check. Pythonic strings are read after
`(in-readtable :pythonic-string-syntax)`. `:reader-syntax` in `.mallet.lisp` names a [reader
syntax](reader-syntax.md) for files without `in-readtable`. `--enable rule:option=value` accepts
decimals and `true`/`false`. `--list-rules` also shows `package-entry`.

## Output

### Columns start at 1

Notice: every column is one higher, in `text`, `line` and `json` output.

```text
3:12     warning     before
3:13     warning     after
```

Keep: there is no way. Subtract 1 in a tool that added 1 to the column.

### Order, lines and file names

The reports of a file are now in line order, then column order. `missing-final-newline` is on
the last line with column 1 (0.9.3 counted one line less when the file had no final newline). In
JSON, `"file"` is the name on disk. A definition nested in another form or behind `#+` is reported
on its own line, not on that of the outer form. Keep: there is no way; sort or match in your tool.

| Output | 0.9.3 | 0.10 |
|---|---|---|
| no newline at the end of a 3-line file | `a.lisp:2:0` | `a.lisp:3:1` |
| JSON name of `x[1].lisp` | `"x\\[1].lisp"` | `"x[1].lisp"` |

## CI

### Exit status and version

Notice: the job turns red, or green, with the same command.

- 1 for [new reports](#code-that-was-clean-gets-new-reports) and for a broken file, which
  0.9.3 passed:
  `File ends before this form is complete  parse-error`, `Unmatched closing parenthesis` or
  `Block comment is not closed`.
- 3 for a config or command-line mistake.
- 0 for `-a` with only `info` reports.

`parse-error` is reported only when Mallet reads the forms, which it does when an enabled rule
needs them: with `(:extends :none)` and nothing enabled, or only text rules such as `line-length`,
a broken file is not reported. If a file is broken on purpose, such as a
test fixture, add `(:ignore "path/to/file.lisp")`.

```bash
mallet -a src                   # before: info reports failed the job
mallet -a --fail-on info src    # after
```

Keep: the other two have no switch. To stay on 0.9.3 while you move, set
`MALLET_VERSION=0.9.3` for the [install script](installation.md).

On a very large tree, the project read now has limits and prints
`Project read for <dir> exceeded the limit of ...`; rules may then report less.

## Lisp API

### Package `mallet` exports less

Notice: a read error such as `Symbol "MAKE-RULE" not found in the MALLET package.`

Gone: `analyze-text`, `parse-args`, `parse-forms`, `print-list-rules`, `tokenize`, `make-rule`,
the `config`, `rule`, `form` and `token` classes and all their `form-`, `rule-` and `token-`
accessors. Internal packages such as `mallet/config` moved under `mallet/core/`. Keep: there is
no way.

```lisp
;; before
(mallet:make-config :rules (list (mallet:make-rule :line-length :max 80)))
;; after
(mallet:make-config :rules '((:line-length :max 80)))
```

`mallet/rule:make-rule` defines a new rule; it does not replace the old function.
`make-config` takes `:for-paths` directives as `:path-rules`, and `load-config` returns a value
to pass to `:config` only. `suppress`, `suppress-next`, `suppress-function`, `disable` and
`enable` are now exported.

`make-config` now checks its arguments as a config file is checked. Notice: an error such as
`Unknown rule name in :disable: :NOPE`. Keep: there is no way.

```lisp
(mallet:make-config :disabled-rules '(:nope))       ; before: ignored
(mallet:make-config :disabled-rules '())            ; after
```

### `violation-column` and `violation-fix`

Notice: columns are one higher, and `violation-fix` returns a character-range edit instead of a
`violation-fix` structure with lines.

```lisp
(mallet:violation-column violation)          ; before: counted from 0
(1- (mallet:violation-column violation))     ; after, to keep that number
```

Keep the old fix structure: there is no way.
