# Adopting Mallet on an Existing Project

For an existing project, start by generating a configuration file that captures the current violations as suppressions:

```bash
mallet --init src/
```

The command generates a `.mallet.lisp` in the project root so you can begin linting new changes without fixing the whole codebase at once. Review the generated config, remove suppressions as you clean up the code, and commit the file with the project.

Each suppression is a `:disable` line for one rule, for the whole project:

```lisp
(:mallet-config
 (:extends :default)
 (:disable :missing-else) ; 1 violation
)
```

So new violations of that rule are not reported either, until you remove the line.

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
- `parse-error` is reported only when Mallet reads the forms, which it does when an enabled rule needs them.
- Mallet does not load your code, so it cannot read project-defined reader syntax.
  It skips a top-level form it cannot read, and drops the code after an unknown `#`
  character, without a report; `--fix` leaves such a file unchanged. Run with
  `--verbose` to list those places on stderr. After unknown syntax, an open or
  unmatched parenthesis is treated as code that was not read, not as an error.
  A bundled syntax is the exception: see [Reader syntax](reader-syntax.md).
- In a file that Mallet reads whole, your own reader macro can hide a use: in
  `(f ^a)`, Mallet sees the symbol `^a`, not `a`, so `--fix` can delete an import of
  `a` that is used only this way. Keep it by ending the line that names it in
  `:import-from` with `; mallet:suppress unused-imported-symbols`.
- A `#+` or `#-` on a package form (`in-package`, `defpackage`, `use-package`)
  can change what a name means. Mallet reads the package with and without that
  form. Where the readings disagree, rules are silent, and `--verbose` lists the
  top-level form.
