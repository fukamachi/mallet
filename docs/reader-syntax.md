# Reader syntax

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

## `:pythonic-string`, for `pythonic-string-syntax`

Text between three double quotes (or four, when a fourth follows the third) is one
string with no escapes, and the docstring rules count it as a docstring. A string
that is never closed is code that was not read.

## `:curry-compose`, for `curry-compose-reader-macros`

`{ }`, `[ ]`, `«»` and `‹›` hold forms, and each of these characters splits a
token. The forms are checked like the arguments of a function call. The function
of `{ }` (the first element, or the second after a non-negative integer) and the
first element of `«»` and `‹›` is a name, and the lists directly inside `‹›` are
not calls. Rules that check calls do not check a bracket form as a call, such as
`{eval _}`. A bracket that is never closed, closed by another sign or has no
opening is code that was not read, not a `parse-error`.
