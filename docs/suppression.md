# Suppressing Violations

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
(defun foo () (format t "A line that is longer than the limit of line-length, which is one hundred characters"))  ; Rules disabled
(defun bar () (format t "Another line that is longer than the limit of line-length, one hundred characters"))  ; Rules disabled
#+mallet
(declaim (mallet:enable :line-length))
```

Whether a rule is off at a place follows the last `disable` or `enable` before it that names the rule or `all`, in this form and in the comment form. After `disable all`, `enable line-length` turns only that rule back on; after `disable line-length`, `enable all` turns every rule back on. Repeated `disable`s do not add up: one `enable` ends them.

**Suppress in scope:**
```lisp
(defun foo ()
  #+mallet
  (declare (mallet:suppress :unused-variables))
  (let ((unused 1)) (list)))
```

**Suppress all rules:**
```lisp
#+mallet
(declaim (mallet:suppress-next :all))
(defun generated-code () (eval '(list 1)))
```

## Inline Comment Directives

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
(defun foo () (very-long-expression-that-cannot-be-shortened-for-technical-reasons :and-its-arguments t))
(defun bar () (another-long-expression :with-enough-arguments-to-pass-the-limit-of-one-hundred-characters t))
; mallet:enable line-length
```

A `mallet:disable` without a matching `mallet:enable` applies to the end of the file, for every rule it names. Write white space after `suppress`, `disable` or `enable`: a longer word, such as `mallet:disable-next-line`, is not a directive.

**Multiple rules in one directive**:
```lisp
; mallet:suppress needless-let* unused-variables
(let* ((x 1) (y 2)) (list y))
```

Rule names and the words `mallet:suppress`, `mallet:disable` and `mallet:enable` are case-insensitive. Every directive reads a name written as a keyword, string or symbol, with or without a package prefix. A `; mallet:suppress` on its own line suppresses violations on the immediately following form: above a top-level form, that form; inside a form, only the next element of the list that holds the comment (a binding, a clause, a quoted form, or a whole `#+`/`#-` form). With no element after it, it covers nothing. When placed as a trailing comment on a line inside a form, it suppresses the violations reported on that line and nothing else. Text and token rules work by lines, so a form on the same line as the covered one shares its line for them.

> **Note:** Trailing same-line suppress is reliable only for single-line forms. For multi-line forms, place the `; mallet:suppress` on a standalone line immediately before the form.

> **Note:** Stale suppressions (directives that don't match any actual violation) are flagged by the `:stale-suppression` rule, as is a directive that names a rule that is not loaded. See [RULES.md](../RULES.md#stale-suppression) for details.
