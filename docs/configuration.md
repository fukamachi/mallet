# Configuration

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

## Which files are read for package definitions

Some rules need the package definitions of other files: which symbols a package exports and
which packages are test packages. Mallet reads them from the `.lisp` files of the linted
file's project. The project root is the nearest directory, at or above the file, that holds
`.git/`, `.hg/`, `.qlot/` or `qlfile`. Only when there is none, it is the nearest one that
holds `.mallet.lisp`, so a `.mallet.lisp` in a subdirectory of a repository does not narrow
what is read. The `.mallet.lisp` in your home directory is your own configuration and does
not mark a project.

A file with no such directory is outside any project. Mallet then reads only the `.lisp` files
directly in the file's directory, so it does not see package definitions in subdirectories.
To have them read, add an empty `.mallet.lisp` at the top of the tree. Mallet may then use it
as the run's config file, which with no directives keeps the defaults.

`--fix` also scans a wider set of files before it removes a name that another file may use.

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

[RULES.md](../RULES.md#package-entry) describes the lines and what the rule checks.

`:for-paths` can disable the rule for a path, or give it another list. That list replaces the
whole `:packages` list, so write every line again. Only the first `:for-paths` that matches a file
applies: if you already have one for `tests`, write `(:disable :package-entry)` inside it.

## Docstring rules

`:missing-docstring`, `:missing-variable-docstring` and `:missing-struct-docstring` are off in the default preset. `:exported-only` is on by default for all three, so they report only exported definitions, at `info`. To report every definition:

```bash
mallet --enable missing-docstring:exported-only=nil src/
```

[RULES.md](../RULES.md#exported-definitions) describes which definitions count as exported.
