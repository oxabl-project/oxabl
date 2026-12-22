# oxabl check, oxabl format and oxabl fix

Read this when you parse `oxabl check --json`, adopt oxabl on legacy code with a baseline, check include files, or pick a format style.

## check

```sh
oxabl check src/orders/post.p --json
oxabl check src --no-format
oxabl check src --no-preprocess
oxabl check src/orders/post.p -I src/inc --schema db/schema.df
oxabl check src --include-findings --json
```

- One path: a file or a directory. A directory walks the root extensions (default `p`, `w`, `cls`, `v`; `[workspace.sources].root_extensions`) and its `.i` files for context-free strict rules only.
- Preprocessing is on by default. `--no-preprocess` skips includes and `&IF` and floods `LINT0001`; use it only when include paths are not set up.
- `--no-lint` hides lint findings; parse and semantic errors still fail the gate. `--no-format` skips the drift channel.
- `--include-findings`: also report findings inside includes, once per including program, at the include's own path and line. They count toward the exit code. Not combinable with `--baseline`.
- `--fix` writes the preferred quick fixes (see Fix below).
- Exit: `0` clean; `1` any finding, drift or failed file; `2` usage or `oxabl.toml` error, a missing baseline, or nothing to check (both `[workspace.features]` off, or no ABL files found).

### JSON (`version` 7)

```text
{ "version": 7, "files_checked": 1, "lint_enabled": true,
  "diagnostics": [ { "path": "src/update.p", "code": "TX006", "severity": "warning",
      "source": "lint", "message": "variable `iCount` is defined without NO-UNDO",
      "help": "Add `NO-UNDO` to the definition.",
      "span": { "start": 16, "end": 22 },
      "start": { "byte": 16, "line": 1, "column": 17 },
      "end": { "byte": 22, "line": 1, "column": 23 },
      "fixes": [ { "title": "Add NO-UNDO", "preferred": true,
          "edits": [ { "path": "src/update.p", "span": { "start": 33, "end": 33 },
              "start": { "byte": 33, "line": 1, "column": 34 },
              "end": { "byte": 33, "line": 1, "column": 34 },
              "new_text": " NO-UNDO" } ] } ] } ],
  "format_enabled": true, "format": { "drifted": ["src/update.p"], "drifted_count": 1 },
  "preproc": [], "unjudged_symbols": 0, "failures": [] }
```

- `path` is as you passed it (relative to your current directory). Lines and columns are one-based. `help` is present only when the rule gives one.
- `severity`: `error`, `warning`, `info` or `hint`. All of them fail the gate.
- `fixes`: the quick fixes of a finding, preferred first, only when it has one. Each edit replaces the bytes `span` of its `path` with `new_text`; an empty span is an insertion. Apply all edits of one fix together. A finding in an include file, in an include file checked alone, in a file with a parse error, or in a file that another checked file includes has no fix. A fix never edits text that an include or a preprocessor name writes.
- `files_checked` counts the roots that were checked and the `.df` files that were linted (`version` stays 6).
- `failures`: files that could not be read or analysed (exit 1).
- `preproc`: include and preprocessor coverage warnings (no exit effect).
- Optional keys: `related`, `includers`, `fixes` on a row; `include_files_checked`, `include_diagnostics` (`--include-findings`), `baseline` (`--baseline`; then `diagnostics` holds only new findings), `summary` (`--summary`), `fragment_roots`.

### SARIF and GitHub annotations

```sh
oxabl check src --format sarif > oxabl.sarif
oxabl check src --format github
```

`--format text|json|sarif|github`; `--json` is `--format json`. `sarif` (2.1.0) and `github` (`::error file=...` lines) hold the findings of the JSON report with the same exit code; with `--baseline`, new findings only. SARIF columns are UTF-16 code units and paths are relative to the workspace root. Neither works with `--summary` or `--watch`. Use them for CI and review tools; parse `--json` yourself otherwise.

### Fix

```sh
oxabl check src --fix
oxabl check src --fix --fix-only TX006
oxabl check src --fix --fix-only missing-no-undo,unused-variable --json
```

- `--fix` applies the preferred fix of each reported finding and writes the file. A finding that `--baseline` hides is not fixed. A finding with no preferred fix (a choice of two fixes) is not fixed.
- A file is written only when all its fixes apply: no two edits change the same text, the token guard of the formatter holds for the whole file, the fixed text parses, and the file did not change on disk during the run. Otherwise it stays as it is and stderr says `not fixed <path>: <reason>`. The write goes through a temporary file and a rename, in the encoding of the file.
- stderr has one line for each file with fixes: `fixed <path>: 2 fixes`. With `--json` the report has `fix`: `{ "fixed": [ { "path": ..., "fixes": 2 } ], "not_fixed": [ { "path": ..., "reason": ... } ] }`.
- One pass. The findings, the format channel and the exit code are those of the files as they are after the fixes, so exit `0` means no finding is left.
- `--fix-only RULE` limits the fixes to these rules, by code or by name; repeat it or separate the rules with commas. An unknown rule is exit 2. `--fix` is not combinable with `--no-lint`, `--update-baseline` or `--watch`, and `--fix-only` needs `--fix` (exit 2).
- A fix is never offered in an include file, in a file with a parse error, in a file that another checked file includes, or in text that an include or a preprocessor name writes.

### Include files

- `oxabl check inc/defs.i` checks the include alone, as a fragment: names it does not define are treated as external and the unused-variable rules stay silent. stderr says so in a `note:`.
- A finding in an include from a context-free strict rule is reported in the include, not in each program that includes it.

### Baseline

```sh
oxabl check src --baseline oxabl-baseline.json --update-baseline
oxabl check src --baseline oxabl-baseline.json
```

- `--update-baseline` writes every current finding (it creates the file), drops fixed ones, keeps entries for files outside this run.
- A gated run reports only new findings and prints `baseline: N new, N baselined, N stale` on stderr. Stale entries do not fail, unless the ratchet is on.
- The ratchet (`--ratchet`, or `ratchet = true` in `[workspace.baseline]` of `oxabl.toml`) exits 1 for an entry whose finding is fixed or whose file is gone, and lists each one. Run `--update-baseline` to remove them. `--json` has `baseline.stale_entries`.
- An entry can hold a `reason` text that a person writes. `--update-baseline` keeps it while the entry matches.
- `--summary` with `--baseline` also counts the baselined findings by rule and by directory, to choose what to fix next.
- oxabl has no inline suppression comment (`// lint-ignore`). The baseline is the one list of accepted findings: commit it, and review a change that adds entries.
- Matching uses rule code, workspace-relative path and a hash of the first flagged line and the whole flagged span, so moving code does not unmatch it and an edit on any line of the span does.
- A version 2 file is still read. `--update-baseline` writes version 3, which an older oxabl refuses.
- A missing baseline file is exit 2. Update the baseline only when asked.

### .NET types

A project that uses .NET classes writes a catalog of them once, from its `assemblies.xml` and its assembly files, and names it in `oxabl.toml`:

```sh
oxabl dotnet-catalog --root .
oxabl dotnet-catalog --assemblies assemblies.xml --assembly-dir lib/assemblies --output .oxabl/dotnet-catalog.json
```

```toml
[workspace]
name = "my-project"

[dotnet]
catalog = ".oxabl/dotnet-catalog.json"
assemblies = "assemblies.xml"
assembly_dirs = ["lib/assemblies"]
```

With the catalog, `check` resolves .NET classes and reports `SEM0004`, a warning, for a member that a class of the catalog and its base types do not declare. Without it, no .NET name is judged. Run `oxabl dotnet-catalog` only when the task is about the catalog.

### Features switched off

`[workspace.features]` `diagnostics = false` or `format = false` turns a channel off; `check` prints a `note:` on stderr. No flag turns it back on.

## format

```sh
oxabl format src/orders/post.p
oxabl format src/orders/post.p --check
oxabl format src/orders/post.p --stdout
oxabl format src/orders/post.p --style oestandards
```

- One path. A directory formats `.p/.w/.cls/.v` under it (not `.i`); name an `.i` file to format it.
- In place it prints nothing and exits 0. `--check` writes nothing, prints `<file>: would reformat` and exits 1 when a file would change.
- A file it cannot format faithfully (parse errors, or a change beyond layout) is left byte-for-byte unchanged with a message, and the exit code stays 0, also with `--check`.
- Style: `--style oestandards|consultingwerk|<file.toml>` beats `[workspace.style]` in `oxabl.toml`, which beats the safe default. The table may start from a preset (`preset = "oestandards"` or `"consultingwerk"`), and the other keys of the table override it. Use the project's style; do not pass `--style` unless asked.
- It does not wrap long lines, rename, reorder or rewrite comments.

## fix

```sh
oxabl fix src/orders/post.p --keyword-case
oxabl fix src/orders/post.p --expand-abbreviations --check
oxabl fix src/orders/post.p --keyword-case --expand-abbreviations --stdout
oxabl fix src/orders/post.p --organize-usings --check
oxabl fix src/screens/main.w --strip-appbuilder
```

- `--keyword-case` and `--expand-abbreviations` change only the spelling of keywords, so a diff holds no layout change. `--keyword-case` writes them in the `keyword_case` of the style; `--expand-abbreviations` writes `DEF VAR` as `DEFINE VARIABLE`. At least one flag is required. The language server offers the same edits as the source actions `source.fixKeywordCase.oxabl` and `source.expandAbbreviations.oxabl`.
- `--organize-usings` sorts the `USING` statements (by name in lower case, in each group of adjacent lines; a wildcard never moves, no `USING` crosses one, and imports of one simple name keep their order, because the compiler takes the first import that gives a name), removes a `USING` that nothing uses and adds one that a `NEW` needs and one class of the include paths resolves. It keeps a `USING`, and prints why on stderr, when a name in a string, `DYNAMIC-NEW`, `DYNAMIC-CAST`, `Class:GetClass`, a `CAST` with a computed type, an include that did not resolve or a macro may need it, and it keeps each wildcard it cannot judge, also while the file writes a type name that nothing listed gives (a class of the same package, of the unnamed package or of `Progress.Lang` does not count, because the compiler gives a wildcard the name before them) or a branch that is not taken defines a macro. It adds no `USING` for a name that a kept wildcard may supply. Source action: `source.organizeImports.oxabl`.
- `--strip-appbuilder` removes the `&ANALYZE-SUSPEND` and `&ANALYZE-RESUME` lines and the `_UIB-CODE-BLOCK`, `_UIB-PREPROCESSOR-BLOCK` and `_XFTR` marker comments, and keeps all code. A `.w` file that has no markers no longer opens in the AppBuilder. Source action: `source.stripAppBuilder.oxabl`.
- It never changes an identifier, a string, a comment, the text of a preprocessor line or an include, a word of a file name (`RUN src/init.p` stays), a word of command text (`UNIX cp input.txt def.txt`, `OS-COMMAND`, `DOS`, and the program and arguments after `THROUGH`; a `VALUE(...)` argument is recased), or a class name (`NEW Log()`, `CAST(x, Variable)`, `AS Int` in a file with `USING`). A member after `:` and a word that the file declares as a name (a variable `procedure`, at every use) keep their spelling. An abbreviation that the file also uses as a name (a variable `term`, a call `LOG(x)`) stays as written.
- With `keyword_case = "Preserve"` (the default), `--keyword-case` has nothing to apply and exits 2. `--expand-abbreviations` then keeps the letter case of each word it replaces.
- Paths, `--stdout`, `--style` and the `[workspace.features]` switch are those of `format`. A file is replaced through a temporary file and a rename: a file that is not writable is refused, and the new file belongs to the user who runs the command. A file that does not parse is left unchanged with a message, and the exit code stays 0.
- `--check` writes nothing. It exits 1 when a file would change, and 3 when a file could not be checked: a tripped guard or an internal panic, or a file that does not parse. `--allow-unparsed` lets the parse case pass; a defect never passes.
- Run it on a file only when the task asks for keyword spelling, the `USING` block or the AppBuilder markup to change.

Docs: https://docs.oxabl.org/toolchain/commands/check/, https://docs.oxabl.org/toolchain/commands/format/
