# Oxabl

[![CodSpeed](https://img.shields.io/endpoint?url=https://codspeed.io/badge.json)](https://codspeed.io/oxabl-project/oxabl?utm_source=badge)


High performance oxidized tooling for Progress ABL, written in Rust.

## Unofficial

No affiliation with Progress.

## Project Roadmap

**Goal**: A high performance suite of tooling to make ABL development fast and effective, without a dependency on the ABL compiler.

### Tooling

These are the current high-priority goals for oxabl tooling. As it stands, oxabl has laid the groundwork for high-performance pre-processing, parsing, and semantic analysis. Next comes tooling on top of that.

- Library / embedding API
  - Use oxabl as a single Rust dependency — no wiring up the individual `oxabl_*` sub-crates
  - Curated umbrella surface: `oxabl::try_parse`, `try_analyze` + `AnalyzeOptions`, `try_format_source`, `render_diagnostics`, serde-serializable diagnostics, a streaming `Lexer` iterator, and `Schema::from_df_dir`, plus named modules (`oxabl::ast`, `parser`, `semantic`, `lint`, `schema`, `formatter`, `workspace`, …)
  - **Fallible by default.** The lexer and parser can panic on some malformed input, so the entry points that matter come in guarded form: `try_parse`, `try_analyze` / `try_analyze_with_fs`, and `try_format_source` return the panic as an `InternalPanic` carrying its message instead of unwinding into your process. The panicking originals (`parse`, `analyze`, `format_source`) remain for compatibility but are deprecated. A recovered *parse error* is not a panic — it still arrives in `Program.errors`, and a formatter *bail* still arrives as a `FormatBail` — so the guard adds one arm and changes nothing else. The guarantee depends on the unwinding panic strategy; a `panic = "abort"` profile silently reduces every guard to a pass-through, and the guard is a documented pass-through on `wasm32-unknown-unknown` (see below).
  - Status: Shipped — the CLI and LSP are the reference consumers; internal recovery helpers are kept off the public surface
- LSP
  - Work with oxabl to parse, lint, and format code directly in your editor
  - sub-millisecond time for single file operations
  - format/lint on save
  - document outline (`textDocument/documentSymbol`): the Outline view, breadcrumbs and "Go to Symbol in File", from `oxabl_pipeline::outline` on the raw buffer (`docs/design/document-outline.md`)
  - inactive `&IF` branches (`textDocument/inactiveRegions`, the shape clangd uses): the branches the preprocessor does not compile under `[workspace.preprocessor]` or the selected include context, sent with the diagnostics of the same analysis. A branch decided on a guess is never in the list (`docs/design/inactive-regions.md`)
  - semantic highlighting (`textDocument/semanticTokens/full`, `full/delta` and `range`): a token for each name that oxabl resolves to one thing (variable, parameter, property, function, method, class, interface, event, table, temp-table, buffer, dataset, database field, temp-table field), with `declaration` and `static`. A name that does not resolve has no token, so the grammar of the editor colours it. A stale request answers `ContentModified` (`docs/design/semantic-tokens.md`)
  - go to implementation, go to super method and the type hierarchy (`textDocument/implementation`, `oxabl/superMethod`, `textDocument/prepareTypeHierarchy`, `typeHierarchy/supertypes`, `typeHierarchy/subtypes`): the classes that extend or implement a class, interface or method and the supertypes of a class, across the files of the workspace from one reverse inheritance index. The first request of a session builds it, and the daemon then builds it in the background after each workspace pass. A request that has to wait for the pass or for the index shows work-done progress. A supertype that oxabl cannot resolve is an item that says so, and an answer that can be short says so (`docs/design/type-hierarchy.md`)
  - signature help (`textDocument/signatureHelp`) and parameter-name inlay hints: the parameters of the function, method, constructor, `RUN` target or common built-in function that a call reaches, every overload with the one the arguments pick first, and the name of the parameter before each argument. A call that oxabl cannot resolve has no signature (`docs/design/signature-help.md`)
  - format a selection (`textDocument/rangeFormatting`, `textDocument/rangesFormatting`): the statements that the selection touches get the layout that the whole file gives them, and no other line changes. A selection that cannot be formatted gives no edits and a log line that says why; a defect in oxabl also shows a warning (`docs/design/range-formatting.md`)
  - source actions (`textDocument/codeAction`, kinds `source.fixKeywordCase.oxabl` and `source.expandAbbreviations.oxabl`): write the keywords of the file or of a selection in the `keyword_case` of the project style, or write abbreviated keywords in full (`DEF VAR` to `DEFINE VARIABLE`). Only keywords change, never an identifier, string, comment, preprocessor text, a file name, a class name, a member after `:`, a word that the file declares as a name (a variable `procedure`) or an abbreviation that the file also uses as a name; the token stream is checked before the edit is offered. The server computes them only when the client names the kind or a person invoked the list. One handler and a list of providers (`docs/design/code-actions.md`)
  - quick fixes (`textDocument/codeAction`, kind `quickfix`): the fixes of the findings in the request range, from the diagnostics that the server published for the current version of the buffer, so a request never waits for an analysis. Each fix is one action with `isPreferred` for the preferred one and a `documentChanges` edit (the version of the analysed text) or `changes` for a client without `documentChanges`. No fix for an include file, a file with a parse error, text that an include or the preprocessor wrote, or a program that the newest workspace pass shows another unit includes; the server never waits for that pass. Follows `diagnostics` in `[workspace.features]` (`docs/design/quick-fixes.md`, `crates/oxabl_lsp/src/quick_fix.rs`)
  - folding and expand selection (`textDocument/foldingRange`, `textDocument/selectionRange`): syntax ranges from `oxabl_pipeline::document_syntax` on the raw buffer (`docs/design/folding-selection.md`)
  - Status: Experimental; usable in-editor via the sideloadable VS Code extension (`clients/vscode/`)
- Formatter
  - Format ABL code from the CLI or LSP
  - `oxabl format <path> [--check|--stdout] [--style <preset|path>]`
  - `oxabl fix <path> [--keyword-case] [--expand-abbreviations] [--check [--allow-unparsed]|--stdout] [--style <preset|path>]`: the keyword edits of the source actions, applied to files and nothing else (`docs/design/code-actions.md`). `--keyword-case` needs a `keyword_case` other than `Preserve`, and exits 2 without one. A file is replaced through a temporary file and a rename (`oxabl format` does the same): a file that is not writable is refused, and the new file belongs to the user who runs the command. Under `--check` the exit code is 1 when a file would change and 3 when a file could not be checked: a tripped guard or a panic, or a file that does not parse unless `--allow-unparsed` is set.
  - Status: CLI available (`oxabl format`); LSP integration shipped — format-on-save through the VS Code extension
- Try-it-yourself
  - A "try it in 10 seconds" demo in the browser
  - WASM is a compile target in CI and the release pipeline; paste a code block into the browser, lint and format instantly
  - Status: Shipped — the browser playground runs the real thing, entirely client-side. `oxabl_wasm` is a thin JSON adapter over the same `oxabl_pipeline` lint and format handles the CLI and the language server drive, so a diagnostic and a reformat in the browser match what you get after installing. That match is now a test, not a claim: a cross-client parity suite asserts the same source yields identical codes, severities, byte spans, and sources through the pipeline, the CLI, the LSP, and these bindings. It caught a real divergence on its first run — two rules came back at a different severity in the browser because a directly-constructed config and a resolved one carried different default severity tables. The first slice is deliberately single-file: no includes, no `.df` schema (so `unknown-table-or-field` is inert), and no `oxabl.toml`, so per-rule severity and style config don't apply. Those are *absent capabilities*, not different behavior — the parity suite asserts they are unavailable rather than asserting a different answer. The website serves the released artifact and the UI around it; this repo owns the build.
- Conformance harness
  - A real-world test suite to ensure oxabl is conformant with all ABL fragments and the compiler
  - Status: oxabl is building a public, open-source corpus featuring several real-world example ABL projects, to exercise as many ABL built-ins as possible.
- Linter
  - Lint rule engine
  - Public API for creating new lint rules and submitting them upstream for inclusion in oxabl's default rule set
  - Status: a first set of rules ships today — `undefined-symbol` (LINT0001), `unused-variable` (LINT0002), `unknown-table-or-field` (LINT0003, live under a loaded `.df` schema), `type-mismatch-assignment` (LINT0004, which also judges a member or a method call through a receiver whose class oxabl knows: see `docs/design/class-members.md`), `block-var-used-outside` (LINT0005), and `assigned-but-never-read` (LINT0006) — configurable per-project via `oxabl.toml`. A `DEFINE` statement, a `FUNCTION` or a `PROCEDURE` in a `DO`, `REPEAT` or `FOR` block belongs to the routine that holds the block, as in ABL. Its name is known after the block's `END`, but not in a different routine. With no schema loaded, oxabl cannot tell a table from an unknown name. So the record operand of a built-in that takes a record (`AVAILABLE`, `AMBIGUOUS`, `CURRENT-CHANGED`, `LOCKED`, `NEW`, `RECID`, `ROWID`, `ERROR`, `RECORD-LENGTH`, `ROW-STATE`, `REJECTED`, `DATA-SOURCE-MODIFIED`, the `BUFFER-GROUP-*`, `BUFFER-PARTITION-ID` and `BUFFER-TENANT-*` functions, and `CAN-FIND`) gives no `undefined-symbol` finding, as in `FIND` and `FOR EACH`. With a schema loaded, a table that the schema does not have is reported. LINT0002 and LINT0006 divide one population between them: a variable never referenced at all is LINT0002's, while one that is written and never read is a dead store reported by LINT0006 at the assignment, so silencing `unused-variable` alone no longer silences the write-only half. Around thirty ABL statement forms are recognized by the parser but not modelled (`PUT`, `EXPORT`, `UPDATE`, `ENABLE`, embedded SQL, …); their identifiers are now harvested lexically and best-effort-resolved, so all three count-gated rules stay quiet about a variable one of them touches rather than reporting it wrongly. That suppression is coarse — per-symbol and file-wide — so `oxabl analyze` reports how many symbols it could not fully judge. The handful of forms that name a *table* without reading a field of it (`DEFINE BUFFER`, `DEFINE PARAMETER BUFFER`, `EMPTY TEMP-TABLE`, `DEFINE QUERY`, `OPEN QUERY`) are treated more precisely: they credit a real read on the table, so a temp-table used only that way no longer looks untouched. Surfaced in-editor through the VS Code extension and as diagnostics from `oxabl check`. Still experimental. `oxabl_lint::Registry` lists the rules with their metadata (code, name, group, description, default severity, stability), accepts your own rules, and runs a subset; `lint_file` stays the run-everything entry point. See [Lint configuration](#lint-configuration) for rule groups, per-directory settings and baselines.
  - **The `.df` files of `[workspace.schema]` load in the order of `files`.** A directory loads its `.df` files in sorted order. The last declaration of a table wins, and a file can add fields and indexes to a table that a file before it declares. A file that `files` names more than once (as itself and through its directory, or by two spellings) loads once, at its last place, with a warning. Two names with different stems (such as a symlink `archive.df` to `prod.df`) are two databases, so both load. This gives the same tables and fields as a load at each place: the last load of a file replaces what its earlier loads declared. `oxabl check`, `oxabl build`, the language server and the schema browser all read the files in this order.
  - **The schema cache keeps the loaded `.df` files between runs.** A parse of the `.df` files costs from about 2% (one large root) to about 23% (five files, 3,000 tables) of a one-file `oxabl check`. So the `oxabl` program (`check`, `format`, `explain`, `analyze`, `build`, `lsp` and the daemon) keeps the loaded form of the files in a cache, and the next process reads that form and parses no `.df` file. An entry is one file, named by a hash of the build of the program and of the path and the bytes of each `.df` file, in load order. On Linux and macOS, the build is its version and the size, the modification time, the change time, the inode and the device of its executable. `touch`, `cp -p` and an archive cannot set the change time and the inode, so in practice another build has another identity. Two builds can have one identity on a filesystem with no real change time or no stable inode (FAT, exFAT, some FUSE mounts, a Windows drive in WSL), or when a build of the same size replaces another in the same tick of the clock and gets its inode. On other systems, the build is its version and a hash of the bytes of its executable. oxabl reads the executable when the process starts, before an update can put another file at its path: on Linux through `/proc/self/exe`, which stays the running file, and on other systems through the path of the executable. The entry starts with a hash of its name and of the bytes after it. oxabl reads an entry only when that hash matches, so an entry that changed on disk, with the same size or with zeroed blocks, is a miss and is replaced. A change of one byte, a new build of `oxabl` or another list of files makes a new entry, and no old entry serves it. The warnings of the load (`SCHEMA0010`, `SCHEMA0011`, `SCHEMA0012`) are in the entry, so each run reports them. The entries are in `$XDG_CACHE_HOME/oxabl/schema` (`~/.cache/oxabl/schema`, and `~/Library/Caches/oxabl/schema` on macOS), or in `OXABL_SCHEMA_CACHE_DIR`. The directory has mode `0700`, and oxabl does not use it when it belongs to another user or when its group or others can write it. It keeps the 16 entries that were used last (a read sets the time of an entry) and removes only the files that it made. oxabl opens an entry without blocking and does not follow a link, and it reads only a regular file of at most 256 MiB, so a FIFO or a device at the path of an entry is a miss. A cache is an optimisation: no directory, no readable executable, a damaged entry, an entry of other paths or a write that fails is a miss, and oxabl parses the files and goes on. A `.df` file that cannot be read is loaded with no cache. The cache trusts every process that runs as the user, as the local build cache does, so it is on only in `developer` mode (`OXABL_CACHE_MODE`; without it, when `CI` is not set). `OXABL_SCHEMA_CACHE=off` turns it off. A test build of `oxabl` uses the cache only when `OXABL_SCHEMA_CACHE_DIR` is set, so a test never reads or writes the cache of the user. A library user of `oxabl_schema` gets it through `SchemaLoader::load_files_cached` and its own `SchemaCache`.
  - **An `.i` opened directly is analyzed as a fragment.** Names its missing includer could supply stay silent, as do the three whole-unit count rules, while parse errors and locally provable findings still surface. The CLI and analyze coverage channels say that the includer was absent; an `.i` expanded through a `.p`/`.w`/`.cls`/`.v` root remains ordinary textual input to that complete compilation unit.
  - **`undefined-symbol` now reports names absent from your configured search paths.** With a workspace index attached — which is every `oxabl check` run — a `USING` import, a `NEW`, or a literal `RUN` target that no configured path supplies is reported at error severity. ABL cannot reference a symbol or a procedure whose code is not on the PROPATH, so the name genuinely is undefined rather than merely unseen. Set your paths in `[workspace.sources].include_paths` in `oxabl.toml` (relative to that file, searched in order, first match wins), or pass directories with `-I`; every such finding carries a help line naming that configuration, because a missing source root produces the same finding as missing code. Four things stay deliberately silent: names in the `Progress.*`, `OpenEdge.*`, `System.*`, and `Microsoft.*` namespaces, which ship with the AVM and have no source on any path; a runtime-computed `RUN VALUE(...)` target, which no indexing could resolve; a member a class declares but does not expose to the caller, which exists and so is an access question rather than a missing name; and every cross-file name at all when no path is configured, since "we did not look" is then the only truthful answer. The `AS CLASS pkg.Missing` declaration spelling is also silent for now — the AST carries no span for that name, so there is nothing to underline.
  - **The preprocessor answers the AVM's predefined names from `[workspace.preprocessor]` in `oxabl.toml`.** The AVM reads `{&OPSYS}`, `{&WINDOW-SYSTEM}`, `{&BATCH-MODE}`, `{&PROCESS-ARCHITECTURE}` and `{&PROVERSION}` from the machine that compiles. oxabl has no such machine, so you state the environment and every `&IF` over these names decides against it. The defaults describe a 64-bit Unix batch compile with a character UI: `opsys = "UNIX"`, `window-system = "TTY"`, `batch-mode = true` (expands to `yes`), `process-architecture = 64`. You can override each key (for example `opsys = "WIN32"`, `window-system = "MS-WINDOWS"`, `batch-mode = false`). The editor dims an inactive branch only on a key that you set: a default decides the branch for the diagnostics, but it does not dim it (`docs/design/inactive-regions.md`). `proversion` has no default because a tool cannot guess it: set it (for example `proversion = "12.8"`), or an `&IF` condition that reads `{&PROVERSION}` or the `PROVERSION` function raises the always-loud warning `PREPROC009` instead of silently deciding against an empty string. The `OPSYS` and `PROVERSION` functions in an `&IF` read the same table. `databases` lists the logical names of the databases connected when the code compiles, in the order of connection (for example `databases = ["ledger", "stock"]`), and the `DBTYPE`, `CONNECTED` and `LDBNAME` functions of an `&IF` answer from it. The list is complete: a database that is not in it is not connected. Use `[]` for a compile with no database. `DICTDB`, the alias that the AVM gives the first connected database, answers as the first name in the list. Without the key, each `[workspace.schema]` file names one database: the file name without `.df` is the logical name, so `schema/ledger.df` connects `ledger`. A file name is not always the logical name (a versioned dump file, for example), and the files are in the order of `[workspace.schema]`, not of connection. So this list is not complete and not ordered: a name that is not in it is a guess (`PREPROC010`), not an absent database, and so are `LDBNAME("DICTDB")` and `DBTYPE("DICTDB")`. `CONNECTED("DICTDB")` is true when the list is not empty. Set the key when a logical name differs from its file name. `DBTYPE("ledger")` answers `PROGRESS` for a listed database, or the type that `database-types` gives (`database-types = { stock = "ORACLE" }`), and `?` for one that a stated list does not hold. `CONNECTED("ledger")` is true for a listed one, and false for one that a stated list does not hold. `LDBNAME("ledger")` answers the name as listed, or `?` for one that a stated list does not hold. Only the logical-name form is modelled: `LDBNAME(1)` and `DBTYPE(1)` depend on the order of connection, so they are a guess. With neither a list nor a schema, every call to one of these functions is a guess too. `{&FILE-NAME}` (the name the file was analysed under, or the include name as written), `{&LINE-NUMBER}` (the line in the current file) and `{&SEQUENCE}` (0, 1, 2, … per reference, shared by the whole compilation unit) are computed from the source and need no configuration. An `&IF` condition is evaluated for the operators and functions whose result oxabl can compute exactly: comparisons (two strings compare as text, two numbers as numbers, decimals exactly; a string against a number is a guess), `BEGINS`, `MATCHES`, `AND`, `OR`, `NOT`, the unknown value `?` (equal only to itself; every other comparison with it is unknown, and `NOT`, `AND` and `OR` follow the three-valued rules, and an unknown condition is false, so `&ELSE` or `&ELSEIF` is taken), integer `+ - * MODULO`, `DEFINED` (0 undefined, 1 `&GLOBAL-DEFINE`, 2 include argument, 3 `&SCOPED-DEFINE`), `OPSYS`, `PROVERSION`, `DBTYPE`, `CONNECTED`, `LDBNAME`, `LOGICAL`, `INTEGER`, `DECIMAL` (whole values), `STRING`, `SUBSTRING`, `LENGTH`, `TRIM`, `LEFT-TRIM`, `RIGHT-TRIM`, `LC`, `INDEX`, `R-INDEX`, `ENTRY`, `NUM-ENTRIES`, `LOOKUP`, `ABSOLUTE`, `MAXIMUM` and `MINIMUM` (all numbers or all strings). `DEFINED` gives the kind of the newest definition of the name, as the AVM does. A scoped define or an include argument hides an older definition until it ends or is undefined. A global define of a name that has a scoped define, or an argument of the include that is being read, is an AVM error and is ignored. A global define below a hidden argument is valid, and an `&UNDEFINE` there removes the visible definition. `DEFINED` of a name that an argument hides is 0, or the kind of the visible definition (1 global, 3 scoped). An `&UNDEFINE` in an include removes the visible definition wherever it was made. A condition with nothing in it (`&IF {&undefined} &THEN`) is false, as in the AVM. Any other name, function or shape (`SEARCH`, `KEYWORD`, `/`, an empty operand inside an expression, …) raises the always-loud warning `PREPROC010`, and the file's edge set is `Degraded` with reason `preprocessor_loss`: the branch is a guess, so the includes inside it may or may not be dependencies. `SEARCH(...)` asks whether a file exists, which no evaluator can know, so it is always such a guess. When an operand settles an `AND` (false) or an `OR` (true) without a guess, the guesses in the other operands of that chain, before it or after it, cannot change the result and raise nothing. A syntax error, or a comparison of a string with a number, is different: the AVM rejects the condition whatever the other operands are, so it always raises `PREPROC010`. An include reference with whitespace inside the braces (`{ name.i }`) expands like `{name.i}`; one whose brace never closes raises `PREPROC008` and is reported as an unresolved include. One run reports at most 100 `PREPROC008`; the 100th says that the rest are not reported. A damaged file can hold a run of thousands of `{`. As in the compiler, the first `}` ends an include reference, also inside double or single quotes: in `{a.i '}' b}`, the text ` b}` after the first `}` is source text. A `~` escapes the next character, so `~}` and `~{` do not end or open a brace of the reference. In an argument, oxabl removes each `~` and the character after it keeps its meaning (`"a~"b" c` is the one argument `ab c`, `a~}b` is `a}b` and `~~` is `~`). A `""` is one `"`, inside a quoted group or outside one; single quotes stay as written. A `~{` in an argument opens a nested reference that a later `~}` closes (or the `}` of a plain `{...}` inside it). A plain `}` after `~{` ends the whole include reference, so in `{a.i ~{&n} b}` the nested reference is never closed. As in the compiler, the nested reference stays in the argument and is read where the include uses the argument, in the context of that use: `~{&name~}` gives the value of the name there, `~{N~}` the argument there, and `~{file.i~}` includes the file there (a missing file is an unresolved include). An argument that the include does not use is not read. A named argument (`&n=~{&m~}`) follows the same rules: the nested reference is read where the include uses `{&n}` or `{N}`. A `~{` that is never closed is the error `PREPROC012` where the argument is used (the compiler stops with error 374), and the file's edge set is `Degraded` with reason `preprocessor_loss`. A nested reference in the value of a `&SCOPED-DEFINE` or `&GLOBAL-DEFINE` is read at the define, so the stored value holds no nested reference. A file that this read includes is a dependency of the file that holds the define, also for the include closure of a branch that is not taken. A `{N}` in the arguments or in the name of an include reference is replaced by the argument of the current include before the reference is read, and then `{&name}` is read (so `{&{1}}` is the value of the name that the argument gives). A missing argument is empty. At the top level of a unit there are no arguments, so such a `{N}` is empty. The compiler reads the end of the reference in the filled text. An argument with a `}` that no `{` opened ends the reference at that `}`, and the rest is source text. An argument that ends with `~`, or holds a `{` that nothing closes, takes the `}` that closes the reference: the compiler stops with error 374. In each case oxabl raises `PREPROC012` and does not expand the include. A `{N}` inside a comment of the include is not substituted, so a nested reference used only there is not read and makes no edge. A nested reference that names its own argument in a define value (`~{1~}` passed to an include that does `&GLOBAL-DEFINE y {1}`) recurses without end: the compiler stops with error 2936, and oxabl raises `PREPROC003` and stores an empty value. `PREPROC012` and `PREPROC013` are reported once for each include reference, however often the include uses the argument, and at most 100 of them in one run. Nested references deeper than 64 levels, or past the include depth limit, raise `PREPROC003` once per run and are dropped. Each use counts against the expansion limit. An `&IF` condition that reads such an argument is a guess (`PREPROC010`). A substituted value that ends with `~` (an argument written `~~`) raises the always-loud warning `PREPROC013`: the compiler reads that `~` with the text after the reference, which oxabl does not model, so the edge set is `Degraded` too.
  - **A named include argument is defined only in its own include file.** In `{file.i &x=value}`, `{&x}` has the value in the text of `file.i`. An include that `file.i` references does not see it, and it is gone when `file.i` ends, as in the compiler. A `&SCOPED-DEFINE` of the including text stays visible in the nested include, and a named argument hides it only in its own include.
  - **The preprocessor stops at an expansion limit.** A define or an include that expands the previous one two times doubles at each level, so a file of a few hundred bytes can ask for gigabytes. One run expands at most 32 MiB (`MAX_EXPANSION_BYTES`): the text of each include, of each `{&name}` and `{N}` value, and of each value that a define builds. Each include or reference also counts 256 bytes, so empty expansions repeated without end stop too. Past the limit, the preprocessor reports the error `PREPROC011` once, at the site in the root file that led there, and expands nothing more. The text of the root file is kept and analysed, and the file's edge set is `Degraded` with reason `preprocessor_loss`.
  - **Case-insensitive lookup is opt-in.** A class or `RUN` target is found by its name as written, then by its lower-case fold. Set `case_insensitive_lookup = true` under `[workspace.sources]` to also match a file whose path differs in case from both (`pkg.UTIL` for `pkg/Util.cls`). It lists directories on a miss, so it costs more. Two distinct matches leave the name unresolved. A custom `FileSystem` supplies its own matching by overriding `find_ignoring_case`.
  - **Each root can search its own directory first.** Some shops compile every program with its own directory, and fixed subdirectories of it, first on the PROPATH. Set `root_relative_include_paths = [".", "rf"]` under `[workspace.sources]` and each root file searches `<its dir>` and `<its dir>/rf` before `include_paths`, for includes, classes and `RUN` targets alike. A class or program found this way reads its own includes with the paths of its own directory. One `oxabl check` run handles roots in any number of directories. The default is empty.
  - **Include path entries can name the OpenEdge installation.** An entry in `[workspace.sources].include_paths` that is `$DLC` or starts with `$DLC/` names a directory under `[workspace.sources].dlc`, the host directory that holds the include sources of the OpenEdge installation your workers use (`include_paths = ["src", "$DLC/src"]`, `dlc = "/opt/oe128-sources"`). `dlc` is a path that is specific to one machine, so `OXABL_DLC_SOURCES` overrides it. With neither set, the includes under a `$DLC/` entry do not resolve. An entry `$LIB:<name>` names a procedure library of `[build.libraries]`. A library holds r-code, so the analysis does not search it. `oxabl check`, the language server, the daemon and `oxabl build` all read these entries the same way.
  - **The files a directory walk picks up are set by `[workspace.sources].root_extensions`.** The default is `["p", "w", "cls", "v"]`, matched without regard to case. Use it for shop conventions, for example `root_extensions = ["p", "w", "cls", "v", "pp"]`. The list replaces the default, so keep the entries you need. `i` is rejected with a warning, because an include file is never a root. A file you name on the command line is always checked.
  - **Source files are UTF-8 unless `[workspace.sources].encoding` says otherwise.** Many ABL trees are stored in a single-byte code page. Set `encoding = "windows-1252"` or `encoding = "iso-8859-1"` (the default is `"utf-8"`; `utf8`, `latin1` and `cp1252` are accepted as aliases), and every file that oxabl reads from disk is decoded that way: roots, include files, classes and `.df` schema files, in `oxabl check`, `analyze`, `format`, the language server and the daemon. Offsets and columns in a report count the decoded text. A UTF-8 byte order mark always means UTF-8, is removed whatever the setting says, and `oxabl format` writes it back. `oxabl format` also writes a file back in its own encoding. With `"utf-8"`, a file that is not valid UTF-8 cannot be read, and `check` reports it as a failure that names the setting. For a tree that mixes UTF-8 files and single-byte ones, keep `encoding = "utf-8"` and set `fallback_encoding = "windows-1252"`: a file that is not valid UTF-8 is then decoded with the fallback. A single-byte encoding decodes every file, so the fallback never applies to it. Under `windows-1252`, the five bytes the code page leaves undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) decode to the C1 control of the same value. A custom `FileSystem` decodes for itself; `oxabl_workspace::EncodedFileSystem` is the disk filesystem that follows the setting, and `RealFileSystem` stays UTF-8.
  - **Oxabl skips XCODE-encrypted source and says so once.** The XCODE utility encrypts ABL source, and the compiler needs the key to read it, so oxabl cannot check such a file. One rule holds for every client (`check`, `format`, the language server, the daemon, `--json` and the library):
    - **The rule.** A unit that reaches an encrypted file, at any include depth, is reported once as "not fully checked", with the warning `SOURCE001` that names the encrypted file. None of the findings of that unit is emitted: no parse, preprocessor, semantic or lint finding, and no finding in a readable include. The unit is withheld whole, because an encrypted include may declare any variable, buffer, temp-table, class member or preprocessor name, and may read or write any variable of its includer. A finding in the readable text can be false, and the absence of a finding proves nothing. For a nested include the warning is on the `{...}` reference in the unit's own file that leads to the encrypted file (`include 'x.i' is encrypted, not checked: the unit is not fully checked and its findings are withheld (reached through this include)`). With more than one encrypted file, the warning names the first and counts the others. The one function that does this is `oxabl_analyze::collect_from_expanded_with_summaries`; the language server and the shared pipeline call it. A fatal preprocessor error does not change the rule. The edge set of the unit is `Degraded` with reason `unreadable_include`.
    - **What is encrypted.** No published format exists, so the detector is strict: a wrong "encrypted" hides a readable file, and a wrong "plain" costs a parse error at most. A file is encrypted only when it starts with the 10 header bytes of the encrypted files seen so far (`13 59 2f 25 07 09 31 49 3b 25`) and one of two things is true. Either the file is shorter than 256 bytes, or its first 512 bytes look random: at least 6 different control byte values, and at least one control byte in 50 bytes. A control byte is a byte below `0x20` other than tab, line feed, form feed, carriage return and NUL. Random data has about one in ten, spread over most of the 27 values. Plain text with control bytes (a printer escape in a string, an include of raw printer codes, a stray `1A`) repeats one or two values, so it is read as source, as is any file with another header. UTF-16 text is not encrypted (NUL is not counted). A file that is shorter than 256 bytes cannot show the profile (a random file of 50 bytes fails it half of the time, and a miss would put garbage into its includer with no message), so the header alone decides: the header holds DC3 and BEL, which plain ABL does not start with. The rule is one function, `oxabl_workspace::looks_encrypted`, that every client uses. `oxabl build` asks the opposite question, because a miss there gives a wrong compile key: it uses `oxabl_workspace::may_be_encrypted` (any control byte in the first 512 bytes) from the same module. Neither depends on `[workspace.sources].encoding`. A read of an encrypted file fails with an error that `oxabl_workspace::is_encrypted` names (`encrypted, not checked`).
    - **`oxabl check`.** An encrypted root gets the warning `SOURCE001` (`encrypted, not checked`) and no other finding, also with `--no-preprocess`. A root that reaches an encrypted include gets the warning at the include, shown when preprocessing is on. The warning is in the `preproc` channel, so it does not change the exit code. Use `--fail-on-encrypted` to make a skipped root fail the run (exit 1, and a `failures` entry in `--json`). The flag also fails a root that reaches an encrypted include, because all its findings are withheld. An encrypted root, and a root that reaches an encrypted include, are not in `files_checked`. An encrypted include file in a walked directory gets its warning, and is neither counted nor a failure. A walked include file that reaches an encrypted include gets the same warning in the `preproc` channel and no finding. The text summary counts the two kinds apart (`checked 0 files (1 encrypted, not checked)` and `(1 reaching encrypted source, not checked)`). `--json` has `encrypted_files` and `withheld_files` when they are not zero. A baseline does not judge a withheld unit: its entries stay, and are not shown as fixed. `--update-baseline` does not remove them.
    - **`oxabl format` and the language server.** `oxabl format` never writes to an encrypted file. It prints `<file>: encrypted, not checked`, and `--stdout` prints the bytes of the file unchanged. The formatter reads no include, so a readable root with an encrypted include is formatted as any other. The language server gives an open buffer that looks encrypted the one `SOURCE001` warning and no edits for formatting, and an open buffer that reaches an encrypted include the one warning and no other diagnostic.
    - **Other commands.** A command that needs the text, such as `analyze` or `parse`, fails with `cannot read <file>: encrypted, not checked`.
  - **A `RUN` target with no extension is tried with the extensions in `[workspace.sources].run_extensions`.** `RUN post-order` can name a program file, but it can also name an internal procedure. oxabl looks for `post-order.p` and then `post-order.w`, and the first file it finds is the dependency. To change the extensions or their order, set the list in `oxabl.toml` (for example `run_extensions = ["w", "p", "pp"]`). A leading dot is ignored, and an entry that is empty or holds a path separator is dropped with a warning. Each extension is tried as written and then in lower case. The default is `["p", "w"]`. A bare name that no file supplies is an internal procedure of a running program, so the dependency edge set has no row for it. A target with an extension or a path (`RUN a/b.p`) still gets a row when no configured path supplies it.
- Easy one-line installer and VS Code extension for getting started
  - Status: VS Code extension available (experimental). Each release of the `oxabl_vscode` component carries the VSIX on GitHub Releases, and the extension updates itself from there (`oxabl.updates`). It highlights ABL with its own TextMate grammar, with no `oxabl` binary; with the binary it launches `oxabl lsp` for format-on-save, live diagnostics, dimmed inactive `&IF` branches, the document outline, code completion of ABL (statements, snippets, names in scope, members after `obj:`, types after `AS` and `NEW` with the `USING` edit, the attributes and methods of handles and system handles and the members of built-in classes, records and fields, `RUN` targets, include files and preprocessor names; see `docs/design/completion.md`), and `oxabl.toml` schema completion. See `clients/vscode/README.md` and `docs/design/vscode-extension.md`. One-line installer: not started.
- Build system
  - Incremental compiling (via the Progress compiler)
  - Remote cache
  - Status: Experimental. `oxabl build` (checked against OpenEdge 12.8 by an opt-in suite) refreshes a persisted dependency graph, says which units must rebuild and why (`--plan`), and compiles them through AVM workers that your own command starts, in dependency order, with retry, crash handling and cancellation. An overlay file (`--config-overlay`) lets a tool that owns the environment of a workspace give the machine-specific settings for one run, and `--print-config` shows where each setting came from. A local cache of compile outputs lets two copies of a workspace share compiles, and a binary built with the `remote-cache` feature also shares them through an oxabl-cache server. See [`oxabl build --plan`](#oxabl-build---plan) and [`oxabl build`](#oxabl-build).

## Project Status

The lexer, source map, ast, and parser crates are stable and green across the workspace test suite.

Requirements:
- `oxabl_lexer`: Stable in `crates/oxabl_lexer`.
  - Produces tokens against all known ABL keywords, primitive datatypes, operators, and identifiers.
  - Correctly tokenises the full keyword, operator, and literal surface, including abbreviations.
  - Benchmarks and token dumps in `crates/oxabl_lexer/benches` and `crates/oxabl_lexer/examples` using a test file in `resources/bench_keywords.abl`.
  - No new features planned, the lexer is complete, and will (most likely) only receive bug fixes and performance improvements.
- `source_map`: Stable in `crates/oxabl_common`.
  - Produces line and column numbers from byte offsets stored in tokens.
  - Used in our token dumps and benchmarks.
  - Source maps line up to their source accurately.
  - It finds the line starts with a scan of the bytes for `\n` (`memchr`). It does not decode characters, and the column is a byte column.
  - `oxabl check` builds one map for each text in a report, and every finding and label in that text uses it. `crates/oxabl/tests/check_source_maps.rs` counts the maps that a test build makes, and fails when the count increases with the number of findings.
  - No new features planned, the source_map is complete, and will (most likely) only receive bug fixes and performance improvements.
- `oxabl_ast`: Implemented in `crates/oxabl_ast`
  - Defines literals, statements, expressions, variable definitions, control flow, and data types.
  - MVP complete, still getting new features to support better diagnostics and formatting.
- `oxabl_parser`: MVP has been completed. Parses:
  - Expressions with proper operator precedence
  - Declarations
  - Statements
  - OO-ABL
  - Preprocessor statements
  - Include file references and positional argument references
  - Postfix operations, and
  - Has error recovery via synchronization on period boundaries
  - Still getting new features, bug fixes, and improvements.
- CLI entry points in `crates/oxabl`. The advertised surface is nine commands — `check`, `explain`, `format`, `fix`, `lsp`, `mcp`, `schema`, `skill`, and `build` (experimental) — plus four **hidden** ones described below. `oxabl --version` (and `-V`) prints the crate version.
  - `check` walks a directory (or single file) for ABL files and reports lint findings plus formatting drift in two channels. This is the pre-commit gate: exit 1 when either channel has something to say.
    - Each thread of a walk has a cross-file index of its own, and the run has one `SharedFacts`: a `RUN` target or a class that many roots reach is read, parsed and declared once for the run, and its parameter lists (`strict.calls`) come from the same parse unless an include or a directive may hold a parameter (one more read for the run). Besides the scan for `SHARED` producers, a root that is already formatted is lexed and parsed once for its analysis and once for its format check. `docs/design/shared-unit.md` has the plan to lex and parse each text once for each run, and `crates/oxabl/tests/check_lex_parse_counts.rs` holds the counts.
  - `format` fixes layout in place, or reports/prints without writing (`--check`, `--stdout`). Like `check`, it exits 2 on an `oxabl.toml` it cannot use; `--style` skips the file.
  - `explain <file>[:line]` — show each unit's direct database effects and transitive summary. Add `--json` for the version 1 explain document. Use `-I` and `--schema` to override project paths and schema. Preprocessing is on. A line selects the innermost unit at that root line; printed lines refer to expanded text. Partial summaries list their reasons. Index choices remain estimates until the XREF gate passes. Exit codes: 0 for a report, 2 for a bad line or unreadable file, 3 for fatal preprocessing failure, 4 for an internal panic, 6 for serialization failure.
  - `mcp [--root <dir>] [--allow-build]` — a Model Context Protocol server over stdio, so a coding agent can ask about ABL code with no editor: `check`, `definition`, `references`, `hover`, `outline`, `workspace_symbols`, `explain`, `expand` and `effects`, by file and 1-based position. It finds or starts the workspace daemon as `oxabl lsp` does (the root is `--root`, or the current directory), and so shares the analysis and the open buffers of an editor. The tools live in the daemon (`oxabl/tools` and `oxabl/tool`), and the server only adapts them to MCP. An answer holds at most 32 KiB and says when it is cut or can be incomplete. A call can be cancelled, and the server ends at the end of its input. See `docs/design/mcp-server.md`. With `--allow-build`, which only the person sets, it also serves `build`, `xref`, `listing` and `debug_listing`: they run the worker command of `oxabl.toml` as child processes of `oxabl build` (`docs/design/mcp-server.md`, "Tools that start a worker"). The VS Code extension offers the same tools to the agents in the editor as language model tools (`docs/design/vscode-extension.md`). The agent skill shows how to register it.
  - `build [--plan [--probe] [--all] [--since <rev>]] [--files <path>...] [--json] [--events] [--report <file>] [--fail-fast] [--no-cache] [--no-remote-cache] [--wait-lock <seconds>] [--yield] [--workers <n>] [--root <dir>] [--config-overlay <file>] [--print-config]`, `build --view <listing|debug-list|xref|xref-xml|preprocess> [--stdin] [--json] FILE` and `build --check-syntax [--stdin] [--json] FILE` — which compile units must rebuild and why (`--plan`), or compile them. `--view` and `--check-syntax` compile one file on a worker with no r-code and show its listing, debug list, XREF or preprocessed text, or only the compiler messages; see [`docs/design/compile-views.md`](design/compile-views.md). See [`oxabl build --plan`](#oxabl-build---plan) and [`oxabl build`](#oxabl-build). Exit codes: 0 when everything compiled or a plan was printed, 1 when a unit failed to compile, 2 for a usage or configuration error, 3 when the store or the workspace cannot be used or no worker can start, 130 when a signal stops the command.
  - `skill show [FILE] [--list]` and `skill install [--agent agents|claude|all] [--check] [--refresh] [--force]` — the agent skill (`SKILL.md` and reference files in the Agent Skills format) that teaches a coding agent to use oxabl. The source is `crates/oxabl/skill/` (it says `oxabl-version: dev`) and the binary embeds it from the fixed list `FILES` in `src/skill.rs`, so the text always matches this version's commands and flags. `show` prints `SKILL.md` or the named file with the binary's version filled in; `--list` names the files. `install` is for the user only (there is no project install). It keeps one store, `${XDG_DATA_HOME:-~/.local/share}/oxabl/skills/oxabl/`, and makes `~/.agents/skills/oxabl` and `~/.claude/skills/oxabl` absolute symlinks to it (`--agent` picks the links; the default is both). oxabl owns the store and replaces it as a whole: it writes a sibling staging directory and swaps it in, so a failed install leaves the old store whole. There is no manifest. A link that is missing is created; a symlink to the store is current. Anything else at a link (a real directory, a file, a symlink elsewhere), and a store whose `SKILL.md` oxabl did not install, is foreign: the install is refused with exit 2 and nothing is written anywhere (every entry is inspected, and every parent directory probed, before the first write). `--force` moves a foreign entry out of the skills folders, because agents scan them and would load a backup there as a second skill: it renames the entry to `${XDG_DATA_HOME:-~/.local/share}/oxabl/skill-backups/<agents|claude|store>-<UTC timestamp>` (the folder is created), never deletes or copies it, then links. The moves run first, before any other write; one that fails (another filesystem) puts the earlier moves back and exits 2 naming the entry and asking the person to move it, with nothing else written. Where a symlink cannot be made (Windows without the privilege), oxabl copies the store to the link's path and says so; such a copy (a `SKILL.md` with name `oxabl` and an `oxabl-version`) counts as oxabl's, so `--check` compares it with the skill and `--refresh` and a new install replace it whole. `--check` writes nothing and exits 1 when the store is missing or stale (it names the files) or a selected link is missing, foreign or points elsewhere. `--refresh` updates the store and the oxabl copies only if they exist; it creates no store and no link. One line for the store and one per link say the path and state. Exit codes: 0, 1 (`--check` only), 2 for a usage or I/O error, a refused entry, or no `HOME`. Tests run every install with their own `HOME` and `XDG_DATA_HOME`. Every shell command in the skill sits in a `sh` block, and the test `crates/oxabl/tests/skill_drift.rs` checks each `oxabl` line there against the binary's `--help`, so a renamed command or flag fails the build.
  - `self-update [--check [--json]]` (hidden from `--help`, like the other tool commands) — check for a newer release and install it (see [Install for developers](#install-for-developers)). Exit codes: 0 when it updated or found nothing newer, 2 when the binary is not managed by an installer or was built without the `self-update` feature, 3 when the check could not be established.
  - Usage: `cargo run -p oxabl -- check <path> --preprocess -I <include-path>`
  - Their `--json` shapes are not yet a stable contract.
- Hidden commands. They are real and reachable — `oxabl <command> --help` works — but they do not appear in `oxabl --help`: `conformance` and `analyze` answer a question about *oxabl* rather than about your source, and `daemon` is started by editor clients, not by hand.
  - `oxabl conformance <path>` — the parser-refinement instrument: how many files parse, which fail and where, and the ranked error patterns behind the failures.
  - `oxabl daemon <workspace-root>` — serve one workspace through the shared oxabl daemon, for clients that speak its `oxabl/*` methods. Its registration names the version of the binary and the build of it: the first 16 hex digits of the BLAKE3 hash of the executable that runs the daemon, with the time the file was written. `oxabl lsp` stops an older daemon, for example one that outlived an upgrade, and starts its own; the other clients of that daemon lose their connection. A newer daemon is left alone, and `oxabl lsp` exits naming both versions and the command that stops it. It also shows that message in the editor as a warning (`window/showMessage`), as it does for every daemon of another version it cannot replace. When it stops an older daemon, it writes the versions to its stderr and to the editor's log (`window/logMessage`). A registration without a version comes from a daemon older than the field: the message calls its version unknown, and `oxabl lsp` replaces it. Two builds of one version, for example two local builds, differ in their build hash. `oxabl lsp` replaces the daemon of another build of its own version when the daemon's executable was written before its own, or when the daemon's executable was replaced or removed on disk (Linux only: `/proc/<pid>/exe` ends in ` (deleted)`). It then writes both builds to its stderr and to the editor's log. A daemon whose executable was written at the same time, or after, is left alone, as a newer version is: equal times do not say which build is older (every file of a Nix store has one time), and the rule must not let two editors on two builds stop each other's daemon in turn. The hash is of the running executable, read once per process (about 0.1 s for a debug binary): it needs no build script and is the same for two copies of one build, which a commit hash or a file path and date would not be. The file time only orders two builds; the hash decides whether they differ. On a system other than Linux, `oxabl lsp` cannot confirm which process listens on the daemon's socket, so it does not stop an older daemon: it names the pid, and you stop it.
    - A daemon exits when it has had no client and no background work (for example a workspace pass) for its idle timeout, 10 minutes by default. It then removes its registration, its socket and its lock file from `$XDG_RUNTIME_DIR/oxabl/daemon/`. The next client starts a new daemon. Set the timeout with `oxabl daemon --idle-timeout <DURATION>` or with the environment variable `OXABL_DAEMON_IDLE_TIMEOUT`: `never`, or a whole number with an optional unit `ms`, `s`, `m` or `h` (seconds without a unit), for example `30m`. The flag wins over the variable. A daemon that `oxabl lsp` starts gets the variable from the environment of `oxabl lsp`. A value that does not parse stops the daemon at its start, with a message that names the value; the daemon does not use the default in its place.
    - A daemon exits when its workspace root is gone. At the start it opens the canonical root and keeps the descriptor. A thread of its own (the accept loop does no file system call for it) looks at the root once each second, so a mount that hangs cannot stop a new connection. The root is gone when the open directory has no link left, or when the path is missing or is no directory. The daemon then writes one line to its stderr and exits, also when a client is connected: the client sees its connection close, and `oxabl lsp` ends with the error "the daemon exited during the editor session". When the path names a directory with another device or inode number, some file systems only changed these numbers (SMB without server inode numbers, an overlay without `xino`, an NFS automount). A daemon with a client then writes one line and keeps running. A daemon with no client exits, because a restart costs little. A check that fails for another reason (a permission error, a slow mount) does not end the daemon. The daemon removes its registration, its socket and its lock file. The idle exit also does not depend on the socket file: a daemon whose runtime directory was removed still exits when it is idle. A test must not leave a daemon behind: the daemon of a test whose temporary directory was removed exits within a few seconds, and the `Session` helper of the LSP tests (`crates/oxabl/tests/lsp/session.rs`) stops the daemon by its pid when the test ends or fails. It signals a pid only when `/proc/<pid>/exe` is the `oxabl` binary under test and the process runs `daemon`, because a registration can outlive its daemon. It gives each daemon the idle timeout `2m` unless the test sets its own. The open root descriptor keeps the file system of the root mounted while the daemon lives, also while it is idle. To unmount it, stop the daemon first.
    - A client that connects while the daemon decides to exit gets no answer: the daemon closes the connection. `oxabl lsp` then looks for a daemon again and starts one, up to three times. A daemon that closes the connection and does not go away is not exiting: `oxabl lsp` stops at once and names its pid.
    - `oxabl daemon` exits with status 75 when another process holds the start lock of its root, for example a daemon that is still exiting. Only then does `oxabl lsp` start a daemon again, first after 0.25 s and then at longer intervals, up to 1 s, until the lock is free or the time limit below ends. Every daemon writes to the stderr of `oxabl lsp`, which is the editor's log. The later ones get the hidden flag `--quiet-if-locked`, so they do not repeat the refusal of the first one every second; every other message of theirs is shown. Any other failure repeats on every start, so `oxabl lsp` reports it after one start, also when the last look for the daemon could not read its registration; the daemon's own message is on the stderr of `oxabl lsp`.
    - A daemon can serve other clients after the `oxabl lsp` that started it has exited, and the read end of its stderr can then be closed. A write to a closed pipe fails, and `eprintln!` panics on a failed write. So once the daemon holds the start lock, a thread watches its stderr (`oxabl_daemon::stderr`). When the reader has gone (`POLLERR` or `POLLHUP`), the thread points stderr at `/dev/null`. Until then stderr stays the original descriptor and every write goes out at once, so the last line of a daemon that aborts (a stack overflow, a failed allocation) reaches the editor. The daemon's own log lines ignore a failed write, for the short time before the thread acts. A reader that is alive and does not read still blocks a write when the pipe is full, as for any process.
    - `oxabl lsp` answers `initialize` only after a daemon serves the root, so the editor sends no request before that. A start on a loaded machine can take many seconds, so `oxabl lsp` has no fixed time for it. It waits while the daemon that it started runs, and while another process holds the start lock (it starts a daemon again after each exit with status 75, as above). All attempts to start a daemon share one limit of 60 s, from the first look for a daemon. The limit is checked while `oxabl lsp` waits for a daemon and before it looks for one again; it does not cover the wait for a daemon that refused the editor to exit, which is 2 s at most for each refusal. An attempt that begins after the limit has passed ends at once and starts no daemon. At the limit it stops with a message that names the daemon, its pid and the reason that it could not read the daemon's registration, if there was one. It leaves a daemon that it started and that did not serve in time running: it can still finish, and the next start finds it. Stop it with the `kill` command that the message gives. A daemon that exits during the start stops the wait at once, and the message names the exit. When the start takes longer than 1 s, `oxabl lsp` writes a line to its stderr and to the editor's log (`window/logMessage`). When the editor sent a `workDoneToken` with `initialize`, it also starts a progress report on that token (`$/progress`) and ends it before it answers. The wait for the daemon's answer to `initialize` has its own limit of 60 s, counted from the moment `oxabl lsp` sends `initialize`, so a long start does not shorten it. A daemon that accepts the connection and does not answer in time stops `oxabl lsp` with a message that names the daemon's pid and the `kill` command. `oxabl lsp` closes the connection, ends its threads for it and leaves the daemon running. It does not ask that daemon again, because it is hung and not exiting. A daemon that closes the connection before it answers is still looked for again, as above.
    - `oxabl lsp` and the daemon never wait on each other, and no client of the daemon waits on another client. Each side reads all frames from the other side as they come, also while it waits to write, and keeps them in a queue until it can handle them. `oxabl lsp` moves frames from the editor to the daemon on one thread and frames from the daemon to the editor on a second thread. Each socket connection also keeps the frames that it must write in a queue, so a send never waits for the peer to read. Thus, a large answer that waits to go out does not stop the reading of the next request, and a client that stops reading (for example, a suspended editor) does not stop the answers to the other clients. A peer that does not read fills one of these queues. When the frames that wait in one queue pass 256 MB (counted as they are on the wire; in memory they can take more), that side closes the connection and writes the reason and the pid of the peer to its stderr. The daemon then serves its other clients on. `oxabl lsp` then tells the editor whether it closed the connection itself, the daemon closed it, or the daemon exited. A write that fails also ends the connection, for example when the peer closes its read side but still sends: the reader stops, and the frames that are still sent, and the requests that wait for the consumer, are dropped, so they do not collect or cost an answer. For the stdio of `oxabl lsp`, stdin becomes `/dev/null`, so the editor's next write fails. When a connection ends, the writer gets up to 2 s to write the frames already sent. `crates/oxabl/tests/open_burst_lsp.rs` opens three large files at once, as an editor does when it restores a session, and wants all answers in 60 seconds. `crates/oxabl/tests/connection_queue_daemon.rs` tests the limits, that the count goes down when the peer reads, that a client that stops reading does not stop another client, and that a client that closes its read side is disconnected. These tests hold the server with `OXABL-TEST-HOLD:lsp.did-open` and `OXABL-TEST-HOLD:lsp.highlights` (test builds only), so they do not depend on the speed of the machine. A test build reads a lower limit, in bytes, from `OXABL_TEST_QUEUE_LIMIT`.
    - **An edit does not wait for a diagnostics analysis.** The language server computes the diagnostics of a file on a worker thread, also when the file opens, and never on the main loop. The analysis holds a database snapshot, and a write to a buffer waits until every snapshot drops. So the analysis of a unit (the parse, the semantic passes and each lint rule) calls a checkpoint for each statement and each rule (`WorkspaceIndex::checkpoint`). When a write is waiting, the checkpoint stops the analysis, and the server runs it again on the new text. This holds for the analysis of an include in the context of a root too. The preprocessor and the lexer have no checkpoint, so a write still waits for them. `crates/oxabl/tests/edit_waits_lsp.rs` times a request after the open and after an edit of a file of about 130,000 lines.
  - `oxabl analyze <file>` — a single file's resolved semantic model, dumped as a per-section-versioned JSON envelope or as text (`--schema <file|dir>` for schema-backed resolution). Introspection, not a gate: it exits 0 whatever it finds. Eight sections are emitted — `scopes`, `symbols`, `types`, `references`, `diagnostics`, `preproc`, `coverage`, and `dependencies` — each carrying its own version under `sections`, so a change to one leaves the others' numbers alone. `dependencies` is where cross-file resolution is observable: which files the run's workspace index actually consulted, and which cross-file names came back empty and why.
- `oxabl_wasm`: browser bindings in `crates/oxabl_wasm`.
  - Three `wasm-bindgen` exports — `analyze_source`, `format_source`, and `version()` (a crate version plus a build identifier, so a crash report names the exact artifact a hand-vendored copy is running) — the first two returning JSON: diagnostics carry source/severity/code/message, byte offsets, and line/column positions; a format result carries the new source, a `changed` flag, and an `error` string when the formatter declines to format (in which case the original source comes back untouched). Line and column come from the shared position helper the CLI's text output uses, so the two cannot drift.
  - Contains no ABL behavior. It is a transport adapter over the shared pipelines, which keeps every client on one implementation. A refusal collapses to one `error` string here because the wire shape has one field for it, while the pipeline keeps a deliberate bail and a contained panic apart for the clients that can tell them apart.
  - CLI-only dependencies live behind the `oxabl` crate's default-on `cli` feature so the library compiles for `wasm32`; a CI job builds the wasm target in the merge queue.

Current Work: continued dogfood-driven trust-hardening. Shipped: types of `:`-qualified member and method-call expressions on classes of the workspace, with the overload pick (`docs/design/class-members.md`), the semantic layer, the layout formatter (CLI + LSP), the language server, the VS Code extension, the curated `oxabl` public API, the browser WASM playground, the shared lint/format pipelines every client now drives, and cross-file/workspace resolution — inheritance chains, `USING` imports, literal `RUN` targets, and `SHARED` producers now link across files, with the CLI and the editor reaching identical answers from the same shared index. (The browser playground stays single-file: its exports take one source and no sibling files, so there is nothing for an index to look at.)

### `oxabl build --plan`

`oxabl build --plan` reads `oxabl.toml` and refreshes a graph of the working tree. It then lists the compile units that a change reaches. It compiles nothing. It starts no worker unless you add `--probe` (see [Compile keys](#compile-keys)). The command is listed in `oxabl --help`. The design is in `docs/design/build-tool.md`.

Until a build has recorded results, a plan lists what changed since the last refresh. After that it compares each unit with its last result, see [What the plan compares](#oxabl-build---plan).

```sh
oxabl build --plan                       # the units that changed since the last run
oxabl build --plan --all                 # also list the units that did not change
oxabl build --plan --files inc/ledger.i  # treat these files as changed (paths are relative to the current directory)
oxabl build --plan --since origin/main   # treat every file that differs from a git revision as changed
oxabl build --plan --json                # the plan as one JSON document
oxabl build --plan --probe --json        # the same, with the compile key of each unit
```

A compile unit is a file under `[workspace.sources].directories` with a root extension (`p`, `w`, `cls`, `v`, or what `root_extensions` says), minus the globs in `[build].exclude`. Without `directories`, the whole workspace is walked. One line names each unit that must rebuild, with the first reason that applies:

| Reason | Meaning |
|---|---|
| `new` | The store had not seen the unit. |
| `named` | `--files` named a file in its closure. A file that is not in the graph is listed as `unknown-file` and changes nothing. |
| `source-changed` | The bytes of the unit changed. |
| `dependency-changed` | A file that stayed in its closure changed. |
| `closure-changed` | Its closure gained or lost a file. This includes a new file that now shadows an include. |
| `unkeyable` | The unit has no compile key, so it compiles on every build. The rules that apply follow the reason. Only with `--probe`. |

Once a build has recorded results, these reasons come from them (the first that applies is shown):

| Reason | Meaning |
|---|---|
| `new` | The unit has no result. |
| `failed` | The last compile failed. |
| `source-changed`, `dependency-changed`, `closure-changed` | As above, now against the last result: a file counts when it changed in a later refresh than the one the result was made from. With `--probe` the key sections that differ name the reason. |
| `propath-changed` | The unit PROPATH differs from the last compile (`--probe` only). |
| `environment-changed` | The environment differs from the last compile; the fields are listed, for example `cpcoll` or `schema: ledger` (`--probe` only). |
| `options-changed` | `[build.compile]` or the requested outputs differ (`--probe` only). |
| `worker-changed` | The worker program is another one (`--probe` only). |
| `unverified` | The last compile has no key, and the reason is in the details. |
| `output-missing`, `output-changed` | An output of the last compile is gone, or was changed outside oxabl. An output with another time stamp and the same bytes is current. |

**`--since <rev>`.** Oxabl runs the `git` binary (no libgit2) in the workspace root: `git diff --name-only --no-renames --relative <rev>` for committed, staged and unstaged edits and deletions (a rename is the old path deleted and the new one added), and `git ls-files --others --exclude-standard` for untracked files that git does not ignore. Each file counts as if `--files` had named it. A file that is not in the graph (a `README`, a build script) is dropped without a message. Exit code 2 when the root is not in a git work tree, when `<rev>` is not a commit, or together with `--files`. Only files under the workspace root are looked at. The graph is still the graph of the working tree: an edit that git does not show (an ignored file) is seen by the refresh like any other.

**`--json`.** One document on stdout, `format` 1. The shape is not stable before 1.0, like `analyze --json`; `format` changes with it.

```json
{
  "format": 1,
  "environment": { "source": "none", "identity": null, "at": null },
  "store": { "generation": 118, "committed": true },
  "units": [
    {
      "path": "ar/post.p",
      "compile_name": null,
      "action": "rebuild",
      "reasons": [{ "kind": "dependency-changed", "paths": ["inc/ledger.i"] }],
      "key": null,
      "unkeyable": ["environment-unknown"]
    }
  ],
  "removed": ["ar/old.p"],
  "unknown_files": ["notes.txt"],
  "summary": { "rebuild": 1, "unkeyable": 0, "up_to_date": 20613, "skipped": 0 }
}
```

- `units` is sorted by path and holds the units to rebuild (`action: "rebuild"`) and the units that cannot compile where they are (`action: "skip"`, `reasons: []`, the reason in `unkeyable`). With `--all` it also holds the others (`action: "up-to-date"`, `reasons: []`).
- Every reason has `kind` and `paths`. `named` also has `via`, one path from the unit to each named file. `closure-changed` also has `gained` and `lost`, and its `paths` is both lists. `unkeyable` also has `details`, the rules that apply. `new` and `source-changed` have no paths.
- `store.committed` is `false` when the plan found the lock taken and wrote nothing.
- `removed` lists units of the store that are gone from the working tree. `unknown_files` lists the files `--files` named that are not in the graph (always empty with `--since`).
- Without `--probe`, `environment` is `{ "source": "none", "identity": null, "at": null }` and every unit has `compile_name: null`, `key: null` and `unkeyable: ["environment-unknown"]`. That is a statement about the plan, not a rebuild reason: the plan still lists only what changed. After a build, a unit that the paths and the configuration alone show cannot compile (`not-on-propath`, `shadowed-by`, `output-collision`, `package-mismatch`, `package-root-not-on-propath`) is a `skip` with that reason in `unkeyable`, as with `--probe`.
- With `--probe`, `environment` is `{ "source": "probe", "identity": "<hex>", "at": "<RFC 3339 time>" }`, and the document has two more fields. `propaths` lists the distinct unit PROPATHs, each as a list of `{ "entry": ..., "digest": ... }` (`dir`, `absent` or `sha256:<hex>`). Each unit has `propath`, an index into `propaths`, `compile_name`, and `key` (64 hex digits) or `null` with the reasons in `unkeyable`. `closure` says where the closure of the key comes from: `parsed` (the analysis of the source), `observed` (what the compiler read at the last compile, see below), or `null` without a key. With more than one PROPATH id, each unit that is a class or reaches one has `class_resolution`: `{ "uniform": <bool>, "differing": [...] }`. Each entry of `differing` is `{ "kind": "class" | "include", "name": ..., "via": <the file that writes the name>, "files": [...], "failed": [...] }`: `files` holds the file the analysis resolved the name to and every other file the name can resolve to, and `failed` names the conditions it fails (`U1`, `U3`, `rcode`, `name`; see `docs/design/build-tool/compile-key.md`, "Uniform resolution"). An entry gives the unit the reason `per-unit-propath-classes`, or `class-rcode` for `rcode`. The document then also has `class_resolution`: `{ "units": ..., "uniform": ..., "released": ... }`, the number of such units, how many of them are uniform, and how many have a key.

### Compile keys

A compile key is 32 bytes. It names one compile: the unit, its closure, its PROPATH, the environment of the worker, the compile options, the requested outputs and the worker program. `oxabl build --plan --probe` starts the worker pool, reads the environment, and computes the key of every unit. The pool starts at the same time as the refresh and stops when the keys are done. A failed probe fails the plan with the exit codes of `oxabl build --probe`. The key is BLAKE3 over a length-prefixed encoding of its inputs, with its own context string; `docs/design/build-tool/compile-key.md` gives the encoding and a worked example.

The PROPATH of a unit is `$OUT`, the `root_relative_include_paths` joined to the base directory of the unit (its own directory, or the package root of a class), `include_paths` (under the root, under `$DLC`, or `$LIB:<name>` from `[build.libraries]`), and the entries of the worker's own startup PROPATH that are under its `$DLC`. An `include_paths` entry that has none of these forms is a usage error. The compile name is the unit path below the first entry that holds it.

**A unit without a key.** Each reason is listed. The unit is in the rebuild set at every plan and compiles at every build.

| Rule | Reason | When |
|---|---|---|
| K1 | `degraded: <path>: <reason>` | The unit, or a class in its closure, has an edge set that may miss dependencies. An include is judged inside the unit that includes it, not as a root. |
| K2 | `unresolved-include: <name> in <path>` | An include does not resolve, in any branch. |
| K3 | `unresolved-class: <name> in <path>` | A class does not resolve, unless its name starts with a prefix of `[build.external_packages]` and a listed library is on the PROPATH with a SHA-256 digest. A directory never supplies a prefix. A name that a workspace superclass declares (a variable, buffer, temp-table and so on) is a member, not a class. |
| K4 | `computed-name: <name> in <path>`, `conditional-name: class statement in <path>` | An include or class name is computed. This includes a class unit whose `CLASS` statement oxabl cannot read in its own text. A class unit whose `CLASS`, `INTERFACE` or `ENUM` statement, or its name, is inside an `&IF` block is `conditional-name`: the branch the compile takes picks the name. Oxabl takes the name from the compile name when only one package root is possible: the class name is the compile name without its extension, with `/` as `.`. The compiler checks the `CLASS` name against the compile name (error 12629), and a unit that fails to compile is never cached, so a wrong guess cannot give a wrong cache hit. The unit keeps `computed-name` or `conditional-name` when more than one directory could be its package root (with `root_relative_include_paths`, or when two `include_paths` entries hold the file), when its path has a `.` in a name part, or, with `root_relative_include_paths`, when the package root is not the unit's own directory. |
| K5 | `outside-workspace: <path>`, `unreadable: <path>` | A file in the closure is outside the root and `$DLC`, or cannot be read. |
| K6 | `environment-unknown`, `unhashable-parameter: <name>`, `unhashable-library: $LIB:<name>`, `dlc-mirror-mismatch: <path>` | The environment is not known, a startup parameter names a directory, a `$LIB:` entry is a directory, or the worker's copy of a `$DLC` file differs from `[workspace.sources].dlc`. |
| K7 | `not-on-propath`, `shadowed-by: <path>`, `output-collision: <path>`, `package-mismatch: <name>`, `package-root-not-on-propath: <dir>`, `outside-root` | The unit cannot compile where it is. Its action is `skip`. Of units whose r-code lands on one path (compared ignoring ASCII case), the smallest path compiles. With the r-code beside the source, a unit outside the root is `outside-root`. |
| K8 | `class-conflict: <name>` | A name accepted as external is also the name of a workspace class. |
| K9 | `per-unit-propath-classes: <name> (<files>)` | The units have more than one distinct PROPATH, and a class name the unit reaches, or an include inside a class whose source its compile reads, resolves to different files: for another PROPATH, or on its own PROPATH against what the analysis found. A user reads a class unit of the build from its r-code in `$OUT`, which comes first, so only the file of that class unit counts for it, and not the includes of the class. |
| K10 | `class-propath: <name> in <class> finds <file>, analysed <file>` | With `root_relative_include_paths`, a class that is not compiled as a unit on the PROPATH of the unit (a class outside `directories`, for example) is compiled under the PROPATH of the unit that uses it, and that PROPATH finds another file for an include or class name of the class than the analysis did. The analysis searches the includes of a class from its package root. |
| K11 | `class-rcode: <file>` | The compile of the unit binds class r-code that oxabl does not hash: a class that is not a unit of this build, and the first PROPATH entry that holds `<pkg>/<Name>.r` or `<pkg>/<Name>.cls` holds the r-code (the compiler takes the r-code first in an entry, whatever the dates). R-code beside a class unit does no harm, because the build compiles the class into `$OUT`, which comes first. The build prints one warning that counts these units and names the r-code. Delete the stray r-code, or make the class a unit. |

**A unit that oxabl cannot read.** A source with a construct the analysis does not model, or an include name it cannot compute, has no key from its source: K1, K2 or K4 in the unit itself. When no other rule applies and the unit is not a class, the build reads the compiler's `XREF-XML` after a successful compile and stores what it read: the **observed closure**. The `XREF-XML` does not show every use of a class, so the closure also holds every `.cls` below the workspace entries of the unit PROPATH and every class unit, each with what it reads. The next plan keys the unit by those files, in a key that never equals a key from the source, so the unit compiles again only when one of those files changes. Such a unit compiles after the class units of the build. The unit has no key, and compiles, when a file of the closure is gone (`observed-missing: <path>`) or unreadable (`observed-unreadable: <path>`), when a new file can shadow one of its includes (`observed-shadowed: <path>`), when a class was added or removed (`observed-classes-changed`), when a workspace class has no key (`observed-class: <class>: <reason>`), or when the unit or a file it read looks encrypted (`observed-encrypted: <path>`): the compiler reports no include made inside encrypted source, so an encrypted unit, or a unit that includes an encrypted file, compiles at each build. A compile whose files the host resolves to other paths gives no observed closure, and the build prints a note. With `xref_format = "text"` nothing is observed. A machine with no store compiles such a unit once. `docs/design/build-tool/compile-key.md` gives the rules.

K3 sees only the class names that the analysis records. It records none from `OpenEdge.*` and `Progress.*`, so a prefix that names those namespaces does not change the key of a unit that uses them; the library digests on the PROPATH are in every key all the same.

**Parity with another tool.** `scripts/plan-parity.sh <plan.json> <list.txt>` compares the rebuild set of `oxabl build --plan --json` with a list of paths (one root-relative path per line) that another tool rebuilds for the same change. It prints the paths it **missed** (in the list, not in oxabl's set) and the **extras** (in oxabl's set, not in the list) grouped by oxabl's first reason, and exits 1 when anything is missed. It needs `jq`. `scripts/parity/run.sh` runs the scenarios under `scripts/parity/scenarios/` on the synthetic corpus in `scripts/parity/corpus/` (`OXABL=target/debug/oxabl scripts/parity/run.sh`); `cargo test -p oxabl` runs it too. A scenario is `edit.sh` (applied to a copy of the corpus after a first plan) and `expected.txt` (the list).

The closure of a unit is every file the compiler can read for it: its includes at any depth, the classes it names and the includes and classes of those, including the ones in branches an `&IF` did not take.

**What the plan compares.** Before a build has recorded results, a plan lists what changed since the last refresh that reached the store. A run that holds the workspace lock writes its refresh, so the next plan starts from it. Run `oxabl build --plan` again and the answer is "0 to rebuild" until a file changes. From the first build on, a plan compares every unit with its last result: a unit with no result is `new`, one that failed is `failed`, and a unit whose key, whose outputs or whose files differ from the result is in the set, so a build that was cancelled leaves its remaining units in the next plan. Without `--probe` there is no key, so the plan cannot see an environment, option or worker change; it says `environment from build at <time>` for the environment it did not probe. A plan that finds the lock taken (a build is running) reads a snapshot of the store and writes nothing. It ends with `(not committed)`.

**The store.** The state is in `[build].state` (default `.oxabl/build`), which must be under the workspace root: `state.db` (SQLite, WAL) and `build.lock`. Set `[build].store` to put `state.db` in another local directory when the root is on a network file system. SQLite WAL cannot run on NFS, SMB or FUSE, so oxabl stops with exit code 3 for a store there. A build writes a `.gitignore` that holds `*` in `.oxabl/`, so version control ignores it; see [Outputs and options](build-wrapper.md#outputs-and-options). The store is a cache of what the files say:

- A store with another format number is deleted and made again. There are no migrations.
- A store that is damaged or cut short is moved to `state.db.corrupt-<seconds>` (only the newest such set stays) and made again.
- A file at the store path that is not an oxabl store stops the run with exit code 3. Oxabl never deletes a file it did not create.

**How fast.** A file is read and hashed only when its size, times or inode changed. A stat taken in the two seconds before a file's last change is not trusted at the next run. A run with no change stats the files and reads the store, and that is all it does. On a synthetic tree of 28,000 files that takes about 0.2 s. An analysis runs again only for a file whose bytes changed, or that looked for a path, found a path absent, or listed a directory, where something changed since.

**Configuration.** `[build]` and its tables (`workers`, `outputs`, `compile`, `verify`, `cache`) are read strictly, as are the top level of `oxabl.toml`, `[workspace]`, `[workspace.sources]` and `[workspace.schema]`: an unknown table or key is a usage error (exit code 2) that names it. A duration is an integer and `s`, `m` or `h` (`"90s"`); a size is an integer and `KiB`, `MiB`, `GiB` or `TiB` (`"20GiB"`). `oxabl build` without `--plan` needs `[build.workers].command` and `[build].output` (or `[build].rcode = "beside-source"` and no `[build].output`), and stops with exit code 2 without them.

### `oxabl build`

`oxabl build` compiles the units that the plan lists. It needs `[build.workers].command` (the command that starts one AVM worker, see `docs/design/build-tool/worker-protocol.md`) and `[build].output` (the directory for the r-code), or `[build].rcode = "beside-source"`, which puts the r-code of each unit beside its source (`a/x.p` gives `a/x.r`) and has no `[build].output`. Oxabl ships no Progress code but its own small worker program. The build runs in this order:

1. It takes the workspace lock (`<state>/build.lock`) and, in the r-code directory, `.oxabl-build.lock`. A second build stops with exit code 3 and the process id of the first, unless the first build runs with `--yield` (see below).
2. It refreshes the graph and, at the same time, starts the workers, probes the environment and hashes the worker-side files. It computes the compile key of every unit and the plan.
3. It deletes the outputs that no result owns, then looks up the keyable units of the rebuild set in the cache and compiles. Nothing compiles before this.
4. The lookup and the compiles overlap: a unit that waits for a lookup is **pending**, and its users wait for it as they wait for a compile. A hit is installed at the final paths and recorded; a miss becomes a compile. Each worker takes the ready job of highest priority: the longest chain of units that waits for it, by last compile time. A job is a set of units that cannot be ordered, a cycle of classes, and goes to one worker, with `MULTI-COMPILE` on. A job of more than one unit compiles in two passes (three when a unit fails in the first): the compiler binds the first r-code it finds for a class, also r-code of an older compile, so only the last pass, which reads this build's r-code of the cycle, counts. When a unit failed in the pass before the last, the units of the job are recorded without a key. A unit compiles after every unit that it reads at compile time: classes before their users. A failed unit does not hold its users back; they compile and are marked **tainted** in the report. A tainted unit is recorded without a key, so the next build compiles it again, and it is never offered to a cache.
5. Each unit that compiled has its outputs moved from the worker's stage (`<state>/stage/<build>/w<n>-<s>`) to their final paths by `rename`, or by copy, `fsync` and rename across file systems. The result is recorded after the outputs are in place. Results are written to the store in batches of 500 units or two seconds, after `syncfs` on the output file system. A unit that failed loses its old outputs, so no user compiles against stale r-code.
6. Each unit that failed compiles once more, in the same order. A unit that failed because its worker was lost twice is not tried again. A unit that compiles on the second try counts as one success.
7. The last schema check runs, the uploader finishes, and the summary says what the cache did.

**R-code beside the source.** With `[build].rcode = "beside-source"`, a runtime whose PROPATH holds only the source directories runs the r-code of the build. Oxabl owns the r-code beside every unit: before the first compile it deletes the r-code beside each skipped unit and each class unit it builds, and a unit that fails loses its r-code. It creates no directory there, and a source directory it cannot write stops the build with exit code 3. The unit PROPATH has no output entry. The manifest `<state>/installed` lists the r-code that oxabl installed beside the sources. A build deletes the r-code in it that no unit expects now (a deleted source, a skipped unit, or the mode `directory` now), when the bytes are the ones oxabl installed, and a directory that this empties. A switch to `beside-source` deletes the r-code in the old `[build].output` and that directory. When the store is gone, oxabl does not know the old output directory: delete it by hand. A `.r` file that was changed or deleted by hand is installed again. The code base's `.gitignore` must ignore `*.r`. See `docs/design/build-tool.md`, "R-code beside the source".

**Output directories.** `[build].output` and the directories of `[build.outputs]` belong to oxabl. Each must be absent or empty the first time (oxabl writes `.oxabl-output` into it), and must not lie inside another. A directory that holds files and has no marker stops the build with exit code 2 and nothing is deleted. Oxabl deletes every file in a marked directory that no result owns.

**Workers that fail.** A worker is lost when its output ends, its process exits, a unit takes longer than `[build.workers].unit_timeout`, or it breaks the protocol. Oxabl stops its process group, starts another worker in the slot and puts the unit that was running, and the units of the same request that had not started, back in the queue. A unit that loses its worker twice in one build fails with `worker lost twice while compiling this unit`. When no replacement can start the build goes on with the other workers; with none left it stops with exit code 3.

**Cancel.** The first `SIGINT` or `SIGTERM` stops dispatch. Busy workers have `[build.workers].cancel_grace` (30 s) to finish their unit; what they finish is installed and recorded. Then the workers get `QUIT`, and any that is still busy is stopped. A second signal stops every worker at once. The exit code is 130 and the store is consistent: the next build compiles what was not recorded. If oxabl is killed, the workers read the end of their input and quit after their current unit.

**`--yield`** makes a build step aside for any newer build. It writes `<pid> yield` (one line) into the workspace lock instead of the pid alone. A later `oxabl build`, with or without `--yield`, that finds the lock busy and the holder marked this way checks that the pid is an `oxabl build --yield` process (so a reused pid is safe), sends it one `SIGINT`, prints `stopping the build (pid N) that yields to a newer one` to stderr, and waits for the lock for `[build.workers].cancel_grace` plus 30 s (or `--wait-lock`, if that is longer). The stopped build exits with 130 like any cancel. A holder that is not marked keeps the old behaviour: exit code 3, or wait with `--wait-lock`. An editor or a wrapper uses `--yield`, so a build from a terminal or an agent does not wait for it.

**`--fail-fast`** stops dispatch at the first failed unit; the units not started are `not-run` in the report, and there is no retry pass.

**`--events`** writes one JSON object per line to stdout while the build runs; the human output goes to stderr. **`--report <file>`** writes the result of the build as JSON, and **`--json`** prints the same document instead of the text. [What `oxabl build` reports](build-output.md) lists every event with its fields, the fields of the report and the exit codes.

**The overlay.** `--config-overlay <file>` (or `OXABL_BUILD_OVERLAY`) names a TOML file with the schema of `oxabl.toml`. Oxabl merges it over `oxabl.toml` key by key (an array replaces) and then reads the result strictly. It may set `[workspace] name`, `[workspace.sources]`, `[workspace.preprocessor]`, `[workspace.schema]` and `[build]`; any other table, an unknown key, a key whose name looks like a secret and a trust key of the remote cache (`tenant`, `cache`, `owner_keys`, `min_roster_version`) are exit code 2. Without an `oxabl.toml` the overlay is the whole configuration. For one setting the order is: flag, environment variable, overlay, `oxabl.toml`, default. `oxabl build --print-config` prints the effective settings, each with its source, and stops. A tool that owns the environment of a workspace (containers, databases, PROPATH) writes an overlay for each run; see [Drive `oxabl build` from a wrapper](build-wrapper.md).

**Exit codes.** 0 every unit compiled, 1 a unit failed after the retry pass (a skipped unit is not a failure), 2 a usage or configuration error (no worker command, no `[build].output` and no `[build].rcode = "beside-source"`, or both, a bad overlay, an output directory that oxabl does not own, workers that disagree), 3 the store, a lock or the workers could not be used, 130 cancelled.

**Compile views and check syntax.** `oxabl build --view <listing|debug-list|xref|xref-xml|preprocess> FILE` compiles one file on one worker and prints one view of it; `oxabl build --check-syntax FILE` compiles it with no output file and prints the messages of the compiler. Neither makes r-code, takes the workspace lock, reads or writes the store or a cache. The file compiles at its place on the PROPATH of the build, so a message in an include names the include file. `--stdin` compiles the text on standard input as the text of the file (an unsaved buffer): the bytes go, unchanged, to a shadow directory below `<state>/view`, first on the PROPATH, and the compiler's name for it is mapped back to the file. The view goes to stdout and the messages to stderr as `<severity> <number> <file>[:<line>:<column>]: <text>`; `--json` prints one document with the view, the messages and the links of an XREF. The exit code is 1 when the compile had an error. `oxabl lsp` answers `oxabl/compileView` and `oxabl/checkSyntax`, and the VS Code extension has a command for each view. The design is in `docs/design/compile-views.md`.

**Caches.** A cache is an optimisation: any cache error is a miss, never a failed build and never a wrong hit. `--no-cache` turns off both caches, `--no-remote-cache` the remote one. A workspace that turns the remote cache on (`[build.cache].remote = true`, or a `.oxabl/cache.toml` file) needs a binary that was built with the remote cache; without it the build stops with exit code 2 and says so, so that a CI job does not run slowly with no signal, unless you pass `--no-remote-cache`. The build ends with one line, for example `local: 12 sets offered, 12 stored`.

**The local cache** is a directory of entries named by compile key, `$XDG_CACHE_HOME/oxabl/artifacts` (`~/.cache/oxabl/artifacts`; `~/Library/Caches/oxabl/artifacts` on macOS) or `[build.cache].local`; `OXABL_BUILD_CACHE_DIR` beats both. Two copies of one workspace, or two branches, share its entries, because a key depends on content and not on the path of the workspace. An entry holds every output file of one unit and a manifest with the size and the BLAKE3 hash of each file. A read copies each file to the stage and hashes it; a file or a manifest that differs, or an entry that lists other files than the build asks for, is a miss, and a damaged entry moves to `v1/quarantine/`, which the next eviction deletes. An entry is built in `v1/tmp/` (by reflink, hard link or copy) and renamed into place whole, after one `syncfs` for a batch. A hard-linked entry shares its inode with the output, so an edit in place of the output makes the next read a miss, never a wrong hit. When the recorded size passes `[build.cache].local_max_size` (20 GiB), the end of a build removes the entries with the oldest `last-used` until 90 % of it is left. The directory is created with mode `0700`; a directory that another user owns, or that the group or others can write, is not used (one warning, every key a miss).

**Who the local cache trusts.** It trusts every process that runs as the user, so it is on only in `developer` mode. The mode is `OXABL_CACHE_MODE` (exactly `ci`, `developer` or `read-only`; another value is exit code 2), else `read-only` when `CI` is set, else `developer`. In `ci` and `read-only` mode the shared cache is neither read nor written. A CI system that does not set `CI` must set `OXABL_CACHE_MODE`. In those modes `[build.cache].local_job_dir` names a directory that serves as the local cache of one job: it must be absent or empty the first time (oxabl writes `.oxabl-cache-job` into it); a directory with files and no marker, the workspace root, an ancestor of it, `$HOME` and `/` stop the build with exit code 2, and nothing is deleted; at the start of each build oxabl deletes only `v1/` beneath it. A local entry that came from a remote cache records the tier and the signer in its manifest, but nothing authenticates that line, so the report shows it as `origin_unverified`.

**The remote cache** is in the binary only when it is built with `--features remote-cache` (`cargo install oxabl --features remote-cache`). The feature is off by default, so the library, the WebAssembly build and a plain `cargo install oxabl` carry no network or crypto code. It is on for a workspace when `[build.cache].remote` is `true`, or when `.oxabl/cache.toml` exists and `remote` is not set; `remote = true` without that file is exit code 2. A binary without the feature stops with exit code 2 and the message `this oxabl was built without remote-cache; rebuild with --features remote-cache or pass --no-remote-cache`.

The file `.oxabl/cache.toml` is part of the repository. It holds `server`, `tenant`, `cache`, `owner_keys` and `min_roster_version` (see the oxabl-cache client documentation), and no secret. `tenant`, `cache`, `owner_keys` and `min_roster_version` are the root of trust: no oxabl file, flag or environment variable can set them. naming one in `oxabl.toml` or in an overlay is exit code 2, and the message names the key; one of `OXABL_CACHE_TENANT`, `OXABL_CACHE_CACHE`, `OXABL_CACHE_OWNER_KEYS` and `OXABL_CACHE_MIN_ROSTER_VERSION` in the environment stops the build with exit code 2 that names the variable, before oxabl compiles or reads any cache. `OXABL_CACHE_SERVER` changes the server only. The mode (`OXABL_CACHE_MODE`, `CI`) and the credentials (`OXABL_CACHE_TOKEN`, `OXABL_CACHE_IDENTITY`, OIDC) come from the environment; oxabl passes them to the client and never reads or prints a credential. Any other problem with the remote cache gives one warning, and the build runs without it: a configuration the client rejects, a server that is down, an answer that fails verification, or no progress for `[build.cache].idle_timeout` (30 s; a slow transfer that keeps sending is not cut off). Each key that the remote cache cannot give is compiled.

A mode that writes (`ci`, `developer`) offers every verified set; the credentials decide where it goes. In `read-only` mode nothing is offered and the summary says `remote: read-only, 0 sets offered`. A `ci` identity that is not a `ci` member of the roster gives one warning, and every offered set shows as `not stored (Unavailable)`. The files of an offered set are read from the output directories; an output that is a symbolic link is `not stored (Unreadable)`, and a link in a directory above it is allowed. Remote hits are also stored in the local cache, with their tier and signer as `origin_unverified`.

**Verification.** A key is computed before the compile, so a set may go to a cache only after the unit passes three checks, which run while the build runs:

- **V1, inputs.** The unit and every file of its closure are hashed again after the unit finished and must equal the hashes of the key. A `$DLC` file is hashed again by the worker that compiled, from the copy the AVM compiles with. A file that changed during the compile (an edit while the unit compiles) keeps the unit out of the caches; the summary counts such units, and the next build compiles them again.
- **V2, schema.** Before a set is released the databases are imaged again, split across the idle workers, by a check that started after the unit finished. It must give the schema identities of the probe. A check starts when a set waits and `[build.verify].imaging_budget` (30) times the duration of the last imaging has passed since it ended, so the checks cost about 3% of a build, and once at the end. `batch_units` and `batch_interval` are ignored. A check that differs, or fails, stops every held and every later write of the build. A cancel releases only the sets that a check already released.
- **V3, reads.** The compile also writes a private text `XREF` (an `xref` output that you ask for serves, in either `xref_format`, otherwise a file under the stage that is not an output). Every file in the second column of its rows (or every `Source` of an `XREF-XML`) must be the unit or in its closure, as the compiler resolved it. A file that is absent, cut off or not in the shape of the format fails V3. R-code under the output directory and members of a procedure library are skipped when the closure holds a class: class resolution is protected by the plan rules. With the r-code beside the source no r-code is skipped. A unit that fails V3 is not written; its result gets no key and the file in its note, so it compiles at each build and the plan says `unverified: <file>`. The analysis missed an input: please report it. On OpenEdge 12.8 the compiler names a file only when it holds a reference. An include with only preprocessor definitions has none, and no class file has one (not a class from source, from the output directory or from a procedure library), so V3 cannot check how those were resolved. The plan rules protect them: classes are keyed only with one PROPATH id and without an external name collision, and every closure file counts by its path and bytes.

With `[build.verify].reads = false`, nothing is written to any cache, and the build says so. A cache that does not write (`read-only`, `--no-cache`) skips verification. The cache mode sets the verification policy: `ci` runs every check at full strength and refuses a setting that would lower one while the build still writes; `--print-config` shows the mode as `verification.mode`, and the report holds the policy and the number of V2 checks.

**The seam.** `oxabl::build::cache::ArtifactCache` has `fetch` (all keys at once, one outcome per key as each completes, every set installed below a stage and complete before it is reported), `uploader` (one `push` per verified set, with the artifact paths and the paths of the files in the output directories, never their bytes; `finish` returns one `StoreOutcome` per key), `writes` and `fill`. A panic in a cache call is caught and is a miss. `Layered` asks a near cache first and a far cache for the misses, and stores what the far cache gave in the near one.

**The worker program.** `PROPATH`, `OPTIONS` and `COMPILE` requests are answered by `OK`, `MSG`, `DONE` and `END`. The worker writes one small procedure for each shape of `COMPILE` statement into its stage, because the phrases (`XREF-XML`, `MIN-SIZE`, `GENERATE-MD5`, ...) are keywords; `languages` and `options` hold only letters, digits and `-_:,.`. The stage path that oxabl sends starts with `./`, because the compiler removes a leading `.` from a relative XREF file name. `DONE` counts the `MSG` lines of the unit, and a count that differs from the lines that came is a protocol error (the worker is lost). A message that has no number, row or column has `0` there, and a message with no file has the unit as its file. The text report lists a compiled unit that has messages, such as a warning with no position, as `warning <number> <file>[:row:column]: <text>`. The compile key hashes the compile part of the worker program only; the driver part (protocol, schema image, messages) can change with no rebuild. A failed unit always has a reason: the compiler messages, the error that stopped the compile, or a note that the worker gave none. The PROPATH entries that oxabl sends are relative to the worker's working directory (the output directory first, when there is one), `$DLC` entries (the worker expands them) or the paths of `[build.libraries]`.

#### Install for developers

On Linux x86_64, one command installs the static release binary (the one CI uses, see below) in `~/.local/bin`:

```sh
curl -fsSL https://raw.githubusercontent.com/oxabl-project/oxabl/master/scripts/install.sh | sh
```

The script checks the SHA-256 of the download, starts the new binary once with `--version`, and then replaces the old one in one step. If a check fails, the old binary stays. It also writes the install record `${XDG_DATA_HOME:-~/.local/share}/oxabl/install.json`. Set `OXABL_INSTALL_DIR` to install somewhere else and `OXABL_VERSION=X.Y.Z` to pin a version. On Windows, use `scripts/install.ps1` (below), or run this script in WSL. On macOS, use `cargo install oxabl`. The script warns you when the install directory is not on `PATH`, and prints how to install the agent skill (`oxabl skill install`).

**Windows.** On Windows x86_64, one command installs the release binary in `%LOCALAPPDATA%\oxabl\bin` (PowerShell 5.1 or 7):

```powershell
irm https://raw.githubusercontent.com/oxabl-project/oxabl/master/scripts/install.ps1 | iex
```

`install.ps1` does what `install.sh` does: the same release rules, the SHA-256 check, one start with `--version`, then the old `oxabl.exe` moves aside and the new one takes its place (Windows cannot overwrite a running program; a later run deletes the old file). It writes the same install record, `${XDG_DATA_HOME:-~\.local\share}\oxabl\install.json`, with `"installer":"install.ps1"`. `OXABL_INSTALL_DIR`, `OXABL_VERSION` and `OXABL_UPDATE_API_URL` work as in `install.sh`. The release asset is `oxabl-x86_64-pc-windows-msvc.zip` with `oxabl.exe` at its top level, and its `.sha256`. The binary links the C runtime statically and has the `self-update` feature. It has no `remote-cache` (the cache client's crypto crate needs a Unix system). On Windows, `check`, `format`, `explain`, `skill` and `self-update` run natively, and paths with a drive letter, `\` or `/` and names in another case work. `build`, `daemon`, `lsp` and `mcp` exit with an error that says they need WSL, until the daemon has a named-pipe transport.

**Self-update.** A binary that the script (or the VS Code extension) installed is *managed*: the install record names its path. A managed binary built with the `self-update` feature (the release binary has it) updates itself:

- `oxabl self-update` checks and installs now. It prints `oxabl was updated from 5.1.0 to 5.2.0` or `oxabl is up to date (5.1.0)`. Exit code 2 means the binary is not managed. Exit code 3 means oxabl could not establish the newest release (network, API, an incomplete release or a failed check). That is never "up to date".
- `oxabl self-update --check [--json]` installs nothing. The JSON is `{"installed":"5.1.0","latest":"5.2.0","update":true,"managed":true}`.
- At the start of `oxabl lsp`, and after `build`, `check` and `format`, a managed binary starts a detached `oxabl self-update --background` when a check is due: at most one success a day, and after a failure a back-off of 15 minutes that doubles up to a day. The command never waits for the network. The state, the lock and the log are in `${XDG_STATE_HOME:-~/.local/state}/oxabl/` (`update-state.json`, `update.lock`, `update.log`).
- After an update, the new binary refreshes the installed agent skill (`oxabl skill install --refresh`). It creates no store and no link; a failure is a warning and the update stands.
- It is off when `CI` or `OXABL_NO_SELF_UPDATE` is set, when the binary is not managed, and when the binary has no `self-update` feature. The feature is off by default, so a plain `cargo install oxabl` carries no network or crypto code; `cargo install oxabl --features self-update` adds it.

Oxabl finds the newest release from the tags `oxabl-vX.Y.Z` (the highest plain version) and reads that release: it must not be a draft or a pre-release, and it must have both assets of its own target: `oxabl-x86_64-unknown-linux-musl` (any system but Windows), or `oxabl-x86_64-pc-windows-msvc.zip` on Windows. For the zip, oxabl checks the SHA-256 of the whole archive, takes only the entry `oxabl.exe` at its top level (the CRC must match), and then follows the same steps as for the Linux file. It trusts HTTPS to GitHub and the SHA-256 of the release; there are no signatures. A running `oxabl lsp` or build keeps its old file; nothing restarts it. For tests, `OXABL_UPDATE_API_URL` replaces `https://api.github.com`. Oxabl uses it only for a loopback host (`127.0.0.1`, `localhost`, `[::1]`); `install.ps1` reads the host from the parsed URL, so a URL with user information is not loopback, and it follows a redirect only to an https URL. On Windows the replace is two renames (the old `oxabl.exe` moves aside, then the new file takes its place), so for a very short time no `oxabl.exe` exists: a command that starts in that window fails with "not recognized". Linux replaces the file with one atomic rename and has no such window. The old file stays until a later update deletes it.

#### Install the binary in CI

Each release of the `oxabl` crate attaches `oxabl-x86_64-unknown-linux-musl` and `oxabl-x86_64-unknown-linux-musl.sha256` to its GitHub release (the tag is `oxabl-v<version>`). The binary has the `remote-cache` and `self-update` features (set `CI` or `OXABL_NO_SELF_UPDATE` and it does not update itself). It is static, so it does not need glibc and it starts in any Linux image, such as the usual OpenEdge images (Ubuntu 22.04). It uses the jemalloc allocator.

Download the binary, check the SHA-256, and run it. This is an example for a GitHub Actions or Gitea Actions job:

```yaml
- name: Install oxabl
  run: |
    version=3.0.2   # the release you want
    base=https://github.com/oxabl-project/oxabl/releases/download/oxabl-v$version
    curl -fsSL -O "$base/oxabl-x86_64-unknown-linux-musl"
    curl -fsSL -O "$base/oxabl-x86_64-unknown-linux-musl.sha256"
    sha256sum -c oxabl-x86_64-unknown-linux-musl.sha256
    install -m 0755 oxabl-x86_64-unknown-linux-musl /usr/local/bin/oxabl
    oxabl --version
- run: oxabl build
```

The `sha256sum -c` step fails the job when the file is not the one that the release holds. Pin the version: do not download "latest" in a job that you cannot repeat.

To build the same binary yourself, run `scripts/build-musl.sh <out dir>` (it needs Docker), then `scripts/check-musl.sh <out dir>/oxabl-x86_64-unknown-linux-musl`. CI runs both scripts on each pull request. The check installs no package: it reads the ELF program headers with `scripts/elf-is-static.sh`.

On Windows, a job can download `oxabl-x86_64-pc-windows-msvc.zip` and its `.sha256` the same way, check the digest (`Get-FileHash -Algorithm SHA256`) and unpack `oxabl.exe`. To build it yourself, run `pwsh -File scripts/build-windows.ps1 <out dir>`, then `pwsh -File scripts/check-windows.ps1 <out dir>/oxabl-x86_64-pc-windows-msvc.zip`. The CI job `windows-binary` runs both on each pull request that touches the release path or the platform code.

#### Testing against a real AVM

The black-box tests of `oxabl build` use a fake AVM. The fake also stands in for the runtime: a test asks it which file a program runs, with the runtime PROPATH in its `PROPATH` variable. One table of runtime cases (`crates/oxabl/tests/common/runtime_cases.rs`) runs against the fake in CI and against OpenEdge in `build_openedge/runtime.rs`, so the fake keeps the measured rule. Two opt-in test files run the tests against OpenEdge. Every test in them is `#[ignore]`, and a test fails, never skips, when its variables are missing.

- `crates/oxabl/tests/build_openedge.rs` needs an installation or container with databases. `OXABL_OPENEDGE_COMMAND` is the worker command as a JSON array with `{program}` and `{root}` (it connects the databases through its `.pf` and starts in `{root}`). `OXABL_OPENEDGE_WORKSPACE` is a host directory that the worker sees, `OXABL_OPENEDGE_WORKER_ROOT` is the same directory as the worker sees it, `OXABL_OPENEDGE_PROVERSION` is the version as `PROVERSION` prints it (`12.8`), and `OXABL_OPENEDGE_DATABASES` lists the connected databases in order. `OXABL_OPENEDGE_WORKERS` (default `1,4,8`) gives the worker counts of the timing test. The runtime tests (`build_openedge/runtime.rs`) set the runtime `PROPATH` in the environment: they put `env PROPATH=...` in front of the AVM executable, so the command must name `_progres` (or `pro`, `mpro`, `bpro`), and `env` must exist where it runs.
- `crates/oxabl/tests/build_openedge_scratch.rs` creates scratch databases from the empty database of the installation and never touches another. `OXABL_OPENEDGE_EXEC` is the prefix that runs a program where OpenEdge is (`["docker","exec","-i","-w","{root}","<container>"]`), `OXABL_OPENEDGE_SCRATCH` is a directory there, and `OXABL_OPENEDGE_DLC` (default `/psc/dlc`) is the installation. It also reads the workspace, worker root and version variables above.

```bash
cargo test -p oxabl --test build_openedge -- --ignored --nocapture --test-threads 1
cargo test -p oxabl --test build_openedge_scratch -- --ignored --nocapture --test-threads 1
```

The compile tests build the fixture in `crates/oxabl/tests/fixtures/openedge/`. They compare r-code with a mask: r-code is not byte-deterministic, so two files are equivalent when they have the same size and differ only where repeated compiles of one unit in one root differ (and two bytes around each such byte). The tests print `EVIDENCE` lines for what the compiler lists in `XREF-XML` and which class a unit is compiled against.

### Feature switches

The `[workspace.features]` table in `oxabl.toml` turns oxabl features on or off for a project. `oxabl.toml` is the one place that decides. In an `oxabl.toml`, both keys default to `true`.

| Key | Covers in the editor | Covers in the CLI |
|---|---|---|
| `diagnostics` | Every diagnostic oxabl reports for a source file (parse, preprocessor, semantic and lint findings), the code lenses of the effect rules and the inlay hints (the database hints and the parameter-name hints). | `oxabl check` does not run or report the diagnostics channel. |
| `format` | Formatting, format selection, so format on save, and the source actions (the keyword fixes, organize `USING`s and strip AppBuilder markup). | `oxabl check` does not run or report the format-drift channel. `oxabl format` and `oxabl fix` refuse to run. |

With `diagnostics = false`, the language server publishes an empty list for each open document. This clears what it published before. With `format = false`, `textDocument/formatting`, `textDocument/rangeFormatting`, `textDocument/rangesFormatting` and `textDocument/codeAction` return no edits. The server keeps the formatting capability, because the file can change while the server runs. A change to `oxabl.toml` applies at once, with no reload.

`oxabl check` writes one note on stderr for each feature that is off, for example `note: diagnostics are off in oxabl.toml ([workspace.features]); not checked`. If both features are off, `check` exits 2. A gate that checks nothing must not pass. `check --no-format` with `diagnostics = false` also checks nothing, so it also exits 2. `--update-baseline` exits 2 with `diagnostics = false`, because it would erase the recorded findings. `--json`, `--watch` and `--baseline` follow the same rules.

`oxabl format` and `oxabl fix` (also `--check` and `--stdout`) exit 2 with `format = false`. It writes nothing. `--style` skips `oxabl.toml`, so it also skips the switch. No command-line flag overrides `[workspace.features]`. `build`, `explain`, `analyze`, `lsp` and `daemon` do not read it.

**An `oxabl.toml` that oxabl cannot read turns both features off.** The language server then publishes no diagnostics and returns no formatting edits until the file is fixed. It sends one `window/showMessage` warning that names the problem, and it keeps the `window/logMessage` lines. A project that turned a feature off does not get it back from a typo.

**With no `oxabl.toml` at all, the language server turns both features off,** and the CLI keeps both on. An editor offers only what needs no setup: the document outline, folding, and selection ranges. So installing the CLI for these features does not start formatting or linting code that no project configured. The server shows no message about it.

A project that wants only the highlighting, outline, folding, and selection ranges in the editor turns both off:

```toml
[workspace]
name = "my-project"

[workspace.features]
diagnostics = false
format = false
```

Remove the table, or set a key to `true`, to turn the feature on.

### Lint configuration

Lint rules are in groups. The `LINT` rules are in the `default` group, which is always on. The `strict.transactions`, `strict.locks`, `strict.access`, `strict.handles`, `strict.nulls` and `strict.calls` groups are off until you enable them. The plan for all strict rules is in `docs/design/strict-analysis-plan.md`. These strict rules are available now. They are in preview and report at `warn`:

| Code | Name | Group | Reports |
|---|---|---|---|
| CL001 | `run-value` | `strict.calls` | `RUN VALUE(...)` with a computed target |
| CL002 | `dynamic-invoke` | `strict.calls` | `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW`, `DYNAMIC-PROPERTY`, `CREATE CALL` |
| CL003 | `signature-mismatch` | `strict.calls` | a `RUN` whose arguments differ from the callee's parameters in count, kind, mode or type |
| CL004 | `unresolved-call` | `strict.calls` | a `RUN` of a name that is neither a procedure of the file nor a program on the search paths |
| CL005 | `shared-state` | `strict.calls` | `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definitions |
| TX006 | `missing-no-undo` | `strict.transactions` | a variable, parameter, temp-table or property without `NO-UNDO` |
| HD001 | `handle-not-deleted` | `strict.handles` | a dynamic object (query, buffer, temp-table, dataset, widget, ...) that some path loses without a delete |
| HD002 | `delete-not-in-finally` | `strict.handles` | a delete that an error between the create and the delete skips |
| HD003 | `persistent-procedure-leak` | `strict.handles` | `RUN ... PERSISTENT SET h` whose procedure nothing deletes |
| HD004 | `memptr-not-freed` | `strict.handles` | `SET-SIZE(m) = n` with no `SET-SIZE(m) = 0` on a normal path |
| HD005 | `missing-widget-pool` | `strict.handles` | dynamic objects created with no widget pool scoped to the procedure, once per file |
| LK001 | `default-lock` | `strict.locks` | a `FIND`, `FOR` or `PRESELECT` phrase, `CAN-FIND` or `OPEN QUERY` phrase on a database table with no lock phrase (it takes `SHARE-LOCK`). It has the fixes `Add NO-LOCK` and `Add EXCLUSIVE-LOCK` (a `CAN-FIND` has the first only) |
| LK002 | `lock-outlives-transaction` | `strict.locks` | a record still locked after its transaction ends, because the buffer's scope is wider (a `DO TRANSACTION` reading into a procedure-wide buffer, or an internal procedure using the file's buffer) |
| LK003 | `lock-upgrade-in-loop` | `strict.locks` | a `NO-LOCK` read locked again with `FIND CURRENT ... EXCLUSIVE-LOCK` (or a re-find by `ROWID`) on every iteration of a loop |
| TX001 | `implicit-transaction` | `strict.transactions` | a `FOR`, `REPEAT`, `DO ON ERROR` or internal procedure that is a transaction block only because it updates the database, with no `TRANSACTION` keyword |
| TX002 | `procedure-wide-transaction` | `strict.transactions` | a main block that updates the database directly, so one transaction spans the whole procedure (once per file) |
| TX003 | `transaction-spans-ui` | `strict.transactions` | `WAIT-FOR`, `UPDATE`, `SET`, `PROMPT-FOR`, `PAUSE` (with no time), `MESSAGE ... VIEW-AS ALERT-BOX` and other input statements inside a transaction |
| TX004 | `transaction-spans-call` | `strict.transactions` | a `RUN` inside a transaction whose callee is not in the file (another program, `RUN ... IN h`, `RUN VALUE`) |
| TX005 | `scope-widened` | `strict.transactions` | a reference outside a `FOR` block that raises the block's buffer scope to the procedure |
| DB001 | `find-in-loop` | `strict.access` | a `FIND` or `CAN-FIND` of a database table that runs once per row of a `FOR EACH` or query loop (N+1) |
| NL001 | `unknown-in-comparison` | `strict.nulls` | a possibly unknown variable used in an ordering comparison or condition |
| NL002 | `unknown-propagation` | `strict.nulls` | a possibly unknown variable in arithmetic that is stored or displayed |
| NL003 | `field-after-failed-find` | `strict.nulls` | a buffer field used after a `FIND ... NO-ERROR` that may have failed, with no `AVAILABLE` test |
| NL004 | `nullable-db-field` | `strict.nulls` | a database field that starts at `?` and is not mandatory, used without a test for `?` |
| NL005 | `missing-return` | `strict.nulls` | a method, user function or computed property getter with a return type, with a path that reaches its end without `RETURN`, or a `RETURN.` with no value, so it returns `?` |

The six rules before `HD001` and the `NL` rules are context-free: each finding depends only on the text of its own file, expanded with no arguments and no includer defines. The `HD` rules read the lifetimes of dynamic objects in one file (`oxabl_handles`) and are checked the same way. They are in preview. An include that ends with an object still live may leave the delete, or the widget pool, to its includer. Such a finding says so in its help, and no autofix may change it. `HD005` is reported once per file, at the file's own first create: a program reports its own first create, and an include that is checked alone reports its own. A `HD` finding whose anchor is in an include is reported in the include when the include alone shows it. Otherwise (the object is created or named in the program, or deleted in an include that has no create) it is reported in the program, at the `{...}` that includes the file, with the include's path and line in the message and a lower-confidence note in the help. It is never reported in both places. The `LK` rules and `TX001`-`TX005` read the buffer scopes, transaction blocks and locks of one file (`oxabl_scope`) and are routed like the `HD` rules. They report only on tables of the loaded schema, so they are silent when no schema is configured (a `DO TRANSACTION` needs no schema for `TX003` and `TX004`). They never report when the analysis cannot decide (a recovered parse, an unexpanded include). `LK002` and the `TX` rules rest on rules of the scope model that are not yet checked against a compiler listing (`docs/design/strict-analysis-open-questions.md`, sections 7.7 and 7.8). `DB001` reads the database effects of one file (`oxabl_effects`), over the same scope analysis, and is routed and silenced the same way (section 8.8). For most files that is the whole answer. It is not for a parametrised include fragment: `{1}`, `{&name}` and `&IF DEFINED(...)` resolve against no includer, so a statement that holds one can compile differently in each includer.

`NL005` has two kinds of finding. A path that falls off the end is found in the control-flow graph of each method, function and computed property getter (`oxabl_flow`), and reported on the closing `END METHOD`, `END FUNCTION` or `END GET`. A `RETURN.` with no value in such a routine is reported on the statement. `RETURN` with a value, `RETURN ERROR`, `RETURN NO-APPLY`, `UNDO, RETURN`, `UNDO, THROW`, `THROW`, `STOP`, `QUIT` and a loop that nothing leaves end a path. An error counts as a path to the end only when the author handled it: a `CATCH` block or an `ON ... UNDO, LEAVE` phrase. The default error handling of a block is not followed, because the flow model of it is not checked against a compiler. A routine with an include that was not expanded, a `{&name}` that expanded to nothing, or an `&IF` the preprocessor did not decide gets no fall-off finding, and a recovered parse gets no finding at all. `VOID` methods, constructors, destructors, `SET` accessors, abstract methods, `FORWARD` and `IN` functions and automatic accessors have no value to lose and are not checked. The OpenEdge 12.8 compiler (12.8.9) accepts a typed method, function or `GET` that falls off its end with no warning, and the routine returns `?`. For a `RETURN.` with no value in a method or function it gives warning 2750 ("missing a return value expression. At runtime it will return the unknown value"), and the routine returns `?`.

**Related locations.** A finding can give other places as related locations, each with a short message, for example the earlier declaration of a name that is declared again (`SEM0001`). The `HD` and `NL` findings give the statements on their path: the `FIND ... NO-ERROR` statements that may leave the buffer empty (`NL003`), the declaration, assignment or test that may give a variable `?` (`NL001`, `NL002`), the statement that reads the record whose field may be `?` (`NL004`), the create of an object and the statement after which a path loses it (`HD001`-`HD004`), and the other creates with no widget pool (`HD005`). In an `ASSIGN`, the source is the pair that may store `?`, and a use after a pair that writes the variable reads that pair. A test such as `IF p = ? THEN` is a source when it can make an unknown value `?`, also when another source gives `?` too. A field whose record may come from outside the unit gives a note at the definition of a parameter, shared or trigger buffer, or at the header of an internal procedure, function, method or trigger that reads a buffer of its file. A buffer of the main block holds no record when the program starts, so it gives no such note. A `NL` finding shows at most eight sources, and `HD005` at most eight other creates; the last says how many more there are. A search for the sources that goes past its work budget, or that meets a `?` it cannot explain, gives no related location, never a partial list. A related location in an include is in the include file, at its own line. `oxabl check` writes each one on a `note:` line after the finding (`note: path:line:col: message`), and `--json` writes them in the `related` array of the finding (since version 4 of the report), each with its `path`, `message`, byte `span`, and `start` and `end` when the file can be read. The language server sends them as `relatedInformation` to a client that advertises `textDocument.publishDiagnostics.relatedInformation`. Another client gets the same diagnostic without them.

**Include files.** A strict rule reports code from an include in the include file, once, and not in the program that includes it. The one exception is a `HD`, `LK`, `TX001`-`TX005` or `DB` finding that the include cannot show alone (see above). `oxabl check <dir>` therefore also checks the `.i` files of the tree, but only for context-free rules, and only where the configuration enables one for that file. A directory that holds only such include files is checked too; `check` exits 2 for "no ABL files" only when it finds nothing to check. Other findings of a fragment (parse errors, undefined names, unused variables) stay hidden, because a fragment often does not parse or resolve alone. A baseline keys such a finding by the include's path. A finding is lower confidence when the part of its statement that the rule reads can change with the includer: a `{&name}`, `{n}`, `{*}` or `{file.i <args>}` reference, an `&IF`, or an argument-less `{file.i}` that did not resolve or has a reference or an `&IF` of its own. An include guard does not count (also the `&IF DEFINED(x) &THEN &ELSE <define x> &ENDIF` form); a comment is not part of a statement; a `{&name}` that an earlier `&SCOPED-DEFINE` in the same fragment gave a fixed value outside any `&IF` does not count (a `&GLOBAL-DEFINE` still does); and `RUN VALUE` (CL001) counts only for its target. The help of such a finding says that it depends on the including file, and no autofix may change it. A TX006 finding on a definition with a literal `SHARED` keeps the "producer and every consumer" help; one whose modifier slot holds a reference says that an includer may make it `SHARED`. The run cannot see what an includer's arguments would add, for example a `NEW SHARED` modifier that comes from `{&mod}`, so such a finding can also be missing. Limits:

- `oxabl check <file>` checks that one file. It does not check the includes of a program. Name the `.i` file to check it.
- `check` does not find an include outside the directory that it walks, or an include with an extension other than `.i`.
- In the editor, an open `.i` file shows its context-free findings. The editor does not show the help, so it does not show the lower-confidence note.
- The text summary and `--json` count these files apart from the roots (`include_files_checked`).
- `HD005` in an include is judged by the roots of the same run, under one conservative rule: it is dropped only when every file that can include it is known and is a root of the run that gives the objects a widget pool. The help names the roots that give none. Any doubt keeps the finding with the note that the includer was not seen: an include reached through another include, an inactive `&IF` branch, a computed or unresolved include name, two include files with the same base name, a root that a trigger file or other non-root file includes, a symbolic link, an include path outside the workspace, a parse that recovered, or another file of the workspace (an include file, a trigger file, notes, a log) that holds a reference to it. Includers outside the workspace directory are not seen. `check --watch` and the editor keep the note. See `docs/design/strict-analysis-open-questions.md` for the full list.
- A finding in an include lists the programs of the run that include it (its includers). `--json` adds an `includers` object to the finding: `count` is the number of checked programs that include the file, at any depth, and `first` holds at most three of them as `path:line`, sorted by path and then line. The line is the `{...}` in the program that brings the include in. A program that reaches the file more than once counts once, at its first site. The text output adds one line after the finding: `note: included by 2 files, e.g. a.p:3, b.p:7`. `count` is `0` when no checked program includes the file; the text output then has no note. When the includes of some checked programs are not known (a program that cannot be read or analysed, or that has an include that does not resolve, cannot be read or is elided), `unknown` gives their number and `count` is a lower bound: the note says `included by at least 2 files, e.g. …; the includes of 1 checked file are not known`, or `includers not known: …` when `count` is `0`. `unknown` is omitted when it is `0`. With `--no-preprocess` no include is read, so a finding has no `includers` and no note. Programs outside the checked tree are not counted. `--watch` does not add includers. The baseline key does not read includers, so a baseline that you recorded before still matches. The Language Server does not show them.

See `docs/design/strict-analysis-open-questions.md` for the reasons and for the plan for rules that depend on the includer.

Configure lint in `[workspace.lint]` in `oxabl.toml`:

```toml
[workspace.lint]
enable = ["strict.calls"]       # turn on groups; "strict" selects every strict.* group
unused-variable = "info"        # a rule by kebab name ...
LINT0006 = "off"                # ... or by code

[[workspace.lint.overrides]]
files = ["legacy/**", "old/report.p"]
disable = ["strict"]            # turn off groups for these files
undefined-symbol = "warn"

[[workspace.lint.overrides]]
files = ["legacy/new"]          # a directory selects every file under it
enable = ["strict.calls"]
```

- **Severities:** `off`, `hint`, `info`, `warn` (or `warning`) and `error`. A rule that you do not configure uses its default severity.
- **Patterns:** globs relative to the directory that holds `oxabl.toml`, written with `/` and matched case-insensitively. `*` stays in one directory and `**` crosses directories.
- **Precedence**, lowest first: the rule default, then `[workspace.lint]`, then each override whose `files` match, in file order. A later override wins, so put broad patterns before narrow ones. In one table, a setting for a rule wins over a setting for its group, and `disable` wins over `enable`. A group toggle turns rules on or off but keeps the severity that an earlier table set. A severity on a rule turns the rule on, also when its group is off. A group toggle in an override replaces a setting for a single rule in `[workspace.lint]`, because an override is more specific than the global table. It does not replace a setting for a single rule in the same override or in an earlier override: overrides rank equal, so that setting stands, whatever the order. A later rule setting always wins. Example: with `CL001 = "off"` in `[workspace.lint]`, an override that enables `strict.calls` turns `CL001` on for its files. With `CL001 = "off"` in an override for `a/**`, a later override for `**/*.p` that enables `strict.calls` leaves `CL001` off in `a/`.
- **Mistakes:** an unknown rule or group name, a toggle of the `default` group, a bad pattern, and an override with no `files` patterns are warnings. oxabl ignores that entry and applies the rest. A value that is not a severity is a config error.

The CLI, the language server and the daemon apply the same settings to each file.

#### Baseline

Use a baseline to adopt a rule on existing code. The gate then fails only on new findings:

```sh
oxabl check src --baseline oxabl-baseline.json --update-baseline   # record the current findings
oxabl check src --baseline oxabl-baseline.json                     # fail only on new findings
```

- A finding matches an entry by rule code, workspace-relative path, a hash of the flagged line and span, and an occurrence number for identical findings. Whitespace runs are collapsed and letters are folded to lower case before hashing, so a change of keyword case does not change the match. The file has no line numbers, so edits that move a finding to a different line do not change the match.
- Paths are made relative to the workspace root (the directory with `oxabl.toml`, else the directory with the baseline file) after the file system resolves them, so `src/sub/../a.p` and `src/a.p` are one file, and a `..` that follows a symlink names the file that is read. On Windows the path also takes the case of the file system, so `SRC\A.P` and `src\a.p` are one file. A finding in a file outside the root is reported but never recorded; `check` says how many.
- Identical findings in one file (same rule, same text) are told apart by their order only. If you add a third identical line above two baselined ones, the count of new findings is right, but the finding that `check` shows as new is the last copy, not the line that you added.
- `check` writes the counts to stderr: `new`, `baselined`, and `stale` (fixed findings that are still in the file). With `--json`, the report has a `baseline` key with the same counts, and `diagnostics` holds only new findings.
- `--update-baseline` adds the new findings and removes the stale entries. It keeps the entries of files that the run did not check. It cannot be used with `--no-lint`.
- Exit codes do not change: `1` for a new finding, format drift or a failed file, `2` for a missing or malformed baseline. Stale entries do not fail the run.
- The file is pretty-printed JSON, sorted by path, code, hash and occurrence:

```json
{
  "version": 2,
  "entries": [
    { "path": "src/orders.p", "code": "LINT0002", "hash": "5f0c3a5e9d2b7c11", "occurrence": 0, "message": "..." }
  ]
}
```

The `message` field is only for the reader; matching does not use it. A version 1 file (which hashed the text with its case kept) is refused with an error: delete it and record the baseline again with `--update-baseline`.

#### Fix

`oxabl check --fix` applies the preferred quick fix of each reported finding and writes the files. The fixes and their rules are in `docs/design/quick-fixes.md`.

```sh
oxabl check src --fix                       # fix every reported finding that has a preferred fix
oxabl check src --fix --fix-only TX006      # only this rule, by code or by name; repeatable, or comma-separated
oxabl check src --fix --json                # the report has a `fix` object
```

- The fix phase analyses the tree on its own, with branch tracking, and applies the preferred fixes of each file together or not at all. A finding that `--baseline` hides is not fixed.
- A file is written only when no two edits change the same text, the token guard of the formatter holds for the whole file, the fixed text parses and a fixed finding is gone, and the file did not change on disk while the run went on. It is written through a temporary file and a rename, in its own encoding. Otherwise it stays as it was, and stderr says `not fixed <path>: <reason>`. A written file has the line `fixed <path>: <n> fixes` on stderr.
- The analysis after the fix phase reports the files as they are on disk. The findings, the format channel and the exit code come from that run.
- `--fix` is one pass, and exits 2 with `--no-lint`, `--update-baseline` or `--watch`. `--fix-only` needs `--fix`; an unknown rule exits 2.
- `crates/oxabl/tests/quick_fix_cli.rs` tests it through the binary. The markers `OXABL-TEST-FAULT:fix.conflict`, `OXABL-TEST-FAULT:fix.guard`, `OXABL-TEST-PANIC:fix.apply` and `OXABL-TEST-HOLD:fix.write` in a source make a test build of `oxabl` conflict two fixes, add a token to the fixed text, panic in the engine, or wait before the file is read again; no other build reads them.

#### Summary

A large result is not a work queue. Use `--summary` to get counts instead of each finding:

```sh
oxabl check src --summary                   # counts per rule, then the files with most findings
oxabl check src --summary --summary-top 25  # list 25 files, not 10
oxabl check src --summary --json            # the same counts in the report
```

- The text output has no finding lines. It shows the number of findings and files, the rules by count, and the files by count (`--summary-top`, default 10; the heading says how many of all files it shows). A tie goes by name. A run with no finding prints the usual "no findings" line and no counts.
- The counts are of the findings that the run reports. With `--baseline`, they are the new findings. With `--include-findings`, they include those findings, by the include file. A finding in an include counts for the include file, once, whatever the number of programs that include it, and also when the include's own check reports it. A file counts once, however its path is spelled.
- The exit code does not change. Parse failures, format drift and the other output on stderr stay as they are.
- With `--json`, `diagnostics` is not changed and the report has a `summary` object: `findings`, `files` (all files with a finding), `by_rule` (`code` and `count`) and `by_file` (`path` and `count`, the first `--summary-top`). The report `version` is 5: it adds `summary` and the `includers` of a finding in an include.
- `--summary` cannot be used with `--watch`. `--summary-top` needs `--summary`.

### WebAssembly browser package

The browser package is owned by this repository. It contains no ABL-specific
implementation: `crates/oxabl_wasm` only converts the shared analysis and
formatting results into a browser-friendly JSON wire shape.

```bash
rustup target add wasm32-unknown-unknown
cargo install wasm-bindgen-cli --version 0.2.126 --locked
./scripts/build-wasm.sh
```

The output is written to `target/wasm-web` by default. Pass a directory as the
first argument to stage it for a static-site consumer. Releases attach the
packaged browser artifact as `oxabl-wasm-web.tar.gz`.

The script builds with the `wasm` cargo profile (`opt-level = "z"`, fat LTO, one
codegen unit) and drops the name section, because a visitor downloads the file.

Two surfaces share the pipelines. `analyze_source` and `format_source` take one
buffer with the default configuration and no preprocessing. The `project_*`
exports hold a bounded virtual workspace in memory (`oxabl.toml`, `.df` schemas,
include files and programs) and answer diagnostics, inlay hints, hover, go to
definition, completion and formatting for one of its files, the same way the
language server does for a file on disk. The schema loads from the virtual
files through `PipelineConfig::load_schema_from_fs`.

The CLI version must match the `wasm-bindgen` crate version, which is pinned
exactly (`=0.2.126`) rather than as a caret range — see the recovery notes below.
A mismatch fails at bindgen time, which is *after* `cargo build` succeeds, so the
CI wasm job will not catch it; only this script or a release will.

#### Crash recovery in the browser

`wasm32-unknown-unknown` builds with `-Cpanic=abort` on stable Rust, so a Rust
panic there cannot be caught inside wasm: it lowers to an `unreachable` trap that
reaches JS as a `WebAssembly.RuntimeError`. `catch_panic` is therefore a
documented pass-through on this target, and the browser gets a different
mechanism with two halves:

1. A panic hook stashes the formatted panic message on
   `globalThis.__oxablPanicMessage` before the abort. std runs the hook to
   completion before the panic runtime aborts, so the write lands before the trap.
2. The consumer's `catch` reads that message and calls `__wbg_reset_state()`,
   generated by `--experimental-reset-state-function`. That builds a fresh
   instance from the already-compiled module with Rust statics reset and re-runs
   the start function — which re-arms the hook, so a second crash is reported and
   recovered just like the first.

So a visitor sees a readable message naming the failure and an engine that keeps
working, instead of a raw trap string and a demo bricked until page reload.

Two build-time assertions in `scripts/build-wasm.sh` protect this, because **no
CI job runs `wasm-bindgen` at all** — the `wasm` job stops at `cargo build`:

- `__wbg_reset_state` is exported. Drop the flag and the artifact still builds
  perfectly; the consumer just calls a function that is not there and recovery
  silently stops working. This assertion is the only thing that turns that into a
  failure.
- No exception-handling instructions were injected. `--force-enable-abort-handler`
  would reach the same reinit machinery, but it injects `try_table`/exnref
  instructions and two `WebAssembly.Tag` imports, raising the browser floor to
  roughly Chrome 128 / Firefox 131 / Safari 18.4 — where the module fails to
  *instantiate* rather than degrading. That is a bad trade on a first-contact
  surface, so the assertion pins the decision.

`./scripts/build-wasm.sh <dir> --verify` additionally enables the `debug-panic`
feature, adding a `debug_panic()` export. No ABL input reaches a parser panic, so
that export is the only way to exercise the crash path by hand. It must never be
used for a release build, and the release workflow does not.

Hangs are **not** covered: an infinite loop freezes the main thread, is
indistinguishable from a trap to a visitor, and needs a Web Worker with a timeout.

## Benchmarks

Oxabl's priority is correctness and speed. A typical file can be parsed in sub-millisecond time, a 10k file codebase is done in a few seconds (with preprocessing off)

Benchmarks are run with `cargo bench -p <crate>`. Each crate has its own benchmark so we can track the performance of individual components in the toolset.

`cargo bench -p oxabl_pipeline --bench tx_rules_bench` runs one set of synthetic programs with each of TX001 to TX004 on, and with none on. TX004 builds the workspace effect summaries of its callees, so its case includes them. A TX004 that costs much more than TX001 to TX003 shows as a gap between the cases.

`docs/performance.md` is the performance guide. It describes the end-to-end and memory benches of `crates/oxabl_bench` (`check/*`, `format/file_end_to_end`, `navigation/*`, `workspace_symbols/query`, `daemon_cycle/features_on_one_revision`, `lexer/large_mixed/*`, `parser/large_mixed/*`, `semantic/large/*`), the allocation budgets and type size guards, the generated workspace (`scripts/bench/gen-workspace`), the command line script `scripts/bench/cli.sh` (GNU `time`, heaptrack, callgrind), and how to read CodSpeed.

These are not sanitized benchmarks — they were run on real hardware with normal background processes, similar to how a developer would actually use the tools. The CI benchmarks are run by CodSpeed.

### Intel i7-8550U Laptop

**Hardware:** Intel Core i7-8550U (8) @ 4.00 GHz, 15.37 GiB RAM, Linux 6.19.10-arch1-1

#### Source Map (`oxabl_common`)

| Benchmark                | Time (min)  | Time (avg)  | Time (max)  | Throughput (avg)  |
| ------------------------ | ----------- | ----------- | ----------- | ----------------- |
| source_map/construction  | 22.341 µs   | 22.636 µs   | 23.002 µs   | 728.99 MiB/s      |
| source_map/lookup        | 98.447 ns   | 98.853 ns   | 99.361 ns   | 50.580 Melem/s    |

#### Lexer (`oxabl_lexer`)

| Benchmark            | Time (min)  | Time (avg)  | Time (max)  | Throughput (avg)  |
| -------------------- | ----------- | ----------- | ----------- | ----------------- |
| lexer/keywords       | 248.71 µs   | 249.82 µs   | 250.95 µs   | 66.053 MiB/s      |
| lexer/strings        | 24.602 µs   | 24.727 µs   | 24.862 µs   | 81.301 MiB/s      |
| lexer/comments       | 13.988 µs   | 14.026 µs   | 14.069 µs   | 175.70 MiB/s      |
| lexer/numeric        | 23.294 µs   | 23.396 µs   | 23.523 µs   | 71.701 MiB/s      |
| lexer/preprocessor   | 31.775 µs   | 31.925 µs   | 32.079 µs   | 80.476 MiB/s      |

#### Parser (`oxabl_parser`)

| Benchmark              | Time (min)  | Time (avg)  | Time (max)  | Throughput (avg)  |
| ---------------------- | ----------- | ----------- | ----------- | ----------------- |
| parser/full_program    | 305.47 µs   | 306.08 µs   | 306.75 µs   | 53.913 MiB/s      |
| parser/expressions     | 93.108 µs   | 93.943 µs   | 94.915 µs   | 24.506 MiB/s      |
| parser/declarations    | 54.445 µs   | 54.707 µs   | 55.016 µs   | 46.928 MiB/s      |
| parser/control_flow    | 82.733 µs   | 83.156 µs   | 83.626 µs   | 28.075 MiB/s      |
| parser/oo_abl          | 76.691 µs   | 76.973 µs   | 77.287 µs   | 51.281 MiB/s      |
| parser/temp_tables     | 50.913 µs   | 51.169 µs   | 51.424 µs   | 50.303 MiB/s      |
| parser/procs_funcs     | 87.470 µs   | 88.238 µs   | 88.983 µs   | 39.352 MiB/s      |
| parser/datasets        | 46.195 µs   | 46.292 µs   | 46.405 µs   | 54.531 MiB/s      |

### Token Dumps

**Full token dump**:
`cargo run -p oxabl_lexer --example dump_tokens`

**Just errors**
`cargo run -p oxabl_lexer --example dump_tokens -- --errors`

**Just summary**
`cargo run -p oxabl_lexer --example dump_tokens -- --summary`

## Optimizations

The current speeds of oxabl are for enough for interactive use. The goal is to get these speeds faster, or maintain the current speed, never decline.

## Contributing

### CI

Every push and PR to `master` runs the following checks (all must pass):

- `cargo check` — compilation
- `cargo test` — full test suite
- `cargo fmt --check` — formatting
- `cargo clippy --all-targets -D warnings` — lints, with the tests and benches built, so a bench that no longer compiles fails the pull request
- `Self-update` — the self-update tests, and clippy with the `remote-cache` and `self-update` features
- `Install script` — `scripts/install.sh` under `shellcheck`, dash and bash, and `scripts/install.ps1` under PowerShell 7, against a fake release server
- `Windows binary` — builds and packs the release binary on a Windows runner, starts it, runs `check` and `format --check` on Windows paths, and runs `install.ps1` and `self-update` there

### Commit Messages

Use [Conventional Commits](https://www.conventionalcommits.org/) format. This drives the automated release process:

- `feat: add X` — new feature (bumps minor version)
- `fix: correct Y` — bug fix (bumps patch version)
- `feat!: breaking change` — breaking change (bumps major, or minor while pre-1.0)
- `chore:`, `docs:`, `refactor:`, `test:` — won't trigger a release, but appear in the changelog

### Releases

Releases are fully automated via [Release Please](https://github.com/googleapis/release-please):

1. Merge PRs with conventional commit messages into `master`
2. Release Please accumulates commits and maintains an open release PR with a generated changelog and version bumps across all `Cargo.toml` files
3. When the release PR is merged, a GitHub Release and git tag are created automatically
4. The release of the `oxabl` crate also gets a static Linux binary with the remote cache (`scripts/build-musl.sh`) and its `.sha256` file

No manual version bumping is needed.

## CodeGen

We generate code for all the keywords and operators to use within the project. Use these commands to generate the code:

```rust
cargo run -p oxabl_codegen -- <command>
```

Valid commands are:
- `kind`
  - generates the `kind.rs` file for the lexer.
- `atoms`
  - generates the `build.rs` file for the lexer.
- `summary`
  - outputs status and usage
- No command
  - generates all files

Commands write generated files directly to their target locations. Generated files include a "DO NOT EDIT" header. No manual file redirection is needed.

# License

[MIT](https://github.com/oxabl-project/oxabl/blob/master/LICENSE)
