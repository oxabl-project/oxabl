# The VS Code extension: grammar, releases and updates

The extension (`clients/vscode`) has five parts. A TextMate grammar
highlights ABL with no other extension and no `oxabl` binary. A language
client starts `oxabl lsp` for format-on-save, diagnostics, the document
outline and semantic tokens when the binary
is there, and the language model tools of the extension ask it questions for agents. The release
publishes it to the Visual Studio Marketplace and Open VSX, which keep it
current. An installer puts the `oxabl` CLI on the machine. A build loop
runs `oxabl build` at open, on save and on changes on disk. This note records
how each part works and why.

## The grammar

### Source and generation

- The structure is hand-written in `resources/abl.tmLanguage.template.json`.
- `cargo run -p oxabl_codegen -- grammar` (also part of `all`) fills the
  template from the keyword data and writes
  `clients/vscode/syntaxes/abl.tmLanguage.json`. Never edit the output. The CI
  job `Grammar drift` fails when the committed grammar is not the generated
  one.
- Two placeholders, only inside JSON strings:
  - `{{word:NAME}}` — a regex for the keyword `NAME` and each legal
    abbreviation. Codegen fails when `NAME` is not a keyword.
  - `{{keywords:CATEGORY}}` — a regex for each spelling in a category, or
    in the `function` or `reserved` set.
  Both are tries in lower case, used inside `(?i)` patterns. Codegen fails on
  an unknown placeholder.
- Two placeholders start a pattern that must not follow a word character:
  `{{boundary}}` before a word character and `{{non-boundary}}` before
  another character (`&`, `.`). See the rule about look-behinds below.
- A repository rule that includes itself can have `"x-nesting-limit": N`.
  Codegen then writes N copies of the rule (`name`, `name-2`, … `name-N`).
  Each copy includes the next where the rule included itself, and the last
  copy does not include itself. So the rule stack holds at most N of them.
  Codegen fails when the rule does not include itself, when N is less than 2,
  or when a copy's name is already a rule.

### Keyword data

- The keywords are the union of the keyword index
  (`resources/abl_keyword_index.html`, every `tr.row`), the reserved list
  (`abl_reserved_keywords.txt`) and the `[[add]]` entries of
  `keyword_overrides.toml`, less its `[[remove]]` entries. Only plain words
  take part.
- A keyword's abbreviation is the shortest one that a source gives and that
  is a prefix of the name (the index has typos, such as `DEFAUT-B`, which are
  ignored). Every prefix from the abbreviation to the full name is a
  spelling.
- Many unreserved index entries are attribute names that are also common
  variable names (`X`, `Y`, `NAME`, `KEY`, `LINE`). A name is not in the
  `other` category when it is unreserved, not in the overrides, documented
  only as an attribute, method, property or event, a single word, and not one
  of a few widget options (`HIDDEN`, `SENSITIVE`, `TOOLTIP`, `VISIBLE`,
  `WIDTH`, …). After `:` it is still highlighted as a member.
- Each spelling has one category; the first that holds it wins:
  `boolean`, `operator-logical`, `operator-comparison`, `operator-pattern`,
  `operator-arithmetic`, `control`, `type`, `modifier`, `handle`, `other`. The
  `function` set (the built-in functions of `builtins.rs` with their
  abbreviations, plus `DEFINED`) applies only before `(`.
- The `reserved` set holds every spelling of a reserved keyword (marked in
  the index or in `abl_reserved_keywords.txt`). Like `function`, it owns no
  spellings: the grammar uses it only to tell a table name from a keyword.

### Rules that are easy to get wrong

- A keyword is not a keyword after `.`, before `.` plus a letter (a qualified
  name such as `customer.name` or `user.name`), or inside a longer identifier
  (`my-define`).
- vscode-textmate appends `\n` to every line. The `&GLOBAL-DEFINE` and
  `&MESSAGE` rules end at `(?=\n)`, and a `~` continuation consumes the
  newline, so the directive goes on to the next line.
- The ten keyword categories are one regex with a capture per category: the
  engine scans each line once for them instead of ten times (about 40%
  faster on large files, with the same tokens).
- The engine takes the match that starts first, and among those the rule
  listed first. A rule that starts with `^\s*` starts before the keyword it
  should lose to. So the label rule starts behind the indentation with
  `(?<=^[ \t]{0,200})` (both vscode-oniguruma 1 and 2 accept it), and an
  indented `DO:` stays a keyword. An unbounded `(?<=^\s*)` costs time
  quadratic in the indentation.
- Definitions (`DEFINE`, `PROCEDURE`, `FUNCTION`, `METHOD`, `CLASS`, …) match
  at the start of a line only. This keeps `DELETE PROCEDURE h` and
  `AS CLASS x` from naming a declaration.
- ABL lets an unreserved keyword name a table (`ITEM`, `MENU`, `RULE`). The
  `record-names` rule scopes the word after a record word as a name when it
  is not reserved and not a system handle:
  - always after `FIND` (and `FIRST`, `LAST`, `NEXT`, `PREV`, `CURRENT`),
    `EACH`, `FIRST`, `LAST`, `BUFFER`, `BUFFER-COPY`, `BUFFER-COMPARE`,
    `LIKE`, `AVAILABLE`, `AMBIGUOUS`, `LOCKED`, `CAN-FIND(`, `ROWID(` and
    `RECID(`. `FIND PREV` at the end of a line keeps `PREV` a keyword: it is
    the one unreserved `FIND` option;
  - after `FOR`, a list of names, but not `TEMP-TABLE` and not a word before
    `OF` (`FOR LOAD OF t`);
  - after `OF`, only before a reserved word, a lock or join option,
    punctuation, a comment or the end of the line. So `OF menu NO-LOCK` is a
    table and `OF MENU-ITEM m-exit` a widget;
  - after `CREATE`, `DELETE`, `RELEASE` and `VALIDATE`, only before `.`,
    `NO-ERROR`, `USING`, `VALIDATE` or `FOR TENANT`, and never
    `WIDGET-POOL`. So `DELETE OBJECT h` and `DELETE PROCEDURE THIS-PROCEDURE`
    keep their keywords.
  The keywords before the name keep their scopes: the rule hands them to
  `#keywords`.
- No `match` or `begin` pattern starts with a look-behind. Oniguruma tries
  such a pattern at every position of every line. A rule that must not follow
  a word character starts with `{{boundary}}(?<![#$%&.-])`, not
  `(?<![\w#$%&.-])`. Before a word character the two accept the same text,
  and tokenizing is about twice as fast. `{{non-boundary}}` does the same
  before `&` or `.`. The placeholders are `\b` and `\B` plus the six
  characters `²`, `³`, `¹`, `¼`, `½` and `¾`: Oniguruma's `\b` takes them as
  word characters and its `[\w]` does not, so a plain `\b` would change the
  tokens after them (`test/grammar/cases/boundaries.p`). A test in
  `corpus.test.ts` fails when a pattern starts with a look-behind.
- Block comments and include references nest. Each opener pushes a rule, so
  without a limit, damaged text (`/*` or `{` many times) makes the rule stack
  deep and each line slower than the one before it. `comment-block` and
  `include` have `"x-nesting-limit": 50`. The `include` rule keeps its
  argument patterns in `include-arguments`, so its 50 copies stay small.
- A `&GLOBAL-DEFINE` or `&SCOPED-DEFINE` in the value of another one is a
  `match`, not a second `begin`. Otherwise each continued line
  (`&SCOPED-DEFINE a ~`) pushes one more define rule.
- Digit runs joined by `/` with no spaces (`12/31/2026`, `2/1/26`, `10/2`)
  are one date constant, as the compiler and the lexer read them: `10/2` is a
  date, `10 / 2` a division. A run followed by a word character, `/` or `.`
  plus a word character is a path part (`rpt/2024/01/x.p`), not a date.
- The `record-names` rule starts with `\b(?<![#$%&.-])`, not
  `(?<![\w#$%&.-])`. Before a letter the two match the same, but Oniguruma
  tries a pattern that starts with a look-behind at every position: the rule
  cost about 20% more time that way, and 3% with `\b`.

### Known limits

- A definition whose name is on the next line gets plain keyword and
  identifier scopes. So does a definition with a comment between its
  keywords (`DEFINE /* x */ VARIABLE n`): a regex cannot skip a comment that
  can nest.
- An unreserved keyword used as a name outside a record position (a
  variable called `count`, a field without its table such as `WHERE date =`)
  shows as a keyword, and so does a label with a keyword's name (`total:`).
  So does a table name on the line after its record word, and a table after
  `TO` in `BUFFER-COPY a TO item`. The LSP semantic tokens correct the names
  that oxabl resolves (see [Semantic tokens](#semantic-tokens)). A name that
  oxabl does not resolve keeps the colour of the grammar.
- The grammar counts at most 50 nested block comments and 50 nested include
  references. Past that depth, `/*` is comment text and `{` is argument
  text, and each `*/` or `}` closes one of the 50 levels. So in a comment
  nested deeper than 50 levels, the highlighting ends the comment too early.
  The compiler has no such limit. Real files nest fewer than 10 levels.
- Continuous input of more than about 45 characters a second into a large
  file can block the window for seconds in a headless run. On a desktop the
  same input gave stale colours, not a blocked window. This is a limit of
  VS Code, not of the grammar, so the extension does not change it. See
  [Input faster than VS Code tokenizes](#input-faster-than-vs-code-tokenizes).

### Input faster than VS Code tokenizes

A comment, a string or an include reference can continue on the next lines.
When an edit opens or closes one of them, the state at the end of each line
below the edit changes, and the tokens of the remainder of the file become
incorrect. VS Code tokenizes in a worker
(`editor.experimental.asyncTokenization`, on by default). The worker sends
the new tokens to the window in parts of about 200 lines. When more edits
come before a part arrives, the window must move each line of the part
through each of these edits. With continuous fast input into a large file,
this work fills the main thread of the window.

The `server-soak` end-to-end scenario measures it (`test/e2e/README.md`).
It types into a fuzzed ABL file of 400 KB (about 13,700 lines) and counts
how long a 50 ms timer in the window is late. All rows below are for the
language server off, 60 seconds of input and VS Code 1.145.2.

By input speed (ABL, typed text):

| Characters a second | Longest block | Share of a 10 s sample blocked |
| --- | --- | --- |
| 11 | 0.13 s | 0% |
| 18 | 0.04 s | 0% |
| 39 | 0.09 s | 0% |
| 44 | 0.37 s | up to 12% |
| 50 | 3.0 s | 18% to 91% |
| 78 | 4.5 s | about 100% |

The limit is between 40 and 50 characters a second. The repeat rate of a
held key is often 25 to 40 a second, so a held key stays below it. Holding
Delete from the top of the file (`OXABL_E2E_HOLD_KEY=Delete`) does not block
the window at 30, 40 or 50 presses a second. At 60 presses a second it
blocks for 97% of the time (longest block 8.8 s). Holding Backspace at the
top of the file does nothing: no text is before the cursor.

By configuration (ABL, typed at about 78 characters a second):

| Configuration | Longest block | Sum of blocks over 100 ms |
| --- | --- | --- |
| ABL as shipped | 6.5 s | 47 s |
| Empty `language-configuration.json` | 3.9 s | 46 s |
| No indentation rules, or no auto-closing pairs | 7.3 s, 3.4 s | 45 s, 44 s |
| Bracket pair colorization off | 4.1 s | 45 s |
| Same text in VS Code's own C grammar | 3.7 s | 43 s |
| Same text in VS Code's own Rust grammar | 3.8 s | 46 s |
| `editor.experimental.asyncTokenization: false` | 0.07 s | 0 s |
| Same text as plain text (no grammar) | 0.03 s | 0 s |

The C and Rust rows need `OXABL_E2E_BIG_FILE=big.c` or `big.rs`.

VS Code 1.147.0 gives the same result (ABL 9.0 s and 48 s, C 3.0 s and
41 s). A CPU profile of the window shows the time in
`setTokensAndStates` of the worker tokenizer controller, in the transform of
the pending edits, and in the rendering of the changed lines. The language
configuration and bracket pair colorization have no effect. The grammars of
VS Code itself have the same effect as the ABL grammar.

All numbers above come from the headless harness (Xvfb, software
rendering). On a desktop (Wayland, VS Code 1.147.0), input of about 80
characters a second gave no input lag and no blocked window. The colours of
the file changed between comment and code for about 60 seconds after the
typing stopped, while the tokenizer worker caught up. The scenario does not
measure this backlog: the timer only sees a blocked main thread.

The full hang of the issue (a click that times out after 120 seconds, and
the memory growth from 1.3 GB to 2.1 GB) did not occur in these runs. The
window answered within 3 seconds. The memory of the VS Code processes grew
about the same with and without a grammar. The cause of the full hang is not
shown: only the stalls are.

The extension cannot set `editor.experimental.asyncTokenization` for ABL
files only: VS Code reads it for all languages, and an `[abl]` value has no
effect. A default from the extension (`configurationDefaults`) removes the
blocks in the measurement, but it changes the tokenization of all languages,
so the extension does not set it. A person who is affected can set it to
`false` in the settings.

The `server-soak` scenario types at about 39 characters a second first. It
fails when the window blocks for more than 1 second, when it is blocked for
more than 10% of a sample, or when the window takes the keys at fewer than
28 characters a second (a slow window gets less load). The scenario is not in
the default CI run: it runs only when `OXABL_E2E_SCENARIOS` names it, so
nothing runs these checks automatically.

### Tests

From `clients/vscode`:

- `pnpm run test:grammar` — assertion tests (`test/grammar/cases`) and
  snapshot tests (`test/grammar/snapshots`), with `vscode-tmgrammar-test`.
  `snapshots/grammar-tour.p` is a tour of the grammar in one program that
  compiles: nested comments, comment markers in strings, escapes, numbers,
  preprocessor names and blocks nested six deep. Open it to see the
  highlighting.
- `pnpm test` — includes `test/grammar/nesting.test.ts`: nested comments
  and include references keep their scopes up to the limit of 50 levels, and
  the rule stack stops at it. It also includes `test/grammar/corpus.test.ts`: every regex
  compiles, and every ABL file in the repository tokenizes, on vscode-textmate 9
  and vscode-oniguruma 2, the engine VS Code uses, and no `match` or `begin`
  regex starts with a look-behind. It also includes `test/grammar/fuzz.test.ts`:
  pathological shapes, random token runs and mutated corpus files must tokenize
  and stay inside a rule-stack depth of 64. Every shape runs at sizes up to
  10,000 (`OXABL_FUZZ_SCALE`), the deep shapes (`/*`, `{` and
  `&SCOPED-DEFINE a ~` many times) too. `OXABL_FUZZ_SECONDS` makes a longer
  run, `OXABL_FUZZ_SEED` replays one. No grammar test checks a time.
- `pnpm bench` — `test/grammar/grammar.bench.ts`: the time of the grammars
  over the ABL and `.df` files of the repository and over each pathological
  shape of size 10,000, with lines cut at the 20,000 characters the editor
  tokenizes. A slow pattern shows as one slow input. CI does not run it, so
  run it for a change of a grammar regex.
- `node test/grammar/compare.mjs <old.json> <new.json> [dir ...]` — tokenizes
  the repository's ABL files (or the given files and directories) with two
  grammars, counts the lines whose tokens differ and times both. Use it for a
  change that must keep every token. `--counts-only` prints no file name and no
  source text.
- `xvfb-run -a pnpm run test:e2e` — the packaged VSIX in a downloaded VS Code:
  activation, the colours that the editor renders, Markdown code blocks, a
  missing binary (a line in the output channel, no message), the install of
  the CLI against a fake GitHub API, the update of the CLI and the build loop
  against a fake `oxabl` (see [The build loop](#the-build-loop)), the outline (Outline
  view, breadcrumbs and "Go to Symbol in File") and the ABL Schema view from a
  real `oxabl` binary, and screenshots. The `outline` scenario needs `OXABL_E2E_OXABL` and
  `OXABL_E2E_RUNTIME` and fails without them. Build the binary with
  `cargo build -p oxabl --locked --features oxabl_common/test-panics`: the `multi-root` scenario
  needs the test hooks of that feature and fails with a plain build. It removes every `oxabl` from
  `PATH` and sets `VSCODE_CLI=1` (otherwise VS Code reads the login shell's
  `PATH` and starts a real language server), and fails when a scenario leaves
  a process running.
  The runner needs a display server only on Linux (`xvfb-run`); on Windows and
  macOS it starts at once. It removes `oxabl.exe`, `oxabl.cmd` and `oxabl.bat`
  from `Path` on Windows too, reads the VSIX with Node (no `unzip`), and stops a
  daemon with `process.kill` where there is no `SIGTERM`. The check for leaked
  processes (`lib/leaks.mjs`) lists the processes through `/proc` on Linux, `Get-CimInstance Win32_Process` on Windows and `ps` elsewhere, and matches the scenario directories in their command lines (on Windows ignoring case and the kind of slash). It kills what it finds and fails the check. When it cannot list the processes, the check fails as not established, never as passed.
  The scenarios that use the fake `oxabl` (a shell script) or a Unix socket
  runtime directory are not yet ported to Windows.

## Semantic tokens

`oxabl lsp` gives a token for each name that it resolves (`semantic-tokens.md`).
The grammar stays the base. VS Code draws a semantic token over the grammar
colour of the same text, and draws nothing for a name that has no token. So a
name that oxabl does not resolve, a keyword, a string and a comment keep the
colour of the grammar, and the file has its full colours before the server
starts, and when there is no `oxabl` binary.

- The extension contributes the token types that are not standard
  (`table`, `tempTable`, `buffer`, `dataset`, `databaseField`,
  `tempTableField`, and `index` and `sequence` for a `.df` document) in
  `contributes.semanticTokenTypes`, each with a
  `superType`. A theme that has no rule for the new type styles it as its super
  type.
- The setting `oxabl.semanticTokens.enable` (default `true`) goes to the server
  in the initialization options and in `workspace/didChangeConfiguration`. A
  change applies with no restart. With `false` the server answers no token.
  VS Code's own `editor.semanticHighlighting.enabled` also applies.
- The extension does not set `editor.semanticHighlighting.enabled`. The theme
  decides, as it does for every language.
- `src/config.ts` builds the setting (`semanticTokenSettings`) and
  `src/config.test.ts` checks it and the manifest.

## Diff views

The old side of a Git diff is a `git:` document. The language client takes
`git` and `gitlens` documents in its selector (with the pattern of the folder of
the client), and a `didOpen` middleware names the file of each one to the
server before the document opens (`oxabl/readOnlyDocument`), but only when the
server says in `initialize` that it takes the message (`experimental.readOnlyDocuments`).
An older server never gets such a document. The server then
gives it semantic tokens, document links, the outline and the folds, and
nothing else: no diagnostics, no code action, no edit. A document outside every
workspace folder is not sent, and the grammar colours it. The rules, the limit
and the tests are in [read-only-documents.md](read-only-documents.md). The rule
of `viewedFile` is in `src/readOnly.ts`, which has no `vscode` import.

## The schema view

The **ABL Schema** view in the Explorer shows the `.df` files of
`[workspace.schema]` from the language server's `oxabl/schema` request, with a
filter, "Open in .df", copy commands and a details page per table. It asks the
server only after it is visible for the first time, so activation does not
read the schema. When the server's `initialize` has
`experimental.schemaUsage`, the details page also asks `oxabl/tableUsage` and
`oxabl/indexUsage` and shows the programs and the index use, and the context
menu of a field has **Show Readers and Writers**, a page from
`oxabl/fieldUsage`; an older server gets no such request. See
[schema-browser.md](schema-browser.md). In a window with several folders it has
one node for each owning folder (below).

## The df language

A `.df` file (an OpenEdge schema dump) has its own language, `df`, so that it is
not plain text. The extension contributes the language, its grammar and a
language configuration. All three work with no `oxabl` binary.

- `contributes.languages` has `df` with the extensions `.df` and `.DF` and the
  file name pattern `*.[dD][fF]`. `onLanguage:df` activates the extension.
- `df-language-configuration.json`: `#` is the line comment and `/* */` the
  block comment (both are tokens of the schema parser, `oxabl_schema`), `(`
  and `"` close themselves, and a word is `[A-Za-z_][\w#$%&-]*`. There is no
  format on save for `df`: the formatter is for ABL.
- `contributes.semanticTokenTypes` has `index` (super type `type`) and `sequence`
  (super type `variable`), the two names that the server gives to a `.df`
  document.

### The df grammar is generated

`syntaxes/df.tmLanguage.json` is generated, as the ABL grammar is. The
structure is in `resources/df.tmLanguage.template.json`. The attribute keywords
come from the schema parser: `crates/oxabl_codegen/src/df_grammar.rs` reads
`crates/oxabl_schema/src/grammar.rs` as text (the codegen crate cannot depend on
`oxabl_schema`: that crate depends on the lexer that the generator writes, and a
broken lexer would stop the generator). It takes the quoted words of
`DIRECTIVE_KEYWORDS` and the `read("X")` and `unread("X")` entries of
`TABLE_ATTRIBUTES`, `FIELD_ATTRIBUTES`, `INDEX_ATTRIBUTES` and
`SEQUENCE_ATTRIBUTES`. The reader fails closed: a list that is missing or empty,
and a line in a list that it does not understand, is an error that names the
list and the line.

- Two placeholders, only inside JSON strings: `{{df:directives}}` and
  `{{df:attributes}}` (the union of the four attribute lists). Each is an
  alternation, longest first, for use inside a `(?i)` pattern.
- `cargo run -p oxabl_codegen -- grammar` (also part of `all`) writes
  `abl.tmLanguage.json` and `df.tmLanguage.json`. The CI job `Grammar drift`
  diffs the whole `clients/vscode/syntaxes/` directory, so it covers both. A
  change of `crates/oxabl_schema/src/grammar.rs` selects that job in
  `xtask/src/changed.rs`, and a change of a `.df` file under `crates/` selects
  `vscode-client`.
- The scopes: `keyword.control.directive.df` for a directive keyword at the start
  of a line (the tree starts a directive only there), `storage.type.df` for the
  object kind, `keyword.other.df` for `OF`, `ON`, `TO`, `AS`, `TYPE` and the
  words that have no value (`UNIQUE`, `PRIMARY`, `INACTIVE`, `WORD`,
  `ASCENDING`, `DESCENDING`, `ABBREVIATED`, `UNSORTED`, `OVERRIDE`,
  `NO-OVERRIDE`, `PROCEDURE`, `CRC`, `DELETE`), `support.type.df` for the data
  type after `AS`, `entity.other.attribute-name.df` for any other attribute
  keyword, `constant.language.df` for `yes`, `no` and `?`, and
  `string.quoted.double.df` for a string. A string runs over lines and `""` in
  it is an escaped quote. `meta.trailer.df` covers the trailer, from a `.` at
  the start of a line to the end of the file.
- A directive keyword after a block comment on the same line starts a directive
  for the parser and does not for the grammar, and so does one after the end of a
  string that runs over lines. These shapes do not occur in a file that a
  dictionary dump writes.

### Sending `.df` documents to the server

The language client takes `{ scheme: "file", language: "df" }` in its selector,
with the pattern of the folder of the client, as it does for ABL. An older
server has no idea of a `.df` document: it takes the text for an ABL buffer and
reports ABL findings for it, as it would for the old side of a diff. So the
gate is the one of the diff views (`src/dfDocuments.ts`, which has no `vscode`
import): a `.df` document goes to the server only when the server says in
`initialize` that it takes them, with `experimental.dfDocuments: true`
(`serverTakesDfDocuments`).

- A `.df` document is a document whose language is `df` or whose path ends in
  `.df` in any case, the same rule that the server uses.
- `didOpen`, `didChange`, `didSave` and `didClose` of a `.df` document go to a
  server that takes them and to no other. The middleware of `src/clients.ts`
  asks the answer of the current server each time, so a restart with another
  server applies.
- A request about a `.df` document gets `null` from the `sendRequest`
  middleware when the server does not take them, because it would fail there and
  the library shows each failure.
- An ABL document and a request that names no document are as they were.
  `src/dfDocuments.test.ts` has a case for each of these rules.

### What the server gives a `.df` document

The server serves a `.df` document that the extension sends (`docs/design/df-documents.md`):
the findings of the `.df` rules and of the schema loader in the Problems panel, the
Outline view and the breadcrumbs (a table with its fields and indexes, and the
sequences), folding, hover, completion and semantic tokens. The names have the
token types `table`, `databaseField`, `index` and `sequence`; the `declaration`
modifier is on the name that an `ADD` directive declares. Format Document, Go to
Definition and every other request about a `.df` document get no answer, so a
`.df` is never formatted as ABL. The e2e scenario `df-document` runs this with a
real `oxabl`.

### Tests

`test/grammar/cases/*.df` are the assertion tests (directives, attributes,
strings and comments, the trailer), `test/grammar/snapshots/schema-tour.df` is a
synthetic schema that has every directive form, and
`test/grammar/dfCorpus.test.ts` checks that every regex of the grammar compiles,
that none starts with a look-behind, and that every `.df` file under `crates/`
tokenizes. A unit test of the
generator (`cargo test -p oxabl_codegen`) holds the strict reader.

## Workspace folders and language servers

`oxabl lsp` takes the first folder of `workspaceFolders` as its root, and it
reads only the `oxabl.toml` of that root. So a window with several folders
needs one server for each folder. The extension decides this with the number
of workspace folders. The rules are in `src/folders.ts`, which has no `vscode`
import. `src/clients.ts` holds the clients.

- **Mode.** A window with zero or one folder is in single mode: one client,
  the selector `{ scheme: "file", language: "abl" }` (and the entries of the
  read-only schemes, see [Diff views](#diff-views)), no `workspaceFolder`
  option, and a start at activation. A window with two or more folders is in
  multi-folder mode. A change of the folders that switches the mode stops all
  clients and starts again with the rules of the new mode.
- **Owning folders.** A folder inside another folder of the window owns
  nothing. The outermost folder owns its files. The paths compare by path
  segment, so `/x/code` does not hold `/x/code2`. Of two folders with the same
  path, the first owns.
- **One client for each owning folder.** Its selector is
  `{ scheme: "file", language: "abl", pattern: RelativePattern(folder, "**/*") }`
  and its `workspaceFolder` option is the folder. With that option
  `vscode-languageclient` sends only that folder as the root, so the server
  reads that folder's `oxabl.toml`, and it does not register the
  workspace-folders feature. The name is `oxabl (<folder name>)`, and the
  output channel is the shared `oxabl` channel. The file
  watchers of the client (`**/oxabl.toml`, `**/*.df`, `**/*.i`) are relative to
  its folder. Every client has the id `oxabl`, so each reads
  `oxabl.trace.server` itself. The id registers nothing twice: the clients
  add no command (the server has no `executeCommandProvider`) and an unnamed
  diagnostic collection each. `vscode-languageclient` writes trace lines with
  no client name, so while `oxabl.trace.server` is not `off` each folder client
  has its own trace channel, `oxabl (<folder name>) trace`; a change of the
  setting restarts the clients. The one client of single mode traces into the
  `oxabl` channel.
  The daemon keeps one session for each root: two folders mean two
  `oxabl lsp` processes and two daemons.
- **Lazy start.** The extension activates on `workspaceContains:**/oxabl.toml`,
  so activation alone starts nothing in this mode. A folder's client starts
  the first time an ABL `file:` document of that folder is open: at
  activation the extension reads `workspace.textDocuments`, and after that it
  listens to `onDidOpenTextDocument`. A folder whose files never open has no
  client and no daemon. A client that failed to start is not tried again
  until a restart, or until the person opens its node in the schema view.
- **Files outside every owning folder** get no server. The extension writes one
  log line for each path. Go to definition *into* such a file still works,
  because the server of the folder answers it. A window in single mode still
  serves a file outside its folder.
- **Stop during a start.** A client that is still starting cannot stop:
  `vscode-languageclient` refuses until `initialize` has an answer, and
  `oxabl lsp` answers after its daemon is ready. The client also sets its
  state to running before it registers its providers, so a stop must wait for
  the current start of the client in every state, not for the state (the
  library starts a client again after a crash, and that makes a new start);
  a start that already ended makes the wait return at once. A stop waits for that
  promise (at most 70 s), then stops the client. A restart and a folder change
  run one at a time and wait for a start under way, and a folder change also
  waits for the starts it causes (a start ends after the daemon is ready), so
  each can wait that long with no message. The schema view follows a folder
  change before those starts. Deactivation waits at most 3 s, because VS Code does not
  wait long for an extension to end; a client still starting then ends with the
  extension host, and its server reads end of input. A start that ends after a
  stop, a folder change or a restart that did not wait long enough stops its
  own client. The stop line of a folder is written after its client stopped.
  A folder removed and added back during a start gets a new client: the
  removal drops its pending start.
- **Folder changes.** A removed folder, and a folder that is now inside another
  folder, lose their client. A folder that now owns an open file gets a client.
- **Callers.** The expanded unit, the include context, go to super method and
  the snippets use the client that serves the document (the active editor's
  document). The extension's own snippets step back only where the server of
  that document completes. Inactive regions attach once for each client, and
  a stopped client drops only the regions and include selections of the
  documents it served. Configuration notifications go to every client.
  Restart, stop and the binary version check act on all clients. A restart
  waits for the one before it, then starts the folders with an open ABL
  document and the folders whose schema node shows an answer. A binary version that differs from the version
  of any client restarts all of them.
- **The schema view.** In single mode the tree is the answer of the one client.
  In multi-folder mode the top level has one node for each owning folder,
  named for the folder. Opening a node is an explicit action: it starts the
  client of that folder when none runs, and shows the `oxabl/schema` answer
  below the node. A folder whose request failed shows the failure and is not asked
  again by itself: Refresh, or a collapse and an expand of the node, asks
  again. Refresh asks the folders that were opened. The watchers for
  schema directories outside the workspace folders work with the answers of
  every folder.
- **Log lines.** The `oxabl` output channel has these info lines. A test reads
  them, so keep the text:
  - `starting the language server of folder "<name>" (<fsPath>)`
  - `stopped the language server of folder "<name>"` (the folder left the
    window or is now nested)
  - `<fsPath> is outside every workspace folder; no language server serves it`

`src/folders.test.ts` tests the rules: nested folders, a sibling with a common
prefix, a file outside every folder, one folder and no folder.

## Snippets

The snippets are in `clients/vscode/snippets/abl.json`. The file maps each
prefix to a `description` and a `body` (one string, or an array of lines). The
body is VS Code snippet syntax with one addition: each keyword is in a
`<<...>>` marker, for example `<<FIND FIRST>> ${1:Customer}`. The extension
(`src/snippetCompletion.ts`) offers the snippets as completion items of kind
Snippet for the language `abl`. It does not use `contributes.snippets`,
because a contributed file has one keyword case. So the snippets need no
`oxabl` binary and no schema, but they need the extension to be active.

- The extension writes the marked words in upper case or in lower case. It
  takes the case from `keyword_case` in `[workspace.style]` of the nearest
  `oxabl.toml` at or above the file (`keywordCaseOf` in `src/snippets.ts`
  reads the plain, dotted and inline forms of the key, with quoted key parts,
  and skips multi-line strings). `Lowercase` gives lower case. `Uppercase`,
  `Preserve` and no setting give upper case, because `Preserve` has no case
  to follow. A file that is not on disk gets upper case.
- `keywordCaseOf` is a line reader, not a TOML parser. When the server
  rejects the file for another reason (for example an unknown key), the server
  uses its defaults, but the reader still gives the setting of the file.
  `clients/vscode/test/keyword-case.json` lists texts of `oxabl.toml` with the
  case the server uses. Vitest checks the reader against the table. The Rust
  test in `vscode_snippets.rs` checks `WorkspaceConfig` against the same
  table. Add a text there when you change the reader. A later step can ask the
  server for the style it resolved and keep the reader only for the case
  where no server runs.
- The extension keeps each `oxabl.toml` lookup in memory (`memoizeReader`), so
  a completion request does not read the disk again. A change of any
  `oxabl.toml` in the workspace clears the memory. A file outside the
  workspace folders gives no change event, so reopen the window after you
  edit it. A request that VS Code cancels stops its search.
- Placeholders and choices are never in a marker, except a keyword inside
  them (`${3:<<CHARACTER>>}`). A sample table or field name is not a keyword.
- Do not put a keyword outside a marker, in any case. A Rust test takes out
  the markers and the placeholders of each body and fails when the oxabl lexer
  finds a keyword in what is left.
- `crates/oxabl/tests/cli_tests/vscode_snippets.rs` fills the markers and the
  placeholders of every body, in both cases, and parses the result with oxabl.
  A `method` body is parsed inside a class.
- The `snippets` scenario of the end-to-end suite chooses `trycatch` from the
  suggest widget in a project with and a project without `Lowercase`, with no
  `oxabl` binary.

When the language server runs, it serves the same snippets in its own
completion list (see [completion.md](completion.md), "Snippets and completion
in one list"). `cargo run -p oxabl_codegen -- snippets` writes the server's
table (`crates/oxabl_pipeline/src/completion/snippets.rs`) from
`snippets/abl.json`, and the CI job `Grammar drift` fails when the committed
table is not the generated one. So a change of `abl.json` needs the codegen
run in the same change.

### Hand-off to the server's completion

The provider of the extension uses the selector `"abl"`. The language client
uses `{ scheme: "file", language: "abl" }`, which VS Code scores higher. VS
Code asks the providers in groups, from the highest score down, and stops at
the first group that returns an item. Do not rely on VS Code to merge the two
lists.

- The server serves the static snippets too, at a statement start where their
  body is valid. It has the resolved `StyleGuide`, so it needs no TOML reader.
- The extension's provider gives no item while the client runs
  (`client.isRunning()`) and
  `client.initializeResult.capabilities.completionProvider` is set
  (`registerSnippets` takes a `serverCompletes` test). A client that stopped
  keeps its initialize result, so the running test is needed: after a crash or
  during a restart, the extension offers the snippets again. Where no server runs,
  or the server is older and has no completion provider, the extension offers
  the snippets as before. A server newer than the extension, with an extension
  older than this hand-off, shows each snippet twice; the two are released
  apart, and an extension that a person installed from a VSIX never updates. `keywordCaseOf` and `test/keyword-case.json` stay
  for that case only.
- The end-to-end scenario `completion` fails when the suggest widget shows
  `trycatch` twice.

### Enter after a trigger character

The extension sets `editor.suggest.selectionMode` to `whenQuickSuggestion`
for `[abl]` in `configurationDefaults`. The server gives the fields after
`DISPLAY Customer.`, because it cannot tell a qualifier from the `.` that ends
the statement. With the default of VS Code (`always`), the list opens with a
row selected, and Enter writes `Customer.CustNum` in place of a new line.
With `whenQuickSuggestion`, a list that a trigger character opens has no row
selected, and Enter writes a new line; a list that opens as the person types
a word, or with `Ctrl+Space`, still has one. The end-to-end scenario
`completion` fails when Enter after `display Customer.` writes a field. A
person can set the value back in the settings.

### Sticky scroll

The extension sets `editor.stickyScroll.defaultModel` to `foldingProviderModel` for `[abl]`, so that sticky scroll holds the headers of blocks and not only the symbols of the outline. The reason and the test are in `docs/design/transaction-view.md`, "Sticky header and folding".

## Completion and validation of oxabl.toml

The extension does not read `oxabl.toml` itself. `package.json` has a `contributes.tomlValidation` entry, which Even Better TOML (Taplo) reads from every installed extension: each `oxabl.toml` gets completion, hover and validation from the JSON Schema at the `url`. Without that extension, oxabl reports a bad key when it reads the file.

`oxabl schema` writes each table in its place and no `$ref`: the server of Even Better TOML 0.21.2 runs out of stack on a completion when a described reference is wrapped in `allOf`.

Taplo takes the `url` as written, so it is an absolute `https` URL: the asset `oxabl.schema.json` of the release `oxabl-v<V>`, where `<V>` is the version in `crates/oxabl/Cargo.toml`. This is the release whose binary the platform VSIXs carry, so the schema does not run ahead of the bundled binary. A binary from another place can be older or newer than the schema.

- The `binary` job of the release workflow writes the asset with `oxabl schema` of the binary that it uploads.
- Release Please writes the version into the URL when it releases the `oxabl` crate (`extra-files` of `crates/oxabl` in `release-please-config.json`).
- `release-vsix.sh` stops when the pinned release has no `oxabl.schema.json`, or when `package.json` names another release. `src/tomlValidation.test.ts` compares the URL with the crate version.

The VSIX also carries `schemas/oxabl.schema.json`, but no entry points at it: the `url` of `tomlValidation` cannot be a path inside an extension.

## Releases

- Release Please releases the extension as the component `oxabl_vscode`
  (package `clients/vscode`, `release-type: node`). Its tags are
  `oxabl_vscode-vX.Y.Z`. The component is not `oxabl-vscode`, because a tag
  `oxabl-vscode-v1.0.0` starts with `oxabl-v`, and a tool that looks for the
  `oxabl` crate's tags would take it.
- A commit that changes `clients/vscode` (including the generated grammar and
  schema) gives a new extension version. Its changelog therefore also lists a
  crate commit that only regenerated the schema. The first release had no
  earlier tag, so its changelog lists every such commit since the start.
- A release of the extension alone also runs the `build` and `publish` jobs of
  the release workflow. `publish` skips crate versions that exist, so this
  costs runner time only.
- `clients/vscode/scripts/package-vsix.sh` writes two kinds of VSIX, each with a
  `.sha256` file (`sha256sum` format), and fails when the VSIX misses a file
  the extension loads or ships a file it must not:
  - **Universal**, `package-vsix.sh <out-dir>`:
    `oxabl-vscode-<version>-universal.vsix`. It has no binary. The extension
    finds `oxabl` as it did before. The name never is
    `oxabl-vscode-<version>.vsix` ("Updates").
  - **Platform-specific**, `package-vsix.sh <out-dir> --target
    <linux-x64|alpine-x64|win32-x64> --binary <file> [--sha256 <file>]
    [--expect-version <X.Y.Z>]`: `oxabl-vscode-<version>-<target>.vsix`
    (`vsce package --target`). It carries the binary as `server/oxabl`
    (`linux-x64` and `alpine-x64`, the same static musl binary) or
    `server/oxabl.exe` (`win32-x64`). `--binary` is the
    binary, or for `win32-x64` the release zip
    `oxabl-x86_64-pc-windows-msvc.zip`, from which the script takes `oxabl.exe`.
    With `--sha256` the script checks the digest (and the file name in the
    checksum file) of `--binary` before it builds, and stops on a difference.
    With `--expect-version` (`linux-x64` and `alpine-x64` only) the script
    runs the staged `server/oxabl --version` before it builds, and stops
    unless it prints exactly `oxabl <X.Y.Z>`. The `win32-x64` binary cannot
    run on the Linux runner, so the script refuses `--expect-version` for it:
    the proof there is the `.sha256` of the released zip.
    The script stages the binary in `clients/vscode/server/` (git-ignored),
    removes that directory on every exit and refuses to start when it exists.
    `.vscodeignore` ships `server/oxabl` and `server/oxabl.exe` and nothing
    else of `server/`. The script checks that the VSIX holds exactly the
    binary of its target (and nothing under `server/` in the universal VSIX).
  The script reads the VSIX with Node (`scripts/zip-entries.mjs`), so it needs
  no `unzip`.
  CI runs the universal form on every pull request and keeps the VSIX as an
  artifact. The release job `vsix` checks that the tag names the packaged
  version, then builds the release VSIXs as below and uploads them.
  The release job `vsix` runs `clients/vscode/scripts/release-vsix.sh` and
  builds four VSIXs for each extension release: the universal one and the
  `linux-x64`, `alpine-x64` and `win32-x64` ones. The rules are:
  - **Pin.** The binary of an extension release is the release
    `oxabl-v<V>` of the `oxabl` crate, where `<V>` is the `version` in
    `crates/oxabl/Cargo.toml` at the extension's tagged commit. The script
    asks GitHub for that release by its tag. It never asks for the newest
    release or tag. The binary is never built in the `vsix` job.
    A release of the crate alone does not release the extension, so the
    VSIXs keep the binary of the last extension release until a commit
    changes `clients/vscode` and the extension is in a release with the
    crate.
  - **Download and verify.** The script downloads
    `oxabl-x86_64-unknown-linux-musl` (for `linux-x64` and `alpine-x64`) and
    `oxabl-x86_64-pc-windows-msvc.zip` with their `.sha256` files. It stops
    when the release is missing, a draft or a pre-release, when an asset is
    missing, when a digest differs, or when a `.sha256` names another file.
    The message names the asset. The Linux binary must also print exactly
    `oxabl <V>` for `--version` (`--expect-version`).
  - **Names.** `release-vsix.sh` accepts exactly the four names
    `oxabl-vscode-<version>-<linux-x64|alpine-x64|win32-x64|universal>.vsix`,
    of one version, and refuses any other VSIX, so a release never has an
    asset `oxabl-vscode-<version>.vsix` ("Updates"). A test in `xtask`
    (`jobs.rs`) fails when a workflow names that form.
  - **Upload.** One `gh release upload --clobber` call sends the four VSIXs and
    their checksums. A rerun replaces each asset.
  - **Fail closed.** The job needs `release-please`, `binary` and
    `windows-binary`. In a release of the extension alone, the two binary
    jobs are skipped and `vsix` still runs. If a binary job fails, or an
    asset is missing or wrong, the `vsix` job fails or does not run, and the
    release offers nothing. The workflow also fails when the crate release
    `oxabl-v<V>` does not exist yet.
  - **Rerun.** A rerun of `binary` or `windows-binary` for a crate tag does
    not rebuild any VSIX. After it, run `vsix` again for each extension tag
    whose `crates/oxabl/Cargo.toml` names that version (a manual run with
    `tag` set to the extension tag).

  `crates/oxabl/tests/cli_tests/release_vsix_script.rs` tests `release-vsix.sh` against
  a fake GitHub with a stand-in for `package-vsix.sh`, and
  `package-vsix.sh --expect-version` and the VSIX names with a stand-in for
  `pnpm`. They need no `vsce`.

### Publishing

The release job `stores` publishes the four VSIXs of each extension release to
the Visual Studio Marketplace and to Open VSX. It runs after the job `vsix`
has uploaded them to the GitHub release, and only when that job succeeded, so a
manual run publishes only with an explicit `oxabl_vscode-v` tag and a manual
run without `tag` publishes nothing. The job downloads the eight assets of the
release. Each `.sha256` file must name its own VSIX, and each VSIX must have
the digest of that file, so the stores get the files of the release. The
digest comes from the same release, so this shows only that the download is
whole. The job can ask GitHub for an ID token, so it runs only pinned code:
`pnpm/action-setup` by its full commit, pnpm by its exact version, and
`pnpm install --frozen-lockfile --ignore-scripts` (vsce and ovsx need no
install script).

**Only a tag on `master`.** The jobs `binary`, `windows-binary`, `vsix` and
`stores` check out `refs/tags/<tag>` with the whole history, also on a push
(the tag then comes from the outputs of the job `release-please`). Their first
step stops when the commit of the tag is not an ancestor of `origin/master`. A
person with write access can tag any commit and start the workflow by hand
from `master`. The deployment branch rule of the environment `stores` sees only
the branch of the run, never the tag, and the OIDC token then names `master`,
so both registrations accept it. This check, not the environment, keeps an
unreviewed commit out of the release and the stores. A test in `xtask`
(`jobs.rs`) fails without it.

- **Marketplace.** `vsce publish --oidc --skip-duplicate --packagePath <file>`
  for each VSIX. A platform VSIX carries its target in its manifest, and
  `vsce` reads it from there. `--oidc` came in `@vscode/vsce` 4.0.0; the
  extension pins 4.1.1.
- **Open VSX.** `ovsx publish <file> --trusted-publishing --skip-duplicate`
  for each VSIX. `ovsx` reads the target from the manifest of a VSIX too, so no
  `--target` is given. `--trusted-publishing` came in `ovsx` 1.2.0; the
  extension pins 1.4.0. `ovsx` uses an access token before trusted publishing,
  so the step fails when `OVSX_PAT` is set.

Both stores use Trusted Publishing: each call asks GitHub for a new OIDC ID
token and exchanges it for a short-lived publishing token. No store token is
in the repository or its secrets. Both tools fail when they get no ID token or
the store refuses it; neither falls back to a token. `--skip-duplicate` lets a
rerun pass for a version that a store already has. A manual run with `tag`
builds the VSIXs again and replaces the assets of the release, and the stores
keep the files of the first run: the zip entries carry the times of the
checkout, so the bytes differ, but the content is the same. The job has
`id-token: write` and `contents: read` only, and it runs in the GitHub
environment `stores`. The registrations on marketplace.visualstudio.com and open-vsx.org
name the owner `oxabl-project`, the repository `oxabl`, the workflow file
`release.yml` and the environment `stores`. A new name for the workflow file
or the environment stops both publishes until the registrations are changed.
Both stores take the namespace from `publisher` in `package.json`
(`oxabl-project`, with that case); a test in `xtask` checks it.

## Updates

The Marketplace and Open VSX update an extension that was installed from them.
An extension that a person installed from a VSIX never updates. The extension
has no update code of its own.

Versions 0.16.0 and older updated themselves from GitHub Releases. They take
the newest `oxabl_vscode-v*` tag and install its asset
`oxabl-vscode-<version>.vsix`, and nothing else. From 0.17.0 the universal VSIX
is `oxabl-vscode-<version>-universal.vsix`, so a release has no asset of that
name. Such an install finds the newest release "not complete yet", installs
nothing, and writes the reason to its output channel; a manual check shows it
as an error. It stays on its version until the person installs from a store.
Do not give a release asset the name `oxabl-vscode-<version>.vsix` again: every
0.16.0 install would take it.

The extension still updates a managed `oxabl` binary (`CliManager` in
`binary.ts`). `startUpdateChecks` runs a check at activation and then every 6
hours; the 24-hour stamp `oxabl.updates.lastCheck` in `globalState` keeps it
to one check a day. Each check reads `oxabl.updates` and the extension mode
again, and does nothing when the mode is `off` or the extension is not in
production mode. A binary that is not managed, that has no `self-update`, or
that runs with `OXABL_NO_SELF_UPDATE` is not asked. The binary answers
`oxabl self-update --check --json` (`{installed, latest, update, managed}`;
any other shape is an error, and nothing is installed). `auto` runs
`oxabl self-update`, shows a status bar message and calls `onChanged`, which
restarts the language server and reconfigures the builds; `notify` asks with
Update, Release Notes (the `oxabl-vX.Y.Z` release) and Skip This Version
(`oxabl.updates.cliSkipped`). A failure is logged and shows no message.
`oxabl.updates` is `auto` (the default; `notify` when VS Code's
`extensions.autoUpdate` is off), `notify` or `off`. **oxabl: Install or Update
the CLI** updates the managed binary at once. The binary keeps its own daily
background check for use outside VS Code; both take the binary's update lock,
so they never install at once. `OXABL_UPDATE_API_URL` replaces
`https://api.github.com` for the CLI install in the end-to-end tests, and only
when it names a loopback host.

## Failed release runs

If the `vsix` job fails before its upload, the release has no assets and the
`stores` job does not run. When a binary job (`binary` or `windows-binary`)
fails, the `vsix` job does not run: re-run the failed binary job, and GitHub
then runs `vsix` and `stores` after it. When a binary asset of the crate
release that the extension pins is missing or does not match its checksum, the
`vsix` job fails ("Releases"): fix the asset first, then re-run the failed job
in the same workflow run. If the `stores` job fails, re-run it: a store that
already has a VSIX skips it. If the jobs did not run at all (Release Please
failed after it created the release), run the workflow by hand from `master`
with the input `tag` set to the release tag (`oxabl_vscode-vX.Y.Z`): the jobs
then build that tag, upload and publish. A tag whose commit is not on `master`
stops each job. A manual run without `tag` uploads
and publishes nothing, and a new push does not create the release again. A
manual run for a tag before 0.17.0 fails: its scripts write the old names and
its lockfile has no `ovsx`.

## Documentation view

The view of the Progress documentation (tree, search, page at the cursor, cache, offline) has its own document: `docs/design/documentation-view.md`.

## Compile views

Six commands compile the active ABL file through the language server and the
worker of `[build.workers]`: `oxabl.compile.listing`, `oxabl.compile.debugList`,
`oxabl.compile.xref`, `oxabl.compile.xrefXml`, `oxabl.compile.preprocess` and
`oxabl.checkSyntax`. The design is in [compile-views.md](compile-views.md). The
modules follow the rule of the build loop: `compileViewModel.ts` has no `vscode`
import (the answer, its checks, the name of a view and what to tell the person)
and `compileViews.ts` holds the editor calls. A view is an `oxabl-compile:`
document with a content provider, so it is read-only, and an XREF has a
document link provider for the lines that name a source line. The messages of
the compiler go to a diagnostic collection of its own, `oxabl-compiler`, so they
sit next to the `oxabl` diagnostics and neither replaces the other. The commands
refuse in an untrusted workspace, as the build loop does: the worker command is
code from the folder.

## Run and the OpenEdge tools

Seven commands start an OpenEdge session in a terminal: **oxabl: Run Program** (`oxabl.run`,
the active `.p` or `.w` file; a play button in the editor title bar), **oxabl: Run Startup
Procedure** (`oxabl.runStartup`, the `[run].startup` of the project), and the tools **oxabl:
Open Data Dictionary**, **Open Procedure Editor**, **Open ProEnv** and **Open AppBuilder
(Windows)** (`oxabl.open.<tool>`).
The settings are those of the workers, with a `[run]` table for what differs
([config.md](build-tool/config.md#run)). The commands work in a native Windows window too, where
`gui` mode (`prowin.exe`) and the AppBuilder exist. The AppBuilder needs Windows: `oxabl run
--tool appbuilder` refuses it elsewhere, and the extension shows that message.

**The CLI resolves the command, the extension starts it.** The extension runs `oxabl run
--root <root> --print-command --json [--config-overlay <file>] [--tool <tool> | -- <file>]`
(`cli.ts`, `readLaunch`) and gets `{command, env, cwd, mode, program, tool, propath,
program_at, parameter_files, warnings}`. The CLI holds every rule (the derived command, the
runtime PROPATH, the name of the program, the tools), so another editor gets them too. The root is the nearest directory
at or above the file that holds an `oxabl.toml` (`findProjectRoot`); for a command with no file
it is the project of the active file, the only project of the window, or one the person picks.
Only the `--config-overlay` of `oxabl.build.args` reaches `oxabl run`; the other arguments
are flags of `oxabl build`. A dirty file is saved before it runs, because the session reads
the file on disk.

**Old r-code.** The runtime takes `x.r` before `x.p` in each PROPATH entry, and the PROPATH
starts with the r-code directory, so a run can start the r-code of an earlier build. Before
`oxabl run` is asked, the extension waits for the build loop of the root to have no build
running or wanted (`BuildController.settled`: it first waits for the file events of a save,
shows a progress notification that the person can cancel, and gives up after 60 s with a warning message: the run then starts with the r-code that is there). The CLI
then looks for the `.r` that the PROPATH reaches first, and when it is older than the source
it reports a warning. The extension shows each warning once for a run, with both files. A run
with the build loop off (`oxabl.build.enable`) does not wait. Include files are not compared.

**Approval.** The first run of a command asks, in a modal dialog that shows the command, the
variables it adds and the directory (`approvalText`). The answer is kept in the workspace
state for the root; **oxabl: Forget Approved Run Commands** (`oxabl.clearRunApprovals`)
removes them all. The dialog writes out the characters that a person cannot see (the Unicode categories Cc, Cf, Zl
and Zp, and the variation selectors: `$'\n'`, `$'\u202e'`; the shared table
`clients/vscode/test/hidden-characters.json` keeps the extension and `oxabl run` in step), so a variable cannot hide the real command. The key (`approvalKey`) holds the
command, the variables, the directory and a hash of the content of each `-pf` file (the CLI
reports them in `parameter_files`). It hides the name of the program only at the places that
`oxabl run` reports in `program_at`, so the same command runs a second program with no
question, any other `{program}` of `[run].command` (the first word, a shell's text, `sh -e
{program}`) is part of the key, and a
change of the command, of a variable (an `LD_PRELOAD`, say), of the directory or of a `.pf`
asks again. The key does not cover: the program that starts and the r-code the PROPATH finds
for it, a `.pf` that another `.pf` names, the PROPATH, what a bare program word finds on the
`PATH` when the command starts, and the environment of VS Code. The extension starts the
command that it showed and does not resolve it again, so a change of `oxabl.toml` after the
question changes nothing. A workspace that is not trusted runs nothing and says why (the
command is code from the folder, as for a build); the play button is not shown there.

**The terminal.** On Linux, macOS and WSL the terminal runs `/bin/sh -c <script> oxabl-run
<command...>` (`runModel.ts`, `terminalOptions`), with the working directory and the variables of
the launch. The command is the arguments of the script, so no shell reads a word of it. The script
runs the command, prints `[oxabl] exited with code N. Press Enter to close the terminal.` and waits
for Enter. Without that, VS Code closes a terminal whose process ended with code 0, and the output
goes with it. On native Windows there is no `/bin/sh`, so the terminal runs `powershell.exe
-NoLogo -NoProfile -EncodedCommand <script>` (`windowsScript`). The script is base64 of UTF-16LE,
so no command line quoting reaches it, and each word of the command is a PowerShell single-quoted
string, so PowerShell reads no word as code. It prints the same line and waits for Enter. A
graphical client (`prowin.exe`) does not block PowerShell, so a `gui` launch pipes the command to
`Out-Null`, which waits for the process.
The character client and the tools need the real terminal that this gives, so the extension
starts no Pseudoterminal.

**Errors.** One message each: a binary that has no `oxabl run`, a missing OpenEdge installation
("OpenEdge was not found: _progres is not on the PATH, and DLC is not set" and how to fix
it, exit code 3 of the CLI), no `oxabl.toml` above the file, an untrusted workspace. An include file
does not run, and a class cannot (the CLI says so).

**Tests.** `runModel.test.ts` (vitest: the launch document, the quoting and the written-out
control characters, the approval key and the `-pf` hashes, the root, the arguments, and the script run with a real `sh`: the output, the exit code, one
word for an argument with a quote, the wait for Enter). The e2e scenarios `run` and
`run-untrusted` use `oxabl_fake_avm` as the runtime and read the text of the terminal.
`crates/oxabl/tests/build_tests/build_run_cli.rs` tests the CLI.

## Debug

**oxabl: Debug Program** (`oxabl.debug`; the entry next to the play button in the title bar of a `.p`
or `.w` file, in the same `editor/title/run` menu; F5) debugs a program in a classic AVM session.
The extension contributes the debug type `oxabl` (`contributes.debuggers`, for the language `abl`),
with the attributes of a launch and of an attach, the initial configurations and the snippets of
`launch.json`, and `contributes.breakpoints` for `abl`, so a breakpoint can be set in any ABL file.
The debugger itself is `oxabl debug-adapter` ([debugger.md](debugger.md)). The extension is a
`DebugConfigurationProvider` and a `DebugAdapterDescriptorFactory` (`debug.ts`); the rules that need
no editor are in `debugModel.ts`, which has no `vscode` import, as `runModel.ts` has none.

**The CLI resolves the command, the adapter starts it.** For a launch with no `command`, the
provider runs `oxabl run --root <root> --print-command --json --mode batch [--config-overlay
<file>] -- <file>`, the same call as **Run Program** (`readLaunch`), with the mode forced to batch:
the adapter keeps the standard input of the AVM for its start key, so a character session cannot
be debugged. It replaces the word that `oxabl run` placed after `-p` (`program_at`) by `{wrapper}`
and gives the adapter `command`, `cwd`, `propath`, `env` (without `PROPATH`, which the adapter sets
from `propath`) and `program` (the name as the AVM sees it). When `oxabl run` reports a `worker_root` that is an absolute path and is not `cwd`, the provider also gives `root` (that path) and `pathMappings` (the project directory to it), so the editor's files and the AVM's files match with no hand-written map. A configuration with its own `localRoot` and `remoteRoot` gets no derived `pathMappings`. A command in which the program is not
a single word after `-p` (a `[run].command` in another form) gives an error that asks for a
`command` in `launch.json`, so a wrong word is never replaced. For `docker exec` and `podman exec`
the provider adds `-e PROPATH={propath}` after `exec`: the variable of the process does not reach
the container. A class has no `-p` form, so the provider asks `oxabl run` for a placeholder program
and replaces it by the wrapper. A launch with `method` does the same and keeps `program`, the `.cls` file, for the adapter to read ("Launch a class method" in the debugger design). The adapter ends an AVM behind `docker exec` with `kill -KILL`
(its default terminate command); `terminateCommand` in `launch.json` sets another. The wait for
the build of the project (`BuildController.settled`) is the same as for a run, because the AVM runs
the r-code that it finds first.

The configuration of the person wins field by field. `program` is replaced by the name that the AVM
sees, and `env` adds to the variables of the project. A configuration with a `command` reads nothing
from `oxabl.toml`. An attach needs only its `port` (and a `host` for a container). An attach to a host
that is not this machine (`127.0.0.0/8`, `localhost`, `::1`) asks first; see below.

**PASOE agent.** A launch with `pasoe` (`instance`, `application`, `avmInstance`, `variables`) takes the PROPATH, the
startup parameters and the database connections of the agent of that instance's ABL application ([debugger.md](debugger.md),
"PASOE code in a classic session"). Before it asks, the extension runs `oxabl debug-adapter --read-pasoe <instance>
--application <name> [--avm-instance <path>] [--variable NAME=VALUE]...` (`readPasoe`, 15 s; the binary only reads the
instance), checks the shape of the answer (`parsePasoeAgent`) and refuses with the binary's message when the file cannot be read
as the agent of the application (an application that is not listed, a variable that has no value, a line that is not understood).
A binary whose `debug-adapter --help` has no `--read-pasoe` gets "Update oxabl.". The derived configuration then has **no**
`propath` (the PROPATH of `oxabl.toml` is not part of the session: the entries of `propath` in `launch.json` go in front of the agent's), a
`docker exec` command still gets the `-e PROPATH={propath}` word, and the `-pf <file>` and `-db <name> [options]` words of the derived command are left
out (`withoutConnections`), and so is a `PROSTARTUP` of `env`, of a `-e` or `--env` pair, of a word `--env=PROSTARTUP=<file>` or `-ePROSTARTUP=<file>`, or of a word `PROSTARTUP=<file>`: the AVM keeps the first connection of a database and only warns about a second, so the command's connection would win over the
agent's. A `-U` or `-P`, a `PROSTARTUP` of a container command with no value, an `--env-file`, a group of short options with an `e` before the container name (`-ie`), and an option of a dropped `-db` that the extension does not know are refused before the question ("PASOE code in a classic session" in the debugger design). Every other word stays in front of the agent's words: the AVM gives an option that comes before a `-db` to that connection, so it can apply to the agent's first database. The question and the output channel list what was left out, and list the words that stay (`optionsBeforeAgent`, which skips `-p <wrapper>` and the words of a container command before the container name). A command of `launch.json` is not changed, and its question says that its connections win. The adapter reads the file again and does the launch; the
extension only shows what it read and keys the approval on it. `pasoe` is for a launch: an attach with `pasoe` is refused. The question
adds a block with the file, the PROPATH (and where it came from), the startup parameters (the value of `-P` hidden), each database
connection and its source, each `-pf` file (a file that this machine cannot read is named, and the question asks at every launch),
the variables that were replaced and where their values came from, the `workDir` (shown, not used), the lines that were not
understood, the words that were left out of the command, and a warning when the command still has `-db` or `-pf` words, a `PROSTARTUP` (also with no value after `-e` or `--env`) or an `--env-file`, or a `-U`/`-P`, or when a `-pf` file of the agent is not read here. The text of every launch says that the adapter adds `-p <wrapper>`, `-debugReady <port>` and `-param <program>` at the end. Its command line ends with the startup parameters. The key
holds the `pasoe` field and everything the reader found, with the hash of `openedge.properties` and the hash of each `-pf` file that the binary read (the binary
reads them, with a path under `avmInstance` mapped to `instance`; the extension never opens a path of the agent itself, because on this machine it could be another file), so a
change of the file, of a PROPATH entry, of a connection or of a `-pf` file asks again. A `-pf` file that this machine cannot read makes the question come at every launch.
After the person agrees, the extension gives the adapter the hash of the instance file as `pasoe.expectSha256` and the state of each `-pf` file of the agent as `pasoe.expectParameterFiles` (the hash of a file that the binary read, `null` for one that it could not read), and the launch fails when the instance file or a `-pf` file changed after the question, a file that was not read is read now (or the reverse), or the agent names other files. The AVM reads the `-pf` files again when it starts, so the window between the adapter's read and the AVM's stays. A `-pf` file that this machine cannot read can hold a `-p`, which the AVM would take over the wrapper's: the question says so.

**The path map.** `pathMappings` (a list of `{localRoot, remoteRoot}`), or one pair as `localRoot` and
`remoteRoot`, maps the paths of this machine to the paths of the AVM for a launch and an attach; with
none, the editor names the files as the AVM sees them, and `cwd` and `root` make no pair. The derived
configuration has the map when `oxabl.toml` sets `[build.workers].root` ("The CLI resolves the command,
the adapter starts it"), so a container needs no hand-written map. The snippet **oxabl: Launch in a
container** writes its own `command`, so it has `[{"localRoot": "${workspaceFolder}", "remoteRoot":
"<root>"}]` itself.

**A derived container command.** A command from `oxabl.toml` that is `docker exec` or `podman exec`
has no `wrapperPath`: the adapter would write the wrapper in a temporary directory of this machine,
which the AVM in the container cannot read, and it would connect to `127.0.0.1`, which a container on
a bridge network does not serve. `derivedContainerProblem` refuses such a launch in `derive()`, after
the fields of `launch.json` are merged and before the approval question. The message names
`wrapperPath`, `wrapperAvmPath`, `host` and `port`, and the "Debug in a container" configuration
(the snippet **oxabl: Launch in a container**). A `wrapperPath` in `launch.json` beside the derived
command is the answer, and a `command` of `launch.json` is not refused.

**Trust and approval.** A workspace that is not trusted starts nothing: the commands, both hooks of the
configuration provider and the adapter factory refuse, so a session that came by another way (a
`launch.json` that VS Code runs itself) starts no adapter and no AVM. VS Code asks its own
question in Restricted Mode too; the extension does not depend on it. Every command that a launch
starts is approved first, the derived one (the question says `oxabl.toml`) and one that
`launch.json` gives (it says `launch.json`): the question shows the command, the variables, the
directory and the terminate command, with the same written-out characters as the run question. The
person approves exactly what runs, so the question shows the command as the adapter expands it
(`expandPlaceholders`, one pass, so a value is never expanded again, as in
`oxabl_dap::debuggee::expand`), the variables that the process gets (`propath` wins over a `PROPATH`
of `env`), and the values `method`, `root`, `wrapperPath`, `wrapperAvmPath`, `host`, `propath` and the path
map (`pathMappings`, or `localRoot` and `remoteRoot`: it changes the file that the AVM runs for a
`program`, so a changed map asks again). The
key (`debugApprovalKey`) holds the command, the variables, the directory, `method`, `root`, `wrapperPath`,
`wrapperAvmPath`, `host`, the path map, the terminate command and the content of the `-pf` files. The PROPATH is
in the key when a command word uses `{propath}`, when `env` names a `PROPATH`, and for a command in
`launch.json`. One word is excepted: the `PROPATH={propath}` word that `derivedFields` added to a
container command (it is one argument of `-e` and holds no shell text). `derivedFields` returns its
index (`propathWordAt`), and only the word at that index, in a command of `oxabl.toml`, is excepted: the
same text from `[build.workers].command` (`{{propath}`) is keyed. The program is
not part of it. The `-pf` files come from the merged command and the effective `cwd` (an absolute
directory; a relative one is refused); the CLI's `parameter_files` serve a derived command in the
directory it chose. The hashed files are the `-pf` files of the command, the file of a `PROSTARTUP` in `env`, and the `-pf`
files that those files name (read as plain files of at most 1 MiB, to a depth of 8 and 64 files). A file
that this machine cannot read, a limit that is reached, a `-pf` inside a shell string, or a `PROSTARTUP`
inside a command word, makes the question ask at every launch, say why and keep no approval. A table in `debugModel.test.ts` gives
each field of `LaunchArguments` a class, `keyed+shown` or `exempt` with a reason, read from `args.rs`: a
new field with no row fails the test. `wrapperPath` must be an absolute file name, and its directory must belong to the user and be
closed to the group and to others, so another user cannot replace the wrapper before the AVM reads it
(the adapter checks; `checkConfig` refuses a relative name). The adapter removes an existing file at
`wrapperPath` only when it is an old wrapper of its own (one `open` with `O_NOFOLLOW`, a regular file,
at most the size of the wrapper read), and refuses any other file, a link or a FIFO. For a Windows AVM (the
wrapper as the AVM sees it has a drive or is a share, or a temporary wrapper on Windows) with a PROPATH, the
question names the ini file that the adapter writes beside the wrapper and the `-basekey INI -ininame <file>`
that it adds (`propathIniOf`): the AVM reads the PROPATH from that file. The ini file and its name follow from the wrapper fields of the
key and from `propath`. `propath` is part of the key only when it can change what runs (a `{propath}` word, a command of `launch.json`, an `env.PROPATH`, a PASOE agent). So a `propath` that was empty and is now not empty adds `-basekey INI -ininame <file>` with no new question: it gives the AVM the PROPATH, which the design leaves out of the key for the variable too. The kind
`debug` is part of the key and the command holds `{wrapper}`, so an approved run is not an approved
debug session. The answers are in the workspace state like those of a run;
**oxabl: Forget Approved Run Commands** forgets both. An attach starts no command. An attach to a `host` that is not loopback asks first (the host and the
port are the key, `attachApprovalKey`) and shows them: the debugger sends the host the paths of the
breakpoint files and shows the source paths that the host names. An attach to this machine needs the
trust only.

**Breakpoint rules.** The adapter says that it takes conditions, hit counts and log messages, so the editor offers them on a breakpoint (Edit Breakpoint: Expression, Hit Count, Log Message). The adapter reads them itself, in a small language, and never runs program code to decide a stop: see [debugger.md](debugger.md), "Conditions, hit counts and log messages". In short: a condition has comparisons of variables, parameters, fields of the current record and array items with literals, with `AND`, `OR` and `NOT`; the hit count is `= n`, `>= n` or `% n`; a message has `{expression}` parts. A text that the adapter does not read is not set, and the breakpoint says why (hover its red circle). In a `.cls` file, a condition or a message that reads a value is refused: every frame there is a frame of a method, and the AVM runs the getters of the object when it lists such a frame. The extension adds nothing for this: no setting and no `package.json` field.

**Several sessions.** A compound launch, or two launches one after the other, start two sessions that share nothing: each has its own adapter process, its own debug port, its own wrapper directory and its own debug console (the adapter claims a port and locks a wrapper that a `launch.json` names, so two configurations that name the same `port` or `wrapperPath` are refused with a message that says so). The approval is asked for each key: sessions that start together with the same key wait for one question and share its answer, and a session with another command asks its own question, so the answer for one never starts the other. A refused question starts none of the sessions that wait for it.

**Errors.** One message each, and the launch ends: a binary that has no `oxabl debug-adapter`
("Update oxabl."), a missing CLI, no `oxabl.toml` above the program, a `command` that is not a list
of words, an attach with no `port`, a program and a class together, an include file, a class file for
the command, and an untrusted workspace.

**Tests.** `debugModel.test.ts` (vitest: the derived fields, the docker case, the refused forms, the
merge, the approval key and text, and the schema of `package.json` against the fields of
`crates/oxabl_dap/src/args.rs`), `debug.test.ts` (the provider with a stand-in for `vscode` and a script
for the binary: the question, the refusal, the second program, the changed command and `-pf`, the
terminate command, an untrusted workspace that runs nothing and asks nothing, an attach, an old
binary, the adapter descriptor, sessions that start together: one question for one key, two
questions for two commands, and a refusal that stops all the sessions that wait, and a launch with a PASOE agent: what the question shows, no PROPATH
from `oxabl.toml`, a change of the instance file, of a `-pf` file or of the agent that asks again, a
`-pf` that cannot be read, a failed read, an old binary). The e2e scenarios `debug` and `debug-untrusted` run the real
extension, the real `oxabl debug-adapter` and the fake AVM: launch, stop at a breakpoint, the call
stack, step into and over, continue to the end and the output in the Debug Console, F5, a
`launch.json` configuration, Stop (the AVM is gone), and an untrusted workspace.

## Language model tools

The extension contributes eleven language model tools (`contributes.languageModelTools`, registered with `vscode.lm.registerTool`), so Copilot agent mode and other agents in the editor can ask oxabl. They need VS Code 1.95 or newer, the first version with the stable tool API, so `engines.vscode` is `^1.95.0`.

| Tool | Asks | Runs |
| --- | --- | --- |
| `oxabl_check` | The findings of a file, or of every program of the workspace. | `oxabl/tool` `check` |
| `oxabl_explain` | The database effects of a program, or of one routine. | `oxabl/tool` `explain` |
| `oxabl_effects` | The routines of the workspace that read, write or lock a table. | `oxabl/tool` `effects` |
| `oxabl_expand` | The compilation unit of a file after preprocessing. | `oxabl/tool` `expand` |
| `oxabl_references`, `oxabl_definition` | Where a name is used, or declared. The name is a position (`path`, `line`, `column`) or a `name`. | `oxabl/tool` `references`, `definition` |
| `oxabl_compile` | The messages of the OpenEdge compiler for one file. It writes no r-code. | `oxabl/checkSyntax` |
| `oxabl_xref`, `oxabl_listing`, `oxabl_debug_listing` | The XREF (text), the listing or the debug listing of one file, from the compiler. They write no r-code. | `oxabl/compileView` |
| `oxabl_build` | Builds the project as the build loop does, and writes r-code. | the `oxabl build` process of the build loop |

### One implementation, reached through the language client

The tools call the daemon's tools, the code that `oxabl mcp` runs (`oxabl_daemon::tools`, [mcp-server.md](mcp-server.md)), so an agent in the editor and an agent on MCP get one answer for one question. There are three ways to reach that code from the extension. The extension takes the first.

- **A custom request of the language client.** The language server serves `oxabl/tools` and `oxabl/tool` for its client (`oxabl_lsp::tools`), with the same function the daemon's `oxabl/tool` method calls (`oxabl_daemon::tools::answer`). The client already has a connection to the session of its folder, so the tools read the unsaved buffers of the editor and the configuration that the editor installed, share its caches, and need no second connection. In a window with several folders each folder has its own client, and `Clients.forTool` starts the client of the folder a tool names.
- Running the `oxabl` CLI for each call. It starts a process with no unsaved buffers and no caches, and the CLI has no `effects` or `expand`. A tool that answers from the disk while the editor shows other text gives a wrong answer without a sign of it.
- Connecting to the daemon from TypeScript. It repeats `locate_daemon`, the start lock and the handshake in a second language.

An analysis that the daemon lacks goes into the daemon, not into TypeScript: `effects` and `expand` are new tools of the daemon (so `oxabl mcp` has them too), and the contract version of the daemon protocol is 9. The extension reads no ABL. It finds a whole word in a file to turn a `name` into a position (skipping comments and strings), asking the daemon for `workspace_symbols` with `exact` when there is no file, and reads the rows of `workspace_symbols` to find where the workspace declares a name; the language server answers about that position.

`oxabl_compile` compiles one file with the worker of `[build.workers]` and returns the messages of the compiler. It sends `oxabl/checkSyntax`, the request of the command **oxabl: Check Syntax with the Compiler**, so the compile reads the open buffer and writes no r-code and no build state. The three view tools send `oxabl/compileView` (`xref`, `listing` or `debug-list`), the request of the view commands (`compile-views.md`), and show the messages of the compile and then `---` and the text of the view, cut at 32 KiB as every answer is. They take the same `path` input and follow the same rules as `oxabl_compile`. When no worker command is configured the answer says so and points to `oxabl_check` (the server's refusal names `[build.workers].command`).

### The build tool

`oxabl_build` builds the project: it writes r-code to the output that `oxabl.toml` names, as **oxabl: Build** does. An agent that edits code can then leave a workspace that runs. It is one more kind of build in the build loop (`BuildController`), and not a second implementation: the process, the arguments of `oxabl.build.args`, the status bar, the Problems panel and the cancel are the loop's.

- **The project.** A call builds one build root (a folder with an `oxabl.toml` that has a worker command and a place for the r-code, as the build loop reads them; `BuildController.toolRoots` reads them again for each call). `files` (at most 200, each below the workspace folder after its links are followed) names the project: the root that holds them. With no `files` the project is the only root in the workspace folder (or in the folder that `folder` names). A call that names files of two projects, or no file in a window with several projects, is refused with the reason (`buildToolModel.ts`, `pickBuildRoot`).
- **The process.** `oxabl build --root R --events --wait-lock 30 --report <file> [oxabl.build.args] [--files F...]`. Unlike the loop's build it does not pass `--yield`: it is the foreground work of an agent, so it stops the build of another window that yields, and it waits up to 30 s for a build outside the extension (a terminal). `--files` makes the build treat the files as changed, as `oxabl build --plan --files` does: each unit that reaches one rebuilds, besides what changed on disk. A named file that is no node of the graph changes nothing and the answer carries a note that says so.
- **One build for each root.** The tool takes the root through the scheduler of the loop (`Scheduler.claim`). A claim waits for the build that runs, which it does not stop, and comes before the build that a file change wants; that build starts when the tool's build has ended. While a tool build runs, a file change is not a reason to stop it (`Root.tool`, the `cancel` hook of the scheduler): the agent waits for its answer, and the change is built after it. A second `oxabl_build` call for the root while one waits or runs is answered at once: "a build of this project is running". A call whose claim waits behind a long build of the loop shows nothing until that build ends; the loop's build is the work the call needs done first.
- **Cancel.** The cancel token of the call stops its claim while it waits, and sends the running `oxabl build` a `SIGINT`, as the editor's cancel does. `oxabl build` lets its busy workers finish their unit and stops them, and exits 130. **oxabl: Cancel Build**, `stop`, a change of the folders (a root that goes away) and the end of the window (`dispose`) stop a tool build too, also a call that still waits behind the build of the loop: the `Root` keeps its claim and a flag (`toolClaim`, `toolAborted`), so the call is given up and starts no build when the loop's build has ended. A cancelled call is a `CancellationError`.
- **What the person sees.** The confirmation (`buildPreparation`) names the project folder, the worker command that `oxabl build --print-config --json` reports, read when the question is asked and with the same `oxabl.build.args` as the build, the `[build.workers].env` entries (each `NAME=value` in a code span, since they also change what runs: `LD_PRELOAD`, the `PROPATH`, the startup parameters; every name is listed and a long value may be cut, a list that is too long for the question shows the names alone, and a list that is still too long is cut and marked, and no build may follow that question), where the r-code goes (the output directory, or beside the source files) and the files it treats as changed. Every word that the model can choose is in a code span that it cannot end. The question comes every time. An untrusted workspace, a file outside the folder, a folder with no project that builds and a setup that cannot be read ask nothing and do nothing: the answer says why. The call is fail closed. `prepareInvocation` remembers the plan that it asked about (`BuildConfirmations`, keyed by the input), and `invoke` takes it once, reads the project and its setup again, and builds only when they are the same (`samePlan`: the root, the files, the command, its environment and the r-code place). A call with no remembered question (the setup could not be read, no question was put, or the list of environment entries was cut), and a call whose project changed after the question, build nothing and say so. A call that waits for the build loop reads the setup once more when it has the root, right before the build starts, and builds only when `samePlan` still holds (`runTool` takes this check, `recheck`). A remembered plan means that a question was put, not that the person answered it: VS Code shows no dialog for an auto-approved tool and gives no signal that tells the two apart. A remembered plan lives for five minutes (`CONFIRMATION_TTL_MS`), so a question that was denied cannot approve a later call. The question is not a boundary against an agent that can edit `oxabl.toml`: `oxabl.build.enable` is on by default, and a change of `oxabl.toml` starts a build of the loop with no question. The check closes the gap between the question and the build for a person who watches, and no more. `oxabl build` itself reads `oxabl.toml` again when it starts, so a change in the last moment before the start is still possible. The status bar and the Problems panel show a tool build as they show the loop's (`oxabl build` source). It shows no notification: the agent reports.
- **The answer.** The counts, `Build of <root> succeeded|failed: N compiled, N fetched from a cache, N up to date, N failed[, N skipped (...)]`, the named files, up to ten notes, for each failed unit (at most 20) `failed: <unit>` and its messages (at most 20) as `file:line:column: severity: text (number)`, and for each other unit with messages (at most 20, up-to-date and fetched units included) `messages: <unit> (compiled|fetched|up to date)` and its messages, cut at 32 KiB as every answer is. The counts and the lines come from the report of the build (`--report`), and are the lines that the `build` tool of `oxabl mcp` writes. A build that failed to compile a unit is an answer; one that could not run (a bad configuration, a lock that another build holds, a binary that is too old) says why. No project that builds, an untrusted workspace and a busy root are answers too.

The loop's own build stays as it was: it does not name files, it yields, and it waits for the lock for an hour.

A compile starts an AVM that can take a license seat, so `prepareInvocation` asks the person first, before each of the four tools that compile (`oxabl_compile` and the views, here) and before `oxabl_build`. The input is the model's, so the question is built from what the extension resolved, and every piece the model can choose is in a Markdown code span that no text of it can end (`codeSpan`): the file after its links are followed, the folder, and the worker command and its `[build.workers].env` entries that the language server of the folder reports (`oxabl/compileCommand`, which reads the configuration as the compile does, with the overlay of the server's own environment; for the compile tools the extension runs no CLI and reads no `oxabl.build.args`). A line says when no command is configured or the server could not say, and another when the environment could not be read (a server that does not send `env`). The question reads the configuration when it is asked; a change of `oxabl.toml` before the compile is not shown. A compile that the tool will refuse asks nothing: an untrusted workspace (the tool does not compile, as the compile commands do not, and says why) and a file outside the folder.

### Cancel and limits

An agent can run several tool calls at once and cancel one. The language server gives each `oxabl/tool` call a thread and a cancel flag (`oxabl_lsp::tools`). `$/cancelRequest` and the end of the client set the flag, and the call answers `RequestCanceled`. The flag goes into `oxabl_daemon::tools::answer`: `check` of the workspace, `effects` and the search of `references` read it before each file and stop. A workspace runs at most four calls at the same time. The count is for the workspace and not for a client: the clients of one daemon (windows and agents) share it, so one agent that sends four calls at once makes a call of another client fail until one ends, and nothing queues a call. A cancelled call frees its place at its next check of the flag, so a retry right after a cancel can be refused; a call over the limit is refused with `RequestFailed`, as a compile view is. A `check` of the workspace and `effects` stop after 25 s and say how far they got.

### Inputs, answers and errors

The input schemas are static, in `package.json`; `files` is an array of strings. The extension validates an input against its own schema before any request (`lmToolsModel.ts`: types, ranges, required and unknown properties, and the combinations of `path`, `line`, `column` and `name`), so a model that sends `"line": "3"` or an unknown property reads a precise reason and the server is not asked. A test of the umbrella crate (`crates/oxabl/tests/cli_tests/vscode_lm_tools.rs`) fails when a schema and the daemon's list disagree about an input or its type, and when a tool exists on one side only, so a schema cannot drift from the daemon silently.

An answer is text of at most 32 KiB with at most 300 characters in a line, the bound of the MCP server. The daemon bounds its answers and says when it left something out; the extension holds the text to the same bound again before it returns it, so no version of the server can hand a model more. A question that has no answer (a path outside the workspace, a line outside the file, a file that does not preprocess) and a bad input are errors of the tool, with the reason as the message. A missing worker command and an untrusted workspace are answers of the compile tools and of `oxabl_build`, because the model can act on them. A server that does not know the request (an older `oxabl`) gives an error that says to update the CLI.

A relative `path` is relative to the workspace folder. A `path` that the extension reads or compiles itself (a `name` with a `path`, the compiling tools, and each of `files`) must be below the folder once its links are followed (`toolPath.ts`, `resolveInside`); this is stricter than the daemon, which also serves a file on an include path outside the folder; the extension checks it before it reads the file, and says the same for a file outside that exists and one that does not. The tools that send a `path` to the server leave the check to the daemon (`Unit::file`: below the root or its include paths). A window with several folders needs an absolute `path` or the `folder` input (the name of the folder); the tool says so when it has neither. A workspace with no `oxabl.toml` is checked with the defaults, and an untrusted workspace is analysed (the language server runs there and reads files only).

### Tests

- Vitest: `lmToolsModel.test.ts` (validation of each tool against the schema in `package.json`, the request of each tool, names and positions with comments and strings skipped, the bound of 32 KiB and 300 characters, the compiler's messages, the question before a compile and its code spans), `buildToolModel.test.ts` (which root a call builds, the arguments of the process with the files last, the question before a build with its environment entries, the remembered questions with their time limit and the plan comparison, the report as the answer and its bounds), `scheduler.test.ts` (a claim waits for the running build and does not stop it, comes before the next build, and is given up or released), `builds.test.ts` (the real `BuildController` over stand-ins for `vscode`, the CLI reader and the child processes: a tool call that waits behind the loop's build is given up by Cancel Build, `stop`, `dispose`, the removal of its root and its own token, and starts no build, and a check that refuses at the grant starts none), `lmTools.test.ts` (the real `registerLmTools` over a stand-in for `vscode`: `oxabl_compile` and the views have a confirmation that names the command the server reports, `oxabl_build` has one that names the project, its command, its environment and the r-code place, and the other tools have none; a build with no remembered question, with a setup that could not be read, or whose command, environment or r-code place changed after the question or during the wait for the loop, or whose list of environment entries was cut, is refused; a build passes the files and the token of the call to the build loop, is refused for a file outside the folder before any build starts, and answers a busy root, a lock held by another build and a project that does not build, an unsaved buffer that VS Code opened through a link to the folder is read, a file outside the folder or a link to one is refused before it is read or compiled), `toolPath.test.ts` (links and `..`), `folders.test.ts` (which folder a tool asks) and a check that the manifest and the registered tools list the same names and activation events.
- Rust: `crates/oxabl/tests/lsp_tests/tools_lsp.rs` sends `oxabl/tools` and `oxabl/tool` to the real `oxabl lsp` over an unsaved buffer, cancels a held call and fills the limit of calls, and checks the form of the `workspace_symbols` rows that the extension reads; `mcp_stdio.rs` asks `expand` and `effects` of `oxabl mcp` and compares every tool's answer with the language server's; `vscode_lm_tools.rs` compares the manifest with the daemon; the tests of `oxabl_build` and the umbrella cover `oxabl build --files` in a real build (`build_compile_named.rs`); `vscode_lm_tools.rs` also names the five tools that no daemon tool backs, and `mcp_stdio.rs` compares the schemas of the tools of `oxabl mcp --allow-build` with those of the manifest; the tests of `oxabl_daemon` stop a cancelled walk, the 25 s limit (moved by `OXABL-TEST-LIMIT:daemon.workspace-budget@<ms>` in the root path), and the files that cannot be analysed.
- End to end: the scenario `lm-tools` invokes each tool through `vscode.lm.invokeTool` against the real server. `vscode.lm.invokeTool` runs only in the extension host, so the scenario loads a small driver extension next to the packaged one (`test/e2e/driver-extension`, `--extensionDevelopmentPath`). It reads request files from a directory and writes the answers beside them, and holds no oxabl logic. The scenario also runs a workspace with no `oxabl.toml` and an untrusted one, a project that `oxabl_build` builds with the fake AVM (r-code, an idle second call, named files, a failed unit, a cancel that ends the `oxabl build` process), and one whose build loop is compiling when the call comes (the call waits, and no moment shows two `oxabl build` processes of the root).

## The CLI and the build loop

The modules follow one rule: a module with logic has no `vscode` import, and a
thin layer holds the editor calls. Pure: `host.ts` (which hosts get a binary),
`server.ts` (where the binary is), `net.ts` (HTTP to GitHub and to the
documentation site), `install.ts` (download, verify, install), `cli.ts` (calls to the
binary), `scheduler.ts` (coalescing), `progress.ts` (events and status text),
`roots.ts` (which root owns a path), `folders.ts` (which workspace folder
serves a file), `zip.ts` (the `oxabl.exe` of the Windows asset). Editor layer: `binary.ts` (prompts and progress of the
install), `builds.ts` (processes, watchers, status bar, diagnostics),
`clients.ts` (the language clients) and `extension.ts`.

### Where it runs

`extensionKind` is `["workspace"]`, so in a WSL, SSH or container window the
extension runs on the remote host, where the files and the binary are.
`host.ts` classifies the host from `process.platform`, `process.arch` and
`vscode.env.remoteName`: Linux x86_64 and Windows x86_64 (`win32-x64`) are
supported, local or remote. An Alpine host (`ID=alpine` in `/etc/os-release`)
is Linux x86_64 and uses the same static musl binary; its platform VSIX
target is `alpine-x64`, because VS Code names an Alpine remote that way, and
a store gives such a host that VSIX. A local Windows window of another architecture
(for example `arm64`) gets the message "Released oxabl binaries exist only for
Linux x86_64 and Windows x86_64 (this is win32 arm64). Open this file in a
window connected to WSL for ABL language features." with the offer to reopen
the folder in WSL (the WSL extension's `remote-wsl.reopenInWSL`, else a link to
the docs page `https://docs.oxabl.org/toolchain/vscode/install/#windows-and-wsl`); any other platform or CPU gets the same first sentence and a
message to run `cargo install oxabl`. These messages show with or without an
`oxabl.toml`, like the install prompt.

On Windows the extension installs the release asset
`oxabl-x86_64-pc-windows-msvc.zip` (Linux: `oxabl-x86_64-unknown-linux-musl`).
It checks the SHA-256 of the zip, takes `oxabl.exe` out of it with its own
reader of a zip (`zip.ts`, Node's `zlib` only; it mirrors
`crates/oxabl/src/self_update/unzip.rs`: the central directory is the truth,
the methods "stored" and "deflate", and a refusal of encryption, zip64, a
duplicate name, a size over the limit and a CRC that differs), writes it as
`.oxabl-install-<id>.exe` (Windows runs a file by its extension), runs
`--version` and replaces the target as `install.ps1` does: a running
`oxabl.exe` cannot be overwritten but can be renamed, so the old file moves
aside to `.oxabl-old-<id>.exe`, the new file moves in (a failure moves the old
one back), and a later install removes the old file. The binary is
`${OXABL_INSTALL_DIR:-%LOCALAPPDATA%\oxabl\bin}\oxabl.exe`. The install record
has the same path on every platform: `${XDG_DATA_HOME:-~/.local/share}/oxabl/install.json`,
where the home directory is `HOME`, or `USERPROFILE` when `HOME` is not set
(`crates/oxabl/src/paths.rs`, `scripts/install.ps1`). The install record names
the same asset contract on every platform.

`capabilities.untrustedWorkspaces` is `limited`. A build runs the worker
command of `oxabl.toml`, which is code from the folder. Running a program or a tool
starts it too, and so does a debug session, so those commands refuse as well. So the build loop
starts only in a trusted workspace (and when trust is granted,
`onDidGrantWorkspaceTrust`), and not even `--print-config` runs before that.
`oxabl.server.path` and `oxabl.build.args` are restricted settings: a folder
cannot name the program or its arguments before it is trusted.

### Finding and installing the binary

The order (`resolveServerBinary`, `server.ts`) is:

1. The `oxabl.server.path` setting, verbatim. A bad path fails when the
   process starts.
2. With a bundled binary: the *managed* binary (`source: "managed"`), the file
   that the install record `install.json` names, when its version is at or
   above the version of the bundled binary.
3. The binary bundled in the extension, `<extension>/server/oxabl` (`oxabl.exe`
   on Windows): the binary of a platform-specific VSIX (`source: "bundled"`).
4. The default install path (`source: "install"`): on Unix
   `${OXABL_INSTALL_DIR:-~/.local/bin}/oxabl`, on Windows
   `${OXABL_INSTALL_DIR:-%LOCALAPPDATA%\oxabl\bin}\oxabl.exe`.
5. `oxabl` on `PATH` (`oxabl.exe`, `.cmd`, `.bat` or `oxabl` on Windows).

Steps 4 and 5 are reached with a bundled binary only when it cannot run. The
universal VSIX has no bundled binary and no step 2 or 3: its order is steps 1, 4
and 5, as it was.

**The bundled binary is a minimum, not a pin.** The oxabl daemon of a root
accepts one version at a time. When the editor ran the bundled binary and a
terminal or an agent ran a newer CLI (`oxabl mcp`, `oxabl build`), the two
stopped each other's daemon, and each build analysed the project again. So the
editor runs the managed CLI when it is not older, and the extension keeps that
CLI up to date. A version is `X.Y.Z`, compared as numbers (`binaryModel.ts`).
A managed version that cannot be read or parsed does not count: the editor runs
the bundled binary. A bundled version that cannot be read does not stop the
bundled binary: it is what the extension shipped, and the output channel says so.

`resolveBinary` is synchronous and has many callers. It reads a choice that
`CliManager.measure` stores: the bundled path and version, the managed path and
version, and the first unmanaged `oxabl` of the install path or `PATH`. The
`--version` of each is read once at activation, before the first language
client and before anything else can start a binary (until then `resolveBinary`
finds nothing), and again after an install or an update of the CLI, and at each
restart of the server (the setting, the record or the file may have changed).
Each measurement writes one line to the output channel: the path, the version
and the reason (`setting`, `managed install`, `bundled`, `install path`,
`PATH`).

A VSIX unpack can lose the executable bit of the bundled binary. On Unix,
`binary.ts` calls `prepareBundledBinary` before it uses the file: it checks
`X_OK`, runs `chmod 0755` when the bit is missing and checks again. When the
`chmod` fails, or the file is still not executable, the extension does not start
it. It logs the reason and shows one error that says to reinstall the extension
or set `oxabl.server.path`, and the lookup goes on with steps 4 and 5. On
Windows nothing is needed.

**The update contract.** The extension and its binary are not always one
version. The bundled binary has the version of the extension. A new extension
version replaces it (a store update, with the VSIX of the same target).
Nothing else updates it: the extension never writes inside its own folder
after the install. A managed CLI is a separate file with its own updates:

- The background CLI check (`CliManager.startUpdateChecks`, "Updates") checks
  the binary that the record names, also when the editor runs the bundled
  binary, under the `oxabl.updates` modes. After an update the
  versions are measured again, and the editor restarts its server on the new
  choice (the editor goes back to the CLI when it is not older any more).
- **oxabl: Install or Update the CLI** works with a bundled binary. It
  updates the managed CLI, or installs it into the default install path when
  nothing is there, for the terminal and for agents. It refuses when a file is
  at the install path that the record does not name (`cliAction`).
- A CLI that stays behind is what makes two versions. With `auto` the next
  check updates it. With `notify` or `off` the extension shows a notice.

**Notices.** With a bundled binary that the editor runs, `decideNotices`
(`binaryModel.ts`, a pure function with unit tests) picks the notices;
`CliManager.showNotices` shows them. Each kind shows at most once for each
extensions folder (the key is `dirname(extensionUri.fsPath)`), and never
after **Don't Show Again**. Both
are kept in `globalState`.

| Kind | When | Buttons |
| --- | --- | --- |
| `older-managed` | The managed CLI is older than the bundled binary and `oxabl.updates` is `notify` or `off` (with `auto` the update runs). | **Update**, **Don't Show Again** |
| `unmanaged` | The first `oxabl` at the install path or on `PATH` is not named by the record, and its version is not the bundled version or cannot be read. | **Use <path> in the Editor** (opens the `oxabl.server.path` setting), **Keep**, **Don't Show Again** |
| `declined` | The person chose **Don't Ask Again** to the install prompt earlier. One note: the extension now carries the CLI, and `oxabl.enable` and `oxabl.build.enable` turn the features off. | none |

**What the extension never touches.** The choice code, the update code and the
notices never write, replace or update:

- A binary that the install record does not name (`cargo install`, a file on
  `PATH`, a Nix store path, a local build, the target of `oxabl.server.path`).
  The extension runs `--version` on it and nothing else. `cliUpdateTarget`
  returns only the record's binary, or the resolved binary when the record names
  it (an install with no bundled binary).
- The install record. Only `installCli` and `oxabl self-update` write it.
- Anything in the extension folder after the install, the bundled binary
  included. The `chmod` of `prepareBundledBinary` is the one exception.
- The person's settings. A button may open `oxabl.server.path`; the person
  writes it.
- A running daemon, or the agent skill and its links.

The extension never removes a binary it installed. A person who wants another
CLI in the editor sets `oxabl.server.path`, which comes first.

With no binary, one prompt offers the install when the extension starts, that
is when an ABL file opens or the workspace has an `oxabl.toml` (`Don't Ask
Again` is kept in `globalState`). The prompt shows without an `oxabl.toml` too,
because the outline needs no setup. Everything that needs a project stays
silent without one: the language server turns diagnostics and formatting off,
and the build loop finds no root, so it runs nothing and shows nothing. The install follows the
contract that `install.sh` and `oxabl self-update` share: newest plain
`oxabl-vX.Y.Z` tag (`/git/matching-refs/tags/oxabl-v`; the extension's own tags
start with `oxabl_vscode-v`, so they never match), a release that is not a
draft or pre-release and has both assets, then download into a staged file in
the target directory, SHA-256, `chmod` (Unix), `--version` must say the expected
version, and one `rename` (on Windows, with the old file moved aside first). The install record
`${XDG_DATA_HOME:-~/.local/share}/oxabl/install.json` is written the same way,
with `installer: "vscode"`. Only a binary named by the record (compared after
`realpath`) is *managed* and updated; the extension never touches another.
The HTTP code (redirects, size limits, loopback-only `http:` for the test
hook `OXABL_UPDATE_API_URL`) is the code of the extension's own update. A
timeout counts idle time, so a slow download of the binary does not fail.

Before each build the extension runs `oxabl --version` and compares it with
the version the language client started with. `oxabl self-update` replaces the
file under a running server, which keeps its old inode; the extension
restarts the client when the version differs. The new `oxabl lsp` then finds
the `oxabl daemon` of the old binary still serving the root: the registration
names the version of the binary, so it stops that older daemon (`SIGTERM`,
`SIGKILL` after one second) and starts one of its own build, which reads
`oxabl.toml` with the new rules. A binary replaced by another build of the
same version (a local build) is found by the build hash in the registration, and
a daemon whose executable was replaced on disk is found by `/proc/<pid>/exe` on
Linux. `oxabl lsp` replaces such a daemon when its executable is older than its
own binary, and a daemon of a replaced executable always. The other clients of
the stopped daemon (a second window, the desktop app) lose their connection and
start again. The client of an older build does not start a daemon again: it
ends with a message that says to reload the window
(`docs/design/daemon-takeover.md`). A daemon that is newer, or that has the
same time, is not stopped: `oxabl lsp` shows a warning that names both versions
and the `kill` command that stops it, then exits. For a newer daemon that
warning is also the error of `initialize`. The extension sends
`initializationOptions.showsNewerBuild`, so the server sends no warning of its
own for that error. The extension shows it once in a window, with a **Reload
Window** button, and does not start that server again (`src/newerBuild.ts`);
**oxabl: Restart Server** tries again. A message that the editor sends to a
server that ended is no reason to stop the client: the close of the connection
decides what happens next, and no error of its own shows (`src/serverExit.ts`). A replaced daemon is written to the output
channel (`window/logMessage`). A daemon also exits 10 minutes
after its last client (`OXABL_DAEMON_IDLE_TIMEOUT`, see `docs/overview.md`), so
a closed window does not keep it. The extension also checks once per binary
version that `oxabl build --help` mentions `--yield`. A binary without it is
updated when it is managed, and otherwise one message asks for a newer oxabl.

### The build loop

A *root* is a folder with an `oxabl.toml` in the workspace. It builds when
`oxabl build --root R --print-config --json` exits 0, has a value for
`build.workers.command`, and has a place for the r-code: a value for
`build.output` (`build.rcode` absent or `directory`), or `build.rcode` =
`beside-source` (`oxabl.build.args` go to this call too: an overlay can supply
the worker command). Another value of `build.rcode` does not build: the
extension does not know where that r-code goes. The same output gives the
directories whose changes are ignored: `build.output` (in `directory` mode
only), `build.outputs.*`, `build.state` and `build.store`. With
`beside-source`, the build writes r-code into the source directories, so no
source directory is on that list. Any other change under `.git` is ignored too.

When the call fails (for example, a binary older than a key of `oxabl.toml`
refuses the file with exit code 2), the root does not build. The extension
writes the reason to both output channels and shows it once as an error
notification, `oxabl build: cannot read the build setup: <reason>`.

The order of the updates for `build.rcode`: the extension first, then the
binary, then the `oxabl.toml` files. An older extension reads `build.output`
only, so it does not build a root with `beside-source`: saves start no build
and nothing tells why. An older binary refuses `build.rcode` (unknown keys are
errors), which the newer extension shows as above. Both cases build nothing,
so no build writes r-code to a place that the project does not expect.

Triggers are the build at open, saves, and a file watcher on
`**/*.{p,w,cls,i,v,df}`, `**/oxabl.toml` and `**/.oxabl/cache.toml`. A `.r`
file is never a trigger, so r-code that a build writes beside the sources
starts no build (the e2e scenario `build-beside-source`). The language server
registers no glob that matches a `.r` file either, and an `.r` event that a
client sends anyway recomputes no open buffer (`crates/oxabl_lsp/tests/integration/watcher_e2e.rs`). The
watcher is there because agents, `git` and other tools edit files without a
save. A save is also seen by the watcher. The extension keeps the modification
time and size of each file at its last event, so the second event of one save
is dropped: without that, the watcher event of a save arrives while the build
of that save runs and cancels it. The output channel names each dropped event
at the level `debug`; the e2e scenario `build-save-keeps-its-build` waits for
that line.

#### Coalescing

`scheduler.ts` follows what rust-analyzer's flycheck and watch-mode compilers
do. A save that comes after a quiet time starts a build at once: the check of
an on-save build takes less time than any wait that a person would not notice.
The quiet time is `oxabl.build.debounce` (default 500 ms). A save within it, and
every change on disk, starts a trailing debounce of that length, with a maximum
wait of 5 s from the first request that waits, so a constant stream of writes
cannot starve the build. At most one build runs per root, and at most one
request is pending. A request while a build runs sends that build one `SIGINT`;
when it has exited and the debounce has settled, the one pending build starts.
Ten different saves in a row stop the build that ran and the one that the first
save started, and then give one new build. An agent that writes 200 files gives
at most one stopped build and one new build. The newest change always wins,
because the pending build starts after the last change.

People press save several times with no edit between. VS Code writes the file
each time, so its modification time changes. The extension therefore keeps the
hash of the content at each save: a save with the hash of the save before it
keeps the build that runs or waits, which reads the same bytes. The hash is
taken after the time stamp and before the request, so the build of a request
never reads older content than the hash. A change on disk forgets the hash,
because the running build may have read what was there between two saves. With
no build running or waiting, the save starts one as any other.

Events from the watcher get 600 ms more. VS Code gives file events to an
extension in batches about half a second apart; the e2e scenario with 200
files written on disk showed three batches between 0.5 s and 1 s apart, which
a debounce of 500 ms or less splits into several builds.

`SIGINT` goes to the `oxabl` process, never to workers: `oxabl build` lets busy
workers finish their unit and stops them (`docs/build-wrapper.md`).

#### Yield

The extension runs `oxabl build --events --yield --wait-lock 3600`. `--yield`
marks the lock so that a newer `oxabl build` without `--yield` (a terminal or
an agent) may stop this build with one `SIGINT` instead of waiting for it or
failing with exit code 3. The editor's build is always the one to give way: it
is a background job and the person or the agent that started another build
wants that result. The build never stops a build that did not ask for it, and
a `--yield` build never stops another `--yield` build. Two windows on one root
therefore do not stop each other in turn: the second build waits for the lock
(`--wait-lock 3600`) and then finds the work of the first up to date. The
preempted build exits 130, and nothing tells it from a cancel, so the extension
knows whether it sent the signal. An exit 130 that it did not cause means
another process took over: the status bar says so and one more build is
scheduled. That build waits for the lock and finds little to do. When builds
keep being preempted, the pause before the next attempt doubles from 1 s to
30 s.

#### What it shows

Two status bar items. VS Code renders an item again when its text changes,
which starts the rotation of a `~spin` icon again; the progress text changes
with every unit, so the spinner is an item of its own whose text never changes,
shown while a build is preparing, running or waiting elsewhere (the e2e
scenario `build-open` checks that it stays one element with one animation).
The other item has the text (`preparing`, then `done/total · N% cached`, then a check
mark for 3 s, an error count that stays until the next success, a warning
with the first line of stderr, or "running elsewhere"). A unit counts once,
also when the retry pass compiles it again. The percent is the share of the
workspace that needs no compile: the units up to date (`units - rebuild` of
`build-started`) plus the units a cache gave, over `units`, rounded down so
that 100% means nothing compiles. It is not the hit rate of this build: after
a save the build rebuilds only the edited units, which no cache can hold, so
that rate is 0% at almost every build. The tooltip holds only what
`build-started` fixes (the units to rebuild, the workspace and the units up to
date before the build), because VS Code redraws an open hover at every change
of it, and a count per unit made it flash without a pause. When no unit was up
to date before the build (`rebuild` equals `units`) and the workspace has 500
units or more, the tooltip also says that this is the first build of the project
and that it can take 10 minutes or more. The signal is in the events of oxabl, so
it needs no guess about files. A build that rebuilds everything for another
reason, such as a change of the environment, gets the same text. The notification
says "N of M units rebuilt" with the hit rate of the build.

Each build passes `--report <global storage>/reports/<hash of root>.json`
(or uses the `--report` of `oxabl.build.args`). After exit 0 or 1 the
extension counts the units without a compile key: a plan reason `unkeyable` or
`unverified`, or a report note "no key from what the compiler read". It warns
once per workspace, root and reason (kept in `workspaceState`, so VS Code does
not repeat it at every start) when the reason names a missing setting (`needs [`)
or a tenth of the workspace has no key: such a project compiles that share at
every save. Encrypted source has no key by nature, so a few such units only
show in the tooltip and the log. Compiler messages go to a diagnostic
collection `oxabl build`: each unit's set is replaced by the `message` events
that come before its `unit-finished`, `unit-fetched` or `unit-up-to-date`. A
fetched or up-to-date unit has the messages of the compile that made its
outputs, so the warnings of a project come back at the first build after the
editor starts, which finds every unit up to date. `MessageStore` skips a set
equal to the stored one and keeps a second index by file, so a build in which
no message changed makes no `diagnostics.set` call and a call costs the
messages of its file. A message file is relative to the root, or absolute (an
include of the worker's installation, which stays where the compiler put it and is
never joined under the root); a name in canonical form that no build resolved
(`$DLC/...`, `$LIB:...`) gets no diagnostic. When `build-started` says
`kept_messages` and the build ends with exit 0, every unit that the build gave
no messages has none now, and its set is cleared; a failed or cancelled build
keeps the sets of the units it did not reach. An older `oxabl` sends no
messages for a fetched unit and no `unit-up-to-date`: its fetched units are
cleared, and nothing else is. **Show Build Log** opens the `oxabl build`
output channel, which holds the text of each build of the window (the same
text as `<state>/logs/<build id>/build.log`, see `docs/build-output.md`). One notification shows when
the first build of the window ends; later builds show the status bar only. A
success is told once per root (`workspaceState`), because "N units up to date"
at every start tells nothing; a failure is told in every window. On
deactivate every running build gets `SIGINT`, and `SIGKILL` after 5 s.

### Tests

The scenarios in `test/e2e/scenarios/build.mjs` run the real extension against
a *fake* `oxabl` (`lib/fake-oxabl.mjs`): a script that answers `--version`,
`build --help`, `--print-config` and a minimal `lsp`, plays a scripted event
stream for `build --events`, and logs each call and each signal it gets. They
check what a person sees (status bar, notifications, the Problems view) and
what the binary was asked to do. The install scenarios use the fake GitHub
API with the fake binary as the release asset. Every VS Code of the suite
gets an install directory and a data directory inside its profile, so no
scenario meets the `oxabl` of the machine.
