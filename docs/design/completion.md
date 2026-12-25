# Code completion

`oxabl lsp` answers `textDocument/completion` and `completionItem/resolve`. The
answer depends on what is written before the cursor: members after `obj:`,
tables after `FIND FIRST`, fields after `Customer.`, programs after `RUN`,
classes after `NEW`, include files after `{`, and statements at the start of a
statement. The steps that build it are in `completion-steps.md`.

## The rule that decides every case

Completion fails closed. When oxabl does not know the context at the cursor,
it gives no list (`null`). It never gives a list that looks complete but is
wrong. A list that can miss items says so with `isIncomplete: true`. A name
that oxabl cannot prove is valid at the cursor is not in the list.

The editor can still show its own list when the server answers `null` (VS Code
shows the words of the open files). That fallback is the editor's own, as for
document highlights.

## Terms

| Term | Meaning |
| --- | --- |
| Current text | The text of the document at the request, from the open buffer. |
| Base | One analysis of a compilation unit that completion reads: the navigation model (`oxabl_pipeline::NavigationModel`: scope tree, symbols, references), its expansion, and the text it was made from. |
| Fresh base | A base made from the current text. |
| Stale base | A base made from an older text of the same document. |
| Word | The name, keyword or path that the cursor is in or at the end of. Completion replaces it. |
| Statement window | The tokens of the current text from the start of the statement at the cursor up to the word. |
| Context | What the window says the cursor needs: one row of the table in "Find the context". |
| Collector | The code that makes the items of one context. |
| Class source | The interface that gives the members of a class (see "The class source"). |

## A request, step by step

1. The language server finds the open document, the byte offset of the cursor
   and the selected include context (`docs/design/include-context.md`).
2. The daemon takes the tokens of the current text (below) and finds the word
   and the statement window. A cursor in a comment, or in a string outside a `{...}`
   reference, gives `null`.
3. The daemon reads the window and finds the context. No context gives `null`.
4. The daemon takes the newest base of the document (fresh, else stale, else
   it makes one). It maps the cursor into the base. The programs of `RUN` and
   the files of `{` need no base: when no base can be made (the
   preprocessing of the text failed), they still answer, with
   `isIncomplete: true`. Every other context then gives `null`.
5. The collector of the context makes the items from the base, the schema, the
   workspace index and the file system.
6. The daemon filters the items by the word, ranks them, cuts the list at the
   limit and sets `isIncomplete`.
7. The language server renders the items in the negotiated position encoding.
8. When the base was stale, the daemon starts a fresh base in the background
   for the next request.

`completionItem/resolve` adds documentation and a signature to one item later
(see "Resolve").

## Where the work runs

| Crate | What it does for completion |
| --- | --- |
| `oxabl_lsp` | The capability, the request and resolve handlers, the gate that drops replaced requests, and the rendering of items, ranges and edits in the position encoding. It does no analysis. |
| `oxabl_daemon` | The bases of each document (`completion` module), the background refresh, the first base of a document that opens (`prewarm`), the answers about classes that each base keeps (`ClassMemo`), the class listing of the include paths, and `compute_completion` and `compute_resolve` on a worker thread. It is the only crate that knows salsa, but completion holds no salsa handle (see "No snapshot"). |
| `oxabl_pipeline` | The engine (`completion` module): the context finder, the collectors, keyword tables, keyword case, matching, ranking and the limit. It works on a base and the current text, with no salsa. |
| `oxabl_semantic` | The span of each scope, and the class source with `class_surface`, the members a receiver reaches. |
| `oxabl_workspace` | `FileSystem::list_dir`, to list the entries of a directory on the include path. |
| `oxabl_preprocessor` | Each `&GLOBAL-DEFINE`, `&SCOPED-DEFINE` and `&UNDEFINE` it carries out and the arguments of each include expansion, for `{&` and `{n}` completion; `oxabl_analyze::ExpandedFile` carries them, placed in the expanded text. Only the expansions of completion record them (`with_define_record`), so other runs do not pay for them. |
| `oxabl_codegen` | The static snippets table of the server, from `clients/vscode/snippets/abl.json`. |
| `clients/vscode` | The extension stops its own snippet provider when the server has a completion provider. |

The engine is in `oxabl_pipeline` so that `oxabl_wasm` can use it later with
its own base.

## The base

### Why completion does not analyse the current text

A completion request comes after each key. The analysis of a unit (lex, parse,
declare and resolve) takes about 100 ms for a 10,000-line file in a release
build (`cargo bench -p oxabl_pipeline --bench semantic_tokens_bench`,
`semantic_tokens/analysis`: 99 ms on a loaded machine; lex 2 ms, parse 2 ms,
semantic passes 90 ms). So the request cannot wait for an analysis of the text
that the last key made. It reads the newest base that exists and maps the
cursor into it. The current text is lexed only where it differs from the base's
text (see "Word and window").

### Fresh, stale and cold

The daemon keeps, for each open document and include context, the newest base
it made (`oxabl_daemon::completion::Bases`): the model, the expansion, the
text it read and the configuration it ran under.

| The newest base is | Then |
| --- | --- |
| Fresh (its text is the current text) | Use it. |
| Stale | Use it with the cursor mapped (below). Set `isIncomplete: true`. Start a refresh. |
| Missing (a request that comes before the base of the open is ready, or a document in a root context) | Make a fresh base now, on the request's worker thread. This request can take longer than the budget. |

A base is stale also when a watched file event names an include that its analysis read (by file name, so a new file that hides an include on the include path counts), when its expansion has an include that did not resolve and any watched file changes, or when any watched file changes while its analysis runs (`Bases::forget_listings`). The text of the document is the same, so the cursor needs no map. Without this, a request in a document whose text did not change reads the old include until the next edit of the document. A client that registers no file watchers sends no event, and the base keeps the old include until the next edit.

### The first base

A document that opens gets its base in the background, so its first request
finds one (`oxabl_daemon::completion::Bases::prewarm`, called by `oxabl_lsp` on
`textDocument/didOpen`). The request does not make it.

- The queue holds at most 8 jobs and at most 2 jobs analyse at the same time.
  The newest document runs first. A ninth job drops the oldest, and a job for
  a document that is already queued replaces it. A client that opens many
  files at once (restored tabs) therefore pays for the 2 running and the 8
  newest, not for all of them.
- **The cost of one open, and its bound.** A job is one more analysis of the
  text: one more parse, and two more lexes (the lex inside the parse, and the
  tokens that the base keeps for its requests). `lex_parse_counts_lsp.rs` counts
  them (2 parses and 3 lexes of the buffer for a client that completes, 1 and
  1 for one that does not). In a release build the analysis takes about 60 ms
  for 10,000 lines (25 to 60 ms in two runs), 90 ms for 24,000, 280 ms for 48,000 and 1.1 to 1.3 s for 100,000
  (the first request of a client that asks at once, which makes its own base).
  A text over `MAX_PREWARM_BYTES` (1 MiB, about 40,000 lines) gets no job, so
  one job costs at most about 0.3 s. The first request of a larger file
  makes its own base, as before.
- **The memory of bases nobody read, and its bound.** A base that no request
  has read stays only for the 4 newest documents (by the order of the opens).
  When a fifth is kept, the base of the oldest document that no request has
  read is dropped, and a request in that document makes its own. A job
  that starts when 4 newer documents hold an unread base makes nothing. A base
  that a request has read is kept as any other base, until the document closes.
  The most that bases nobody read hold is 4 bases of 40,000 lines each, about
  160 MB (10 MB for 10,000 lines, see "No snapshot"), and at most 2 analyses
  run besides.
- An edit drops the job of the document if it still waits: a request then makes
  the base of the text it reads. A job that runs already cannot be stopped (an
  analysis has no checkpoint), so it ends as a base of the older text, which
  the request maps its cursor into as for any stale base.
- A close drops the job and the slot. A job that runs keeps nothing, also when
  the document opens again meanwhile: a job stores its base only while it holds
  the claim of the slot that it started in, and the new slot belongs to another
  claim (`completion_prewarm_lsp.rs`).
- A change of the configuration or of the schema drops the bases and the
  waiting jobs. `oxabl_lsp` then queues the open documents again, once for
  each event and after the last drop of the bases, with the new generation. It
  queues them in the order of their last use (open, edit or completion
  request), the newest last, so the document the person works in runs first and
  keeps its base when more than 4 are open. The first request in it after the
  change finds a base; the first request in an older one may make its own.
- A request never waits for a job. With no base yet, it makes its own, as
  before; the job that ends later finds the base and makes nothing. This costs
  one analysis twice when a request comes while a job runs, and it means a
  request never waits longer than it would without the job. A job that is held
  for any reason cannot delay an answer (`completion_prewarm_lsp.rs`).
- A running job holds a claim of its own, not the claim of a refresh, so a
  request that finds a stale base still starts a refresh while a job runs. A
  claim ends in a drop guard, so a panic of a job or of a refresh cannot leave
  a document that no refresh can serve again. A panic is logged to stderr.
- A job starts only when the slot of its document is there, no other prewarm
  claims it, and no base of the current configuration and schema exists.
- A client that does not declare `textDocument.completion` in its capabilities gets no job: it never asks, so the base would cost memory and CPU for nothing.
- A document in a selected root context (an include) gets no job: only a
  request knows the selected root, and it makes that base as before.
- LSP has no notification for the active editor, so the job runs for each open,
  not for each switch of tab. A client that says which document is active
  could use `prewarm` the same way.

A refresh analyses the current text on a background thread and stores the
result as the new base. One refresh runs for each document at a time. A
refresh that ends after a newer text has arrived still stores its base,
because that base is newer than the one it replaces. A refresh that ends after
its document closed, or after a configuration change, keeps nothing: it only
fills a slot that is still there.

### No snapshot

Salsa checks for cancellation only at the boundary of a query. The analysis of
a unit has no boundary inside it, so a database snapshot held through one
makes the next `didChange` of any buffer wait until the analysis ends, and the
server answers nothing in that time. So no base is made under a snapshot, and
no request takes one. The language server copies what a request needs on its
main thread (the text of the document from its document store, the
configuration, the generation and schema revision, and the open buffers for an
include in a root context), and the daemon makes a base from these with the
pipeline's own run index (`LintPipeline::navigation_model`), as the inlay
hints do. A base is therefore not the salsa memo of `navigation_model`: each
open document keeps its own model, and its includes are read from disk, as
diagnostics read them.

This costs memory. Each open document keeps two bases, the newest and the one
before it, which a resolve of an older list reads; each is a model and an
expansion of the whole unit. A review measured about 45 MB of resident memory
for each 40,000-line procedure file (debug build, both bases, on top of the
salsa memo that semantic tokens keep). An include in a root context keeps two
analyses of its whole root. The bases go when the document closes or the
configuration or the schema changes.

A refresh claims its slot with a token, the id of the base it makes. Only the
refresh that holds the slot's token ends the claim, so a refresh that ends
after its document closed and opened again leaves the new claim running.

### Map the cursor into a stale base

The daemon compares the base text with the current text: the length of the
common prefix `p` and of the common suffix `s` (the suffix does not overlap the
prefix). The text between them is the changed region.

- A base offset before `p` stays the same. A base offset in the common suffix
  moves by the difference of the two lengths. A base offset in the changed
  region has no place in the current text.
- The cursor is usually in the changed region. Its place in the base is `p`:
  the scope that holds byte `p` of the base holds the cursor.
- A symbol whose declaration is in the changed region of the base is dropped,
  because the current text may no longer declare it. A declaration that the
  current text adds in the changed region is not in the base. So a stale base
  always gives `isIncomplete: true`.
- When the changed region of the base or of the current text holds a token
  that opens or closes a scope (`PROCEDURE`, `FUNCTION`, `METHOD`,
  `CONSTRUCTOR`, `DESTRUCTOR`, `CLASS`, `INTERFACE`, `ENUM`, `END`, `CATCH`,
  `FINALLY`, `ON`, `GET`, `SET`), the scope at `p` may not be the scope of the
  cursor. Then no names of the unit are offered, the statement keywords are
  the ones of the scope kind at `p`, and the list has `isIncomplete: true`.
  Items that do not depend on the scope (tables, programs, files, types)
  stay.

The physical offset then goes to the expanded text of the base through the
expansion (`ExpandedFile::expanded_offsets`, below).

### Physical and expanded offsets

The model counts bytes in the expanded text. `ExpandedFile::expanded_offset`
gives one place for a physical byte. An include that the unit reads twice has
two places, so the engine needs all of them:
`ExpandedFile::expanded_offsets(file, real) -> Vec<u32>` gives every place of a
byte of one file id, and each expansion of an include has its own file id, so
the engine asks for each id of the document (`Navigation::file_ids`). A
physical byte with no place, or one in the text of an `&IF` branch that the
preprocessor did not take (`ExpandedFile::skipped_text`), gives `null`: the
analysed text has no code there.

### The scope at the cursor

The declare pass records the span of each scope (`Scope::span`): the span of
its owner statement, which covers the body and the `END` of a block. The file
scope covers the whole text. A block that the parser closed at the end of the
text without `END` covers up to the end of the text: the parser marks it
(`Program::unclosed_blocks`, for each block kind whose `END` the end of the
text replaced), so that a routine the person is still writing holds the
cursor. The compiler accepts such a block with no error when no other `END`
(apart from the `END` of a `CASE`) is in the text, and the parser then records
no error; with another `END` in the text it records the missing `END`. Both
spans end at `u32::MAX`, so the scope tree needs no text length.
The scope at an offset (`ScopeTree::innermost_at`) is the innermost scope whose
span holds it; completion then steps out of the implicit scope of a
`DEFINE TEMP-TABLE` or a frame.

### A parse error before the cursor

`NavigationModel::recovered` is the first place where the parser recovered.
When it is before the start of the statement window (mapped into the base),
names declared after it can be lost or in the wrong scope. Then the list gets
`isIncomplete: true`. An error in the window or after it does not change the
names that are visible at the cursor, because a name must be declared before
its use.

### Includes

- **An include with a selected root context.** The base is the analysis of
  the root, with the open buffers over the disk, as go to definition makes it
  (`with_navigation`). It is not memoized by salsa, so the daemon keeps it in
  `Bases` under the key of the include and the root, and refreshes it as above.
  When the text of the root, or of another open include the base read,
  changed, the request preprocesses the root again (no analysis) to see that it
  still reads the include, answers from the old base with `isIncomplete: true`,
  and starts a refresh. A base of the same include in another root context is
  dropped when a base is made for the selected one.
  The cursor maps to each place where the root expands the include. When there
  are several, the names are the names visible at every place (same name and
  same kind), so each name is valid in each expansion. When the root no longer
  expands the include, the answer is `null`.
- **An include in fragment mode.** The base is the analysis of the include
  alone (`SourceContext::IncludeFragment`). The names of the includer are not
  known, so every list gets `isIncomplete: true`.
- **A window that reaches the start of the include.** When the window holds
  tokens and reaches the start of the include, the statement may have begun in
  the includer. In a root context, the window goes on into the root only when
  the expanded text before the include ends a statement; if not, the answer is
  `null`. In fragment mode the answer is `null`. An empty window at the start
  of an include is a statement start in both modes.
- **A window that starts after an include reference.** The reference is a
  possible statement boundary. With whitespace and comments skipped, the
  window starts after it only when the expanded text before the window has no
  code, or its last code byte is `.` or `:`. An include that expands to a
  statement fragment (`FIND `, `ASSIGN x = `) gives `null`, and so does an
  inline include in a statement (`FIND {partial.i} `) whose expansion does not
  end one. The check reads the expanded text of the base, so a request after
  an include always needs a base.

### What is cached

| Data | Kept | Ends |
| --- | --- | --- |
| The newest base of each open document and include context | `oxabl_daemon::completion::Bases` | Document closed, configuration or schema changed, include context changed. A watched change of an include it read makes it stale (see "Fresh, stale and cold") |
| What the requests of a base learned about other classes (`ClassMemo`: the descriptor and the members of each class the walk of a surface read, also a miss) | The `classes` of each `Base` | Any watched file created, changed or deleted, or a change of the configuration or schema (the base keeps no answer of an older epoch). An edit of a class in an open buffer is not read until it is saved and the client sends `workspace/didChangeWatchedFiles`: this needs the file watchers that the server registers, so a client that does not register them shows the old class until the base is replaced (an edit of the document) |
| The class listing of the include paths | One for each include path entry, in `ClassListings` of `oxabl_daemon::completion::Bases` | A watched `.cls` file or folder created or deleted under the entry drops it, so does a folder above the entry, and so does an `.r` file that a client reports (the listing depends on r-code, see above; the server does not ask for r-code events). A `.cls` file changed under it is read alone and patched into the list. More than 16 such reads for one event make the list stale: the old list is served as incomplete until a new walk ends. A change of `oxabl.toml` or of the include paths drops every entry. After 60 seconds for an entry outside the watched folders (or when the client watches no files), for an entry whose walk was not whole, and for an entry whose walk saw r-code (no event covers it); after 10 minutes for the others, as a backstop for an event that never came. At most 64 entries are kept (the one used longest ago goes first) and at most one walk of an entry runs |
| The bases that resolve may read | The two newest bases of each document, by base id | When a newer base replaces them |
| The directory listings of `RUN` and `{` | `ListingCache` in `oxabl_pipeline::completion` (one per session, in `oxabl_daemon::completion::Bases`), at most 256 directories, the oldest goes first | A watched file created, changed or deleted in the directory (`workspace/didChangeWatchedFiles`), a change of the configuration or schema, or 3 seconds. A listing found older than that is freed and read again, never used |
| Keyword tables and snippets | Static data | Never |

## Find the context

### Word and window

A base keeps the tokens of its text (`oxabl_daemon::completion::Base`: lexed
once, in the refresh that makes the base). A request takes its tokens from
them (`oxabl_pipeline::completion::tokens`):

- The text is the base's text: the request lexes nothing.
- The text is newer: the request keeps the tokens of the base that end before
  the line above the first changed byte, and lexes from there
  (`Lexer::starting_at`) up to the end of the changed bytes, the end of the
  word and the two tokens after it. The lexer reads past the end of a token
  only on its own line (and one line more after a `~` at a line end), so
  these tokens are the ones a full lex gives. A `&SCOPED-DEFINE` or
  `&GLOBAL-DEFINE` that no `PreprocEnd` has closed moves the start back to it,
  because a new lexer does not know its mode.
- No base: the request lexes the whole text (`oxabl_lexer::tokenize`). The
  first request of a document does this once, to ask whether it needs a base.

The tokens of a request are always the first tokens of a full lex of the
text, so comments and strings are right. `completion_tokens` (a test of
`oxabl_pipeline`) compares the answers with the tokens of the base and with a
full lex, and counts the bytes that a request lexes; the unit test of
`tokens.rs` tries an edit of many kinds at each byte of texts that depend on
their context.

- The three `{` contexts (below) are checked first, also inside a string,
  because the preprocessor expands `{1}`, `{*}`, `{&name}` and `{file}` in strings. Then a
  cursor inside a `Comment` or `StringLiteral` token gives `null`.
- A `.` right before the cursor (or before the word) that is joined to a name
  on its left (an identifier, or a keyword that is not reserved) is a
  qualifier: the person is typing `Customer.` and a field. Any other `.`
  before whitespace, a comment or the end of the text ends a statement.
- A cursor right after a `.` that ends a statement, or right after a `:` that
  follows a keyword (`DO:`, `REPEAT:`, `ELSE DO:`), with no space between,
  gives `null`: the person ended a statement and did not ask for the next
  one. A `:` joined to a name goes to the "Members" row.
- The word is the identifier-like text that ends at the cursor: letters,
  digits, `-`, `_`, `#`, `$`, `%`. In a path context (`RUN`, `{`) it also
  holds `/`, `\` and `.`. The replace range is the word. When the client
  supports `insertReplaceSupport`, the replace range runs to the end of the
  word after the cursor and the insert range ends at the cursor.
- The window starts after the nearest statement end before the word:
  - a `.` that ends a statement (a `Period` token that is not joined to a name
    on its left and right, as in `Customer.Name`),
  - a `:` that ends a block header: a `Colon` token that is followed by
    whitespace, a comment or the end of the text and is not right before the
    cursor (`DO:`, `FOR EACH Customer:`, `PROCEDURE p:`). A member access has
    no space after its `:`,
  - `THEN`, `ELSE` and `OTHERWISE`, which start a nested statement,
  - a preprocessor directive line (`&IF ... &THEN`, `&ELSE`, `&ENDIF`,
    `&GLOBAL-DEFINE`, ...),
  - an include reference (`{file.i}`) when its expansion ends a statement
    (see "Includes"),
  - the start of the text.
- A window that holds a macro or argument reference (`{&name}`, `{1}`) gives
  `null`: oxabl cannot read the statement as the compiler sees it. An include
  reference (`{file.i}`) ends the window: it is a statement boundary only when
  the expanded text before the window ends a statement (see "Includes").

A `:` joined to a name on its left (`FOR EACH Customer:`) can be a block colon
or a member access. The finder does not decide from the text. The collector
decides from what the name resolves to (see "Members").

### The contexts

The finder first looks at the text before the cursor for an unclosed `{`
(the three `{` rows), because an include reference is not a statement. Then
it reads the window from its end. The first row that matches wins.

| Cursor after (window ends with) | Context | When oxabl cannot find it |
| --- | --- | --- |
| `{&` | Preprocessor names | Always found |
| `{` followed by digits, in an include | Include arguments | `null` outside an include |
| An unclosed `{` (the text after it has no `}` before the cursor) | Include files | Always found |
| A receiver joined to `:` (`obj:`, `obj:Get():`, `THIS-OBJECT:`, `SUPER:`, `Cls:`, `NEW Cls():`, `CAST(x, Cls):`) | Members | `null` |
| `FIND [FIRST\|LAST\|NEXT\|PREV\|CURRENT]`, `FOR [EACH\|FIRST\|LAST]`, `, EACH`/`, FIRST`/`, LAST` in a `FOR` or `OPEN QUERY` header, `PRESELECT EACH`, `DO FOR`, `REPEAT FOR`, `DEFINE ... BUFFER b FOR [TEMP-TABLE]`, `CREATE`, `DELETE`, `RELEASE`, `VALIDATE`, `BUFFER-COPY`, `BUFFER-COPY a TO`, `BUFFER-COMPARE`, `CAN-FIND([FIRST\|LAST]`, `AVAILABLE`/`AVAIL`, `OF`, `LIKE` | Records | Always found |
| A name joined to `.` (`Customer.`, `b.`, `ttLine.`, `shop.`, `shop.Customer.`) in an expression position | Qualified name: fields of a record, or tables of a database. Right after a record keyword of the row above (except `LIKE`), only a database name qualifies: `FIND FIRST shop.` gives the tables of `shop`, and `RELEASE Customer.` ends a statement | `null` |
| `WHERE`, or a `WHERE` before the cursor in the same `FOR`, `FIND`, `CAN-FIND`, `OPEN QUERY` or `PRESELECT` with an operator or `AND`/`OR`/`NOT`/`(` at the end of the window | Fields of the records of the statement, then values; right after `WHERE` also the join conditions (see "Joins") | Values only |
| The name of the record of a record phrase, with no option after it: `FIND [FIRST\|LAST\|NEXT\|PREV\|CURRENT] t`, `FOR EACH t`, `, EACH t`/`, FIRST t`/`, LAST t` in a `FOR` or `OPEN QUERY` header, `PRESELECT EACH t`, `CAN-FIND([FIRST\|LAST] t`, with a database qualifier when it has one | Record options: the `OF` joins (see "Joins") | `null` |
| A complete operand (a name, a literal, `?`, `)`) or a phrase option (a lock, `NO-WAIT`, `NO-ERROR`, `NO-PREFETCH`) at the end of the window, after a `WHERE` of a record phrase of `FIND`, `FOR`, `CAN-FIND`, `OPEN QUERY` or `PRESELECT` whose parentheses are closed | Record phrase options: `AND` and `OR` while the condition is open, `NO-LOCK`, `SHARE-LOCK` and `EXCLUSIVE-LOCK` when the phrase has no lock, `NO-WAIT`, `USE-INDEX`, `NO-PREFETCH` and `OF` when not yet written, `OUTER-JOIN` for a record after the first of `OPEN QUERY` only (the compiler refuses it in `FOR`), `NO-ERROR` for `FIND`, `BY` for `FOR`, `OPEN QUERY` and `PRESELECT`, `BREAK BY` and the block options of `FOR`, `INDEXED-REPOSITION` and `MAX-ROWS` for `OPEN QUERY`. No fields. The phrase is the text after the last `,` before its `WHERE`. After `BY` or `USE-INDEX` there is no list | `null` |
| `RUN` (also `RUN ... ` while the target is still being typed) | Programs and internal procedures | Always found |
| `NEW`, `AS`, `AS CLASS`, `RETURNS`, `INHERITS`, `IMPLEMENTS` and a `,` after it, `CAST(x,`, `TYPE-OF(x,`, `USING`, `CATCH e AS`, the return type of a `METHOD` header | Types | Always found |
| `DEFINE` and its modifiers (`NEW`, `GLOBAL`, `SHARED`, `PRIVATE`, `PROTECTED`, `PUBLIC`, `PACKAGE-PRIVATE`, `PACKAGE-PROTECTED`, `STATIC`, `ABSTRACT`, `OVERRIDE`, `SERIALIZABLE`, `NON-SERIALIZABLE`, `INPUT`, `OUTPUT`, `INPUT-OUTPUT`, `RETURN`) | Keywords after `DEFINE` | Always found |
| Nothing (the word is the first token of the window) | Statement start | Always found |
| `=`, an operator, `(`, `,` in a call, `IF`, `RETURN`, `WHEN`, `THEN` of an expression, `AND`, `OR`, `NOT` | Values (an expression) | Always found |
| The start of an item of `MESSAGE`, `DISPLAY`, `PUT`, `EXPORT`, `UPDATE`, `SET`, `ENABLE`, `ASSIGN` or `FORM`: the keyword alone (also after `STREAM name` and `UNFORMATTED`), or then only operands, operators and calls, with a complete operand last and no open `(` | Values (an expression). A phrase word in the window (`VIEW-AS`, `WITH`, `FORMAT`, `SKIP`, ...) ends the list: the tails of these statements give `null` as before | `null` |
| Anything else | None | `null` |

Keywords are compared by `Kind`, so `DEF VAR`, `defi buf` and `FIND FIRST`
in any case and any legal abbreviation match. The finder never compares
keyword text.

## The collectors

Each collector says what it gives, where it reads it, and what makes its list
incomplete or `null`.

### Statement start

Statement keywords that are valid in the scope at the cursor, and the names
that can start a statement.

| Scope kind at the cursor | Statement keywords |
| --- | --- |
| File scope of a procedure file (`.p`, `.w`, `.i` root) | Every statement of the keyword documentation index (`keyword_docs.rs`, entries of kind `Statement`), by its first word, except the class-only ones (`CLASS`, `INTERFACE`, `ENUM`, `METHOD`, `CONSTRUCTOR`, `DESTRUCTOR`) and `END`, which closes no block there |
| File scope of a class file before the `CLASS`, `INTERFACE` or `ENUM` statement | `USING`, `CLASS`, `INTERFACE`, `ENUM`, `BLOCK-LEVEL`, `ROUTINE-LEVEL` |
| Class body | `DEFINE`, `METHOD`, `CONSTRUCTOR`, `DESTRUCTOR`, `ON`, `END` |
| Interface body | `DEFINE`, `METHOD`, `END` |
| Enum body | `DEFINE`, `END` |
| A routine body (procedure, function, method, constructor, destructor, property accessor, trigger, `DO`, `FOR`, `REPEAT`, `CATCH`, `FINALLY`) | As the file scope of a procedure file, without `PROCEDURE`, `FUNCTION`, `USING`, `BLOCK-LEVEL` and `ROUTINE-LEVEL` |
| The statement after `THEN`, `ELSE` or `OTHERWISE` at the file scope of a procedure file | As a routine body: it is the branch of another statement |

The names at a statement start are the values that a statement can begin with
(an assignment target, a method call, a record for `Customer.Name = ...`):
variables, parameters, properties, buffers, temp-tables and tables, and
`THIS-OBJECT` and `SUPER` in a class. They come from the "Values" collector.

`WHEN` and `OTHERWISE` are not offered: the base does not say that a `CASE`
block holds the cursor, and a keyword that is not valid there is a wrong item.

Server snippets (see "Snippets") are offered at a statement start in the scope
kinds where their body is valid.

### Keywords after `DEFINE`

The second words of the `DEFINE ...` entries of the keyword documentation
index (for example `VARIABLE`, `BUFFER`, `TEMP-TABLE`, `PARAMETER`,
`DATASET`, `QUERY`, `STREAM`, `FRAME`, `BROWSE`, `BUTTON`, `EVENT`,
`PROPERTY`, `DATA-SOURCE`, `IMAGE`, `MENU`, `SUB-MENU`, `RECTANGLE`,
`WORK-TABLE`), and the modifiers that may still come, in their legal order
(`NEW` only first, `GLOBAL` only after `NEW`, an access modifier only in a
class body, `INPUT` and `OUTPUT` only for `PARAMETER`). The scope kind
filters the second words: `ENUM` only in an enum body; `PROPERTY` only in a
class or interface body; `PARAMETER` only in a procedure, a trigger or the
file scope of a procedure file. A block counts as the routine that holds it.
In a method, constructor, destructor or property accessor no modifier is
offered (a class has no shared variable, and a method has no `DEFINE
PARAMETER`). In a user-defined function `NEW` and `SHARED` are offered, and
`INPUT`, `OUTPUT`, `RETURN` and `PARAMETER` are not.

### Values

The names that are valid in an expression at the cursor:

- Every symbol of the `Values` namespace in the scope at the cursor and its
  ancestors (variables, parameters, properties, class data members), and the
  buffers, temp-tables and default buffers of tables (as records, for
  `Customer.`).
- A name declared in the same routine is valid only when its declaration ends
  before the cursor: ABL needs a definition before its use. Class members,
  internal procedures, and functions declared before the cursor or with a
  `FORWARD` before the cursor, are valid everywhere in their scope. The symbol
  table merges a `FORWARD` with the definition, so for a function the engine
  also looks for a `FUNCTION <name>` statement before the window in the
  current text (only the document's own text: a `FORWARD` in the root before
  an include is not seen, and the function is then missing).
- A name the cursor cannot see (declared after it, or in the text a stale base
  changed) does not hide a name of an outer scope that it can see.
- In a static method, a static property accessor or a static constructor, only
  the static members of the class are offered.
- In a class body: the members that the class inherits, from the class source
  (`class_surface` with role `ThisObject`, and with role `TypeName` for the
  static ones; a static routine reads only the second). They come after the
  names of every scope, and a name that the body declares hides the inherited
  one. The built-in members it inherits are in the list (see "The class source").
- Built-in functions (the `Function` entries of the keyword documentation
  index, which name each function once by its full name, with the title as the
  detail) and user functions, and `THIS-OBJECT`, `SUPER` (when the class names
  a parent) and `NEW` where they are valid.
- A name keeps the spelling of its declaration: the label is the text of its
  name in the analysed text, not the folded name of the symbol table. A word
  that is a statement and a name in scope (`THIS-OBJECT` at a statement start)
  is one item, the statement.
- The label and kind identify a name. With several places of the cursor (an
  include that the root reads twice), a name is offered only when each place
  has a name with the same label (without case) and kind.
- Synthesized symbols (schema fields, inherited members that the resolve pass
  made at a use) are never taken from the symbol table: they are not
  declarations, and their name span is a use site.

`isIncomplete: true` when the class of the scope has an incomplete surface,
in fragment mode, and with a stale base.

### Records

Buffers, temp-tables and tables, as the row of the statement allows:

| After | Items |
| --- | --- |
| `DEFINE BUFFER b FOR` | Tables and temp-tables (not buffers) |
| `DEFINE BUFFER b FOR TEMP-TABLE` | Temp-tables only |
| `FIND`, `FOR EACH`, `CREATE`, `DELETE`, `RELEASE`, `AVAILABLE`, `CAN-FIND`, `BUFFER-COPY`, `OF`, ... | Buffers, temp-tables and tables (a table is its default buffer) |
| `LIKE` | Tables, temp-tables and buffers, for `LIKE t.field`; after `LIKE t.` the field context |

- Buffers and temp-tables come from the `Buffers` namespace of the scope at
  the cursor and its ancestors, with the rule of "Values" for declarations
  before the cursor. A class body adds the inherited buffers and temp-tables
  of the class source.
- Tables come from the loaded schema (`Schema::tables`). A table of the
  OpenEdge metaschema (`_file`, `_field`, ...) is offered only when the word
  starts with `_`.
- No schema configured or loaded: only buffers and temp-tables, with
  `isIncomplete: true`.
- With two or more database names (see "Database-qualified names"), the
  names come too (kind `Module`, detail `database`), for `db.`.

### Joins

Two places offer a join, from the relations between the tables of the schema (`docs/design/schema-usage.md`, "Relations"). `CompletionRequest::relations` carries them; a request that is at neither place never reads them (`needs`, which also says whether the request wants a base).

- Right after `WHERE` (the word is the first thing after the keyword, also a word typed there): one item for each relation between the record of the phrase `T` and another record `R`, where `R` is another record of the statement or a buffer that the cursor reaches. The label is the condition, with the names the file writes (`ordhead.CustNum = customer.CustNum AND ...`). The detail is `relation 85%: 1 OF, 3 joins, name match` (`confirmed relation 100%` for a confirmed one). The items sort before the names of the place, the most confident first, at most 10. A rejected relation, or one with confidence 0, is never offered. Their kind is `Snippet` and they insert plain text.
- Right after the record name, before any option (the `RecordOptions` context): one `OF R` item for each record `R` that the compiler's own rule joins with `T` (`oxabl_schema::of_join_fields`: one unique key whose fields the other table has, and not two candidates). The detail is `join on CustNum`, and the relation's detail when one is known; the order is the relation's confidence. An `OF` that a rejected relation of the same fields names is hidden. With no item the answer is `null`, as it was before.

The daemon gives the request the relations of the last workspace pass when a background job has made them, and else the relations that name matches give, kept for one schema revision and one state of `oxabl-relations.toml`. A request at a join place asks the session to keep usage (`Session::want_usage`) for the next pass, and never waits for a pass and never starts one. It never builds the usage index or the relations of a pass, and it never waits for a lock that a build holds: one job for each pass that kept usage (`oxabl_daemon::usage::after_pass`, started when the pass is stored, or by a request that finds the relations missing or outdated) builds the index and then the relations on a thread of its own. A job checks, before each step, that its pass is still the stored one and that no edit has moved the session, so a newer pass or an edit ends it; the newer pass gets its own job. While the relations of a pass are not built, a request uses the name matches (and, after a change of `oxabl-relations.toml`, the previous relations of the pass) and the answer with the evidence of the pass comes with a later request. The slots make a build outside their lock and then keep it, so a reader of a slot never waits for `Relations::infer`. The name-match relations are made once for each schema revision, on the completion thread of the first request.

### Qualified names and fields

For `q.` (and `q.word`) the collector looks at `q` in this order:

1. A buffer, temp-table or default buffer of a table in the scope at the
   cursor: the fields of its table.
2. A database logical name (see "Database-qualified names"): the tables of
   that database.
3. `db.t` with a database `db` and its table `t`: the fields of `t`.
4. Else `null`. When `q` is both a record and a database, the answer is `null`.

A name that is not a name (`1.`, a number) is no qualifier: the `.` ends a
statement. Right after a record keyword, only step 2 applies. That case reads
the schema only, so it needs no base, and a `.` typed there starts no
analysis.

Fields:

- A schema table: every field of the `.df` table, with its type and format in
  the detail (see "Items").
- A temp-table: the fields its `LIKE` clause gives, then its own fields from
  its `TempTable` scope, in the order of `EffectiveTable::declare`. A `LIKE`
  of a schema table gives the schema fields, with format; a `LIKE` of a
  temp-table follows that temp-table (at most 8 levels). A `LIKE` source that
  oxabl does not know (the declaration has a `LIKE` before its first `FIELD`,
  and the analysis resolved none) gives the own fields and
  `isIncomplete: true`.
- A buffer: the fields of its table or temp-table.
- In a `WHERE`, the fields of the records the statement names (the record
  after `FIND ...`, each record after `EACH`, `FIRST` or `LAST` of a `FOR`,
  `PRESELECT` or `OPEN QUERY` header, and after `CAN-FIND(`, with a database
  qualifier when it has one) come first. The values follow. A field is
  inserted without a qualifier only when no other record that the cursor can
  reach has a field of that name: the other records of the statement, and the
  buffers bound in the scope at the cursor and its ancestors. Else the
  compiler finds the bare name ambiguous, so the field is inserted with its
  record (`Order.CustNum`), once for each record of the statement that has
  it. A record whose fields are not all known (an unknown table, a `LIKE`
  that does not resolve) can have any name, so with one in reach every field
  is qualified. A record name that does not resolve adds
  `isIncomplete: true`. On the right of a comparison (`Customer.CustNum >`,
  or `CustNum =` for a field of a record of the statement), the type of that
  field is the expected type of "Match, rank and limit".

### Members

After `receiver:`, the members of the class of the receiver.

**Receiver typing.** The receiver is read from the tokens of the current
text, not from the base, because the statement is not complete. The engine
types these forms and no others:

| Receiver | Class and role |
| --- | --- |
| A name in the scope at the cursor whose declared type is a class (variable, parameter, property, data member) | Its class, role `Instance` |
| `THIS-OBJECT` in a class body | The class of the file, role `ThisObject` |
| `SUPER` in a class body with `INHERITS` | The parent class, role `Super` |
| A type name (`app.Util`, or a simple name that the `USING` imports of the file give) | That class, role `TypeName` (static members only) |
| `NEW Cls(...)` | `Cls`, role `Instance` |
| `CAST(expr, Cls)` | `Cls`, role `Instance` |
| `link:Name` or `link:Name(...)` after one of the above | The type of the member, when it is a class. A method name whose candidates do not all return the same class gives no type. |

A system handle (`SESSION:`), a `HANDLE`, a static object (`BUFFER b:`) and a
value or type name of a documented built-in class get the attributes and
methods of `handle-completion.md`. Any other receiver gives `null`: an event
(`obj:Done:`), a parenthesized expression, an array element, a name that does
not resolve, and a name declared in the changed region of a stale base. A
name whose type is a buffer or table (`FOR EACH Customer:`) is a block colon,
so the answer is `null` too. So is a frame, browse or stream name in the header
of a `DO`, `REPEAT` or `FOR` block (`DO WITH FRAME f:`).

**The surface.** The members come from `class_surface` (below) with the role
of the receiver. Role, access and static rules are the ones of
`class-members.md`: `TypeName` reaches only `STATIC` members; `Instance`,
`ThisObject` and `Super` reach only instance members; outside the class, only
`PUBLIC` members; `Super` reaches only what the class inherits. An enum type
name gives its members as static properties.

- One item for each member name. A method with several overloads is one
  item; its detail gives the first overload (`METHOD [STATIC] <return type or
  VOID> (<modes and types of the parameters>)`) and ` (+N overloads)`. A
  parameter has its mode and its type, with no name: the index keeps no
  parameter name, and resolve shows the declarations with their names.
  An override is one declaration with the method it overrides, also when it
  spells a parameter type another way (`Object` under `USING Progress.Lang.*`
  and `Progress.Lang.Object`): the walk compares the class names that the
  imports of each declaring file give. A name that does not resolve keeps both
  declarations.
- `isIncomplete: true` when the surface is not complete: an ancestor that was
  not read, a level whose member list is not whole (`members_complete =
  false`), a built-in ancestor that the catalog does not hold whole
  (`TypeView::is_complete()`), a cycle in the inheritance, and a built-in method
  that a method of the workspace may hide with a parameter list that oxabl
  cannot compare. The members of `Progress.Lang.Object` come from the catalog, so
  they never make a list incomplete.
- A receiver whose class oxabl can type always gives a list, also an empty
  one. Every member of the surface is in the list whatever the word after the
  colon: the client filters them, and the items that match the word come
  first. This differs from the other contexts, which keep only the items that
  match. The reason is that a member list is short, and the client filters it
  as the person types.
- A name that the context finder reads as a receiver can be a keyword that is
  part of a dotted name or follows a `:` (`app.Color:`, `oUtil:Message:`). A
  keyword alone (`DO:`, `ELSE:`) is a block colon and gives `null`.
- `THIS-OBJECT:` and `SUPER:` in a static method, a static property accessor
  or a static constructor give `null`: the compiler refuses them there.
- The type name of a parent of the workspace, written in a subclass, also gives
  the `PROTECTED` static members (not that of a built-in parent: see "Out of scope"). An inherited `PACKAGE-PROTECTED` member is never offered: the
  index does not model packages, and the list is incomplete, so an omission is
  safe and a wrong member is not.
- The walk of the supertypes reads at most `MAX_SUPERTYPES` (64) distinct
  classes. It reads each class once, so a class that many types name costs one
  read. A hierarchy with more classes, and an inheritance cycle, give an
  incomplete list.
- A receiver reaches the private members of its class only when the cursor is
  in the body of that class: a value of the class of the file (`oOther:`) and
  its type name give them, as the compiler does.
- A member of a class of the analysed file keeps the spelling of its
  declaration in the analysed text. A member of a class of the workspace has
  the spelling of its declaring file.

### The class source

Member completion asks one interface for the members of a class, whatever its
origin: a class of the analysed file, a class of the workspace or a built-in
class. `class_surface` is the one API. A built-in class is not a `ClassSource`:
the walk reads the shipped catalog (`oxabl_semantic::builtin::Catalog`) where a
supertype name means a built-in type.

```rust
/// Classes and their own members, by qualified name: the workspace index.
pub trait ClassSource {
    /// The class or interface `name`.
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>>;
    /// The members `name` declares itself, in declaration order.
    fn class_members(&self, name: &IndexName) -> IndexAnswer<Arc<[MemberDescriptor]>>;
    /// The classes, interfaces and enums whose qualified name starts with
    /// `package` (for example `"app.models."`, or `""` for the root), for type
    /// completion. `complete` is false when the source cannot list them all.
    fn classes_in(&self, package: &str) -> ClassList;
    /// Whether a miss of `class` is a fact: the source looked for the class on
    /// the paths where it can be. Defaults to `true`.
    fn searches_paths(&self) -> bool { true }
}

/// The members `reach` gives for `class`, own and inherited, nearest first.
/// `inside` says that the cursor is in the body of `class` (a class of the
/// analysed file): its private members are then reachable through an instance
/// or the type name. `ThisObject` and `Super` are inside by their nature.
pub fn class_surface(
    semantic: &Semantic,
    source: &dyn ClassSource,
    class: ClassRef,
    reach: MemberReach,
    inside: bool,
) -> ClassSurface;

pub enum ClassRef {
    /// A class declared in the analysed file.
    Local(SymbolId),
    /// A class by qualified name, from a class source.
    Named(IndexName),
    /// A built-in type of the shipped catalog. The receiver of a built-in
    /// value or type name is read from outside: `PUBLIC` members only.
    Builtin(BuiltinTypeId),
}

/// Named `MemberReach`, because `coercion::Reach` is the name of the class
/// lattice's reach.
pub enum MemberReach { Instance, TypeName, ParentTypeName, ThisObject, Super }

pub struct ClassSurface {
    pub members: Vec<SurfaceMember>,
    /// False when a member can be missing: see "Members".
    pub complete: bool,
}

pub struct SurfaceMember {
    /// As the declaration or the documentation writes it.
    pub name: String,
    pub kind: SymbolKind,
    pub access: AccessModifier,
    pub is_static: bool,
    /// The nearest class that declares it, qualified.
    pub declared_in: String,
    /// One entry per overload for a method of the workspace, one entry for any
    /// other member. Empty for a member of the built-in catalog.
    pub signatures: Vec<MemberSignature>,
    /// The rows of the built-in catalog that the member has (the overloads that
    /// the built-in levels add, or the one row of a built-in member).
    pub builtin_rows: u16,
    /// Whether the declaring class is an enum: a static property is then an
    /// enum member.
    pub declared_in_enum: bool,
    /// Where the documentation of `completionItem/resolve` comes from.
    pub origin: MemberOrigin,
}

pub struct MemberSignature {
    pub ty: MemberType,
    pub params: Option<Arc<[MemberParam]>>,
    /// The class `ty` names, when the analysis resolved it (a member of a
    /// class of the analysed file).
    pub class: Option<ClassRef>,
}

pub enum MemberOrigin {
    /// A class of the analysed file; the anchor of the overload set.
    Local(SymbolId),
    /// A class file of the workspace and the imports its types are written
    /// under. The id of the file is valid in one run of the index only, so
    /// nothing keeps it.
    Workspace { file: IndexedFileId, imports: Arc<ImportContext> },
    /// A row of the built-in catalog: the nearest row of the name. The member
    /// has no `MemberSignature`: the row gives the types and the parameters,
    /// its documentation is the one of the row, and `builtin_rows` counts the
    /// rows of the name.
    Builtin(BuiltinMemberId),
}

/// The class a property or a called method evaluates to, for a chain; `None`
/// when its declarations do not all name one class oxabl knows.
pub fn member_class(source: &dyn ClassSource, member: &SurfaceMember, call: bool)
    -> Option<ClassRef>;
```

`WorkspaceIndex` already answers `class` and `class_members`.
`WorkspaceClasses` is the `ClassSource` over it; its `classes_in` answers an
empty, incomplete list, and its `searches_paths` is the `searches_any_path` of
the index. Type completion does not read it (see "Types", "As built"). The
type hierarchy's own trait, which reads the class files of a workspace, is
`oxabl_index::hierarchy::ClassFiles`, so the two names differ.

`class_surface` walks `INHERITS` and `IMPLEMENTS` with `lookup_supertype_with`
(the one reading of a supertype name that the resolve pass, `inherited.rs`
and this walk share: the compiler order of a type name, and a built-in type
only when the answer is sure) and the imports of each declaring file, with a
visited set, and applies the access rules of `class-members.md`. It does not
change the resolve pass.

**Built-in levels.** A supertype name that means a built-in type ends the walk
at that type (`SupertypeLookup::Builtin`). After the levels of the workspace the
surface reads, with no list of members made first:

- the flattened surface of each built-in type that the walk reached
  (`Catalog::surface`, nearest first; it holds the members of the supertypes of
  the type, with each override hidden) and, for a `ClassRef::Builtin`, the
  flattened surface of the type itself;
- the shared tails, only for a name that no level gave (the resolve pass reads a
  tail on a miss only): the implicit methods of an enum for an `ENUM` of the
  workspace and for a built-in enum, those of a flags enum, and the members of
  `Progress.Lang.Object`, which every class and interface has.

A method of a built-in level with the name of a method of the workspace is an
overload, unless it has the parameter types of that method (it is the method that
one overrides): the parameters are compared as the resolve pass compares them
(`workspace_vs_builtin`), and a list that oxabl cannot compare leaves the
surface incomplete. The access rule is the one of the levels of the workspace
(`PROTECTED` members in a subclass: `THIS-OBJECT`, `SUPER` and the names of the
body). A member of the catalog has a `MemberOrigin::Builtin` and no
`MemberSignature`; the completion item reads the row (`write_type` and
`params()`), and its documentation is `member:<row>` of `reference_documentation`.
A built-in receiver (a value or a type name of a built-in class, read by
`handles.rs`) has the role `Instance` or `TypeName` with `inside` false, as the
resolve pass reads it: it lists the `PUBLIC` members, and an event is not in a
value reference. The surface is complete when every built-in type that it
reads is (`TypeView::is_complete()`).

A test compares, for every reflected class of the shipped catalog and for each
role (`Instance`, `TypeName`, `ThisObject`, `Super` and the type name of a
parent in a subclass), the names of `class_surface` with the names that the
resolve pass finds (`surface_builtin_tests.rs`).

Signature help (#438) reads the same surface for the parameters.

### Types

Classes, interfaces and enums, and data types where the position allows them.

| After | Items |
| --- | --- |
| `AS` in `DEFINE VARIABLE`, `PARAMETER`, `PROPERTY`, `FIELD`, a routine parameter, `RETURNS` | Data types (`CHARACTER`, `INTEGER`, `INT64`, `DECIMAL`, `LOGICAL`, `DATE`, `DATETIME`, `DATETIME-TZ`, `HANDLE`, `ROWID`, `RECID`, `LONGCHAR`, `MEMPTR`, `RAW`, `COM-HANDLE`; `BLOB` and `CLOB` only for `FIELD`) and all types |
| The return type of a `METHOD` header | Data types, `VOID`, and all types |
| `AS CLASS`, `CAST(x,`, `TYPE-OF(x,` | All types |
| `CATCH e AS` | Classes and interfaces (`Progress.Lang.Error` is an interface); no enums |
| `NEW` | Classes that are not abstract (enums and interfaces are not offered). After `IF`, `NOT`, `AND`, `OR`, `WHEN` and `WHERE` it is the record function and offers no type |
| `INHERITS` | Classes that are not `FINAL` |
| `IMPLEMENTS`, and `,` after it | Interfaces |
| `USING` (the first word of a statement) | Packages and types, inserted qualified; `pkg.*` for a package. The `USING` phrase of `FIND` and `BUFFER-COPY` is no type position: a qualified name after it gives fields |

The types come from:

1. The class of the analysed file.
2. Each `USING pkg.Name` of the file, and the types of each `USING pkg.*`
   package (`classes_in("pkg.")`).
3. The types at the root of the include paths (`classes_in("")`).
4. When the word holds a `.`: the packages and types under that prefix.
5. When the word has at least one character and no `.`: each type in any
   package whose simple name matches the word (from the class listing).
   Accepting one adds a `USING` (below).

Packages are items of kind `Module` that insert `pkg.` and ask the client for
a new list (`command: editor.action.triggerSuggest`).

**The class listing.** `ClassListing` in the daemon is the list of `.cls`
files under each include path entry (and each root-relative entry of the
analysed file), made once on a worker thread, with the qualified name, the
path and the kind of each class. The kind and the declared name come from a
scan of the first tokens of the file up to the `CLASS`, `INTERFACE` or `ENUM`
keyword and its name, with `ABSTRACT` and `FINAL`. A file whose declared name is not its
path under the entry (`lib/app/Circle.cls` seen from the entry `.` declares
`app.Circle`, not `lib.app.Circle`) is not listed under that entry, because
the compiler cannot load it by that name. A package is a directory that holds
a listed class at some depth. A file with an include reference or a directive
before the header has no known kind: it is offered in each position, with the
detail `kind not known`. The listing stops after 50,000 class files read (a file that is read and not listed counts) and is then incomplete. A walk reads the whole file and scans only its first 64 KiB for the header, so a long file costs its read and no more lexing; a file that is cut and holds no header there makes the list incomplete, also on each later walk. A directory that holds r-code (`Name.r`) with no source of the same name beside it (`.cls`, `.p`, `.w` or `.v`) makes the list incomplete too, because the compiler loads a class from r-code alone (one pass over the directory listing collects the stems of the sources, so the check costs the size of the directory and no more). While it is
being made, and when it is incomplete, type lists get `isIncomplete: true`.
The same qualified name in two entries counts once (the first entry wins, as
the compiler searches the PROPATH).

The documented built-in classes, interfaces and enums (`OpenEdge.*`, `Ccs.*`
and `Progress.*`, from the catalog of `handle-completion.md`) are one more list,
after the lists of the include paths: a class of the workspace with the same
qualified name hides the built-in one. The package `Progress.Lang` is imported
by every file, so its types keep their simple name and add no `USING`. The
catalog says which classes are final, which are enums and which a `NEW` can
make (`can_new()`: not abstract and with a public constructor), so a `NEW`
offers no abstract built-in class and none with no public constructor. The types of the
catalog of .NET types (`[dotnet] catalog`, `dotnet-catalog.md`) are one more
list, after the built-in classes. A .NET type that the catalog lacks is not
listed, so every type list gets `isIncomplete: true`.

**As built.**

- The collector reads the request's `ClassCatalog` (`oxabl_pipeline::completion`),
  not `ClassSource::classes_in`: a types request reads the text and the
  listing and makes no base (`wants_base` is false), and the listing is made
  for each include path entry of the open file, with no workspace index. The
  daemon's `ClassListings` is the catalog. The built-in classes are appended
  to its answer in the collector, as the last list. `ClassSource::classes_in`
  stays as it was.
- The listing is made for each entry, not for the whole path, because the
  entries of a class file differ (its package root). The first request that
  needs an entry starts its walk on a worker thread and answers with what it
  has. The walk reads each `.cls` file once (`class_header` in
  `oxabl_pipeline::completion`: the first statements, up to the `CLASS`,
  `INTERFACE` or `ENUM` statement). It skips a directory or a file whose name
  holds a `.` or a space, and a name that starts with `.`. The limits are
  50,000 class files, 50,000 directories and 32 levels of packages for each
  entry; a walk that meets one says that its list is incomplete. An entry that
  exists and cannot be listed (a procedure library) is incomplete; a missing
  one is not. A `.cls` file whose header holds no `CLASS`, `INTERFACE` or `ENUM`
  statement is not listed.
- A header with an include reference or a directive before it has no known
  kind: it is listed under the name its path gives, and its item has the
  detail `kind not known`. Such a file cannot be checked against its path, so
  it also appears under an entry above its package root (`lib.app.Odd` for
  `lib/app/Odd.cls` under the entry `.`).
- The word of a type is the whole dotted name, so the replace range starts at
  its first part. A word with no `.` gives: the data types of the position,
  the class of the file, the types the file writes with their simple names (a
  type of the root of the include paths, an explicit `USING`, a type of a
  `USING pkg.*` package), and, once the word has a character, the other types
  by their simple name with the `USING` edit. A package of the root is not an
  item: the word `app` finds `app.Util` by its simple name.
- A word with a `.` gives the types and packages under its part before the
  last `.`. A prefix that holds no package and no type (`CHARACTER.` at the
  end of a statement) gives `null` when the listing is whole, and an empty
  list with `isIncomplete: true` while it is not: `null` would tell the client
  that no list is coming, and it would not ask again.
- `USING` with no `.` gives the first part of each package and the types of
  the root; with a character it also gives each type, qualified. With a `.` it
  gives the packages and the types under the prefix, and `pkg.*` for the
  prefix itself. `pkg.*` is a package item that writes the `*` and asks for no
  new list; the other package items write a `.` and ask for one.
- An `INHERITS` in an `INTERFACE` header (and a `,` after it) gives interfaces:
  an interface inherits interfaces. In a class header it gives classes.
- `RETURNS CLASS` and `AS CLASS` give every type, with no data types.
- No class is offered as the parent of the class of the file, whether the file
  is in the listing or not, and no `FINAL` class is offered after `INHERITS` of a class header.
- The listing of an entry has one walk at a time. An event that arrives during a
  walk makes it walk again when it ends, so a drop never starts a second walk
  of the same entry. The session keeps at most 64 entries (with
  `root_relative_include_paths` each directory of an open file adds some), and an
  entry whose walk runs is never dropped, and neither is an entry that the
  same request asked for; a request that finds no room lists nothing and says
  so. A request that names more than 64 distinct entries lists the first 64
  and no other, and its answer is incomplete with nothing awaiting (it met its
  bounds): it makes no walk for the rest, so it never removes its own entries
  and never waits for a list that cannot be kept.
- A `.cls` file that a client reports as changed (each save, in VS Code) walks
  nothing: the daemon reads that one file as a walk does (the same names,
  limits and exclusions) and puts what it says in the place of what each listing
  above it held of it. A listing is not made stale, so the next answer is whole.
  A file that cannot be read, or is cut before its header, makes the listing
  incomplete, and the listing is walked again after 60 seconds. A walk that runs
  may have read the old file, so it walks again. One event reads at most 16
  files (one for each listing above each file): a larger one, such as a branch
  switch, makes the listings stale, and they are served as incomplete, with the
  old classes, until a new walk ends. A created or deleted path that has a `.cls` or `.r` extension,
  or no extension (it can be a folder, which a client may report alone), drops
  them: those of the entries above the path, and those of the entries under it,
  which a folder takes with it (the server registers no glob for r-code, because a build writes
  thousands of files, but a client that reports every file sends these events;
  a changed `.r` file drops nothing). The server registers the glob
  `**/*.cls` and the other root extensions, which
  match no folder: a client that reports nothing for a folder that goes is covered
  by the 10 minutes of the backstop.
- The `USING` statements, the class of the file and the place of the edit come
  from the tokens of the current text, with `BLOCK-LEVEL` and `ROUTINE-LEVEL`
  statements skipped before or between the `USING` statements, with the lexer continuing past the
  tokens a request has when the cursor is inside the preamble.
  `ItemData::Using` carries the edit through the engine and the answer moves it
  to `additional_edits`; the server writes it as `additionalTextEdits`.
- A package item writes a `.` and has the command `editor.action.triggerSuggest`.

### The `USING` edit

A type that a `USING` does not import yet is inserted with its simple name,
and the item has an `additionalTextEdits` entry that adds
`USING pkg.Name.` (the keyword in the project's case).

- The edit goes after the last `USING` statement at the top of the current
  text. With none, it goes at the start of the line of the first statement,
  after a header comment, and ends with a line break.
- No edit, and the simple name, when a `USING pkg.Name` or a `USING pkg.*`
  of the file already imports the type.
- No edit, and the qualified name, when the simple name would mean another
  type (an import, an explicit `USING` of a type that the listing does not hold, or a root type of that name, or the class of the file), when
  the cursor is in an include file, and when an include reference or a
  preprocessor directive comes before the first statement (oxabl cannot tell
  where a `USING` is valid).
- The edit is made from the current text, not from the base, so a stale base
  cannot place it wrong.

### `RUN`

- Internal procedures of the unit (the `Procedures` namespace of the file
  scope), wherever they are declared. The `RUN` statement at the cursor is not
  complete, so the parser reads a `PROCEDURE` right after it as its target
  and loses that one declaration. So when the first token after the cursor is
  `PROCEDURE name`, that name is an item too. No other `PROCEDURE` of the
  text is read: one in an `&IF` branch that is not compiled is not offered.
- Programs on the include path: the directory part of the word is listed in
  each root-relative entry and each include path entry
  (`FileSystem::list_dir`). Files with an extension of `run_extensions`
  (default `p`, `w`) and `.r` are items of kind `File`, with the path relative
  to the entry; directories are items of kind `Folder` that insert `dir/` and
  ask for a new list. A name that two entries give counts once, with the path
  of the first entry in the detail.
- After `RUN x IN h`, `RUN VALUE(`, `PERSISTENT`, `ON SERVER`: no list. The
  target is already written or computed.
- No include path configured: internal procedures only, with
  `isIncomplete: true`. A directory that cannot be listed adds
  `isIncomplete: true`.
- The word is the whole path (`util/he`), and the replace range is the path.
  Names that start with `.` are not offered.
- The cost is bound. A request lists each directory once, and an include
  path entry that is named twice is read once. The daemon keeps each listing
  for three seconds (`ListingCache` of `oxabl_pipeline::completion`, at most 256
  directories, the oldest dropped first, dropped with the bases), so the requests of the next keys do
  not read the disk again. A file event drops the listing of the directory
  of the file and the listings under it at once, so a created or deleted
  file shows in the next answer. A change that no event reports shows after
  three seconds. Each insert frees the listings that expired, and the oldest listing goes when the cap is reached. The entries are
  filtered by the last part of the word before items are made. At most 1000
  matches of one directory are offered, and they are the best ranked ones
  (the order of the final list, with the name order to break a tie), not the
  first in the alphabet. More make the list incomplete, and the client asks
  again as the word grows.

`list_dir` returns `None` when the file system cannot list (the in-memory
file system of a test can). `None` gives `isIncomplete: true`, never an empty
directory. The one exception is a directory that does not exist: its parent
lists, and holds no entry of that name. That directory is empty, as
`util/` under the entry `lib` when only the entry `.` has it. An entry that
is a file (a procedure library, `lib/app.pl`) cannot be listed, so it makes
the list incomplete.

### Include files, preprocessor names and include arguments

- `{`: the files and directories under each include path entry, by the
  directory part of the word, as for `RUN`. Files with the extension `.i`
  come first; any other file is offered too, because an include can have any
  extension.
- `{&`: the preprocessor names defined at the cursor. The preprocessor records
  each `&GLOBAL-DEFINE`, `&SCOPED-DEFINE` and `&UNDEFINE` it carries out in a
  branch it takes (`PreprocessedFile::defines`) when the run asks for it
  (`Preprocessor::with_define_record`, `ExpandOptions::record_defines`,
  `LintPipeline::with_define_record`; only the bases of completion set it,
  so `check`, `format`, `build` and the lint runs copy no name or value),
  and `ExpandedFile::defines`
  places each in the expanded text, between the text before and after it in
  its file (`PlacedDefine`). A `&SCOPED-DEFINE` holds up to the end of the
  file that writes it; the others hold to the end of the unit. The engine
  replays the directives before the cursor as the preprocessor's table does,
  with a stack for each name: a `&SCOPED-DEFINE` pushes a definition (or
  replaces the one its file made), a `&GLOBAL-DEFINE` sets the global one and
  is ignored over a scoped one, an `&UNDEFINE` removes the newest so that the
  one under it shows again, and a scoped one ends with its file. The names
  are the ones a definition holds at the cursor, with the value as the
  detail. With a stale base, a directive whose name lies in the changed text
  is not replayed; the named arguments the root
  passes to the include (`{x.i &name=value}`, `ExpandedFile::include_arguments`)
  in a root context, unless a directive in the include sets the name again;
  and the names the preprocessor defines itself (`OPSYS`, `WINDOW-SYSTEM`,
  `BATCH-MODE`, `PROCESS-ARCHITECTURE`, `PROVERSION`, `FILE-NAME`,
  `LINE-NUMBER`, `SEQUENCE`). In fragment mode the list has
  `isIncomplete: true`.
- The cursor in a `{...}` reference has no place in the expanded text: the
  expansion replaced the reference. Its place is right after the byte before
  the `{`, or the start of the file's text when the `{` is the first byte.
- Include arguments: in an include with a root context, the items `1` up to
  the number of positional arguments of the reference that includes it (a
  named argument takes a place too, as the compiler numbers them), with
  the argument as the detail; with several references, up to the smallest
  number, and no detail when the references pass different text. `{` alone
  gives these items first and then the include files; `{` and digits gives
  only these items. In fragment mode and outside an include, `{` and digits
  give `null`.

## Keyword case and abbreviations

The case comes from `keyword_case` of `[workspace.style]` of the file's
resolved configuration (`PipelineConfig::style`), the same value the
formatter uses.

| `keyword_case` | Keywords in labels and inserted text |
| --- | --- |
| `Uppercase` | Upper case |
| `Lowercase` | Lower case |
| `Preserve` | The case of the word when it holds a letter (all lower case gives lower case, else upper case); with no letter, the case of the nearest keyword before the cursor in the current text; with none, upper case |

The same case applies to data types, built-in functions, the `USING` of the
edit and the keywords of snippets. Names (variables, tables, fields, members,
classes, files) keep the spelling of their declaration, of the `.df` or of the
disk.

Completion always inserts the full keyword (`DEFINE`, `VARIABLE`). A typed
abbreviation is a prefix of its keyword, so `def` and `defi` match `DEFINE`.
The finder reads abbreviations through the lexer (`Kind::Define` for `def`).
`keyword_abbreviation = "AbbreviateEverything"` does not abbreviate: the
formatter does not abbreviate in that mode either.

## Database-qualified names

With two or more databases (`docs/design/multi-database.md`, "The mode"), the
schema knows their names. `db.` takes a logical name of
`[workspace.preprocessor] databases`, a declared alias or `DICTDB`, without
case.

- A table item names its database in the detail (`Database table, shop`), and
  `db.` gives the tables of that database. `db.Customer.` gives the fields of
  `Customer`.
- A table item inserts the table name alone when that name means this table at
  the cursor, and `db.table` when it does not: two databases hold the name, a
  database with no schema file could hold it, a buffer or temp-table of that
  name is visible, or the statements before the cursor bind the name
  elsewhere. After `db.`, an item inserts the table name.
- When default buffers of one name from two or more databases are in use
  (`dba.acct` and `dbb.acct`), each has its own item.

With one database, the schema model has no database names. As the preprocessor
does when `[workspace.preprocessor].databases` is absent, the logical name of a
database is the file name of its `.df` without the extension (`schema/shop.df`
gives `shop`), and the database of a table is the `.df` that defines it
(`Schema::table_source`).

- With more than one `.df`, a table item names its database in the detail, and
  `db.` gives the tables of that database (with the name `db` matched without
  case).
- Items are inserted without the database name. A table that two `.df` files
  define is one table in the model; its item names the first database.

## Match, rank and limit

**Match.** The word matches a label when its characters appear in the label
in the same order, without case, and its first character is the first
character of the label or of a part of it (after `-`, `_`, `.`, `/`, or an
upper case letter after a lower case one). So `cusnu` and `cn` match
`CustNum`, `cu` matches `bCust` (the part `Cust`), and `us` does not. The match is monotone: a label that matches a word also matches
each prefix of it, so the client can filter a list the server gave without
losing items. A path matches on its last part.

**Rank.** `sortText` orders the items by these keys, in order:

1. Where the match starts: a match from the start of the label comes before
   one that starts at a later part of it (`c` in `iCount`), whatever the fit.
   A fitting name in the middle of a word does not go above a name whose
   start the person typed.
2. Fit: an item whose type fits the expected type comes first. The expected
   type is known on the right of an assignment (`x = |` reads the declared
   type of `x`), of a comparison in a `WHERE` (`Customer.CustNum = |`), and
   after `RETURN` in a function or method with a return type. A type fits when
   `oxabl_semantic::coercion::assignable` says so. In a `WHERE`, the fields of
   the statement's records come next.
3. Match quality: the same text (without case), then a prefix, then a match at
   the starts of parts, then any other match. A field that a `WHERE` inserts
   with its record (`Order.CustNum`) is matched and ranked by the field name
   first, and by the whole label only when the field name does not match.
4. Nearness: a name of the innermost scope, then each outer scope, then
   members the class inherits, then keywords and snippets, then schema tables
   and fields, then workspace types and programs.
5. The label, without case.

**Limit.** At most 200 items. A longer list is cut after ranking and gets
`isIncomplete: true`, so the client asks again as the person types.

**`isIncomplete`.** The protocol has one flag. The server sets it when the
list can change as the person types or can miss items: a stale base, a cut
list, a parse error before the window, fragment mode, an incomplete class
surface, an incomplete class listing, no schema or no include path, a
directory that cannot be listed. The client then asks again at each key
instead of filtering a list it holds as whole.

## The language server

**Capability.** `completionProvider` with `triggerCharacters` `:`, `.`, `{`,
`&`, `/` and `resolveProvider: true`. It is advertised for every client. A
request that a trigger character made (`context.triggerKind` 2) gets a list
only in a context that character starts: `:` members, `.` a qualified name,
`{` include files and arguments, `&` preprocessor names, `/` the path of
`RUN` or of an include. Any other gets `null`, so a `.` that ends a statement
after a record keyword (`RELEASE Customer.`) or a `/` that starts a comment
pops no list.

A `.` after a name in any other statement (`DISPLAY Customer.`) can be the
end of the statement or a qualifier, and the server cannot tell them apart:
it gives the fields. In VS Code the list then opens with its first row
selected, and Enter would write a field name in place of a new line. So the
extension sets `editor.suggest.selectionMode` to `whenQuickSuggestion` for
`[abl]` (`configurationDefaults`): a list that a trigger character opens has
no row selected, and Enter writes a new line. Tab, the arrow keys and a
click still choose an item. A person can set it back in the settings.

The daemon finds the context before it reads a base. A position with no
context, or one whose collector does not exist yet, answers `null` and makes
no base and starts no refresh. A context that reads no analysis (the tables
of a database right after a record keyword, the files after `{` in a file
that is not an include) answers with no base too, except a window after an
include reference: it needs the expanded text. An operator that needs a left
operand and has none (`/` or `*` at a statement start, the first character of a comment) is
no context.

**Request.** `textDocument/completion` runs on a worker thread. The requests
of one document run one at a time. A request that a newer one replaced before
it started, or that the client cancelled with `$/cancelRequest`, answers
`RequestCanceled` (-32800) and computes nothing (as `HoverGate` does). A
request holds no database snapshot (see "No snapshot"), so an edit neither
waits for it nor cancels it. A failed analysis answers an error, never an
empty list.

**Answer.** `null` when there is no context. Otherwise a `CompletionList`
with `isIncomplete` and `items`, also when `items` is empty.

**Items.**

| Field | Value |
| --- | --- |
| `label` | The name as declared, or the keyword in the project's case; a path for a program or an include file |
| `kind` | See below |
| `detail` | See below |
| `sortText` | The rank, as fixed-width digits |
| `filterText` | The label. For a path it is the whole path, because the client filters on the text of the replace range |
| `textEdit` | Replaces the word with the inserted text (`InsertReplaceEdit` when the client supports it) |
| `insertTextFormat` | `Snippet` only for a snippet item or a call item with its arguments (`docs/design/call-fill.md`), and only when the client supports snippets |
| `additionalTextEdits` | The `USING` edit |
| `command` | `editor.action.triggerSuggest` for a package or directory item; `editor.action.triggerParameterHints` for a call item that opens its parentheses; `oxabl.fillCall` for a call item whose arguments come after the insert (`docs/design/call-fill.md`) |
| `data` | What resolve needs (below) |

| Item | `kind` | `detail` |
| --- | --- | --- |
| Variable | `Variable` | The type: `CHARACTER`, `INTEGER EXTENT 3`, `app.Circle` |
| Parameter | `Variable` | The mode and type: `INPUT CHARACTER` |
| Property, class data member | `Property` | The type |
| Method | `Method` | `METHOD [STATIC] <return type or VOID> (<params>)` of the first overload, and ` (+N overloads)` |
| User function | `Function` | `FUNCTION <return type> (<params>)` |
| Internal procedure | `Function` | `PROCEDURE` |
| Built-in function | `Function` | The title in the documentation index (`ENTRY function`) |
| Database table | `Struct` | `Database table`, or `Database table, <db>` with two or more database names |
| Temp-table | `Struct` | `Temp-table` |
| Buffer | `Struct` | `Buffer for <table>` |
| Schema field | `Field` | The type, `EXTENT n` when it has one, and `FORMAT "<format>"` when it has one: `CHARACTER FORMAT "x(30)"` |
| Temp-table field | `Field` | The type |
| Class, interface, enum | `Class`, `Interface`, `Enum` | The qualified name |
| Enum member | `EnumMember` | The enum |
| Event | `Event` | `EVENT` |
| Package | `Module` | `package` |
| Database | `Module` | `database` |
| Statement or other keyword | `Keyword` | The title in the documentation index, when it has one |
| Data type | `Keyword` | `data type` |
| Snippet | `Snippet` | The snippet's description |
| Program, include file | `File` | The path of the file |
| Directory | `Folder` | none |
| Preprocessor name, include argument | `Constant` | Its value when known |

Types in a detail are upper case. Names in a detail keep their spelling.

### Resolve

`completionItem/resolve` adds `documentation` (Markdown) and, where it is not
set, `detail`. It never changes the label, the inserted text or the edits.

| Item | Documentation |
| --- | --- |
| A symbol of the unit | The hover of its declaration: `Navigation::hover` at its name in the base the item came from |
| A schema table or field | `schema_hover::table_markdown` and `field_markdown` |
| A workspace class member | Each overload's declaration, with its parameter names, and the class that declares it, as the hover of an inherited member. The file is found again by the name of the class |
| A built-in class member | Each overload of its name in the class and the link to the class page (`handle-completion.md`) |
| A handle attribute or method | The summary, data type or return type, access, syntax, the handle types that have it, and the link (`handle-completion.md`) |
| A keyword or built-in function | The title and the link of `keyword_docs.rs`, as hover |
| A workspace class, interface or enum | Its doc comment |
| A program or include file | Its path relative to its include path entry |

A symbol, a workspace class or member and a program or include file also show their doc comment, after the text of the table (`doc-comments.md`, "Completion").

`data` names what resolve reads: `{ "doc": n }` for a keyword or built-in
function, `{ "base", "symbol" }` for a symbol of the unit,
`{ "base", "table" }` and `{ "base", "table", "field" }` for the schema of the
base, `{ "base", "class", "kind", "member" }` for a member of a workspace
class (the declaring class, and a code for the kind of member),
`{ "base", "type" }` for a workspace class by its full name, and
`{ "base", "path", "entry" }` for a program or include file. A list that needs no analysis names the newest base of the document, if there is one. A table id
is valid only in the schema it came from, so a table or field resolves
against the schema of its base. When the base is no longer kept, a symbol,
table, field or class item resolves with no documentation. A keyword does not
need the base, and a path then shows only its path.

## Snippets and completion in one list

The extension offers the static snippets of `clients/vscode/snippets/abl.json`
itself today (`docs/design/vscode-extension.md`, "Hand-off to the server's
completion"). VS Code asks its providers in groups by score and stops at the
first group with an item, so it does not merge the server's list with the
extension's. With completion:

- The server serves the same snippets. `cargo run -p oxabl_codegen --
  snippets` writes `crates/oxabl_pipeline/src/completion/snippets.rs` from the
  JSON file, and the CI job `Grammar drift` fails when the committed file is
  not the generated one. The `<<...>>` keyword markers are written in the
  project's keyword case.
- A snippet item is offered at a statement start where its body is valid:
  `method` in a class body; `class` at the file scope of a class file before
  the `CLASS`; `proc` and `function` at the file scope of a procedure file; the
  others in a procedure file scope and in routine bodies. A client without
  snippet support gets none.
- With a loaded schema of at most 30 tables, the table placeholder of `find`
  and `foreach` (`${1:Customer}`) becomes a choice of the tables
  (`${1|Customer,Item,Order|}`), sorted, at its first place; its other places
  become `$1`, which mirrors the choice. With more tables, it keeps its
  default text: a longer choice list is not useful, and the field and table
  completion inside the placeholder gives the real names.
- The extension drops its snippet provider when the server's
  `initializeResult.capabilities.completionProvider` is set, and keeps it
  where no server runs. `keywordCaseOf` and `test/keyword-case.json` stay only
  for that case.

## The budget

A completion in a 10,000-line file answers within 100 ms when a base exists.
The request path lexes what the current text changed in the base's text,
compares the two texts, maps the cursor, collects at most a few thousand candidates and
renders at most 200 items. It never runs a semantic analysis when a base
exists.

It is measured in two ways:

- `cargo bench -p oxabl_pipeline --bench completion_bench` (CodSpeed tracks
  it). The file is the 10,000-line file of `semantic_tokens_bench`. The
  benches are `fresh/<context>` (the base is of the text the request reads)
  and `stale/<context>` (the base is of the text before a one-line insert above
  the cursor: lex the change, compare, map and collect). The benches
  `request_fresh/<context>` and `request_stale/<context>` (`define` and
  `expression`) are the whole request of the daemon: `wants_base`, then the
  answer. Each must stay under
  20 ms in a release build. Each later step adds its contexts.

  | Context | Fresh | Stale |
  | --- | --- | --- |
  | `statement`: a statement start in a procedure (`FI`), keywords, snippets and names | 0.6 ms | 1.0 ms |
  | `define`: after `DEFINE ` | 0.05 ms | 0.5 ms |
  | `expression`: `total = c`, names and built-in functions | 0.25 ms | 1.8 ms |
  | `find_first`: after `FIND FIRST `, buffers, temp-tables and tables | 0.22 ms | 2.7 ms |
  | `qualified`: after `DISPLAY Customer.`, the fields | 0.02 ms | 0.5 ms |
  | `where`: after `WHERE Customer.CustNum > `, fields and values, with the check for a field another record has | 0.7 ms | 1.2 ms |
  | `run`: after `RUN `, 721 procedures and 40 programs | 0.2 ms | 0.7 ms |
  | `run_large`: after `RUN ` in a small file, with an include path entry of 20,000 programs named three times; the directory is listed for each request (`FreshListing`, the CLI) | 8.5 ms | |
  | `run_large_word`: the same after `RUN prog1` | 9.2 ms | |
  | `warm/run_large`: as `run_large` with the daemon's listing cache warm (what the editor sees) | 0.9 ms | |
  | `warm/run_large_word`: as `run_large_word` with the cache warm | 1.2 ms | |

  The `members` benches use their own fixture: three classes of 120 members
  each (a property, a data member and a method in two overloads), each class
  inheriting the one before. `instance` is `oUtil:` in a procedure over the
  second, `this_object` is `THIS-OBJECT:` in the third, and `inherited_names`
  is `Util` at a statement start in a method of the third. `cold` makes the
  request with a run that has read no class file, as a request does with no
  memo; `memoized` shares a `ClassMemo`; `memoized_stale` adds a line above the
  cursor since the base.

  | Context | Cold | Memoized | Memoized, stale |
  | --- | --- | --- | --- |
  | `instance`: `oUtil:`, 240 members of two levels | 2.6 ms | 0.57 ms | 0.61 ms |
  | `this_object`: `THIS-OBJECT:`, 360 members of three levels | 3.0 ms | 0.87 ms | 1.3 ms |
  | `inherited_names`: `Util` in a class body | 4.3 ms | 1.7 ms | 2.2 ms |

  The `types` benches ask a catalog of 50,000 classes in 500 packages (the
  most one entry lists) in a small file, with no base: `simple_name` is
  `AS Class12` with `USING pkg1.*.` above it (every class matches, the best 200
  are kept), `imported` is `AS ` after the same `USING`, `new_dotted` is
  `NEW pkg7.`, and `using` is `USING pkg`. The names are 4.2 ms, 0.6 ms, 0.7 ms
  and 3.0 ms, in a bench build. A request keeps no more candidates than the
  answer holds, so a word that matches every class does not cost the ranking of
  50,000 items.

  Measured on a quiet machine, release build (wall time of criterion; the
  `run_large` rows are bound by the directory listing, not by lexing). Before a
  base kept its tokens, a request lexed the 10,000 lines (2.2 to 4.6 ms fresh),
  and a stale one lexed the base text too, to find a token that opens or
  closes a scope in the changed text (4.6 to 6.2 ms). The whole request of the
  daemon (`request_fresh/define`, `request_stale/define`) went from 5.2 ms and
  9.0 ms to 0.04 ms and 0.8 ms.
- A black-box test over stdio (`crates/oxabl/tests/lsp_tests/completion_budget_lsp.rs`)
  shows that the request path does not wait for an analysis: the refresh of a
  source with the marker `OXABL-TEST-HOLD:completion.refresh` waits before it
  analyses, in test builds only (`oxabl_common::hold_if_injected`). A completion
  after an edit answers while the refresh is held, from the stale base, with
  `isIncomplete: true`; the test then releases the hold.
- A second black-box test (`crates/oxabl/tests/lsp_tests/completion_review_lsp.rs`)
  uses the marker `OXABL-TEST-HOLD:completion.base@<ms>`: the first base of
  the document waits, in test builds only. A `.` at the end of a statement
  answers while the hold lasts, and a request that needs a base has no answer
  until the test releases it.
- No test checks the limit of 100 ms itself: a test checks behaviour and never
  time. The benches of `completion_bench` (CodSpeed) and
  `scripts/bench/lsp-completion.py` measure it.
- `scripts/bench/lsp-completion.py <oxabl> <workspace> <runtime dir> [<file>]`
  measures the same through `oxabl lsp` on a file of the `erp` workspace of
  `scripts/bench/gen-workspace`, for eight contexts. Release build, 9,414 lines
  (`src/app/m31/p3161.p`), 30 requests for each series, in milliseconds:

  | Context | First | Fresh p50 | Fresh p95 | Stale p50 | Stale p95 |
  | --- | --- | --- | --- | --- | --- |
  | `FI` (statement) | 3.8 | 2.1 | 3.3 | 6.9 | 11.0 |
  | `DEFINE ` | 4.1 | 2.4 | 3.4 | 7.7 | 10.5 |
  | `x = r-t` (expression) | 11.6 | 12.2 | 15.4 | 16.5 | 20.3 |
  | `FIND FIRST tbl00` (200 items) | 17.9 | 8.4 | 11.5 | 12.1 | 13.9 |
  | `DISPLAY tbl0001.` | 3.5 | 2.6 | 3.3 | 8.2 | 11.7 |
  | `WHERE tbl0001.fld01 = ` (200 items) | 11.1 | 9.7 | 15.2 | 13.8 | 17.4 |
  | `RUN src/app/m1` | 4.0 | 2.0 | 3.4 | 7.5 | 11.2 |
  | `AS cls.pk3.C1` (40 items) | 6.0 | 3.9 | 4.8 | 7.3 | 10.9 |

  "First" is the first request 1 s after the open (`COMPLETION_SETTLE`, the
  default), when the background base of "The first base" is ready. With
  `COMPLETION_SETTLE=0` the request comes at once, makes its own base, and
  takes 82 to 101 ms (9 to 10 ms for the type context, which needs no base),
  as it did before the first base was made in the background.

  With the file of 17,958 lines (`src/app/m17/p1792.p`, measured before the
  first base) the worst p95 is 39 ms (a `WHERE`, stale).

The first request after a document opens finds the base that the open
started ("The first base"), so it is inside the limit too, when the open is
older than the analysis (80 to 110 ms for 9,400 lines in a release build). A
request that comes earlier than that makes its own base and takes as long as
the analysis (`COMPLETION_SETTLE=0` of the script).
`crates/oxabl/tests/lsp_tests/completion_prewarm_lsp.rs` asks the first request of four
files of 10,000 lines after their jobs ended, and more requests after it, and
the daemon must parse nothing for them (`oxabl/testLexParseCounts`); a second
test holds the jobs with `OXABL-TEST-HOLD:completion.prewarm@<ms>` and shows
that a request does not wait for them, a third that at most two jobs run, and that an
edit or a close drops one that waits, a fourth that a client with no
`textDocument.completion` capability gets no job. Further tests show that a
panic of a job ends no worker and a panic of a refresh leaves the document free
to refresh, that a job of a closed document keeps nothing in the document that
opens again, that a running job does not stop a refresh, that a change of the
configuration queues the open documents again, that a text over the limit gets
no job, and, with 12 documents opened at once, that only the newest 4 unread
bases stay (and that a base a request read is not dropped). A request reads a
base and marks it read under one lock (`Bases::newest_read`), so a job that
stores another unread base meanwhile cannot evict it (a unit test of the
daemon: the race needs two threads at one instant). Another test changes the
configuration with 6 documents open, each last used once, and wants the base
of the last used one to stay; another shows that one event makes one queue (a
watched `oxabl.toml` change with held jobs makes one analysis for each
document, none for nothing). A source with
`OXABL-TEST-COUNT:completion.prewarm` makes a test build log
`oxabl-test: completion base prewarm made <uri>`, `not needed` or `evicted`
when a job ends or a base is dropped; `OXABL-TEST-PANIC:completion.prewarm` and
`OXABL-TEST-PANIC:completion.refresh` panic the job and the refresh after they
claimed the document. A source with `OXABL-TEST-COUNT:completion.prewarm-events`
also logs `oxabl-test: completion prewarm queued <uri>` and `... held <uri>`,
and a held job ends when the test makes the file `<path>.release`: a test that
needs two held jobs waits for those lines and releases the jobs itself, and a
test that counts bases asserts the bound (never more than 4 unread, the newest
4 stay) and not the number of `evicted` lines, which depends on how the two
workers run. `lex_parse_counts_lsp.rs`, `edit_waits_lsp.rs` and
`open_burst_lsp.rs` also run with a client that declares completion.

CI holds no time limit for the budget. It holds what makes the budget: a request
with a base parses nothing, and a request never waits for an analysis that runs
in the background. The release numbers of the table above need a manual run of
`scripts/bench/lsp-completion.py` on a release build.

## Out of scope, and the seams left

- **Built-in classes (#154).** A value or a type name of a built-in class
  lists its members (`handle-completion.md`), and the built-in types are in
  type completion. The members a user class inherits from a built-in class are
  in its list through `class_surface` (see "The class source"). A value or a type
  name of a built-in parent in a subclass lists the `PUBLIC` members only,
  because the resolve pass reads a built-in receiver from outside: the
  `PROTECTED` static members that `class-members.md` gives to the type name of a
  parent are not listed for a built-in parent, and no `PROTECTED` member is listed
  through a value of a built-in class.
- **.NET types (#465).** Done: `dotnet-catalog.md`. The types of the catalog are
  one more list of type completion, and the members of a value or a type name
  come from the catalog in `completion/handles.rs`, beside the handles and the
  built-in classes. Without a catalog, a receiver of a .NET type gives `null`.
- **Signature help and parameter names (#438).** A procedure, a function or
  a program, a method or a constructor item writes its call with one
  placeholder for each parameter (`docs/design/call-fill.md`). The built-in
  class methods (#154) join it when the catalog of built-in classes gives
  them signatures. Signature help reads `SurfaceMember::signatures`.
- **One-line descriptions (#473)** fill `MemberDoc::summary` and the keyword
  documentation of resolve.
- The methods of events (`Subscribe`): `null`. The attributes and methods
  of handles, widgets, buffers and system handles are in
  `handle-completion.md`.
- Keyword options in the middle of a statement (`NO-LOCK`, `NO-ERROR` after
  `FIND FIRST Customer`): `null`.
- `WHEN` and `OTHERWISE` in a `CASE` block.
- `RUN p IN h`: the procedures of the program that the handle runs.
- `oxabl_wasm`: the engine needs no salsa, so the browser can use it later.

## Tests

The black-box tests are over stdio against the real server, with synthetic
files only: `crates/oxabl/tests/completion_*_lsp.rs`. `completion_joins_lsp.rs`
tests the joins: the name match first, the evidence of a pass, the `OF` items,
no item for tables with no relation, a rejected relation, a change of
`oxabl-relations.toml`, a request that does not wait for a held pass, and a
request that does not wait for the relations of a pass that a job builds
(`OXABL-TEST-HOLD:daemon.relations@<ms>` in the text of `oxabl-relations.toml`,
test builds only). A separate tester writes
them from a specification of behaviour; `completion-steps.md` names the file of
each step. The bench
is in `crates/oxabl_pipeline/benches/completion_bench.rs`. The VS Code e2e
scenario `completion` checks that the suggest widget shows the server's items
and the snippets in one list.
