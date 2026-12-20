# `.df` documents

A `.df` file open in the editor is a document of its own kind. The server gives it diagnostics, an outline, folds, hover, completion and semantic tokens. It never treats the text as ABL.

The code is `crates/oxabl_lsp/src/df_document.rs` (the documents, the requests, the worker) and `crates/oxabl_pipeline/src/schema_document.rs` (what each feature says, over the lossless tree of `oxabl_schema`).

## What is a `.df` document

A document is a `.df` document when one of these is true:

- The path of its URI, without the query and the fragment, ends in `.df` in any case.
- Its `textDocument/didOpen` says the language is `df`.

The server says that it takes such documents in `initialize`: `capabilities.experimental.dfDocuments` is `true`, next to `readOnlyDocuments`. The VS Code extension sends a `.df` document only to a server that says so (`clients/vscode/src/dfDocuments.ts`). An older server would take the text for ABL.

A read-only document (`docs/design/read-only-documents.md`) stays a read-only document, also when its path ends in `.df`.

## Not a buffer

A `.df` document is not an open buffer, as a read-only document is not. It has no salsa input, no entry in the overlay of unsaved text, no workspace pass and no include context. The server keeps its text in `DfDocuments`.

So the analysis of ABL code keeps the schema that it read from disk until the file is saved. An edit of an open `.df` changes only the diagnostics, outline, hover and the other features of that document. When the file is saved, the client sends `workspace/didChangeWatchedFiles`, the server loads the schema again, and the ABL buffers are analysed again. The server reads the extension of a changed file in any case: `SHOP.DF` is a schema file.

The server also lints an open `.df` document again after such an event, because the files before it, or the configuration, may have changed.

## Bounds

- At most 256 `.df` documents are served. The one opened or edited the longest time ago stops being served: its diagnostics are cleared, every request about it gets `null`, and the server forgets its language, so the document is not a `.df` document any more.
- At most 8 documents keep their parse model. The one that a request or a parse used the longest time ago goes first. A model holds the tree, the tokens, the encoded tokens, the outline, the folds and the text, so it is the larger part of the memory of a document: about 80 MB for a 2.5 MB file, and the server grew by about 470 MB for one 10 MB file (model and analysis together). The bound counts documents and not bytes, so eight 10 MB dumps keep about 4 GB. A document with no model (more than 8 documents are open) is parsed again when a request needs it, and the request waits for that parse as it waits for the first one.
- At most 8 documents keep their last analysis. An analysis holds the schema that the files before the document fold into, about 20 MB for the same file.
- At most one lint and at most one parse run for each document (`df_jobs.rs`). A lint that is due while one runs marks the document dirty, and it starts again when the running one ends, with the newest text. So a burst of edits during a long lint costs one more lint, not one for each edit.
- At most 2 lints and at most 2 parses run at the same time, for all documents. The others wait in a queue, and the document that asked last starts first, because it holds the text that the editor shows now. A configuration change asks for the lint of every open document: the cap makes them run in turn.
- A worker sends its result from a drop guard, so a worker that panics, also where the panic guard does not reach, still frees its place in the job table. A parse that cannot start (no thread) answers the requests that wait for it with `null`, and so does a close, and the drop for the bound of 256.
- A document that is closed or opened again drops what waits for it. A job that runs for it ends, and its result is dropped: each open of a URI has a number, and a result of an earlier open is never kept or published, also when it has the same version.
- At most 2 folds of the configured files are kept (see "The fold of the earlier files").
- At most 256 requests wait for a first parse. A request over that gets `null`.
- An outline has at most 5000 entries, children included (`MAX_OUTLINE_SYMBOLS`, the same number as `MAX_INCLUDED_SYMBOLS` of the ABL outline). Over that, the tables have no children and each table that lost some says `outline limit reached` in its detail, the marker of the ABL outline. When the tables alone are over the limit, the list is cut, and its last entry is named `outline limit reached` and counts the entries it stands for. The rule is all or nothing: when the whole outline does not fit, every table loses its children. A dump of 400 tables with 13 fields and indexes each (5600 entries) shows no field at all, and a dump of 350 such tables (4900 entries) shows all of them.

## Diagnostics

On `didOpen` the lint starts at once. On `didChange` it starts after the debounce window of the buffers (200 ms). `didClose` publishes an empty list.

On `didSave` nothing starts when the client watches the files: the save sends `workspace/didChangeWatchedFiles` for the file, and that event lints every open `.df` document again. A save changes no text, so the lint of the last edit already read it. A client that does not watch the files gets a lint at once after a save.

The lint is `oxabl_pipeline::schema_lint::lint_df_text_cached`, with the `PipelineConfig` and the file system of the session, on a worker thread (`oxabl_common::stack::builder`). The worker reads the files before the document and folds them. For a 12 MB schema this costs 1 to 3 seconds, so it never runs on the main loop.

- The text is the text of the editor, never the file on disk.
- When the path is a configured schema file, the configured files before it are folded first. A delta file then reads the objects it changes, and gets no `SCHEMA0020` for them.
- Any other path (a file that no `oxabl.toml` names, a document with no file) starts from an empty schema and gets its own diagnostics alone.
- The worker reads the usage of the last workspace pass (`oxabl_daemon::usage::latest`, which never waits for a pass) and gives it to the rules that say what a change would break: DF012 adds the uses it would break, DF008 whether a search chooses the index. With no usage (no client asked for it, or no pass has run) the messages are the plain ones, so the text of a finding depends on the history of the session. A lint that ran before the pass is not made again until the next edit.
- The published list is the loader's own diagnostics (`SCHEMA*`) and the findings of the rules, with the version of the document.
- A result for a version that the document has left is dropped. So is a result for an earlier open of the same URI.
- A lint that panicked publishes an empty list with its version, and the server logs the document. The editor then does not keep the findings of an older version.
- When `[workspace.features]` turns diagnostics off, an empty list is published.

### The fold of the earlier files

The fold of the configured files before a document is the most costly part of a lint, and it does not change when the text of the document changes. `FoldCache` (`schema_lint.rs`) keeps the last 2 folds. A fold is found by the paths and the bytes of the files it was made from (their length and a hash of their text), so a file that changed on disk never gives an old fold, with no event needed. The lint still reads the files before the document, which is cheap next to parsing and folding them, and a keystroke in a delta does not fold a large base again.

A `workspace/didChangeWatchedFiles` event that names a `.df` file drops each fold that was made from it, to free the memory. The cache is not a source of truth: when it is empty, the lint folds the files itself.

## What the features say

All features except hover read the tree of the text and nothing else, so they answer for a file that extends another one.

| Request | Answer |
| --- | --- |
| `documentSymbol` | A table with the fields and indexes that the file adds to it (`detail`: the data type, or the flags of the index). A sequence. One entry for every other directive, named by its keywords and names (`UPDATE FIELD t.f`, `RENAME FIELD t.a TO b`, `DROP TABLE t`). A field or an index of a table that the file does not declare is a child of a container that has the table name and the detail `declared in another file`. The range of a table covers its fields and indexes. A client with no `hierarchicalDocumentSymbolSupport` gets a flat list with container names. The outline has at most 5000 entries, the limit of the ABL outline for include declarations (see "Bounds"). |
| `foldingRange` | One range for each directive that spans more than one line, and one for the footer. At most the `rangeLimit` of the client: the first ranges in file order stay, because the directives do not nest. |
| `hover` | On a name token in a directive header: the text of `schema_hover` for the table or the field, in the schema after the file. A field or a table with `VALEXP` or `VALMSG` shows `Validation:` and `Message:`. An index and a sequence show their facts. A table or a field ends with how the last workspace pass uses it (`Used in 2 units: 1 read, 1 write (last workspace pass)`) when a request already built the index of that pass. |
| `completion` | See below. |
| `semanticTokens/full`, `/full/delta`, `/range` | The names of tables (`table`), fields (`databaseField`), indexes (`index`) and sequences (`sequence`), without their quotes. The name that an `ADD` directive declares has the modifier `declaration`. The field names of an `INDEX-FIELD` are `databaseField`. The delta request is answered with all tokens. |
| `formatting` | One edit that replaces the whole text with `oxabl_schema::format_df` of it. See "Formatting". |
| `references` | The uses in code of the table, field or index at the cursor, and the names in the configured `.df` files. See "References and lenses". |
| `codeLens`, `codeLens/resolve` | A lens above each `ADD TABLE`, `ADD FIELD` and `ADD INDEX` of a configured schema file. See "References and lenses". |

Every other `textDocument/*` request about a `.df` document, and every request about a `.df` document that is not open, gets `null`. So `textDocument/rangeFormatting` never formats a `.df` as ABL, and neither does `textDocument/formatting`: a `.df` has its own formatter.

### References and lenses

`textDocument/references` of a `.df` document, and the reference lenses of a configured schema file, are in `crates/oxabl_lsp/src/df_references.rs` and `df_lens.rs`. The name at the cursor is `oxabl_pipeline::schema_document::object_at`: a name of a directive header, the table of an `OF` or an `ON`, or the field of an `INDEX-FIELD`. Any other place gives `null`. The answers are in `docs/design/references.md`, "From a `.df` document", and `docs/design/reference-lenses.md`, "On a `.df` document". Both read the schema on disk (the last saved schema), so a new table that the document adds and no save has written has no references and no lens count until the file is saved.

### Rename

`textDocument/prepareRename` and `textDocument/rename` of a `.df` document are in `crates/oxabl_lsp/src/rename.rs`. `prepareRename` answers with the name at the cursor, without its quotes, for a table or a field, and `null` for any other place and for an index or a sequence. It reads the tree only. `rename` runs on a worker thread, as a references request does, and renames the table or field in the `.df` files and in the code (`docs/design/rename.md`, "Database tables and fields"). The edit carries the version of each open document it changes. The edit of the `.df` has a change annotation (when the client takes `changeAnnotationSupport` and `documentChanges`) whose label says whether the rename appended a `RENAME` directive to the delta file or edited the `ADD` directives in place, and that needs confirmation when the rename lists places that can name the object at run time. The rename refuses while an open `.df` document of a configured file holds text that is not saved: the schema of the session is the saved one.

### Formatting

`textDocument/formatting` of a `.df` document answers with one edit that replaces the whole text, made by `oxabl_schema::format_df` (`docs/design/schema-edit.md`, "Format"; the same code as `oxabl format x.df`). The options of the client (tab size, spaces) are ignored, as they are for ABL. The answer is the empty list when the text is already formatted, when `format_df` refuses the change (the formatted text would not give the same schema), and when the text has a parse error (`SCHEMA0001`). The request waits for the parse of the current version, like completion: it is answered with `null` when that parse cannot come (the parse failed and the last model is of an older version), because an edit that is made from a model that the editor has left would not fit the text that it holds. The edit is made on the answer thread. `rangeFormatting` gives `null`.

### Hover reads the last analysis

Hover needs the schema after the file. It reads the analysis that the worker made for the current version of the document. Until that analysis is done (the first moments after an open, or after an edit), hover gives `null`, and the client asks again at the next move. A name that the schema does not have (a table no file declares, an object that a later directive renames or drops) has no hover.

At most 8 documents keep an analysis. A document that lost its analysis for that bound (more than 8 documents were linted since) has no hover until its next lint, which an edit, a change of the configuration or an event of a watched `.df` file starts. Hover does not start a lint itself.

### Completion

The items depend on the place of the cursor. The word before the cursor, with its opening quote, is replaced; only the items that start with the typed text are given.

| Place | Items |
| --- | --- |
| The start of a line, right below a line of an `ADD` or `UPDATE` directive | The attributes of its object that it does not have yet (`INDEX-FIELD`, `FIELD-TRIGGER` and `TABLE-TRIGGER` can repeat). The list is `oxabl_schema::attribute_keywords`. |
| The start of a line below a `DROP` or `RENAME` directive, or in the footer | None. |
| The start of any other line (the first line, or after a blank line) | `ADD TABLE`, `ADD FIELD`, `ADD INDEX`, `ADD SEQUENCE`, and the same with `UPDATE`, `RENAME` and `DROP`. |
| After a directive word that is alone on its line | `TABLE`, `FIELD`, `INDEX`, `SEQUENCE`. |
| After `AS` | The data types, as a dump writes them (`integer`, `int64`, ... `clob`). |
| After `AREA` or `LOB-AREA` | The quoted area names that the file already uses, each once. The attribute that holds the cursor does not count. |
| After `ENCRYPTION` or `CYCLE-ON-LIMIT` | `yes`, `no`. |

Inside a comment, or inside a string that starts before the word, there is no item. A blank line between the directive and the cursor ends the directive for this purpose.

## The tree

The server never parses on the main loop. On `didOpen` and `didChange` it starts a parse job for the document (`oxabl_schema::parse_df_tree`, then the outline, the folds and the tokens, which the requests only render). The result is a model of one version of the text: the tree, the answers, and the text that was parsed.

- The parse worker also builds the answers that a request would render: `documentSymbol` (a tree or a flat list), `foldingRange` (cut at the `rangeLimit` of the client) and the encoded data of the full semantic tokens. They are in the position encoding of the session, and the form of the outline, the encoding and the limit are fixed for a session. The worker keeps them in the model. The main loop copies nothing: it hands the model's answer (an `Arc`) to the answer thread, `oxabl-df-answer`, one for each client, which copies it into the response and sends it. For the tokens, that thread makes the JSON from the encoded data. A `range` request for the tokens goes the same way: the thread filters the tokens and encodes the few that are left. The loop builds a response with the result in place (`Response::new_ok` would copy a large value once more). The cost of an answer does not depend on the size of the document, only on the bounds of the outline and of the folds, and on the number of tokens (a copy of 20 bytes each, then the JSON of the answer). An answer that the thread makes can reach the client after the answer to a later request: a response carries its request id, and a client does not depend on the order. When the thread cannot start or has stopped, the loop makes the answer itself.
- `documentSymbol`, `foldingRange` and the semantic tokens answer from the last parsed model, also when the text has moved on since. The answer is then for the older text: it is what the editor had before its last edit, and the next request has the new one. After tokens of an older text, the server asks the client to ask again (`workspace/semanticTokens/refresh`, for a client that takes it) when the new parse is done.
- A document that has no model (the first moments after an open, or a model that the bound of 8 dropped) has to be parsed. A request for it asks for the parse when none is on its way, waits, and is answered when the parse arrives. When that parse panics, the waiting requests get `null`, and the next request starts a parse again. Waiting never blocks other requests: the server parks the request and goes on.
- `completion` needs the tree of the current text, because the place of the cursor is in it. It answers from the parse or the analysis of the current version, and gives `null` while neither is done. The client asks again at the next key.
- `hover` reads the analysis of the current version (see above).

For a large `.df` this keeps a request for an ABL buffer from waiting for the parse, the outline, the folds or the tokens of a schema file. No cost of the document is left on the main loop. What is left on the way to the client is the work of the answer thread and the serialization, which the connection's writer thread does; the proxy of `oxabl lsp` also reads and writes each frame again. Both are linear in the size of the answers.

## Tests

- `crates/oxabl_pipeline/tests/integration/schema_document.rs`: each function of `schema_document` over synthetic text. It covers the shape of the outline, the range rules, the fold spans, the hover of each object and the cases that give nothing, every row of the completion table and the places that give no item, and the tokens.
- `crates/oxabl/tests/lsp_tests/df_document_lsp.rs`: the same through `oxabl lsp`. It also covers the capability, the diagnostics (a reserved name, a text that breaks off, a fix, a close), a file with an upper case extension, an unconfigured file, a configured delta, the flat outline, `null` for the other requests and for a document that is not open, the bound of 256 documents, an unsaved `.df` that changes no ABL diagnostic until the file is written and the client announces it, a schema file with an upper case extension, and a save of the schema that lints the open deltas again.
- The same file shows the workers with holds in the worker (see `docs/agents/testing.md`): many edits during a held lint start one more lint, not one for each edit; an old version is never published after a newer one; four documents start two lints; the fold of the files before a delta is made once until one of them changes; a lint that panics publishes an empty list; a request that waits for a parse that panics gets `null`; a lint worker and a parse worker that panic at their start, outside the panic guard, still send a result, and so free their place (two of each, then a third document is served); a request for an ABL buffer is answered while a `.df` parse is held; a request is answered from the last parsed text while a new text is parsed; the models of the oldest of ten documents go, and a request for one of them parses it again (a test build logs each parse with `OXABL-TEST-COUNT:lsp.df-parse`); a model that a request used last stays when a ninth model comes, and the one that was used the longest time ago goes; a parse that fails while a newer text is parsing leaves its waiting request to that parse; the tokens of a document that lost its model during a parse are refreshed when the parse ends; the folds of a document stop at the `rangeLimit` of the client; a save lints again only for a client with no file watch; a lint of an earlier open of the same URI is dropped; a document that the bound drops stops being a `.df` document; and an unsaved `.df` text never reaches the tools (the `outline` tool reads the file on disk, with an ABL buffer as a control).
- `crates/oxabl_pipeline/tests/integration/schema_lint.rs` tests the fold cache without a server, and `df_jobs.rs` its job table.
- `crates/oxabl/tests/lsp_tests/df_format_lsp.rs`: a messy text gets one edit of the whole text, a formatted text and a text with a parse error get none, a request right after an edit formats the new text, a version that no parse covers gets `null`, and `rangeFormatting` stays `null`.
- `crates/oxabl/tests/lsp_tests/df_references_lsp.rs`: the references of a table, a field (an abbreviated use, a use in an include, a write) and an index (`USE-INDEX`), the declaration flag, a gap and the control that makes none, a name that is no object, and the lenses (see `docs/design/reference-lenses.md`).
- `crates/oxabl/tests/lsp_tests/schema_rename_lsp.rs`: the rename of a table or a field (see `docs/design/rename.md`).
- `crates/oxabl_daemon/tests/integration/df_references.rs` and the last test of `usage.rs`: the places of the references search of a `.df` object against the rows of its usage and the places of its lens, the declarations of the `.df` files, the gaps.
- `crates/oxabl_pipeline/tests/integration/schema_document.rs` also covers `object_at` (one row for each form of a header), `object_places`, `lens_sites`, `use_index_name` and `Referent::of_schema`.
- `crates/oxabl/tests/lsp_tests/df_outline_waits_lsp.rs` times a request for an ABL buffer that follows the `documentSymbol`, `foldingRange` and `semanticTokens/full` requests of a generated `.df` of 100,000 lines, also right after an edit, with no test marker: it must be answered in 500 ms. It also checks that the folds stop at the `rangeLimit` that the client sent. The bounds keep the answers small, so the timing alone cannot tell where each answer is built: another test reads the thread that built the outline, the folds and the tokens from the log of a test build. Each builder writes its own line, so a part that is built anywhere but on the parse worker has no line or has another thread name; the copy of each answer for its request writes a line too, and it must name the answer thread. The test group `timing-waits` of `.config/nextest.toml` runs this test and the other `_waits_lsp` tests one at a time under `cargo nextest`.
- `clients/vscode/test/e2e/scenarios/df-document.mjs`: the language, the grammar colours, the colours of the token types, the Problems panel, the Outline view, hover and Format Document (a lower case directive comes back in upper case) in a real VS Code.
