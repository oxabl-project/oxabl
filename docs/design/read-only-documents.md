# Read-only documents

A diff view shows two documents. The right side is the file. The left side is a document of another URI scheme: a `git:` document for a Git diff, a `gitlens:` document for GitLens. The client sends this document to the server like a file, but the server must not treat it like one. This page says what the server serves for it, and why the rest is refused.

## What a read-only document gets

The server answers these requests for a read-only document, with the same code as for a file:

- `textDocument/semanticTokens/full`, `/full/delta` and `/range`
- `textDocument/documentLink`
- `textDocument/documentSymbol`
- `textDocument/foldingRange` and `textDocument/selectionRange`

Every other `textDocument/*` request about it gets `null`: hover, definition, highlights, completion, signature help, references, call hierarchy, formatting, code actions, code lenses and inlay hints. `null` is a valid answer for each of them, so the client shows nothing and logs no failure. Hover and definition need the effect summaries and the index of the file as it is on disk, and these do not match an old text. They may come later, with their own rules.

A request that comes after the announcement and before the `didOpen` (the editor can ask for the new model as soon as it exists) gets `null` too, because the document has no text yet. It never gets an error. A `git:` document does not change, so the editor does not ask again after a `null`: the client order (the announcement, then the `didOpen`, with the same writer) is what makes the first request arrive after the text, and the `null` is only a safety net.

It gets no diagnostics, no quick fix, no edit and no build. A client that asks for `oxabl/compileView` on such a document gets the same error as for any URI that is not a file.

## How it is analysed

The text comes from `textDocument/didOpen`, so the server needs no file on disk. The server analyses that text as **the unsaved text at the path of the file that the document shows**. The include paths, the schema and the configuration are those of the workspace root of that path. A `{x.i}` in the old text resolves from the root as it would for the file, and `Customer.CustNum` resolves against the schema. The file need not exist: a diff of a deleted or renamed file works.

The analysis is for one request. The text is put over the unsaved texts of the open buffers for that request alone (the overlay, `Session::buffer_overlay`). Nothing is kept:

- The document is **not a session buffer**. It has no salsa input, no revision and no debounce timer. `Session::buffers`, `buffer_paths`, `buffer_generation` and the completion bases never see it, so it cannot replace the open buffer of its file, move the generation that the workspace pass is judged against, or appear in the overlay that the workspace pass and the other analyses read.
- It publishes no diagnostics. It does not even publish the empty list that a close publishes for a buffer.
- It has no include context.
- The cached analysis of an open buffer (the tokens, links and highlights of a buffer that is its own root) is never used for it. Each request costs a new expansion and analysis of the text, as for an open include with unsaved changes in `semantic-tokens.md`. A diff view asks once for a revision.

## Which documents are read-only

The server never reads a URI of another scheme to find a path. The query of a `git:` URI is the concern of the client that made it. So the **client names the file** with a notification, before it sends `textDocument/didOpen`:

```json
{ "method": "oxabl/readOnlyDocument", "params": { "uri": "git:/w/main.p?…", "path": "/w/main.p" } }
```

A document that was not announced is an ordinary buffer, as before: an `untitled:` document or a document of a client that knows nothing of this method still gets diagnostics.

The server says that it knows the announcement in its answer to `initialize`: `capabilities.experimental.readOnlyDocuments` is `true`. A client sends a document of another scheme only to a server that says so. An older server ignores the unknown notification, and it would take the document for a buffer: it would publish the findings of the old revision and share the text with the other clients of the session.

An announced document is never a buffer, whatever the server decides:

- The announcement of a `file:` URI, and of a URI that has an open buffer, is ignored. A file is a buffer.
- A document is **served** only when `path` is absolute and inside the workspace root that the client declared at `initialize` (a client that declares none has any absolute path served). Any other document is known as read-only and not served. It has no token and no link, its `didOpen` is dropped, and the client's own grammar colours it. This is the rule "outside every workspace folder stays TextMate only".
- The server serves at most 32 read-only documents for a client (`MAX_SERVED` in `crates/oxabl_lsp/src/read_only.rs`). When a 33rd is announced, the document that was announced or asked about the longest time ago stops being served and loses its text. A diff that the editor still asks about (a refresh, a change of theme) stays served. A walk through the history of a file opens many old revisions, and each holds its text.
- The server keeps at most 1,024 announcements (`MAX_KNOWN`); the one that is used the longest time ago leaves first. The URI of a document that left stays in a second list of at most 1,024 URIs (`MAX_LEFT`). Such a document is still read-only and not served: a late `didOpen` of it never makes a buffer. Its `didClose` removes it from the list.
- `didChange` applies to the text of a served document. `didClose` forgets it and its announcement.

## The VS Code extension

`src/clients.ts` adds to the selector of each language client one entry for each scheme of `READ_ONLY_SCHEMES` in `src/readOnly.ts` (`git`, `gitlens`), each with the pattern of the workspace folder of the client, so a document outside every folder does not match. The file of the document is the path of its URI. `viewedFile` checks that it is absolute and inside a root of the client.

The client has a `didOpen` middleware (`ReadOnlySync` in `src/readOnly.ts` makes the decisions). For a document that is not a `file:` document it sends `oxabl/readOnlyDocument`, and then lets the library send `didOpen`. It does not wait for the write of the announcement: the write ends in a later turn of the event loop, and a request of the editor for the new model could go out before the `didOpen`. The writer keeps the order of the two messages.

A document goes to the server only when the server has said `readOnlyDocuments` in `initialize` and `viewedFile` accepts it. Otherwise the middleware drops its `didOpen`, and the grammar colours it. The `sendRequest` middleware answers `null` (and sends nothing) to a request whose `textDocument.uri` is not a `file:` URI and was not announced: VS Code still asks for the tokens, links and symbols of the old side, and an older server would fail each request, which the library shows as an error notification. `ReadOnlySync` forgets every announcement when the client stops, because the library sends the open documents again after a restart. The `didChange` and `didClose` middleware drop the events of a document that was not sent: the library keeps such a document in its list of synchronised documents, and its close would reach the server as the close of a buffer.

VS Code's Quick Diff (the change marks in the gutter) reads the committed text of each *visible* modified file as a `git:` model. In VS Code 1.145 these models do not reach the extension host, so a file that is only open in an editor announces nothing. The scenario `diff-view` opens 37 modified files of a Git repository in 3 editor groups, waits until Quick Diff shows its change marks in the visible editors (it fails without them), and checks that the output channel logs no announcement until the diff opens. Tabs that are not visible have no Quick Diff, so the test does not claim more than the visible editors. If a later VS Code sends these models, that check fails, and the client must then send only the documents that a diff tab shows (`window.tabGroups`, `TabInputTextDiff`).

Hover, definition and document highlights are not served for the old side. Highlights and definition would use the same overlay gate as the links. They are a possible follow-up.

A window with several folders has a client for each folder (`vscode-extension.md`). A read-only document goes to the client of the folder that holds its file.

## Tests

- `crates/oxabl/tests/lsp_tests/read_only_lsp.rs` runs `oxabl lsp` over stdio with `git:` URIs: the capability in `initialize`, the same tokens as a `file:` document with the same text (also after a `didChange`), the text of the document and not of the buffer of its file, a file that is not on disk, links resolved from the root of the file, outline and folding, no diagnostics, the open buffer, the workspace symbols and the outline of the file unchanged, requests of the file that run while a token job of the old side holds its text, `null` for each request that is not served and for each request before the `didOpen`, the root, the limit of served documents, the last-asked ranking, and a document whose announcement left the bound.
- `clients/vscode/src/readOnly.test.ts` tests which documents the client sends, the path it names, the capability gate, the drop of the events of a document that was never sent, the requests that get no answer for a document the server does not have, and the reset when the client stops. A test build of the server hides the capability when `OXABL_TEST_HIDE_READ_ONLY` is set (`oxabl_common::injected_env_flag`).
- The scenario `diff-view` of `clients/vscode/test/e2e` opens a real Git diff in VS Code and compares the colours of both sides line by line. `diff-view-old-server` runs the same diff against a server with the capability hidden: the old side has the grammar colours, nothing is announced and no request fails (`clients/vscode/test/e2e/README.md`).
