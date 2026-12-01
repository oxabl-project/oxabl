# Read-only documents

A diff view shows two documents. The right side is the file. The left side is a document of another URI scheme: a `git:` document for a Git diff, a `gitlens:` document for GitLens. The client sends this document to the server like a file, but the server must not treat it like one. This page says what the server serves for it, and why the rest is refused.

## What a read-only document gets

The server answers these requests for a read-only document, with the same code as for a file:

- `textDocument/semanticTokens/full`, `/full/delta` and `/range`
- `textDocument/documentLink`
- `textDocument/documentSymbol`
- `textDocument/foldingRange` and `textDocument/selectionRange`

Every other `textDocument/*` request about it gets `null`: hover, definition, highlights, completion, signature help, references, call hierarchy, formatting, code actions, code lenses and inlay hints. `null` is a valid answer for each of them, so the client shows nothing and logs no failure. Hover and definition need the effect summaries and the index of the file as it is on disk, and these do not match an old text. They may come later, with their own rules.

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

An announced document is never a buffer, whatever the server decides:

- The announcement of a `file:` URI, and of a URI that has an open buffer, is ignored. A file is a buffer.
- A document is **served** only when `path` is absolute and inside the workspace root that the client declared at `initialize` (a client that declares none has any absolute path served). Any other document is known as read-only and not served. It has no token and no link, its `didOpen` is dropped, and the client's own grammar colours it. This is the rule "outside every workspace folder stays TextMate only".
- The server serves at most 32 read-only documents for a client (`MAX_SERVED` in `crates/oxabl_lsp/src/read_only.rs`). When a 33rd is announced, the oldest one that is served stops being served and loses its text. A walk through the history of a file opens many old revisions, and each holds its text. The server keeps at most 1,024 announcements (`MAX_KNOWN`); the oldest leaves first.
- `didChange` applies to the text of a served document. `didClose` forgets it and its announcement.

## The VS Code extension

`src/clients.ts` adds to the selector of each language client one entry for each scheme of `READ_ONLY_SCHEMES` in `src/readOnly.ts` (`git`, `gitlens`), each with the pattern of the workspace folder of the client, so a document outside every folder does not match. The file of the document is the path of its URI. `viewedFile` checks that it is absolute and inside a root of the client.

The client has a `didOpen` middleware. For a document that is not a `file:` document it sends `oxabl/readOnlyDocument`, waits for the send, and then lets the library send `didOpen`. A document that `viewedFile` refuses is not sent at all.

A window with several folders has a client for each folder (`vscode-extension.md`). A read-only document goes to the client of the folder that holds its file.

## Tests

- `crates/oxabl/tests/read_only_lsp.rs` runs `oxabl lsp` over stdio with `git:` URIs: the same tokens as a file with the same text, the text of the document and not of the buffer of its file, a file that is not on disk, links resolved from the root of the file, outline and folding, no diagnostics, the open buffer, the workspace symbols and the outline of the file unchanged, `null` for each request that is not served, the root and the limit.
- `clients/vscode/src/readOnly.test.ts` tests which documents the client sends and the path it names.
- The scenario `diff-view` of `clients/vscode/test/e2e` opens a real Git diff in VS Code and compares the colours of both sides line by line (`clients/vscode/test/e2e/README.md`).
