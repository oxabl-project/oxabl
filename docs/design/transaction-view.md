# The transaction view

The view shows where each transaction block and buffer scope of a file starts and ends, how they nest, and why a block is a transaction. It puts no text in a line and moves no code. The transaction inlay hints (`docs/design/inlay-hints.md`) did both, so the VS Code extension now turns them off by default.

## The request

`oxabl/transactionBlocks` answers for one file. Its types are in `oxabl_daemon_protocol`. The daemon serves it by path with byte spans. `oxabl lsp` serves it by `textDocument.uri` with ranges. It needs no lint rule.

The answer has:

- `blocks`, a list in source order in which a block comes before the blocks inside it. `parent` is the index of the closest transaction or unknown block around an entry. A buffer scope is never a parent, and the buffer scope of a transaction block has that block as its parent.
- `unknownScopes`, the buffers whose scope is not known, each with the reason.
- `incomplete`, why a line that no entry covers is not known to be outside a transaction. It is absent when the file shows every answer.

Each entry has a `kind`, the `range` of the block, the `headRange` of its header, the `excludedRanges` of the routines written inside it (they are not part of the block), a `label`, a `reason`, `inTransaction` (the statements of the block run in a transaction), `causeRange` (what made an implicit transaction: its first update, or a read with `EXCLUSIVE-LOCK`, which can be in the header), `causeFile` (the file and the place of that statement, when another file wrote it: an include, or in a selected include context an include inside the shown one; `causeRange` is then absent; `oxabl lsp` gives it a URI, the one that go to definition gives for that file, also behind a link) and `locks` (the database tables that statements of the block lock, with the strongest lock). What called code locks is not listed. A `CAN-FIND` keeps no record, so it adds no lock. A buffer scope entry also names the buffer and its table.

| Kind | The block |
| --- | --- |
| `explicit` | Has the `TRANSACTION` keyword. |
| `implicit` | A `FOR`, `REPEAT`, `DO ON ERROR` or internal procedure that TX001 reports. |
| `procedureWide` | The main block that TX002 reports. |
| `subtransaction` | A transaction block inside a transaction block of the same routine. |
| `unknown` | May be a transaction block, or is one whose kind the rules do not give. |
| `bufferScope` | The scope of a buffer of a database table. |
| `tempTableBufferScope` | The scope of a buffer of a temp-table. |

## The view says what the rules say

The facts come from one run of the scope analysis, the run of the inlay hints (`oxabl_pipeline`). `implicit` and `procedureWide` are the selections of TX001 and TX002 (`oxabl_lint::hints`). The language server keeps the hints and the blocks of a file together, so one text is analysed once for both.

A kind that the rules would not give is `unknown`:

- A file the rules do not judge (a recovered parse, an include that did not arrive, too many references): each block that can be a transaction block and has no `TRANSACTION` keyword is `unknown`, and no buffer scope is named.
- An update of a table that the loaded schema does not show, or with no schema.
- The routine block of a function, method, property accessor or `ON ... DO` trigger with an update, and of a trigger procedure.
- A block that updates the database inside a block whose status is `unknown`. `inTransaction` stays true.
- A block with a statement the model cannot read (a dynamic buffer method, a skipped statement).
- In a class, a buffer scope that no `DO FOR` or `REPEAT FOR` writes.

A file that reaches encrypted source has no entry at all, and `incomplete` says why, because the lint run reports nothing else of such a unit.

A call does not make its caller a transaction block, so it gives no `unknown`. A transaction that a caller of the file opened is not in the answer.

In an include file read alone, the main block belongs to the includer, so `incomplete` is set. With a selected include context, the blocks come from the root, as the diagnostics do. A block is in the answer only when its start and its end are both in the file. The main block of a root file is the whole file: an include reference can be its first or its last text. A transaction or unknown block that lines of the file run in, and that has no entry, sets `incomplete`.

## VS Code

- **Gutter.** One bar for each level of nesting, over the lines of the block. The color gives the kind: transaction, unknown, database buffer scope, temp-table buffer scope. A transaction or unknown block also has a mark in the overview ruler.
- **Hover.** On the header of a block and on the update that made it a transaction: the kind, the reason and the locked tables.
- **Status bar.** The outermost transaction around the cursor: `In a transaction: FOR EACH customer (implicit, line 40)`. Else `Transaction unknown`, or `No transaction`. A click goes to the header.
- **Tree.** "ABL Transactions" in the Explorer lists the blocks as they nest.
- **Commands.** `oxabl: Go to Start of Transaction` and `oxabl: Go to Statement That Began the Transaction`, see "Navigation".
- **A new transaction.** A background on the header and the update when an edit begins one, see "The moment a transaction begins".
- **Setting.** `oxabl.transactionView.marks`: `all` (default), `transactions` (no bars for buffer scopes) or `off`. The setting hides marks; the status bar and the tree stay. It is on by default, because the view takes the place of the transaction hints, which are now off.

The client asks again when the diagnostics of the file change and after the person switches to it. A cursor move reads the last answer and asks nothing.

## Navigation

Both commands act on the outermost block around the cursor, which is where the transaction starts. A subtransaction starts no transaction.

| The outermost block | Start of the transaction | Statement that began it |
| --- | --- | --- |
| `explicit` | Its header | Its header |
| `implicit`, `procedureWide` | Its header | `causeRange`, or `causeFile`, which opens that file |

Every other answer is a message and the cursor stays:

- No block around the cursor: no transaction, or, in an `incomplete` answer, oxabl does not know, with the reason.
- An `unknown` block: it may have started the transaction of the blocks inside it, so no header is a safe start.
- A `subtransaction` with no block around it: the block that started the transaction has no entry.
- No place for the cause (`causeFile` is `null`): a preprocessor name or an include argument wrote it.
- No `causeRange` and no `causeFile` field at all: the server is of daemon contract 12, which does not say where a statement of another file is. The message says that this server does not know.
- No answer for the file (diagnostics are off, the server is older, or none arrived yet).

The commands read the last answer of the file. They start no analysis. They never go by the lines of an older text:

- After an edit, and until the answer for the new text is there, a command says that oxabl has not analysed the last edit. So does a click on the status bar or on a row of the tree. The ranges are not carried over the edit, as the marks are: an edit can also change which block the cursor is in.
- When the cause is in an include that has unsaved changes, the command asks for a save.

## The moment a transaction begins

When an edit turns a block that started no transaction into one that does, the header of the block and the statement that made it one get a background and an outline. An explicit transaction has its header only, and so has one whose statement is not in the file. No text is added and no line moves. The hover of a mark says that the transaction began since the last edit.

The comparison is `beginningsOf` in `transactionBeginnings.ts`: the last complete answer of the file, the new one, and the edits between them.

- **A transaction begins** at an `explicit`, `implicit` or `procedureWide` block with no block around it. A subtransaction and a block inside an `unknown` block begin none. A subtransaction that an edit leaves with no transaction around it begins one.
- **The same block.** A block is the block whose header starts where the new header starts, once the edits are undone. The label can change: `EXCLUSIVE-LOCK` added to a header leaves the block the same. The main block of a file is always the same block.
- **A block that an edit wrote** is new text, not a block that turned into a transaction, and gets no mark: a typed or pasted block, or a header that a formatter replaced with the lines around it. A paste of many blocks marks none of them. It can mark the main block, when the pasted code makes the whole procedure a transaction. A replacement of the first token of a header, such as a change of its keyword case, keeps the block.
- **Unknown.** A block that was `unknown`, or inside an `unknown` block, was not known to start no transaction, so it gets no mark when it becomes known. An answer with `incomplete` adds no mark and removes none, and the next complete answer is compared with the last complete one. So the syntax errors of code as it is typed mark nothing and lose nothing. An include file read alone is always incomplete, so it gets no mark.
- **Open.** The first complete answer of a file marks nothing: there is nothing to compare with.
- **Undo and redo** bring back a text that the developer had, so a comparison that spans one marks nothing.
- **Other causes.** A block that turns into a transaction with no edit of its file, such as an edit of an include that it uses, gets its mark.

A mark goes away, and does not come back for that transaction:

- When the cursor leaves the block, after it was in it. The cursor is the one of the active editor. The mark belongs to the file, so it goes from every editor of the file. A cursor that another editor of the file holds in the block does not keep it: the person does not work there.
- When the person saves the file. A save that the editor makes by itself (auto save) is not one. A save also makes the saved text the text to compare with. When no edit came after the last complete answer, that answer is of the saved text. Else the saved text has no answer yet: the next complete answer is only what later ones are compared with, so it marks nothing, also for an edit made between the save and that answer.
- When the block no longer starts a transaction.
- When the file closes or its server restarts.

After 1,000 edits with no complete answer, the client forgets the last one and starts again at the next.

**Setting.** `oxabl.transactionView.markNewTransactions`, `true` by default. The view is on by default because it moves no code (the hints that move code are off), and the mark moves none either: it appears only after an edit that began a transaction, and it goes away by itself. It is its own setting so that a person can keep the bars and not have a background appear while they type. `oxabl.transactionView.marks: off` turns every mark of the view off, this one too.

## Sticky header and folding

The header of the block at the top of the window is the header of its transaction, so a developer deep in a block can see where it starts.

VS Code builds sticky scroll from the outline first (`editor.stickyScroll.defaultModel`, `outlineModel`). Measured in VS Code with the outline model, a cursor deep in a block that is longer than the window had:

| File | Cursor in | Sticky lines |
| --- | --- | --- |
| No symbol | `DO TRANSACTION:` | the header (VS Code does not use an empty outline) |
| With symbols | a `FOR EACH` of the main block | none |
| With symbols | a `DO TRANSACTION:` of a procedure | the `PROCEDURE` line only |

The outline holds no blocks (`docs/design/document-outline.md`), and this view does not put them there. So the extension sets `editor.stickyScroll.defaultModel` to `foldingProviderModel` for `[abl]` in `configurationDefaults`. The folding ranges of oxabl hold the blocks and the procedures (`docs/design/folding-selection.md`), so all three cases hold their headers. A person who wants the outline model back sets it for `[abl]` in the settings.

Sticky scroll now also holds the first line of the other ranges that are longer than one line: a long statement, a block comment, an `&IF` branch and a region. The outline and the breadcrumbs do not change.

The main block of a procedure has no header line. When it is the transaction block, the status bar and the tree name it.

A transaction block folds with those ranges, as every block does. The `transaction-view` scenario checks the sticky lines and one fold.
