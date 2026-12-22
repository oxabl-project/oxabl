# The transaction view

The view shows where each transaction block and buffer scope of a file starts and ends, how they nest, and why a block is a transaction. It puts no text in a line and moves no code. The transaction inlay hints (`docs/design/inlay-hints.md`) did both, so the VS Code extension now turns them off by default.

## The request

`oxabl/transactionBlocks` answers for one file. Its types are in `oxabl_daemon_protocol`. The daemon serves it by path with byte spans. `oxabl lsp` serves it by `textDocument.uri` with ranges. It needs no lint rule.

The answer has:

- `blocks`, a list in source order in which a block comes before the blocks inside it. `parent` is the index of the closest transaction or unknown block around an entry. A buffer scope is never a parent, and the buffer scope of a transaction block has that block as its parent.
- `unknownScopes`, the buffers whose scope is not known, each with the reason.
- `incomplete`, why a line that no entry covers is not known to be outside a transaction. It is absent when the file shows every answer.

Each entry has a `kind`, the `range` of the block, the `headRange` of its header, the `excludedRanges` of the routines written inside it (they are not part of the block), a `label`, a `reason`, `inTransaction` (the statements of the block run in a transaction), `causeRange` (what made an implicit transaction: its first update, or a read with `EXCLUSIVE-LOCK`, which can be in the header), `causeFile` (the file and the place of that statement, when another file wrote it: an include, or in a selected include context an include inside the shown one; `causeRange` is then absent) and `locks` (the database tables that statements of the block lock, with the strongest lock). What called code locks is not listed. A `CAN-FIND` keeps no record, so it adds no lock. A buffer scope entry also names the buffer and its table.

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
- No place for the cause: a preprocessor name or an include argument wrote it.
- No answer for the file (diagnostics are off, the server is older, or none arrived yet).

The commands read the last answer of the file. They start no analysis.

## Not done

Sticky scroll of the header, the mark at the moment an edit begins a transaction, and folding of transaction blocks (#700) are not part of this.
