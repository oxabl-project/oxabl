# oxabl explain

Read this when you need to know what a program does to the database before you change it, or to judge the impact of a table or index change.

```sh
oxabl explain src/update.p
oxabl explain src/update.p:14 --json
oxabl explain src/update.p -I src/inc --schema db/schema
```

- One file per run. `FILE:LINE` (one-based, a line of the file as written) selects the innermost unit at that line; without it every unit is shown.
- Preprocessing is always on. Lines in the output are **expanded** lines (after includes), so they can differ from the file's own line numbers.
- `-I` adds include paths before `oxabl.toml`'s; `--schema` replaces its schema. Without a schema, tables are unknown (`?:name`) and no index is chosen.
- `RUN` targets found on the include paths are followed: their effects show as `transitive` with `via`.
- Exit codes: `0` report, `2` bad line or unreadable file, `3` preprocessing failed, `4` internal panic, `6` JSON serialization failure.

## Text output

From a sample `update.p` that includes `defs.i`, runs `audit.p` and has a `bumpBalance` procedure:

```text
src/update.p (expanded lines)
unit main <main> @1
  direct: read Customer share-lock(default) once @5 index=CustNum (primary; tie=none; whole=true; equality=0; range=false)
  direct: read Customer exclusive-lock once @9 index=CustNum (unique-equality; tie=none; whole=false; equality=1; range=false)
  direct: update Customer n/a once @11
  summary: complete
  transitive: read Customer exclusive-lock once
  transitive: read Customer share-lock(default) once
  transitive: update Customer n/a once
unit procedure bumpBalance @13
  direct: read Customer exclusive-lock once @15 index=CustNum (unique-equality; tie=none; whole=false; equality=1; range=false)
  direct: update Customer n/a once @16
  summary: complete
  transitive: read Customer no-lock once via /work/sample/src/audit.p::main
  transitive: read Customer exclusive-lock once
  transitive: update Customer n/a once
```

Each line is `<direct|transitive>: <operation> <table> <lock> <shape> [@line] [index=NAME (reason)] [via ROUTINE]`.

- `direct`: what this unit's own statements do. `transitive`: the unit plus everything it calls, merged per table, operation and lock.
- The `update`s of one statement into one buffer are one line: an `ASSIGN` of ten fields is one update, whose `fields` list the ten and whose line is the first field's. A `CREATE` and the `ASSIGN` after it are two lines.
- A `direct` line can have two kinds of line under it. `fields: read a, b; written c` lists the fields of the effect's own buffer that the statement shows: the `WHERE`, `BY` and `OF` fields of a read, the field of an assignment. `read all` and `written all` stand for a whole record (`UPDATE b`, `IMPORT b`, `BUFFER-COPY` with no `USING` list). `join: CustNum eq customer.CustNum (where)` lists a comparison of a search with a field of another buffer (`where`, or `of` for an `OF` phrase, with `, or` when the comparison is a branch of an `OR`).
- `summary: partial` means the transitive list may miss effects; the `unknown:` lines under it say why.

## Values

| Field | Values |
|---|---|
| unit kind | `main`, `procedure`, `function`, `method`, `constructor`, `destructor`, `property-get`, `property-set`, `trigger`, `db-trigger` |
| operation | `read`, `create`, `update`, `delete` |
| table | a database table; `tt:NAME` a temp-table (direct only); `?:NAME` (direct) or `?NAME` (transitive) a table the schema does not have, or any table with no schema. With a schema loaded, a read or write of such a table makes the summary partial (`unit:unknown-table`, or `unit:unplaced-table` when the name may be a table of the schema that oxabl could not place) |
| lock | `no-lock`, `share-lock`, `exclusive-lock`, `share-lock(default)` (no lock phrase), `n/a` (writes, temp-tables), `unknown` / `unknown(...)` |
| shape | `once`, `per-row` (inside one loop), `nested(N)` (N loops deep). A loop is a record loop (`FOR EACH`, or one that `GET NEXT` or `FIND NEXT` drives) or a counted `DO`/`REPEAT i = a TO b`. A `FOR EACH`'s own read is `once`; a `FIND` inside it is `per-row`. |
| index reason | `use-index`, `contains`, `key-value`, `unique-equality`, `equality`, `range`, `sort`, `primary`, then `tie=`, `whole=`, `equality=`, `range=`; or `rowid`, `table-scan`, `unknown:<why>` |
| partial reason | `unit:<why>` (own effects unknown: `dynamic`, `skipped-statement`, `unknown-table`, `unplaced-table`, `no-schema`, `unexpanded-include`, `recovered-parse`, `too-complex`, `dynamic-field`), `call:<why>` (a call target unknown: `dynamic`, `handle`, `super`, `event`, `method`, `unexpanded`, `not-found`, `unusable`, `ambiguous`, `no-routine`), `bound` (an analysis limit was reached) |

Index choices are estimates of what the compiler picks.

## JSON (`--json`, version 1)

```text
{ "version": 1, "file": "src/update.p", "coordinates": "expanded-lines",
  "units": [ { "kind": "procedure", "name": "bumpBalance", "line": 13,
    "effects": [ { "table": "Customer", "operation": "read", "lock": "exclusive-lock",
                   "shape": "once", "line": 15, "index": "CustNum",
                   "reason": "unique-equality; tie=none; whole=false; equality=1; range=false",
                   "via": null,
                   "fields": { "read": ["CustNum"], "written": [], "all_read": false,
                               "all_written": false },
                   "joins": [ { "field": "CustNum", "other_buffer": "Order",
                                "other_table": "Order", "other_field": "CustNum", "op": "eq",
                                "kind": "where", "line": 15, "conjunct": true } ] } ],
    "summary": { "complete": false, "partial": ["call:not-found"], "recursive": false,
                 "effects": [ { "table": "Customer", "operation": "read", "lock": "exclusive-lock",
                                "shape": "once", "line": null, "index": null,
                                "reason": null, "via": null } ] } } ] }
```

The document also has `relations`, the relations between tables that the joins of this file and the schema show, for the tables that the file touches (see below): `{ "scope": "file", "relations": [...], "warnings": [...] }`. Each relation is the object of `oxabl effects --relations --json` (`pairs` as `{from, to}` objects, `evidenceCount`, evidence with `path`, `root`, `start`, `end`), so one parser reads both. The text output lists them after the units under `relations:`.

`name` is `null` for the main block. A direct effect has `fields` and `joins`: `fields` lists the table's own spelling of each field, and `all_read` and `all_written` are true for a whole record, with `except` naming the fields that an `EXCEPT` list leaves out (absent when there is none); a join has `op` (`eq`, `ne`, `lt`, `le`, `gt`, `ge`, `begins`, `matches`), `kind` (`where`, `of`), the `line` of the comparison and `conjunct` (true when it holds for every record the search finds). A `find` or `can-find` of a database table that runs in a loop may also have `loop_key`: `{"kind": "invariant"}` when every pass asks for the same record, or `{"kind": "row", "on": [...]}` with the names in its key that a record or the counter of the loop gives. It is absent when neither is established. Summary effects have no `fields`, `joins` or `loop_key`, and no `line`, `index` or `reason`; `via` names the first routine called on the way (`<path>::<routine>`). The shape may change before oxabl 1.0: read `version`.

## Call map (`--calls`)

Read this before you move methods out of a large class, or routines out of a program.

```sh
oxabl explain --calls src/orders/Orders.cls
oxabl explain --calls src/orders/Orders.cls --json
oxabl explain --calls src/orders/Orders.cls:12
```

```text
src/orders/Orders.cls (file lines)
method Recalc @4
  calls: Helper @5,6
  called by: Lonely @22,23
  buffer Order (Order): position, read @7
  temp-table ttLine: position, read @8,9
method Helper @12
  called by: Recalc @5,6
  temp-table ttLine: position, write @13,14
  buffer bOrder (Order): position, read, write @15,16,17
method Lonely @19
  calls: Recalc @22,23
  temp-table ttLine: read @22
```

- One row per routine of the file, with the unit kinds of `explain`. The main block of a class has no row when it holds nothing. A line selects one routine and keeps its callers.
- Lines are lines of the file as written, unlike the effects above. A routine or a use that an include brings has the line of the `{...}` reference; a routine also says the include and its line there.
- `calls` and `called by` are calls inside the file. A call through an object or a handle that is not `THIS-OBJECT` is `unresolved`, except `Class:Method()` with the name of the file's own class. Reading a property runs its `GET` with no call edge, and a `SUBSCRIBE` callback has none: a routine with no caller here can still run. `run`, `persistent`, `library`, `remote` and `call` name other programs, `new:` a class that is created, and `unresolved:` a call with no known target and why.
- Buffers and temp-tables are only those of the file level or class level, default buffers included. A buffer that a routine declares, a buffer parameter and `CAN-FIND` of a database table are left out. Two routines that share a name here share state.
- Access: `position` (which record the buffer holds), `read`, `write`, `passed` (`BUFFER b` goes to a call, which may change the record), `unmodelled` (a statement oxabl does not know names it).
- `incomplete:` says why calls or uses may be missing: under the file name for the whole file (`recovered-parse`, `unexpanded-include`, `too-many-calls`), under a routine for that routine.
- No other file is searched: callers outside the file are not listed. `oxabl unused` searches the workspace.

```text
{ "version": 1, "file": "src/orders/Orders.cls", "coordinates": "file-lines", "incomplete": [],
  "routines": [ { "id": "method:Recalc", "kind": "method", "name": "Recalc", "line": 4,
    "calls": [ { "id": "method:Helper", "lines": [5, 6] } ],
    "called_by": [ { "id": "method:Lonely", "lines": [22, 23] } ],
    "programs": [ { "name": "audit.p", "kind": "run", "lines": [9] } ],
    "classes": [ { "name": "orders.Total", "lines": [10] } ],
    "unresolved": [ { "name": null, "reason": "dynamic", "lines": [11] } ],
    "buffers": [ { "name": "bOrder", "kind": "buffer", "table": "Order",
                   "access": ["position", "read"], "lines": [7] } ],
    "incomplete": [] } ] }
```

`id` is the kind and the name (`main` for the main block), with `#2`, `#3` for further declarations of both, such as overloads. A call by name reaches each of them, and its edge then has `"one_of": true`. A routine from an include has `include`: `{ "file": ..., "line": ... }`. A program row of `RUN entry IN h` has `procedure`.

## Index report

`oxabl effects --index-report [--table T] [--json] [PATH]` reads the effects of every file under `PATH` and lists, for each table that a statement touches, the indexes that no search chose (`unused`), the indexes that no known search chose while an unknown search can have (`useUnknown` in the JSON, `use not known` in the text), the indexes that the lint rule `redundant-index` calls redundant, and the searches that read a whole index. A search that oxabl cannot place (a dynamic query, a statement it skips, an include that did not expand) is listed under the gaps and never counts as a use, so an index is `unused` only when oxabl can read every search of the pass; with a gap it is of unknown use. A unique or primary index that no search chose is still listed as `unused`, with the reason it is no candidate to drop (`it enforces the key`): the text adds it to the line and the JSON has `unusedKeys` (`index`, `note`). When `PATH` is a folder or a file inside the workspace, the report reads only those files: it begins with `partial report: N file(s) read ...`, `unused` then means that no search in the files read chose the index, and the JSON has `partial: true` and `filesRead`. It needs a schema: exit 2 without one, and for a table the schema does not have. `--json` has `version` 1. The text shows each place as `path:line`; the JSON gives its byte `start` and `end` in the file.

```sh
oxabl effects --index-report --table Customer src
```

## Relations

OpenEdge has no foreign keys, so oxabl guesses the relations between tables. A relation goes from a table `from` to the table `to` that holds a unique key, with the pairs of fields, a confidence (per mille) and its evidence: an `OF` join (600), an equality of a `WHERE` that holds for every record found (300 for each unit, at most five units), and field names of `from` that match every field of the key (500). The evidences combine as independent. A join whose other side is no unique key is no evidence. `explain` gives the relations of one file; `oxabl effects --relations [--table T] [--json] [PATH]` gives those of every file under `PATH`, with the places of the evidence.

```sh
oxabl effects --relations --table Customer src
```

`oxabl-relations.toml` beside `oxabl.toml` confirms or rejects a relation by table and field names:

```text
# oxabl-relations.toml
[[confirm]]
from = "OrderLine"
to = "Order"
fields = [["OrderNum", "OrderNum"]]

[[reject]]
from = "Item"
to = "Category"
fields = [["Cat", "Cat"]]
```

A confirmed relation has confidence 1000. A rejected one stays in the answer with confidence 0, and completion never offers it. An entry that names an unknown table or field, or fields that cover no unique key, is a warning in the answer.

Docs: https://docs.oxabl.org/toolchain/commands/explain/
