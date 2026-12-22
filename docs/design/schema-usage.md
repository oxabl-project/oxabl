# Schema usage

This document says where a workspace reads and writes each table, field and index of the schema, and how a client asks. The facts come from the database effects of each file (`docs/design/field-effects.md`) and from the names that its semantic pass binds (`Semantic::lookups`). The code is `oxabl_pipeline::usage`, the daemon methods `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage` (`crates/oxabl_daemon/src/usage.rs`), and the command `oxabl effects --index-report`.

## The rows of a file

A `FileUsage` is what one root file keeps. It is built from the `FileEffects` of the analysis, the lookups of its semantic pass and the `ExpandedFile`, which places each span of the expanded text in the file that wrote it (`FileUsage::of`). A row keeps ids and byte places, no names:

| List | Row |
|---|---|
| `effects` | The table, the operation, the lock, the read kind, the shape, the access (index, reason, tie break, whole index), the fields of the statement, and the place of the statement. |
| `fields` | One reference to a field: table, field position, place of the written name, write or read, abbreviated, qualified, and the length of the written name. |
| `records` | A statement that covers a whole record or a field list (`BUFFER-COPY`, `EXPORT`, ...). |
| `tables` | A table named in the text, such as `FIND cus` or `DEFINE DATA-SOURCE ds FOR customer`. |
| `joins` | A comparison of two fields of two tables in a phrase. |
| `names` | A name of a field that is no access of it: in an `EXCEPT` list, or through a temp-table that copies the field with `LIKE`. |
| `unknowns` | A gap (below). |

A table is its `TableId` of the schema and a field or index is its position in the table. The ids hold for one schema revision. A change of the schema makes the next workspace pass a full pass, so a kept row never meets another schema. A temp-table has no row: the index is about database tables.

A place is a file (the root, or an include that holds a row) and a byte span in the text of that file. A span that no file writes (the value of a preprocessor name) has no place. The row is dropped and the unit gets a gap: `unplaced` for a search (an effect row), `unplaced-name` for a field, a table name, a record statement or a join.

### Names with no effect

Many statements name a table or a field and read or write no record: `DEFINE DATA-SOURCE`, `DEFINE QUERY`, `LIKE`, `ON ASSIGN OF`, `TRIGGER PROCEDURE`, `IF AVAILABLE`. The effects have no row for them, so semantic resolution keeps each place where it binds a schema table or a field of one. `FileUsage::of` makes a `tables` row or a `fields` row for each such place that no row from the effects holds. A local temp-table or buffer of the same name is no use of the schema table. The effects walk also gives no field use for a field of a `FORM`, a `DEFINE FRAME`, a column of a `DEFINE BROWSE` or a `REPOSITION`, a field that a data source lists in `KEYS`, a field of `RELATION-FIELDS` or `PARENT-ID-RELATION`, a field that an index of a `LIKE` temp-table lists, and the field of `ON event OF table.field`. Their rows come from the lookups too.

A bare name in a `FORM` or a `DEFINE FRAME` takes its field as the compiler chooses it: from a record of an enclosing block, else from a record that the code used before, else from any table or temp-table. A column of a browse takes it from the records of its query. When two records have the name, no field is named and the unit gets a gap `unknown-table`: the compiler refuses such a program, so the records that oxabl saw are not the records that the compiler sees.

A name in an `EXCEPT` list and a name through a temp-table that is `LIKE` a table make no `fields` row: the program does not access the field, and hover, `fieldUsage` and find references do not count them. The program does not compile without the field, so they are `names` rows, which only a change of the schema reads (`UsageUses`, DF013 and `oxabl db check`).

A table with a database qualifier (`db.table`) that resolution reads as a field of an unknown record, as in `AVAILABLE db.table` and `BUFFER db.table`, is a use of the table. The parser keeps only a part of the name in `ON ASSIGN OF db.table.field`, `TRIGGER PROCEDURE FOR ASSIGN OF db.table.field` and `ON event OF table.field`, so resolution reads the whole name from the text.

A statement that the parser skips, or whose text it does not keep, binds nothing. A table name in that text that no row holds at that place is a gap `skipped-statement`.

A file keeps at most 262,144 rows. Past that it keeps no more and gets a gap `truncated`. A root keeps places in at most 65,000 files.

### Where the effects come from

`LintPipeline::with_usage(true)` makes an analysis hand its shared facts to a sink after the semantic pass. The sink asks for the effects (the facts the strict rules read, computed once for the run) and turns them into a `FileUsage`. `LintResult::usage` gives it. The effects themselves are not kept. No second lex, parse or analysis runs. A run with no schema keeps nothing. A pipeline that is not asked pays nothing.

## Gaps

A row cannot show everything. A gap is a unit or a file that can touch any table in a way the rows do not show:

| Gap | Cause |
|---|---|
| `dynamic` | A dynamic query or buffer can name any table. |
| `dynamic-field` | A field is named at run time. |
| `skipped-statement` | The parser skipped a statement that can name a table, or did not keep a part of a statement that names one. |
| `unexpanded-include` | An include did not expand. |
| `recovered-parse` | The parse recovered from an error. |
| `too-complex` | The file is past the analysis limit. |
| `unknown-table` | A table name the analysis could not place and the schema may have: the name of two or more tables by its leading part, a name that an unread include or an unread base class can define. The search is not in the rows, or, for a table of the schema in a class with an unread base class, it is listed as an unknown search and is no known use. A name that is no table and no leading part of one (a table of another database) is no gap. |
| `unplaced` | A search comes from text no file writes. It can have chosen any index. |
| `unplaced-name` | A field, table name, record statement or join comes from text no file writes. The search that holds it has a place and a known index, so no index is unknown for it. |
| `truncated` | The file has more rows than it keeps. |

`unexpanded-include` and `recovered-parse` are also gaps of the file, with no unit: an include whose text is missing from the expansion, and a parse that skipped text, can use any table (`FileUsage::of`, `FileUsage::note_recovered_parse`). A file that the pass could not analyse is a gap too. A gap is never a use and never a proof that nothing uses a name. An answer lists the gaps beside its rows.

## Names that are not sure

With two or more databases, a row says how its statement names the table (`how`: `qualified`, `bound` or `unqualified`), whether the written name is a proper prefix (`abbreviated`) and whether a database with no file could hold the name (`noFile`). The builder also keeps a doubt list (`FileUsage::doubts`) from the names of the semantic pass. A name that a database with no file could hold, or that the bound buffers leave open, has a doubt for each table it may be. A doubt of a candidate is a `names` row of the table with `noFile` or `notCertain`, beside the gap of the use. It is information: it is in no other list, so no count of units and no place to rename reads it, and no consumer takes its absence as "not used". An answer about a table counts the doubts of that table in `noFileUses` and `notCertainUses`, and `noFileUses` also counts the names of the workspace that no table answers (`audit.acct`, or a name that no database with a file holds).

Each name that asks the schema also has a lookup row (`FileUsage::lookups`): its unit, the place of its table or sequence part, the lookup key, what it meant and what the bound buffers gave it. A name that names no database has a row for each of its two keys. A sequence name, a `LIKE`, a run-time literal and a name that nothing holds have a lookup row and no record row. A run-time literal has no table-name row either, so a rename does not edit the string. A schema change reaches a use by these rows ("Lookup keys" in `multi-database.md`).

With two or more databases, `UsageIndex::abbreviation_conflicts` (added names) and `removal_conflicts` (removed tables and sequences) find the uses by these rows and judge each one: the name is looked up again under the schema after the change, with the row's binding, and the two answers are compared (`usage/judge.rs`, "The judge" in `multi-database.md`). For added names that schema is the current one plus the names (`Schema::with_names`). The kinds are `ambiguous`, `rebinds`, `breaks` (the name means nothing after the change) and `unsure`. One place of a program is one conflict.

## The index

`UsageIndex::build` groups the rows of all files of a workspace pass by table, in one walk over every row. It is built once for each pass, on the first request that needs it. An answer reads the rows of one table: one hash lookup, then those rows. Nothing is quadratic in the number of tables, fields, files or rows. `usage_scaling` counts the rows that the walk and the abbreviation check read (`ROW_STEP`) for 1,000 and for 4,000 files and fails when the second count is more than 4.5 times the first.

The answers:

- `table_usage`: the units that touch the table, in the order of their root path and position, each with its effects. A unit that only names the table has one effect of operation `names` for each of those places. A window (`offset`, `limit`) cuts the list. The gaps come with it.
- `field_usage`: each reference to the field, and each record statement whose list covers it (`whole_record`). The gaps come as one line for each kind: the number of files and the first three.
- `index_usage`: for each index, the known searches that chose it, the searches that read it whole, `unused`, `use_unknown` and `redundant_to`. `unused` means that no search chose it and that every search of the pass is known: the table has no search with an access the model cannot name, no gap can hold a search (a dynamic query, a skipped statement, an include that did not expand, a recovered parse) and every file was analysed. When no known search chose an index but one of those exists, `use_unknown` is true and `unused` is false: the index is not known to be unused. A search with an unknown access is listed apart, and so is each gap that can hold a search (`GapKind::can_hold_search`: not `dynamic-field` and not `unplaced-name`, which name no search, so `index_report` lists neither). An unknown search is never a use and never a non-use. An inactive index and a word index are neither: no search can choose them. The gaps as searches of any index are made once for each index (`GAP_STEP` counts them), and `index_choice`, which the `.df` rule DF008 asks through `SchemaUses::index_chosen`, counts the effect rows of the table and makes no `SearchUsage`.
- `index_report`: the unused, the redundant, the whole-index searches and the indexes of unknown use of each table that a statement touches. A table that no statement touches is counted, not listed. The report counts each known search and makes a row only for a search that reads a whole index (`UsageIndex::index_usage_whole`), so a large workspace pays no path and unit label for the searches it does not list; `usage_scaling` counts `SEARCH_STEP` over the report. The text and JSON renderers are in `report.rs`.

`redundant_to` is `oxabl_schema::redundant_to`, the definition that the lint rule DF008 uses, so both call an index redundant or neither does.

## Abbreviated names

ABL accepts a unique leading part of a table or field name. A new name can change what a written part means. The compiler's results, with a field `CustNa` added beside `CustName` and `CustNum`:

| Use | Result | Conflict |
|---|---|---|
| `customer.CustN` | A prefix of three fields: refused (message 3509). | `Ambiguous` |
| `customer.CustNa` | The exact name wins: the use silently means the new field. | `Rebinds` |
| `customer.CustNam` | Still a prefix of one field. | none |
| `customer.CustName` | Written in full. | none |

For a new table `cust`, `FIND cus` is refused (725) and `FIND cust` means the new table. An unqualified use of a field of another table, in a unit that also reads the new field's table, can mean either: the compiler's answer for a prefix that is also a table abbreviation decides nothing, so the use is `Unsure`.

`UsageIndex::abbreviation_conflicts` finds them from the written text of each use. For a new field it reads the field rows of one table, and then the field rows of the units that read that table. For a new table it reads the table-name rows, and the qualifier of a field (`cus.CustName`) is one of them. The analysis resolves an unqualified field only when it is written in full, so an `Unsure` use is a field whose full name the new field takes.

`Occurrence::abbreviated` and `Occurrence::write` of the references search (`docs/design/references.md`) tell the same facts for one referent.

## The workspace pass keeps the rows

A session collects usage only after a client asked for it (`Session::want_usage`, set by each usage request). The first usage request therefore finds a stored pass with no rows. `SessionGenerations` holds a flag `usage`, so a pass that kept none is not current for a session that wants them, and the pass runs again with `LintPipeline::with_usage(true)`. `ConfigKey` holds the same flag, so that full pass starts from no kept part. Every pass after it is incremental: only a file that changed gets its rows again. A session that never asks pays nothing: no pass of it runs the effects analysis for the rows, and `stored_usage_rows` of a pass of such a session is `None`.

The collector of a file is the sink of the analysis (`oxabl_analyze::SharedFactsSink`). An analysis that the pass runs for the dependency edges reaches it through `analyze_from_expanded_sinking`, which asks the shared facts for the effects and runs no lint rule. `KeptFile::usage` holds the `Arc<FileUsage>`. `estimated_heap_bytes` of a pass counts the rows.

`WorkspaceSnapshot::usage` is the `UsageSlot` of a pass: its id and the `UsageIndex` that the first request builds, on its own thread, from `KeptPass::usage_inputs` (the rows of the files in the order of the pass, and the files that gave none). A snapshot that is carried to newer buffers shares the slot. A file that the pass could not analyse is a gap of every table, with the reason of the pass.

## The requests

The daemon methods are `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage` (contract 10, `oxabl_daemon_protocol`). Each answer travels as `Sourced<...>` with the `SchemaIdentity`, the `Freshness` and the `Provenance` of the stored pass, as `oxabl/impact` does. With no schema loaded the answer is `Unavailable("no schema is loaded")`.

| Request | Names | Page |
|---|---|---|
| `oxabl/tableUsage` | `table`, as `Schema::resolve_table` reads it (exact, else a unique prefix) | `limit` units, 200 by default, at most 1,000 |
| `oxabl/fieldUsage` | `table` and `field`, the field as the table reads it (exact, else a unique prefix) | `limit` rows, 500 by default, at most 2,000 |
| `oxabl/indexUsage` | `table` | none; at most 2,000 known searches and 2,000 unknown ones, `truncated` when cut |

A name the schema does not have answers with `table: null` (or `field: null`) and no rows. A page has a cursor, `"<pass>:<offset>"`. The pass is the id of the `UsageSlot`, so a cursor of an earlier pass is `-32801` (`ContentModified`) with the words "the workspace changed; ask again without a cursor", and a text that is no cursor is `-32602`. An edit that no analysis read keeps the pass, and so the cursor.

A request waits for the pass through the same cancellable wait as the references search, so a cancel stops the wait and the pass goes on for later requests. It needs no include path in `oxabl.toml`: the rows come from the files, not from the edges between them.

The language server (`crates/oxabl_lsp/src/usage.rs`) runs each request on a thread of its own, at most four for each workspace (a fifth is `RequestFailed`), with a cancel flag for `$/cancelRequest` and the end of the client. It writes each place of the answer as `location: { uri, range }` (the range in the encoding of the session, from the text of the open buffer, else the file on disk) with the `include` flag beside it, and each `root` as `rootUri`. An answer that is `Unavailable` is an error response with its reason. The capability is `experimental.schemaUsage`.

In test builds only, a request whose text or whose workspace path holds `OXABL-TEST-HOLD:daemon.usage@<ms>` waits in the daemon before it asks for the pass, and a root path with `OXABL-TEST-BOUND:lsp.usage-calls@<n>` lowers the bound of four.

## `oxabl effects --index-report`

`oxabl effects --index-report [--table T] [--json] [PATH]` makes the same rows in the process: the files of `PATH` are found as `oxabl check` finds them, each is analysed once on `-j` threads with `LintPipeline::with_usage(true)`, and `index_report` reads the index. The exit code is 0 for a report, and 2 for a configuration error, no schema, no files, or a table the schema does not have. With two or more databases `--table` takes `database.table`, and a name that more than one table answers is exit 2 with the names to ask with, here and with `--relations`. The JSON has `version` 1, one entry for each table with a finding (`unused`, `unusedKeys`, `useUnknown`, `redundant`, `wholeIndex`, `unknown`), `cleanTables`, `untouchedTables`, the gaps, `filesRead` and `partial`. `unusedKeys` lists the unused indexes that are unique or primary with a `note` (`unique index: it enforces the key`): a search does not choose an index to enforce a key, so `unused` is no advice to drop it, and the text line carries the note. A client that shows `unused` for an index row (`oxabl/indexUsage` has `unique` and `primary`) adds the same words. `partial` is true when `PATH` is a folder or a file below the root of `oxabl.toml`: the report read part of the workspace, the text begins with `partial report: N file(s) read ...`, and `unused` reads `no search in the files read chose it`, because a search outside them can choose the index. Without `--index-report` the command prints its usage and exits 2.

## Relations

OpenEdge has no foreign keys. `oxabl_pipeline::relations` guesses them from the code and the schema, and keeps the evidence of each guess. A `Relation` goes from the table `from` to the table `to` that holds the key. It has the pairs of fields (a field of `from`, a field of `to`, in the order of the key), the unique index of `to` that the pairs cover, a confidence in per mille, a state (`inferred`, `confirmed`, `rejected`) and the evidence.

A relation needs a key. The fields of `to` must cover every component of an active unique index that is not a word index (a join on non-key fields is not a foreign key). A join whose other side is no key is the evidence of nothing.

| Evidence | Where it comes from | Weight |
|---|---|---|
| `of` | an `OF` phrase (`JoinKind::Of`) | 600 |
| `join` | an equality of a `WHERE` that holds for every record found (`JoinKind::Where`, `op` equal, `conjunct`) | 300 |
| `name-match` | every component of a unique index of `to` is a field of `from` with the same name and a type that holds the same values (the same type, or `integer` and `int64`), and `from` is not `to` | 500 |

The confidence folds the evidence as independent: `1000 - 1000 * prod((1000 - w) / 1000)`, in integer per mille. Only the first five code evidences (`of` first, then `join`) count, and each one is a different unit: a unit that joins two tables twice is one evidence. So an `OF` and a name match give 800, and a name match alone gives 500. A relation keeps at most 20 evidences, the strongest first; `evidence_count` has all of them. A confirmed relation is 1000 and a rejected one is 0.

The code evidence is one pass over the `JoinRow`s of the pass: the rows of one search (the phrase that holds the comparison: each `JoinRow` keeps the index of the effect row it came from, so two phrases of one statement are two searches, even on two buffers of one table) and one pair of tables are grouped, each group is tried in both directions, and a group gives a relation for each key that its pairs cover. So `a = a` in one statement and `b = b` in another make no evidence for the key `(a, b)`. A unit keeps one evidence of a relation, and a written join counts once: an include that several roots expand gives one evidence, with the first root by name. The name match counts the field names once, files each key under its rarest field name, and looks up each field of each table in that map, so a candidate key is one step (`relations.name_step`), and the work is the fields plus the candidates, not the tables times the keys. A field name that leads more than 8 keys (`Id`, `Code`: every table has a key of that name) gives no name match: it says nothing about which table a field points to, and each table that has the field would pair with each key. A key that few tables lead and many tables use (`CustNum`) stays, with one relation for each table that has the field. Two tables that share a name, in two databases, give no name match: they are copies of one table. Two bounds hold the rest: at most 50,000 relations and 4,000,000 candidate keys. Past a bound the name matches stop and `Relations::truncated` is true.

### The overrides file

`oxabl-relations.toml` beside `oxabl.toml` confirms or rejects relations:

```toml
[[confirm]]
from = "OrderLine"
to = "Order"
fields = [["OrderNum", "OrderNum"]]

[[reject]]
from = "Item"
to = "Category"
fields = [["Cat", "Cat"]]
```

The names are the schema's, in any case. With two or more databases a relation names its tables `db.table`, and it can join tables of two databases, because code can. An entry then writes `db.table` too; a name with no database means the one database that holds it, and a name that two databases hold is a warning. `fields` has the pairs (a field of `from`, a field of `to`) and must cover a unique key of `to`. A confirmed relation is 1000 and needs no other evidence; a relation the evidence did not show is added. A rejected relation stays in the answer with its evidence and confidence 0, and completion never offers it. An entry that names an unknown table or field, or fields that cover no key, is a warning in the answer, never a relation. A file that does not parse, or is larger than 4 MiB, is one warning and no entry. A list or a key that is not `confirm`, `reject`, `from`, `to` or `fields` does not parse, so a misspelled list is a warning and never an empty file. Each list keeps at most 10,000 entries; the rest are a warning. A relation that is both confirmed and rejected is rejected.

### `oxabl/relations`

The daemon method `oxabl/relations { table? }` answers `Sourced<RelationsResponse>` with the `SchemaIdentity`, the `Freshness` and the `Provenance` of the stored pass, the relations (at most 5,000, the most confident first), `total`, `truncated` and the `warnings` of the overrides file. With `table` (as `Schema::resolve_table` reads it, or `db.table` with two or more databases) the answer holds the relations that have the table on either side. The method adds types to the protocol and changes no shape that exists, so the contract stays 10. A request asks for the usage rows like the usage requests do (`Session::want_usage`), waits for the pass through the same cancellable wait, and never starts a pass of its own for later requests.

The relations are made from the join rows of the pass once for each pass, on the first request that needs them. The slot of the pass keeps them with the stamp of `oxabl-relations.toml` (the directory of `oxabl.toml`). Each request compares the stamp with the file, so a change of the file changes the next answer with no new pass, with or without a client that watches files.

### In `explain` and on the command line

`oxabl explain --json` has a `relations` object with `scope: "file"`, whose relations are the objects of `oxabl effects --relations --json` (`relation_json`): the relations that the joins of this file and the schema show, from `Relations::infer_touching(schema, the joins of this file, overrides, the tables of this file)`: a relation is listed when one of its tables is a table that a row of the file names, so a file that touches no table has none, and the name match counts no candidate for the other tables of the schema. The text output lists them under `relations:` after the units, when there are any. `oxabl effects --relations [--table T] [--json] [PATH]` reads every file as `--index-report` does and gives the relations of the workspace, with the place of each evidence.

## Join completion

The completion of joins (`docs/design/completion.md`, "Joins") reads the relations of the last workspace pass that the background job of the pass has built (`oxabl_daemon::usage::latest_relations`: it never starts a pass, never builds the index or the relations, and never waits for a build) and, when there are none yet, the relations that name matches give. The job (`oxabl_daemon::usage::after_pass`) starts when a pass that kept usage is stored: one job for each pass at a time, it builds the usage index and then the relations, and it ends before a step when its pass is no longer the stored one or an edit has moved the session. A request for the relations (`oxabl/relations`) builds them on its own thread when the job has not. When another thread is building them, the request waits for it and looks at its cancel flag every 20 ms, so `$/cancelRequest` ends the wait (the thread that builds does not stop: the build is bounded). The index of a pass is collected and built in one initialiser, so a request and the job that race for it collect the rows of the pass once. A completion right after `WHERE` or a record name asks the session to keep usage, so the first pass after it has the joins. The daemon keeps the name-match relations for one schema revision and one state of the overrides file.

## In the editor

Three things in the editor read the last workspace pass. None starts a pass or waits for one (`oxabl_daemon::usage::latest`); each is silent while no client asked for usage, because the pass then kept no rows.

- **Hover.** The hover of a table or a field of the schema, in ABL and in a `.df` document, ends with a line from the counts that the index keeps for each table and each field (made in `UsageIndex::build`, so a lookup is one hash lookup): `Used in 2 units: 1 read, 1 write (last workspace pass)`. A unit is a main block, procedure, function or method of a root file. The table counts its effects and the units that name it or one of its fields (a unit that reads a field of a parameter buffer uses the table); the field counts the units that name it and the units with a statement that covers it as part of a record (`BUFFER-COPY`, `EXPORT`), the same statements that `fieldUsage` lists; a unit counts once. A field that a record statement covers makes `field_counts` walk the rows of its table, so the other fields keep the one hash lookup. `No use found in the last workspace pass` is the line for a name no unit uses, with `, and some files could not be read` when the pass could not analyse a file, or `, and some code cannot be analysed` when it has another gap (a dynamic query, a skipped statement): a name is not proved unused by code that was not read. The names are exact (`Schema::table_id`, `Table::field`): a `.df` document that adds `CustNa` or `cust` gets no line from `CustName` or `customer` of the pass. `usage_line` makes the line for both hovers. The hover of ABL code gives it the table and the field that the name resolves to, by `db.table` with two or more databases, so two databases with a table of one name have their own counts; the hover of a `.df` document reads them from its title line (`schema_hover::subject`). An ambiguous name has no usage line. Neither hover builds the index, and neither waits for a build: both read an index that a request or the job of the pass already built (`usage::latest_built`), so the line is missing until then, as the completion's join items are.
- **DF008.** `SchemaUses::index_chosen` says whether a search of the workspace chooses an index. A search that chooses it adds `; a search of the workspace chooses it, so check the access before you drop it` to the message. No such search, with no unknown search or gap in the pass, adds `, and no search of the workspace chooses it`. With an unknown search or a gap the answer is not known and the message is the plain one.
- **DF012.** `SchemaUses::breaking_uses` gives the uses that a new name makes ambiguous or rebinds, as `path:line` (`1 use would break, such as a.p:3`). The rule asks once for all the new names of a file (`breaking_uses_of_each`): with two or more databases each name is judged on its own, under one copy of the schema that holds all of them, so the cost does not grow with a copy for each new table. It is `UsageUses`, an adapter over the index and the schema of the pass, which reads each file once to place a use on a line. An `Unsure` use is not counted. The conflicts of a new table name come from the table-name rows indexed by the text that was written (made on the first call, one walk over the rows): a name reads its own prefixes and the rows written so, never every row, so a document that adds many tables costs the walk and a lookup for each name. A new field reads the uses of its table, which it names in full (`index_chosen` names its table in full too): a table that the document adds is no abbreviation of a table of the pass.

The `.df` lint runs on its worker with the usage of the last pass at the time it starts. A document that was linted before a pass kept usage has the plain message until its next lint.

## Tests

- `crates/oxabl_pipeline/tests/integration/usage_index.rs`: the rows of real analyses, the answers, the report, and the abbreviation conflicts (Ambiguous, Rebinds, Unsure, and each use that is left alone), also for a use in an include.
- `usage_scaling.rs`: the inner steps of the build and of the conflict check for 1,000 and 4,000 files, with the number of used tables growing with the files.
- `crates/oxabl_pipeline/tests/integration/relations.rs`: each kind of evidence and its weight, the bound of five units and of 20 kept evidences, a key that two fields make (in one statement, and in two), an include that three roots expand, a name match with no unique index, a join whose other side is no key, the overrides file (confirm, reject, a warning for each bad entry, a file that does not parse, the bound of entries), the types of a name match, and the inner steps of the name match for 1,000 and 4,000 tables, also when every table has a key of one shared name.
- `crates/oxabl/tests/lsp_tests/completion_joins_lsp.rs`: the join and `OF` items through `oxabl lsp`, with the evidence of a pass, the overrides file, and a held pass that the request does not wait for.
- `crates/oxabl_pipeline/tests/integration/usage_uses.rs`: the counts of a table and a field, a gap in the pass, the `path:line` of the uses that a new field or table breaks (with `Unsure` left out and a file that cannot be read), and `index_chosen`. `usage_scaling.rs` also counts that the new tables of one document cost one walk.
- `crates/oxabl/tests/lsp_tests/schema_usage_hover_lsp.rs` and the cases of `df_document_lsp.rs`: the hover line in ABL and in a `.df` document, DF012 with the place of a use, and DF008 with the choice of a search.
- `crates/oxabl_daemon/tests/integration/relations.rs`: `oxabl/relations` over a pass (the evidence with its places, the stamps), the table filter, an edit of `oxabl-relations.toml` that changes the next answer while the cursor of the pass stays good, and that a session that never asks keeps no usage.
- `crates/oxabl/tests/cli_tests/effects_cli.rs` and `explain_fields_cli.rs`: `oxabl effects --relations` (JSON and text, one table, the overrides file) and the `relations` of `oxabl explain`.
- `crates/oxabl_daemon/tests/integration/usage.rs`: the three answers as data, the cursor, the cancel, the cross-check with the `effects` tool (the same routines) and with find references (the same places for a field), that a name with no statement on a record is a use, and that a session that never asks keeps no rows.
- `crates/oxabl/tests/lsp_tests/schema_usage_lsp.rs`: the same through `oxabl lsp`, with the locations, the bound of four requests and the cancel.
- `crates/oxabl/tests/cli_tests/effects_cli.rs`: the report on a fixture with a used index, an unused index, a redundant index, a whole-index search and a dynamic query.
