# Schema browser

The schema browser shows the `.df` files that `[workspace.schema]` names: the
databases, their tables, fields, indexes and sequences. It needs no database
connection and no OpenEdge installation. `oxabl lsp` answers two requests, and
the VS Code extension shows the answer in the **ABL Schema** view.

## The tree

`oxabl_pipeline::schema_view` makes the tree. It finds the `oxabl.toml` above
the workspace anchor, expands `[workspace.schema] files` as the analysis does
(a directory gives its `.df` files in sorted order), and reads each file with
the configured source encoding. It reads at each request, so the answer always
agrees with the disk. A file that the list names more than once (as itself and
through its directory, or by two spellings) is loaded once, at its last
place, with a warning for each extra name. Two names with different stems
that resolve to one file are two databases, so both load. The configuration
does this for every reader of the list (`schema_files` in `oxabl_pipeline`), so the
analysis, the build and the tree read the files in one order. The last place
gives the same tables and fields as a load at each place, which the analysis
did before: the last load of a file replaces what its earlier loads declared.

- Each `.df` file is one database. Its name is the file name without the
  extension. A file is read after the files before it (with two or more
  databases, after the earlier files of its database,
  `oxabl_pipeline::schema_database`), with the merge rules of the loader
  (`oxabl_schema::SchemaLoader::load_file_after`, the code that
  `SchemaLoader::load_files` runs for each file). The analysis merges all
  files of a database into one schema in which the last declaration of a table wins. The
  tree shows what each file declares, so a table that two files declare shows
  in both databases. The duplicate warnings of one file are about that file
  only: a table that an earlier file also declares gives no `SCHEMA0010` in
  the tree, as the analysis gives it.
- A file that adds fields or indexes to a table that an earlier file declares,
  or changes it, shows that table with `declared: false`, as the file leaves
  it, with the fields and indexes that the file declares. Its location is the
  first directive of the file that names it (an `ADD FIELD`, an `ADD INDEX`,
  an `UPDATE` or a `RENAME`). The loader refuses a field or an index of a
  table that no earlier file declares (`SCHEMA0001`, an error), and the tree
  leaves it out too.
- In one file, a second declaration of a table, sequence (`SCHEMA0010`), field
  or index (`SCHEMA0011`) replaces the first, as the loader does, and gives a
  warning in `problems`. A field declared twice with two types has no type and
  gives the error `SCHEMA0012`. The loader's caps (`SCHEMA0031`) apply.
- The loader applies the `UPDATE`, `RENAME` and `DROP` directives of a delta
  file in file order, each one to the schema that the files and the
  directives before it made. A table, field, index or sequence that a file
  drops is not in its tree, and a rename shows the new name. A directive that
  cannot apply (an object that is not there, a rename onto a name that is
  taken, a drop of a field that the primary index still uses), a `CHANGE` directive and
  a form of the others that the parser does not read give the warning
  `SCHEMA0020` at the directive, and change nothing. A delta file whose
  directives all apply is complete. `UPDATE DATABASE` and `ADD DATABASE`
  name the database and change nothing: they are known directives, so they give
  no warning and do not make the file incomplete. A table that a file adds and
  then renames keeps `declared: true` under its new name. The tree reads N files
  with one running schema that each file folds into, so its cost grows in
  proportion to N (`crates/oxabl_bench/tests/schema_view_alloc.rs`).
- `complete` is false when the file cannot be read, when its parse or merge
  reported an error (for example a file that breaks off in a quoted string),
  when a directive of it did not apply (`SCHEMA0020`), or when its path is
  not UTF-8 (the error `SCHEMA0021`: the answer writes the path with
  replacement characters, and an editor cannot open the file). The tree then has what the loader read, and
  `problems` says what went wrong.
- The tables are in file order. The tables of the built-in metaschema
  (`_file`, `_field`, ...) are not in the tree: no `.df` declares them, so
  they have no location, and they are the same in every database.

`oxabl_pipeline::schema_table` turns one `Table` of any schema into the node of
the tree: a table of one file, or a table of the merged schema of the analysis.
A hover over a table (#409, not built yet) can use the second.

Each node keeps the byte span of its name. The language server converts the
spans to ranges in the negotiated position encoding (`SchemaDatabase::place`).
The name of each table, field, index and sequence is on its `ADD` line, so the
range is on that line.

## Requests

`oxabl/schema` takes `{}` and answers:

```json
{
  "config": "/abs/oxabl.toml",
  "reason": null,
  "warnings": [],
  "databases": [{
    "name": "sales", "path": "/abs/db/sales.df", "uri": "file:///abs/db/sales.df",
    "complete": true, "problems": [],
    "tables": [{
      "name": "Customer", "declared": true, "label": "Client", "dumpName": "cust",
      "hidden": false, "frozen": false, "range": { "start": {...}, "end": {...} },
      "triggers": [{ "event": "CREATE", "procedure": "crcust.p", "override": false }],
      "fields": [{ "name": "CustNum", "dataType": "integer", "format": ">>>>9",
                   "mandatory": true, "caseSensitive": false, "range": {...} }],
      "indexes": [{ "name": "CustNum", "unique": true, "primary": true, "word": false,
                    "inactive": false, "fields": [{ "name": "CustNum", "ascending": true,
                    "abbreviated": false }], "range": {...} }]
    }],
    "sequences": [{ "name": "NextCust", "initial": 1, "increment": 1,
                    "cycleOnLimit": false, "range": {...} }]
  }]
}
```

- An attribute that the `.df` does not set is not in the node: `label`,
  `description`, `dumpName`, `area`, `format`, `initial`, `extent`,
  `decimals`, `help`, `order`, a bound of a sequence (no bound is no limit).
  The attributes that few objects set are absent the same way. A table has
  `category`, `multitenant`, `keepDefaultArea`, `bufferPool`, `encryption`
  (`true` or `false`), `cipherName` and `triggers`. A field has `columnLabel`,
  `lobArea`, `lobBytes`, `lobSize`, `clobCodepage`, `clobCollation`,
  `clobType` and `triggers`. An index has `isLocal`. A trigger is `{ event,
  procedure, override, crc }`: `override` is true for `OVERRIDE` and false for
  `NO-OVERRIDE`, and `procedure` and `crc` are absent when the `.df` gives
  none (`CRC "?"`). `dataType` is absent only for a field that the file declares twice with
  types that conflict (`SCHEMA0012`).
- `problems`: `severity`, `code`, `message` and the `range`, when the problem
  has a place in the file.
- `warnings`: problems of the configuration that leave the other files in
  the answer, such as a schema directory that holds no `.df` file or a file
  named twice.
- `directories`: the directory of each configured file entry and each
  configured schema directory, also one that holds no `.df` yet. A client
  watches them.
- With no database, `reason` says why, and the answer is not an error: no
  workspace yet, no `oxabl.toml` above the workspace, an `oxabl.toml` that
  cannot be used, or one whose `[workspace.schema] files` gives no `.df` file
  (with the warning of each directory that matched none).

With two or more databases (`docs/design/multi-database.md`), the answer has
one entry for each database of each file, and each entry has `logicalName`, the
name of that database. A shared file is in the answer once for each of its
databases, each time read after the earlier files of that database.

`oxabl/schemaTable` takes `{ database, table, logicalName? }`: `database` is
the `uri` of a database in the answer above, `table` a table name
(case-insensitive), and `logicalName` that of the same entry, which chooses the
database of a shared file. Without it the first database of the file reads it,
and a `logicalName` that does not read the file is an `InvalidParams` error. It
answers `{ database: { name, path, uri, complete }, table }` with the table
node, or `null` when the database has no such table. A `database` that is not
a configured `.df` file is an `InvalidParams` error. It reads only that file,
and the earlier files only when that file adds to a table it does not declare
or has a change.

Both requests run on a worker thread. A newer `oxabl/schema` request makes an
older one stop before its next file, and again before it builds the JSON, and
answer `ContentModified`, so a burst of saves does not stack full reads. A 12 MB `.df` with 2,000 tables and
80,000 fields gives an answer of about 24 MB in 2 to 4 seconds (release build),
most of it to send the JSON.

### The daemon method

The language server forwards both requests to `oxabl/schemaTree` of the
`oxabl_daemon` session (`crates/oxabl_daemon/src/schema_tree.rs`), which reads
the configuration above the anchor and calls the same
`oxabl_pipeline::schema_view_until` and `schema_view_table`. The contract
version is 13: an older client is refused at the handshake.

A request is `{ "table": { "database": <path>, "table": <name>, "logicalName": <name> },
"attributes": true }`. Both members are optional: no `table` asks for the
whole tree, and `attributes` defaults to false. The answer is
`{ "schema": { revision, tableCount, loaded }, "answer": ... }`, where
`schema` is the identity of the session's installed configuration. `answer`
carries `"kind": "tree"` and the fields of the tree above, or
`"kind": "table"` and the `database` and `table` of `oxabl/schemaTable`. A
table that the database does not have is
`{ "kind": "table", "table": null }`.

The wire tree is the pipeline tree with `span` (a byte range in the file) where
the LSP answer has `range`, and with no `range` and no `text`. `config`,
`directories` and a database `path` are text with replacement characters where
the path is not UTF-8, as in the LSP answer. With `attributes`, each table,
field, index and sequence also has `attributes`: the attributes of the
directive that declares it, each `{ name, keyword, value }`, where `keyword`
and `value` are byte spans. `value` is `null` for a flag and for a composite
value such as `TABLE-TRIGGER`. The language server never asks for them.

The language server serializes the answer, replaces each `span` with the
`range` in the negotiated encoding, and adds the `uri` of each database. It
reads the `.df` files itself for the text of the ranges, because the wire does
not carry it. `oxabl/schemaTree` reads the disk at each request, as the LSP
requests always did, so the tree can be one debounce ahead of the `schema`
identity.

## VS Code

The view `oxabl.schema` (**ABL Schema**) is in the Explorer. It shows when the
extension is active and asks the server the first time it is visible, so a
window that never shows it reads no `.df`.

- Database, then table, then its fields and indexes. Sequences are in a
  **Sequences** node under the database, and the problems of a file are at
  the top of its database.
- With two or more databases, the top of the tree is each database, by its logical name, with its `.df` files under it. A shared file is under each of its databases. The pages of a table and of a field ask about the table of that database: `oxabl/schemaTable` gets the `logicalName`, and the usage requests get it as `database`. An open page follows its database. When the name in the page is no database of a new answer (`oxabl.toml` renamed or removed it), the page moves to the one database that reads its `.df` now, and takes that title. With no such database or with several, or when the page of that database is open already, the page says that the name is gone.
- **Filter** (`oxabl: Filter Schema`) filters as you type: a case-insensitive
  substring of a table's name, label, description or dump name keeps the whole
  table, and one of a field's name, label or description keeps that field. An
  ABL abbreviation of a table name is a prefix of the name, so the filter
  finds it too. The filter applies 200 ms after the last key, or at `Enter`. A filter that keeps 50 tables or fewer shows their fields at
  once. The view message says what the filter is, or that nothing matches.
  `Escape` puts the previous filter back; **Clear Filter** removes it.
- A click on a field, index, sequence or problem opens the `.df` with the
  cursor at the name on its `ADD` line. **Open in .df** in the context menu
  does the same for a table and a database.
- **Copy Name** and, on a field, **Copy table.field**.
- **Show Table Details** (inline on a table) opens a page with the table's
  fields and indexes from `oxabl/schemaTable`. Each name links to its line in
  the `.df`. The page has no script. When the server's `initialize` has
  `experimental.schemaUsage`, the page then asks `oxabl/tableUsage` and
  `oxabl/indexUsage` (first page) and adds two sections below the indexes.
  **Programs** groups the effects by operation (reads by their lock), each row
  `unit — file:line` linking to the statement, and lists the units and files
  that could not be counted as a note, never as a use or a non-use. A page with
  a `next` cursor says `showing N of M units`. **Index use** gives each index
  its known searches and marks it `unused`, `use unknown` (no known search chose
  it, but an unknown search or a gap can have) or `redundant to X`, lists the
  searches with no known index, and says when its list was cut. A row whose
  file cannot be read when the answer is made has a `null` range and shows as
  text with no link (`unit — file`). Each render of a page cancels the usage requests of the render before it, and so do closing the page and the end of its scope (`latestRender.ts`): the server keeps at most four usage requests for each workspace, and a request that nobody reads must not keep one. A cancelled request is not shown as a problem. A request that
  fails shows a note in its own section and leaves the rest of the page. The
  page sends no usage request to a server without `experimental.schemaUsage`.
- **Show Readers and Writers** in the context menu of a field opens a page from
  `oxabl/fieldUsage`: **Readers** and **Writers**, each row linked to its
  statement, with the marks `abbreviated: <written>`, `whole record` and
  `include`, the gaps as a note, and `showing N of M rows` for a next page. A
  server without `experimental.schemaUsage` gets no request, and its page says
  that this oxabl does not report where a field is used.
- The attributes that the answer carries beyond the first set (above, "The
  tree") show too. A table has the facts category, multitenant, buffer pool,
  encryption (`yes` or `no`, absent when the `.df` does not set it) and cipher
  name, and a **Table triggers** list (event, procedure, override, CRC). A field
  with a trigger goes in a **Field triggers** list. The fields table gets a
  **Column label**, **LOB area** or **LOB size** column only when a field of
  the table has a value for it, and the indexes table a **Local** column only
  when an index is local, so a table with none of these attributes has the page
  it had before. The tooltips of the tree show the same attributes, and an
  index flag `local` shows after the flags of the index. Every text of the
  `.df` is escaped, a procedure name too.
- A change, creation or deletion of a `.df` or an `oxabl.toml`, a restart of
  the server and **Refresh** ask again (after 300 ms, so a save that writes
  twice asks once). Each request is counted, and an answer that a newer request
  replaced is dropped. An open details page asks again too, and also drops an
  answer that a newer request replaced. A workspace file watcher sees only the
  workspace folders, so the view also watches each of the answer's
  `directories` that is outside them (compared with `path.relative`), also
  one that holds no `.df` yet, and the `oxabl.toml` of the answer when it is
  above them. A `.df` matches in any case of its extension
  (`*.{df,DF,Df,dF}`), as the loader takes it.
- The message above the tree shows the `warnings` of the answer, the reason
  for an empty schema, and what the filter keeps. A server without the request
  gives "This oxabl is too old for the schema view".

The logic without `vscode` (the answer types, the filter, the details page) is
in `src/schemaModel.ts` and has unit tests. `src/schemaView.ts` is the editor
layer.

## Tests

- `crates/oxabl_daemon/tests/integration/schema_tree.rs`: `oxabl/schemaTree`
  through the dispatch table on two `.df` files, one a delta, and a non-ASCII
  name. The tree has the same JSON as `oxabl_pipeline::schema_view` once
  `range`, `span` and `attributes` are removed, and every node's `span` is the
  pipeline node's span. A `table` request gives the same node as
  `schema_view_table`, a missing table gives `Table(None)`, `attributes` gives
  the `FORMAT` keyword and value spans of a field, an anchor outside the root
  is `InvalidParams`, and `schema` is the identity of the session's installed
  configuration.
- `crates/oxabl/tests/lsp_tests/schema_lsp.rs`: the real `oxabl lsp` over stdio. Two
  `.df` files with a table in both, a table and a field with one name,
  non-ASCII names (ranges in UTF-16 and UTF-8), a field added to a table of
  another file, a file that breaks off and a file that is not there. The
  answer for one table, a change on disk, and each reason for an empty schema.
  Also: a delta file that is complete and shows the tables it changes, and a
  directive that cannot apply (`SCHEMA0020`); a full dump that begins with
  `UPDATE DATABASE`; a table that a file adds and renames; the new attributes of tables,
  fields and indexes; fields of a table that only
  a later file, or no file, declares; a field, an index and a type declared
  twice in one file; a file named three ways; a schema directory without a
  `.df` beside a database; a path that is not UTF-8; `oxabl/schemaTable` while
  another configured file is a named pipe that no one writes (it must not read
  it); a tree request that a newer one replaces, while it reads its first or
  its last file; a file named before and after its own directory (the tree
  shows the field it adds and go to definition finds it); an extended table that starts with an `ADD INDEX`; and
  the `directories` of the answer.
- `crates/oxabl_schema/tests/delta.rs`: each `UPDATE`, `RENAME` and `DROP`
  directive of a delta file, a directive on an object of an earlier file, each
  directive that cannot apply (`SCHEMA0020` at its span, nothing changed), a
  field that comes before a change and before the `ADD TABLE` that replaces its
  table, `UPDATE DATABASE`, and
  `load(a, delta) == load(b)` for each pair under
  `crates/oxabl_schema/fixtures/delta/` (the `dump-inc` pair is the output of
  an OpenEdge incremental dump).
  `crates/oxabl/tests/cli_tests/schema_delta_cli.rs`: `oxabl check` over a full
  `.df` and its delta, and the `SCHEMA0020` warning on stderr.
- `crates/oxabl/tests/cli_tests/schema_named_twice_cli.rs`: `oxabl check` over the same
  two workspaces gives no finding and exit 0, as before the dedupe.
  `OXABL_CHECK_BIN` runs the cases with another build, for a comparison.
- `clients/vscode/src/schemaModel.test.ts`: the filter (a field by name, label
  and description, a table by an abbreviation, a dump name and a label), the
  escaping of the details page, the view message with warnings, the message
  for a server that is too old, the directories outside the workspace, and
  the watchers (any case of `.df`, an `oxabl.toml` above the folder). Also
  the newer attributes: the table facts, the trigger lists with an escaped
  procedure name (`<`), the field and index columns that show only when a
  value is there, a table with none of them whose page is unchanged, and the
  tooltip text.
- `clients/vscode/src/latestRender.test.ts`: a later render, and the close of a
  page, cancel the render before it; the cancel codes.
- `clients/vscode/src/schemaUsage.test.ts`: the `experimental.schemaUsage`
  gate, the Programs groups with one link for each effect, a gap that is not
  counted, the `showing N of M units` note, the escaped unit name, the index
  columns with an unused, an unknown-use and a redundant index and an unknown
  search that is listed but not counted, the field readers and writers with the abbreviated
  and whole-record marks, a place with no range shown as text with no link, and the escaped gap.
- The e2e scenario `schema` (`clients/vscode/test/e2e`): the view, the filter,
  a click that opens the `.df` on the `ADD FIELD` line, **Copy table.field**,
  the details page with the programs and the index use, the field page of
  `Phone` and a click on a reader that opens `main.p` at its line, a change of
  the `.df` on disk, a `.df` outside the workspace folder and its change, a
  `.DF` created in an empty schema directory outside the workspace, and the
  warning of a schema directory without a `.df`. The scenario
  `schema-config-above` opens a folder whose `oxabl.toml` is one directory
  above it, and an edit of that file shows.
- The fuzz target `navigate` also checks the tree of the fuzzed `.df`: every
  span is in the file and on character boundaries, the tree and the loader
  hold the same tables and fields (both ways, also when an earlier file
  declares the tables the file extends), every range is placed with the
  language server's `byte_to_position` and agrees with an independent count of
  lines and UTF-16 units, and the tree serializes.

## Known limits

- The detail page does not show the programs that read or write the table.
  The effects of `oxabl abl effects` need a workspace pass; a later change can
  add them.
- A delta file shows the tables it changes after its changes, with the fields
  and indexes that it declares itself: a field of an earlier file that the delta
  updates is in the schema of the analysis and not in the tree of the delta. The
  tree does not list the directives of a file. A `CHANGE` directive is never
  applied.
- The loader's caps count the tables of all files; the tree counts per file,
  so past 100,000 tables in all the tree can show tables that the analysis
  refused.
- With one database, the database name is a guess from the file name. A `.df`
  holds no logical database name. With two or more databases the names come
  from the configuration.
