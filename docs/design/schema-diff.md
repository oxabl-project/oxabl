# The structural diff of two schemas

`oxabl_schema::diff` lists what changed between two loaded schemas, object by object and attribute by attribute. `oxabl db diff A B` prints it. A pull request that changes a `.df` needs this list: a text diff of a `.df` shows lines, and a reviewer needs to know that a field lost its `FORMAT` or an index changed its field order.

The module is `crates/oxabl_schema/src/diff/`: `mod.rs` (the types and the pairing), `attributes.rs` (the table of attributes), `hints.rs` (the rename file) and `render.rs` (the text and the JSON). The command is `crates/oxabl/src/schema_cmd/`.

## The model

```text
diff(a: &Schema, b: &Schema, hints: &RenameHints) -> SchemaDiff
SchemaDiff { tables: Vec<TableDiff>, sequences: Vec<SequenceDiff>, hint_problems: Vec<String> }
TableDiff  { name, change: ObjectChange, attributes: Vec<AttrChange>, fields: Vec<FieldDiff>, indexes: Vec<IndexDiff> }
ObjectChange = Added | Removed | Renamed { from } | Changed | Same
AttrChange { keyword: String, class: AttrClass, old: Option<String>, new: Option<String> }
```

- Only an object that differs is listed. A table with the change `Same` has attributes that are the same and fields or indexes that differ.
- An added or removed table has no fields and no indexes of its own in the result: the table is the change. The reader of a delta takes the members from the schema.
- Every list is in the order of the case-folded name of the object, so the same two schemas always give the same result.
- `old` and `new` are `.df` texts, ready to print after the keyword (`"x(8)"`, `yes`, `10`). A text has its quotes, and a quote inside it is doubled. `None` is an attribute that the side does not set. A flag always has a value, `no` when the `.df` does not write it.
- `SchemaDiff::is_empty` is true when there is no table and no sequence in the result. A problem of a hint is not a difference of the schemas.
- `SchemaDiff::logical_only` drops the physical attributes. An object whose only changes were physical goes away, and so does a table that holds no other change.

## Pairing

Two objects are one when their folded names are equal, or when a hint renames one to the other. The pairing builds one map from folded name to object for each side and one pass over each list, so the cost is linear in the number of objects. A name that differs only in case is one object with a change of the attribute `NAME`.

A hint takes precedence over a name: a hint `T,a,b` pairs the table `a` of the first schema with the table `b` of the second, even if both schemas have a table of the other name too. Two hints can swap two names.

The members of a table (fields, indexes) are paired inside the pair of tables that holds them. A member of a table that was added or removed is not listed.

## The attributes

`attributes.rs` has one table for each kind of object. A row has the `.df` keyword, the class and a getter of the model. The delta writer reads the same rows, so a diff and a delta cannot disagree about what a change is.

| Object | Rows |
|---|---|
| table | `NAME`, `AREA`\*, `DESCRIPTION`, `DUMP-NAME`, `FROZEN`, `HIDDEN`, `LABEL`, `VALEXP`, `VALMSG`, `TABLE-TRIGGER`, `CATEGORY`\*\*, `MULTITENANT`, `KEEP-DEFAULT-AREA`\*, `BUFFER-POOL`\*, `ENCRYPTION`\*, `CIPHER-NAME`\* |
| field | `NAME`, `AS`, `EXTENT`, `MANDATORY`, `CASE-SENSITIVE`, `FORMAT`, `LABEL`, `INITIAL`, `DESCRIPTION`, `DECIMALS`, `POSITION`, `ORDER`, `MAX-WIDTH`, `HELP`, `VALEXP`, `VALMSG`, `COLUMN-LABEL`, `FIELD-TRIGGER`, `LOB-AREA`\*, `LOB-BYTES`\*, `LOB-SIZE`\*, `CLOB-CODEPAGE`, `CLOB-COLLATION`, `CLOB-TYPE`, and the five `-SA` texts of the field |
| index | `NAME`, `AREA`\*, `DESCRIPTION`, `UNIQUE`, `PRIMARY`, `WORD`, `INACTIVE`, `IS-LOCAL`, `INDEX-FIELD` |
| sequence | `NAME`, `INITIAL`, `INCREMENT`, `MIN-VAL`, `MAX-VAL`, `CYCLE-ON-LIMIT` |

\* the physical class: where the database keeps the data, not what the data is. A dump of a database holds storage that a project's `.df` may not, so a comparison of the two ignores these by default.

\*\* the `not stored` class, below.

- `TABLE-TRIGGER` and `FIELD-TRIGGER` are one attribute each: the triggers of the object as one text, ordered by event, because a trigger belongs to its event and the order of a `.df` is not a difference.
- `INDEX-FIELD` is the whole field list in order, with the direction, `ABBREVIATED` and `UNSORTED` of each field. A new order is a change.
- `INITIAL ?` (the unknown value) and `INITIAL "?"` (a text) are different values.
- `CATEGORY` of a table and the `CAN-READ` and `CAN-WRITE` of a field are class `not stored`: `load_df.p` accepts them and the database keeps none, so a dump never has them. A row of that class is in the table (the model keeps the value) and is never a difference. `SQL-WIDTH` is not stored either: a loaded one replaces `MAX-WIDTH`, so the `MAX-WIDTH` row reads the `SQL-WIDTH` when a field has one, and `SQL-WIDTH` is no difference of its own. `AttrClass::NotStored` is a third class beside logical and physical; `logical_only` drops it like the others and it never reaches the JSON.
- `DUMP-NAME` compares the dump name that the database holds: the attribute, else the name of the table as written. OpenEdge fills a missing dump name with the table's name when it loads the table, and `dump_df.p` always writes it, so a `.df` with none and a dump of the same table are one value. A rename keeps the dump name (step RN02), and the loader of this crate does the same: a `RENAME TABLE` gives a table that has no `DUMP-NAME` the name it had. So a renamed table whose two `.df` files set no dump name differs in `DUMP-NAME` (`~ table u: DUMP-NAME "t" -> "u"`), and the delta writes `UPDATE TABLE "u"` with `DUMP-NAME "u"` after the `RENAME TABLE`. The dump name is always written, never cleared with `?`: a table that goes back to its own name gets that name.
- The attributes that the model keeps as opaque extras of a field are compared by key, with the key in upper case as the keyword, after the rows of the table. A key that only one side has is a change.
- The `LABEL-SA` and `VALMSG-SA` of a table are stored by OpenEdge (step PR01) and dumped, and the model has no field for them (`docs/design/schema-print.md`, "What the model does not keep"), so no comparison sees a change of them: the diff, the delta and `--schema-drift` all miss it. So do `ADD CONSTRAINT`, `ADD DATABASE` and an attribute of a table or an index that the grammar does not know. A model field for the two texts is a change of the schema cache codec, which M4 does not make.
- A test destructures every model struct (`Table`, `Field`, `FieldDetails`, `Index`, `Sequence`) and changes each value in turn, so a new public field fails the build until it has a row, and a row that reads the wrong value fails its own check.

## Renames

A rename comes only from a hint. `read_rename_hints` reads the rename file of `prodict/dump_inc.p`:

| Line | Meaning |
|---|---|
| `T,old,new` | a table |
| `F,table,old,new` | a field; the table is the name that it has in the first schema, or the new name of a table that a `T` line renames, which is the form that `dump_inc.p` matches (step RN01) |
| `I,table,old,new` | an index, with the table as for `F` |
| `S,old,new` | a sequence; the delta line is `RENAME SEQUENCE "old" TO "new"` (step RN01) |

At most 100,000 lines are read (`MAX_HINT_LINES`). A blank line is skipped. Any other line that is not a hint is a problem with its line number, and the other lines still count; there is no comment form.

A hint is applied only when all of these hold. Otherwise it is a problem, listed with its line, and it changes nothing; the diff never guesses a rename and never applies half of a hint.

- Both names are present: the old name in the first schema, the new name in the second one. For a field or index, in the table that the hint names (its counterpart in the second schema when a hint renames the table).
- The two names differ in more than case.
- No other hint names the same old name or the same new name in the same scope. All the hints that share a name are refused, because the file does not say which one is right.

## OpenEdge results

| Row | Result | What the code does | Test |
|---|---|---|---|
| RN01: the `S` line of the rename file | `S,old,new` works: `dump_inc.p` writes `RENAME SEQUENCE "old" TO "new"` and then `UPDATE SEQUENCE "new"` | a sequence hint pairs the two sequences like any other hint | `a_sequence_rename_hint_pairs_the_two_sequences` |
| RN03: the `INDEX-FIELD` name after a `RENAME FIELD` | the index takes the new name of the field; only the field, the index name and the `INDEX-FIELD` line change | an index whose only change is a renamed field is not changed: the field list of the first schema is compared with the renamed fields in place | `an_index_that_names_a_renamed_field_has_not_changed` |

## The command

`oxabl db diff <a> <b> [--renames FILE] [--format text|json]`. `db` has the alias `database`; the name is in one place, the attribute of the `Db` variant in `main.rs`. `oxabl schema` is another command (the JSON Schema of `oxabl.toml`) and is not changed.

`--databases` compares two folders database by database: the stem of each `.df` file names its database, without case (`docs/design/multi-database.md`). Each database loads alone, so two databases can hold a table of the same name. The text has one section for each database, `database <name>:`, and says when only one folder has it: first those of the second folder, in the order of their folded names, then those only the first has. `--format json` prints `{"version":1,"databases":[...],"hintProblems":[...]}`, and each database is the object of a diff with `name`, `inA` and `inB`. A rename hint applies to each database that both folders have, and is a problem only when none of them can apply it. `--format df` is an error: a delta is for one database. The exit code is 1 when a database differs or only one folder has it.

- A side is a `.df` file or a folder (`df_files_in_dir`, loaded in that order with `SchemaLoader::load_files_without_metaschema`). The built-in tables are not part of either side. A folder with no `.df` file is refused, because an empty side would make every object of the other side an addition.
- A file is read as UTF-8. A file that is not UTF-8 is read in the code page that its trailer names (`cpstream=NAME`, in the last 512 bytes), as a dump of a database writes it (a dump with the default code page of the session is not UTF-8 when a label has an accent). The command reads no `oxabl.toml`. A file that is not UTF-8 and has no such trailer, or has a byte that the code page leaves undefined, is a load error, so no diff is made.
- `--format df --codepage NAME` writes the delta in the code page `NAME` (a name that `SourceEncoding::from_code_page` knows; any other is exit 2 with no output), refuses a delta that holds a character the code page cannot hold, and ends it with the trailer of a dump whose count is the bytes written (TR01, PR04).
- Exit `0`: the schemas are the same. `1`: they differ. `2`: a usage error, a path that cannot be read, a rename file that cannot be read (or over 16 MiB), or a side that did not load whole. A load error (`SCHEMA0001`; a text that ends inside a directive, an `ADD FIELD` with no type and an `ADD` of a form that no OpenEdge dump has are errors, because OpenEdge refuses such a file and backs out the whole load, step TR06) a directive that the loader read and does not apply (`SCHEMA0020`: a `CHANGE`, an unknown form of `UPDATE`, `RENAME` or `DROP`) and an object that a side adds twice (`SCHEMA0010` and `SCHEMA0011`, where the last one wins in the model, and OpenEdge refuses the second `ADD`: "TABLE already exists" and the load is backed out) can hide a difference, so the command makes no diff. Other warnings go to stderr and the diff is made.
- A hint problem is a warning on stderr and a line of `hintProblems` in the JSON. It does not change the exit code.

### Text

One line for each change. The first character says what: `+` added, `-` removed, `~` an attribute changed, `>` renamed. A field or index is `table.name`, and under a renamed table it has the new name of the table.

```text
+ table t
- field t.f
~ field t.f: FORMAT "x(8)" -> "x(10)"
~ table t: AREA "a" -> "b" (physical)
> field t.a -> t.b
```

`(none)` is an attribute that the side does not set.

### JSON

```text
{ "version": 1, "a": [paths], "b": [paths],
  "tables": [ { "name", "change", "from"?, "attributes": [ { "keyword", "class", "old", "new" } ],
                "fields": [ { "name", "change", "from"?, "attributes" } ], "indexes": [ ... ] } ],
  "sequences": [ { "name", "change", "from"?, "attributes" } ],
  "hintProblems": [ "line 3: ..." ] }
```

`change` is `added`, `removed`, `renamed`, `changed` or `same`. `old` and `new` are a text or `null`. The JSON is written by hand in `render.rs`, because `oxabl_schema` has no JSON dependency; the strings are escaped as JSON requires, and `crates/oxabl/tests/cli_tests/schema_diff_cli.rs` parses the output.

## Bounds

The pairing and the comparison are linear in the number of objects and attributes. The loader already bounds the number of tables and fields. The rename file has at most 100,000 lines, and the command reads at most 16 MiB of it. The reader and the diff take any text and never panic: a seeded test feeds the reader random text.

## Tests

- `crates/oxabl_schema/tests/diff.rs`: each kind of change for each kind of object, one test for each row of the attribute table, renames with and without a hint, the hints that are refused, the case-only change, the real rename file and `.df` pair of `prodict/dump_inc.p` (`fixtures/delta/dump-inc/`), and the JSON shape.
- `crates/oxabl_schema/src/diff/attributes.rs`: the model structs against the table.
- `crates/oxabl/tests/cli_tests/schema_diff_cli.rs`: the exit codes, the text, the JSON, a folder as a side, the rename file, and that the bare `oxabl schema` is as it was.

## Delta

`oxabl db diff A B --format df` writes the delta `.df` that turns A into B (`diff/delta.rs`). `--reverse` swaps the two sides and reverses each rename hint (`RenameHints::reversed`: old and new swap, and the table of an `F` or `I` line becomes the name that the table has in the other schema).

```text
pub fn write_delta(diff: &SchemaDiff, a: &Schema, b: &Schema, options: &PrintOptions) -> Result<Delta, DeltaError>;
pub struct Delta { pub text: String, pub data_loss: Vec<String> }
pub enum DeltaError { NotWritable(Vec<String>) }
```

The writer takes the changes from the diff, so the attribute table of `attributes.rs` is the one source of what changed. It writes each `UPDATE` line with the printer (`print::update_lines`, which uses the layout table of `print/layout.rs`), in the order of the layout. A delta and a dump spell an attribute the same way.

The diff rows and the printer share what they write: the quoting (`print::quote_text`), the data type word (`print::type_text`) and the `MAX-WIDTH` that the database holds (`Field::stored_max_width`: a loaded `SQL-WIDTH` replaces it). Each `each_*_attribute_is_compared` test of `tests/diff.rs` also writes the delta of its pair, loads it after the first text and wants no difference from the second, so a row that the diff compares and the writer cannot write fails there.

### Order

`SCHEMA_ORDER` and `TABLE_ORDER` in `delta.rs` are the order. The writer runs the stages in the order of those two tables, and each row that depends on OpenEdge has its step. The order is not the order of `prodict/dump_inc.p` (`DROP TABLE` first), and it is not the order of the issue ("drops last") for fields and indexes.

| Stage | Step | Why it is here |
|---|---|---|
| `RenameTables` | DL03 | a later directive names the table by its new name |
| `RenameSequences` | RN01 | the sequence has its new name when `UPDATE SEQUENCE` names it |
| `AddTables` | | a new table needs nothing from another change |
| for each table that is in both schemas, `TABLE_ORDER` | | |
| `AddSequences`, `UpdateSequences` | | |
| `DropTables`, `DropSequences` | DL06 | a dropped object is named by no other directive |

| Stage of a table | Step | Why it is here |
|---|---|---|
| `RenameFields` | DL03 | the new name of a field is free before a directive names it |
| `DropReplacedIndexes` | DL04, DL16 | an index that is dropped and added again has the same name; an index that uses a field that is dropped and added again must go before the field; so must an index of a field whose `CASE-SENSITIVE` changes |
| `DropRecreatedFields` | DL05 | the new field has the old name |
| `AddFields`, `UpdateFields`, `RenameIndexes` | | |
| `AddIndexes` | | the new index has no `PRIMARY` and no `INACTIVE`, as in the `dump_inc.p` delta. A table whose indexes are all dropped and added again is refused: OpenEdge cannot drop its last index that is not a word index (PI05) |
| `SetPrimaryIndex` | DL01 | the new primary index comes before the old one is dropped |
| `SetInactiveIndexes`, `UpdateIndexes` | DL14 | the form `UPDATE INACTIVE INDEX "i" OF "t"`, as `dump_inc.p` writes it |
| `DropIndexes` | DL02 | an index goes before the field that it uses |
| `DropFields` | DL02 | no index uses the field any more |
| `UpdateTable` | | after the objects of the table |

A rename is ordered so that its new name is free when it runs: a chain (`x` to `y`, `y` to `z`) runs from its end, a name that stays taken (by a dropped object, for example) and a cycle (two objects that swap names) are refused. The order is made with one pass over the chains, with no recursion.

### What each change becomes

- An added table is `ADD TABLE`, then each of its fields and then each of its indexes, with `PRIMARY` and `INACTIVE` in `ADD INDEX` (the table has no other index). An added field, index and sequence is an `ADD`.
- A changed attribute of a logical kind is an `UPDATE` line. A physical attribute (`AREA`, `BUFFER-POOL`, LOB storage, `ENCRYPTION`) of an object that stays is written only with `DeltaOptions::physical` (`--physical`); a new object keeps its `AREA` in its `ADD`. A cleared physical attribute is never written: no directive clears an area (DL11). A text that the new object does not set is cleared with `?` (`""` for `VALMSG`, as `dump_inc.p` writes it); a `yes`/`no` attribute with `no`; a flag with its negative keyword (`NULL-ALLOWED`, `NOT-CASE-SENSITIVE`); the limit of a sequence with `?`. A trigger is `"event" ...` when it is new or changed and `"event" DELETE` when it is gone.
- A field whose `AS` or `EXTENT` changes is dropped and added again, and each is a line of `data_loss`. The indexes that use it go with it (dropped first, added after). A renamed field that also changes type is a drop and an add, not a rename.
- An index that holds a field whose `CASE-SENSITIVE` changes is dropped before the `UPDATE FIELD` and added after it, also when the index itself does not change. It is not a data loss.
- An index whose `INDEX-FIELD`, `UNIQUE`, `WORD` or `IS-LOCAL` changes, and an inactive index that becomes active, are dropped and added again. An index that names a renamed field is not: `RENAME FIELD` renames the field in the index (RN03).
- A new primary index is `UPDATE PRIMARY INDEX`; a new inactive index and an index that becomes inactive are `UPDATE INACTIVE INDEX`.
- A name that differs only in case is a `RENAME` to the new spelling. A table, an index and a sequence go through a name that is free (`RENAME "t" TO "temp-1"`, then `RENAME "temp-1" TO "T"`); a field is renamed in one step (DL12). The field of an index is compared by the name of the field in any case, so a field that changes case does not change its indexes.
- A change that no line can write is named in `DeltaError::NotWritable` and nothing is written: a flag that is cleared and has no negative keyword, a number that is cleared, an attribute of a field that the grammar does not know and that goes away, a primary index that loses its flag with no index to take it, a field that is dropped while a kept index uses it.

### The check

The last step of `write_delta` is a check: it applies the text to a copy of A with `SchemaLoader::load_file_after`, and the result must have no diagnostic and no difference from B. A delta that fails is refused with the differences that are left. No quirk of the model can make a delta that looks right and is not. A test makes the check fail on purpose (`INITIAL` cleared: `?` is the unknown value, not no value), and the guard has a break check.

### OpenEdge results

OpenEdge 12.8.9 loaded each delta that this writer makes for the pairs of step DL onto a database that held the first schema, and a dump of the result had no difference from a dump of the second schema (the pair of DL03 needed the `UPDATE TABLE` for the dump name, see "The attributes"). The deltas of the pairs `case-rename`, `index-fields` and `inactive` of `fixtures/delta-write/`, of a pair that changes a label and drops every `AREA` line, and of an empty schema to four indexes with no `PRIMARY` line were loaded onto a database that held the first schema. The dump after the load had no difference from the dump of the second schema (for the last pair the two dumps were byte for byte the same: the delta puts `PRIMARY` on the index that OpenEdge picks, step PI01). The results that decided the order:

| Row | Result | What the code does |
|---|---|---|
| DL01 new primary before the drop of the old | `ADD INDEX`, `UPDATE PRIMARY INDEX`, `DROP INDEX` loads, and so do the other four orders (drop first, `PRIMARY` inside the `ADD`); dropping the old primary promotes the new index | `UPDATE PRIMARY INDEX` comes before the `DROP INDEX` of the old one, as `dump_inc.p` writes it: the table never has no index |
| DL02 `DROP INDEX` before `DROP FIELD` | a `DROP FIELD` before the `DROP INDEX` lines is refused ("Try to modify unknown INDEX") and the load is backed out; a `DROP FIELD` alone loads and drops every index that uses the field, unless the primary index is one of them: then the load is refused ("must change Prime-Index before deleting primary Index", step PI06). The loader does the same | an index goes before the field that it uses |
| DL03 `RENAME TABLE` first, then the new name in `OF` and `ON` | the old name after the rename is refused ("Try to modify FIELD without table"); `UPDATE TABLE ... DUMP-NAME` is needed when the target's dump name is the new name (RN02) | renames first; the new name in every later directive |
| DL04 an index whose fields change | `DROP INDEX` and `ADD INDEX` loads; `UPDATE INDEX` with new fields is refused ("Cannot add index field to existing index"); `ADD INDEX` of an existing name is refused; `dump_inc.p` renames the old index away, adds, then drops | `DROP INDEX` and `ADD INDEX` |
| DL05 a field whose data type changes | `UPDATE FIELD ... AS` is refused ("Cannot change datatype of existing field"), and so is a data type through `DATA-TYPE`; `DROP FIELD` and `ADD FIELD` loads | `DROP FIELD` and `ADD FIELD`, with the data loss named |
| DL06 drops at the end | `DROP TABLE` and `DROP SEQUENCE` load at the end and at the start | the drops come last |
| DL07 the delta of `dump_inc.p` | it loads to the same schema as ours for the pairs of 02 to 06; for 01 it writes the new unique index `INACTIVE` (a new unique index of an existing table), ours is active as the second schema has it | the opt-in test compares each delta with the second schema |
| DL08 a `#` comment in a delta | accepted at the start, between directives, inside an attribute list, after the trailer and at the end of a directive line; a commented directive is not executed; `/* */` is not a comment between directives | the writer writes no comment: the data loss is on stderr and in `dataLoss` |
| RN01 the `S` line | see "Renames" | `RENAME SEQUENCE "old" TO "new"`, then `UPDATE SEQUENCE "new"` |
| RN02 `DUMP-NAME` after a table rename | it stays the old name | the delta writes `UPDATE TABLE` for the dump name |
| RN03 the `INDEX-FIELD` name after `RENAME FIELD` | the index follows the new name | an index that names a renamed field is renamed, not dropped and added |
| DL11 `UPDATE` of an area | `UPDATE TABLE "t"` and `UPDATE INDEX "i" ON "t"` with `AREA "Other"` (an area of the database) load, and a dump after the load still has the old area: OpenEdge keeps the area. `AREA ?` is refused for a table and for an index ("Error during MODIFY") and the load is backed out | the delta leaves physical attributes out unless `--physical`; with it an area is written as an `UPDATE`, which OpenEdge ignores; a cleared one is never written |
| DL12 `RENAME` to a name that differs only in case | `RENAME TABLE "t" TO "T"`, the same for an index and for a sequence: refused ("Error during RENAME", the load is backed out). A field is renamed in one step and the dump has the new case. Two steps through a free name load for a table, an index and a sequence, and the dump has the new case | two steps for a table, an index and a sequence, one for a field |
| DL14 the form of `UPDATE INACTIVE INDEX` | `OF "t"` (the output of `dump_inc.p`, `fixtures/delta/dump-inc/delta.df`) and `ON "t"` both load, and the dump has the index `INACTIVE` | `OF` |
| DL16 `CASE-SENSITIVE` of a field that an index holds | `UPDATE FIELD` with `CASE-SENSITIVE` or `NOT-CASE-SENSITIVE` is refused ("MODIFY FIELD caused a warning") and the load is backed out, for a primary, a plain and an inactive index, also after an `UPDATE INACTIVE INDEX` in the same delta. It loads when no index holds the field, and after a `DROP INDEX` in the same delta. The other attributes of an indexed field (`FORMAT`, `INITIAL`, `LABEL`, `MANDATORY`, `DECIMALS`, `ORDER`, `POSITION`, `MAX-WIDTH`, `VALEXP`) load | `DROP INDEX` before the `UPDATE FIELD`, `ADD INDEX` after it. A table whose every index that is not a word index holds such a field is refused (PI05) |
| TR01 to TR05 the trailer | a delta with no trailer loads; the count is never read | no trailer unless `--codepage` is given; with it, the count of the printer (TR01) |

Rows that no run has decided yet. Each keeps the conservative path, and its test says so with the marker `pending OpenEdge confirmation`. The ids are ones that the code needed and that section 4 of the plan does not have:

| Row | What the code does while it is pending |
|---|---|
| DL09 a flag with no negative keyword, a number and an unknown attribute cleared | refused (`NotWritable`) |
| DL10 the text that clears a validation message | `""` for `VALMSG` (as `dump_inc.p` writes it) and `?` for every other text |
| DL13 `UNIQUE`, `WORD` or `IS-LOCAL` changes, and an inactive index that becomes active | `DROP INDEX` and `ADD INDEX` |
| DL15 the file `fixtures/print/directives.df`, which holds every directive form that the printer writes | not loaded by OpenEdge yet; the test of the printer applies it with the loader of this crate |

### Bounds

The writer is linear in the objects and attributes of the diff: a hash map for each lookup, one pass for each stage, and one copy of A for the check. The delta is written in memory. A long chain of renames is a loop (`a_long_chain_of_renames_is_ordered_from_its_end`, 5,000 renames).

### Tests

- `crates/oxabl_schema/tests/delta_write.rs`: each pair of `fixtures/delta/` and `fixtures/delta-write/` (one for each row of the order table) loads to the second schema and back, with the merging loader and not with the check of the writer; the data loss; the refusals; the trailer and the line end; `RenameHints::reversed`; a seeded generator of pairs.
- `crates/oxabl/tests/cli_tests/schema_diff_cli.rs`: `--format df` and `--reverse` through the binary, the data-loss line, the exit codes, `--codepage`, and the JSON fields `dataLoss` and `notWritable`.
- `crates/oxabl/tests/build_openedge/schema/delta.rs` (opt-in, needs OpenEdge): our delta and the delta of `dump_inc.p` for the same rename file, each loaded into a scratch database that holds A, dump to schemas that each have no difference from B (the two deltas differ: `dump_inc.p` writes a new unique index of an existing table `INACTIVE`, step DL07).
