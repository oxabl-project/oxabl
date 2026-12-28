# The `.df` printer

`oxabl_schema::print_schema` writes a loaded `Schema` as a `.df` text in the layout of the OpenEdge dump program (`prodict/dump_df.p`). The delta writer, the edit engine and the formatter need one printer, so that two tools write one attribute in one way.

The printer is in `crates/oxabl_schema/src/print/`:

| File | Content |
|---|---|
| `mod.rs` | The public functions, the directive types and the writer of directives |
| `layout.rs` | The layout table of each kind of object, and the model values of each attribute |
| `value.rs` | The quoting and the writing of one value |
| `trailer.rs` | The trailer and its count |

## What the printer writes

- The sequences first, in the order of the model (the dump lists them in the order they were added). Then the tables by name, in either case (the names fold to upper case, so `tb` comes before `t_b`, and `Z` before `_x`; two dumps in `fixtures/print/dump-table-fold.df` and `dump-index-fold.df` show it); for each table `ADD TABLE`, each `ADD FIELD` by `POSITION` (a field with no position last), each `ADD INDEX` with the primary index first and the others by name, in either case (step PR01). The model keeps the order of the file, which is not a value of the model, so `test_support::model_text` lists the tables, fields and indexes in this order too.
- Each directive ends with a blank line. The text of several objects is the concatenation of their texts.
- One header line, then one line for each attribute, indented by two spaces. The dump ends the header of a field and of an index, each `INDEX-FIELD` line, each `TABLE-TRIGGER` line and each `FIELD-TRIGGER` line with a space, and the printer does the same. The older dump `fixtures/sp2k.df` has no space after its one field trigger.
- `print_schema` never writes a table of the built-in metaschema. It writes the tables of `Schema::tables` only.
- With `PrintOptions::codepage` set, the text ends with the trailer. With `None`, it has no trailer.
- With `LineEnd::CrLf`, each end of a line is `\r\n`. A line break inside a value stays as the model holds it.

`print_table` writes a table with its fields and its indexes. `print_field`, `print_index` and `print_sequence` write one directive each. `print_directive` writes one directive of a delta file (see "The directives of a delta").

## The layout table

`layout.rs` has one table for each kind of object. A row has the keyword, the style of its value and, for a flag, the keyword that writes `false`. The rows are in the order of the dump.

A test checks that each keyword of `grammar.rs` has a row, and that each row has a keyword of `grammar.rs`. A new keyword in the grammar fails that test until the layout places it.

The styles:

| Style | Writes |
|---|---|
| `Quoted` | A string in quotes. Each `"` inside is doubled (the reverse of the loader). |
| `Word` | A bare word when the text has only letters, digits, `_` and `-`; else a string. |
| `Number` | A decimal number. |
| `Flag` | The keyword alone, when the flag is true. |
| `YesNo` | The keyword and `yes` or `no`. |
| `Trigger`, `TableTrigger` | `"event" NO-OVERRIDE PROCEDURE "name" CRC "x"`. A trigger with no CRC writes `CRC "?"`. A table trigger has a space at the end. |
| `IndexField` | `"name" ASCENDING` or `DESCENDING`, then `ABBREVIATED` and `UNSORTED`, with a space at the end. |
| `ExtraNumber`, `ExtraText` | An attribute that the model keeps as text in `Field::extras` and that the dump puts among the known ones. A number is bare; the other text is a string. |
| `Inverse` | The negative of another row (`NULL-ALLOWED`, `NOT-CASE-SENSITIVE`). The printer never writes it, and `attribute_text` writes it on request. |
| `NotKept` | An attribute of the grammar that the model drops. Nothing to write. |

The unknown value `?` is written bare. `INITIAL` writes `?` for a field that starts at the unknown value, and a string for the others, so `INITIAL "?"` stays a string (the model keeps `Field::INITIAL_QUOTED` for it).

The other attributes of `Field::extras` are written after the known ones, in their stored order, with their keyword in upper case: a number is bare, an empty text is the keyword alone, and any other text is a string. The extras that the layout names (`SQL-WIDTH`, `VIEW-AS`, `LENGTH`, `CAN-READ`, `CAN-WRITE`) are written in their place among the known attributes, because the dump has them there.

### Table

| Keyword | Style | Place |
|---|---|---|
| `AREA` | Quoted | dump |
| `LABEL` | Quoted | dump |
| `DESCRIPTION` | Quoted | dump |
| `VALEXP` | Quoted | dump |
| `VALMSG` | Quoted | dump |
| `FROZEN` | Flag | dump |
| `HIDDEN` | Flag | dump |
| `CATEGORY` | Quoted | unmeasured |
| `MULTITENANT` | YesNo | unmeasured |
| `KEEP-DEFAULT-AREA` | YesNo | unmeasured |
| `BUFFER-POOL` | Quoted | unmeasured |
| `ENCRYPTION` | YesNo | unmeasured |
| `CIPHER-NAME` | Quoted | unmeasured |
| `DUMP-NAME` | Quoted | dump |
| `TABLE-TRIGGER` | TableTrigger | dump |

The model drops `CAN-CREATE`, `CAN-DELETE`, `CAN-DUMP`, `CAN-LOAD`, `CAN-READ`, `CAN-WRITE`, `LABEL-SA`, `REPLICATION` and `VALMSG-SA` of a table.

The dump always writes `DUMP-NAME`: a table that was loaded with none gets its own name, as written (`DUMP-NAME "ALPHA1"` for `ADD TABLE "ALPHA1"`, no truncation). The printer writes the dump name that the model holds and no other, so the print of a schema loaded from a file with no `DUMP-NAME` has none. A comparison treats the two as one value (`docs/design/schema-diff.md`, "Attributes").

### Field

| Keyword | Style | Place |
|---|---|---|
| `DESCRIPTION`, `FORMAT` | Quoted | dump |
| `FORMAT-SA` | Quoted | dump |
| `INITIAL` | Quoted | dump |
| `INITIAL-SA` | Quoted | dump |
| `LABEL` | Quoted | dump |
| `LABEL-SA` | Quoted | dump |
| `POSITION` | Number | dump |
| `SQL-WIDTH` | ExtraNumber | unmeasured |
| `MAX-WIDTH` | Number | dump |
| `VIEW-AS` | ExtraText | dump |
| `COLUMN-LABEL` | Quoted | dump |
| `COLUMN-LABEL-SA` | Quoted | dump |
| `VALEXP`, `VALMSG` | Quoted | dump |
| `VALMSG-SA` | Quoted | dump |
| `HELP` | Quoted | dump |
| `HELP-SA` | Quoted | dump |
| `LENGTH` | ExtraNumber | dump |
| `EXTENT` | Number | dump |
| `DECIMALS` | Number | dump |
| `LOB-AREA` | Quoted | dump |
| `LOB-BYTES` | Number | dump |
| `LOB-SIZE` | Word | dump |
| `CLOB-CODEPAGE`, `CLOB-COLLATION` | Quoted | dump |
| `CLOB-TYPE` | Number | dump |
| `CAN-READ`, `CAN-WRITE` | ExtraText | unmeasured |
| `ORDER` | Number | dump |
| `MANDATORY` (negative `NULL-ALLOWED`) | Flag | dump |
| `CASE-SENSITIVE` (negative `NOT-CASE-SENSITIVE`) | Flag | dump |
| `FIELD-TRIGGER` | Trigger | dump |

A field that has no `LOB-SIZE` writes none: the model cannot tell `LOB-SIZE ?` from no attribute. The dump writes `EXTENT` before `DECIMALS`. A blob or a clob has no `MAX-WIDTH`; its `LOB-AREA`, `LOB-BYTES` and `LOB-SIZE` stand between `POSITION` and `ORDER`, and the older dump `fixtures/sp2k.df` puts them after `HELP`, so the printer keeps them after `DECIMALS`. A loaded `SQL-WIDTH` replaces `MAX-WIDTH` in the database, so the dump never has it.

### Index

| Keyword | Style | Place |
|---|---|---|
| `AREA` | Quoted | dump |
| `UNIQUE` | Flag | dump |
| `PRIMARY` | Flag | dump |
| `INACTIVE` | Flag | dump |
| `WORD` | Flag | dump |
| `IS-LOCAL` | Flag | unmeasured |
| `DESCRIPTION` | Quoted | dump |
| `INDEX-FIELD` | IndexField | dump |

The model drops `BUFFER-POOL` of an index.

### Sequence

| Keyword | Style | Place |
|---|---|---|
| `INITIAL`, `INCREMENT` | Number | dump |
| `CYCLE-ON-LIMIT` | YesNo | dump |
| `MIN-VAL` | Number | dump |
| `MAX-VAL` | Number | dump |

A limit that the model holds as `None` is not written; the dump writes `MAX-VAL` only when it is set.

### What the dumps show, and what they do not

"dump" means that a dump of OpenEdge 12.8.9 of a synthetic schema with every attribute shows the place of the row (`fixtures/print/dump-*.df`; the printer writes each of them back byte for byte, and the dump of a dump is the same text, step PR02). "Unmeasured" means that no dump shows the row, and the row keeps the place of the older dump `fixtures/sp2k.df` or of the dump program. The test `the_unmeasured_list_is_what_the_openedge_dumps_do_not_show` in `layout.rs` checks the list `UNMEASURED` against the dumps. The reasons:

- `CATEGORY`, the `CAN-*` attributes and `IS-LOCAL` load and are not stored (`_File._Category` stays blank), so no dump has them.
- `SQL-WIDTH` is not stored: its value becomes `MAX-WIDTH`.
- `MULTITENANT`, `KEEP-DEFAULT-AREA`, `BUFFER-POOL`, `ENCRYPTION` and `CIPHER-NAME` need a database with that feature, and `load_df.p` refuses them on the test database. `REPLICATION` and `KEEP-DEFAULT-AREA` are "Unknown TABLE keyword" there.

What else the dumps decided:

- A dump by table name (`dump_df.p ("t", ...)`) has the table and no sequence. `dump_df.p ("ALL", ...)` leaves out a `HIDDEN` table; with only a hidden table in the database it writes no table and no sequence (`fixtures/print/dump-hidden.df` is the dump by name, which keeps `HIDDEN`). The printer writes every table that the model holds.
- The `cpstream` line is the code page argument as typed (`""` gives the code page of the session); the text before the trailer does not depend on it (step PR03).
- The count of the trailer is in bytes of the written file (step PR04).
- A `-SA` attribute takes digits only, a field `AS rowid` and an array field in an index are refused, and a table name that is an OpenEdge keyword (`old`, `new`) is refused. The printer writes what the model holds, so it can write a text that `load_df.p` refuses. A lint rule for each of these is not part of the printer.

## The trailer

```text
.
PSC
cpstream=<code page>
.
0000058137
```

`trailer(codepage, count, line_end)` writes the five lines. The count has at least 10 digits. A control character in the code page name is left out. `trailer_count(text)` is the count that `dump_df.p` writes (step TR01): the bytes of the file through the first `.` of the trailer and its line feed, which is the length of the text before the trailer plus 2. It counts bytes, so a multi-byte character counts each of its bytes (step PR04). `load_df.p` never reads the count: a wrong count, a file with no trailer, a trailer with no count and a trailer with no `cpstream` line all load (steps TR02, TR03 and TR04). With CRLF line ends this crate still writes the length of the text plus 2, which is one less than the bytes through the `.` and its CRLF; a dump made on Windows has not been measured (step TR05). The count is of the bytes of the file as written: `recount_trailer` makes it again for a file that is not UTF-8, and `oxabl format` calls it with the encoding of the file. The reader of this crate ignores the count too.

The fixture `sp2k.df` has `0000060070` for a text of 58,159 bytes before its trailer. The fixture was edited after the dump, so its count is not the count of its text.

## The primary index of a table

OpenEdge 12.8.9 keeps one primary index in each table that has an index that is not a word index, whatever the text of the `.df` says. The loader does the same, so `Index::primary` is what OpenEdge holds and the printer, the diff and the delta read nothing else. The runs, each on a fresh database (the file names are the ones of the run, not of the repository):

| Step | Run | Result |
|---|---|---|
| PI01 | a table that gets `zz` and then `aa`, no `PRIMARY` anywhere | the dump has `PRIMARY` on `zz`: the first index added, not the first by name. The same when a later file adds the first indexes to a table that has none. A table that has a primary index keeps it when a later file adds an index with no `PRIMARY` |
| PI02 | `zz`, then `aa` with `PRIMARY` | `aa` is primary; an `ADD INDEX` that says `PRIMARY` takes the flag from the primary index |
| PI03 | the primary index `p` and the indexes `z`, `a`, `m` (also with `Z`, `_x`, `a10`, `a9`, `B1`, `b2`) dropped alone | the first of the others by name is primary: `a`, `a10`, `Z`. The names fold to upper case for this order and for the order of the dump: `Z` comes before `_x`, and `xA` before `x_y` |
| PI04 | a `WORD` index added first, then a plain index | the plain index is primary. Dropping the primary index skips a word index too |
| PI05 | `DROP INDEX` of the only index that is not a word index | refused ("Cannot remove last non-word index") and the load is backed out |
| PI06 | `DROP FIELD` of a field that the primary index uses, with other indexes on another field | refused (161, "must change Prime-Index before deleting primary Index"); a field that only other indexes use is dropped with them |

The loader does the same: an `ADD INDEX` makes the primary index as PI01 and PI02 say, and a `DROP INDEX` as PI03 to PI05 say (the last one and PI06 are `SCHEMA0020`), and a `DROP FIELD` drops the indexes that use the field. The edit engine settles the primary flags of a table after an edit the same way, so the model of an edited text is the model of its load.

## What the model does not keep

The printer writes the model. It does not write:

- Comments and blank lines of the source text.
- `ADD DATABASE` and `ADD CONSTRAINT`.
- The attributes of the layout tables that the model drops (see above).
- The attributes of a table or an index that the grammar does not know.
- The `TYPE` of a table.
- `UPDATE`, `RENAME` and `DROP` directives. The loader applies them, so the printer writes the result.

The formatter works on the tree (`docs/design/schema-tree.md`), so it keeps all of them.

Some values come back in another form, because the model keeps one value for both:

- A bare `?` is no value for a text of a field (`LABEL`, `HELP`, `FORMAT` and the others), as OpenEdge reads it, and the printer writes no line. A quoted `"?"` is the text `?`.
- `VIEW-AS` and the other attributes that the model keeps as they are have one value for a bare `?` and a quoted `"?"`.
- A bare word and a quoted string are one value. The printer writes a string.
- `ADD UNIQUE INDEX` is the `UNIQUE` attribute.
- A field that two files declare with different types has the type `Error`. The printer writes `unknown`.
- A type that the loader does not know comes back in lower case.
- A multi-line value in the event or the procedure of a trigger ends the trigger when it is read again, because the reader takes the rest of the line after a line break for a new line. OpenEdge names have no line break.

## The round trip

For each text that the loader reads, `model_text(load(print_schema(load(text))))` is `model_text(load(text))`, and the second print is the first. `oxabl_schema::test_support::model_text` lists every value of the model, with no source span, one line for each table, field, index and sequence. It lists the extras of a field in the order of their text, because the printer puts the extras that the dump places among the known attributes in their place.

`crates/oxabl_schema/tests/print.rs` runs the round trip on every `.df` file of the repository (the test lists them and fails when a file is missing), on the fixtures of `fixtures/print/`, and on 300 generated tables whose values are made of quotes, line breaks, `#`, `/*`, `.`, `?` and directive keywords. The tests that read `model_text` need the feature `test-support`, which the other crates of the workspace turn on in their dev dependencies; `cargo test -p oxabl_schema --features test-support` runs them.

### Known differences from the Sports2000 dump

`print_schema(load(sp2k.df))` is `sp2k.df` except for these places (the constant `SP2K_DIFFERENCES` in the test):

| In the fixture | Printed | Why |
|---|---|---|
| `ADD UNIQUE INDEX "custnumbillto" …` | `ADD INDEX …` and a `UNIQUE` line | `UNIQUE` is an attribute of the model |
| `LABEL ?` | no line | no `LABEL` |
| `INITIAL now` | `INITIAL "now"` | `INITIAL` is a string |
| the attributes of `UPDATE TABLE "Warehouse"` | in `ADD TABLE "Warehouse"` | the loader applies the update |
| `LOB-SIZE ?` | no line | no `LOB-SIZE` |
| the two `INDEX-FIELD` lines of `warehousename2` | a space at the end | the dump writes the space |
| `UPDATE INDEX … BUFFER-POOL`, `UPDATE TABLE`, `ADD CONSTRAINT` | no text | applied, dropped by the model, or not kept |
| the one `FIELD-TRIGGER` line | a space at the end | the dump of OpenEdge 12.8.9 writes the space; the older dump of the fixture has none |
| the count of the trailer | the count of the printed text | the fixture was edited after the dump |

The comparison with a real `dump_df.p` needs an OpenEdge scratch database. It is opt-in and is not part of this change.

## The directives of a delta

`print_directive` writes one directive of a delta file:

- `Add` writes an object: a table (its own attributes only), a field, an index or a sequence.
- `Drop` writes `DROP TABLE "t"`, `DROP FIELD "f" OF "t"`, `DROP INDEX "i" ON "t"` or `DROP SEQUENCE "s"`.
- `Rename` writes `RENAME TABLE "a" TO "b"`, `RENAME FIELD "a" OF "t" TO "b"`, `RENAME INDEX "a" TO "b" ON "t"` or `RENAME SEQUENCE "a" TO "b"`.
- `Update` writes the object and the attributes that `attribute_text` made.
- `UpdatePrimaryIndex` and `UpdateInactiveIndex` write `UPDATE PRIMARY INDEX "i" ON "t"` and `UPDATE INACTIVE INDEX "i" OF "t"`, the second as `dump_inc.p` writes it (step DL14).

`attribute_text(kind, keyword, value)` writes one attribute with the style of its layout row, so a delta and a dump write one attribute in one way. `AttrValue::Unknown` writes `?`, which clears the attribute in an `UPDATE`. It gives `None` for what it cannot write: a keyword of another kind, an attribute that the model drops, a value of the wrong type, and a flag that is `false` where the grammar has no keyword for it (`FROZEN`, `HIDDEN`, `PRIMARY`, `UNIQUE`, `WORD`, `INACTIVE`, `IS-LOCAL`). `MANDATORY` and `CASE-SENSITIVE` write `NULL-ALLOWED` and `NOT-CASE-SENSITIVE` for `false`. The caller of such an attribute decides what to do; the delta writer refuses the change.

The order of the directives of a delta is in `docs/design/schema-diff.md`, "Delta". `crates/oxabl_schema/fixtures/print/directives.df` is the golden text of one directive of each kind, and a test loads it onto a base schema.
