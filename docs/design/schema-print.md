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

- The sequences first. Then, for each table in the order of the model, `ADD TABLE`, each `ADD FIELD`, each `ADD INDEX`.
- Each directive ends with a blank line. The text of several objects is the concatenation of their texts.
- One header line, then one line for each attribute, indented by two spaces. The dump ends the header of a field and of an index, each `INDEX-FIELD` line and each `TABLE-TRIGGER` line with a space, and the printer does the same.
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
| `AREA` | Quoted | sp2k |
| `LABEL` | Quoted | pending PR01 |
| `DESCRIPTION` | Quoted | sp2k |
| `VALEXP` | Quoted | sp2k |
| `VALMSG` | Quoted | sp2k |
| `FROZEN` | Flag | pending PR01 |
| `HIDDEN` | Flag | pending PR01 |
| `CATEGORY` | Quoted | pending PR01 |
| `MULTITENANT` | YesNo | pending PR01 |
| `KEEP-DEFAULT-AREA` | YesNo | pending PR01 |
| `BUFFER-POOL` | Quoted | pending PR01 |
| `ENCRYPTION` | YesNo | pending PR01 |
| `CIPHER-NAME` | Quoted | pending PR01 |
| `DUMP-NAME` | Quoted | sp2k |
| `TABLE-TRIGGER` | TableTrigger | sp2k |

The model drops `CAN-CREATE`, `CAN-DELETE`, `CAN-DUMP`, `CAN-LOAD`, `CAN-READ`, `CAN-WRITE`, `LABEL-SA`, `REPLICATION` and `VALMSG-SA` of a table.

### Field

| Keyword | Style | Place |
|---|---|---|
| `DESCRIPTION`, `FORMAT` | Quoted | sp2k |
| `FORMAT-SA` | Quoted | pending PR01 |
| `INITIAL` | Quoted | sp2k |
| `INITIAL-SA` | Quoted | pending PR01 |
| `LABEL` | Quoted | sp2k |
| `LABEL-SA` | Quoted | pending PR01 |
| `POSITION` | Number | sp2k |
| `SQL-WIDTH` | ExtraNumber | pending PR01 |
| `MAX-WIDTH` | Number | sp2k |
| `VIEW-AS` | ExtraText | sp2k |
| `COLUMN-LABEL` | Quoted | sp2k |
| `COLUMN-LABEL-SA` | Quoted | pending PR01 |
| `VALEXP`, `VALMSG` | Quoted | sp2k |
| `VALMSG-SA` | Quoted | pending PR01 |
| `HELP` | Quoted | sp2k |
| `HELP-SA` | Quoted | pending PR01 |
| `LENGTH` | ExtraNumber | sp2k |
| `DECIMALS`, `EXTENT` | Number | sp2k |
| `LOB-AREA` | Quoted | pending PR01 |
| `LOB-BYTES` | Number | sp2k |
| `LOB-SIZE` | Word | sp2k |
| `CLOB-CODEPAGE`, `CLOB-COLLATION` | Quoted | pending PR01 |
| `CLOB-TYPE` | Number | pending PR01 |
| `CAN-READ`, `CAN-WRITE` | ExtraText | pending PR01 |
| `ORDER` | Number | sp2k |
| `MANDATORY` (negative `NULL-ALLOWED`) | Flag | sp2k |
| `CASE-SENSITIVE` (negative `NOT-CASE-SENSITIVE`) | Flag | sp2k |
| `FIELD-TRIGGER` | Trigger | sp2k |

A field that has no `LOB-SIZE` writes none: the model cannot tell `LOB-SIZE ?` from no attribute.

### Index

| Keyword | Style | Place |
|---|---|---|
| `AREA` | Quoted | sp2k |
| `UNIQUE` | Flag | sp2k |
| `INACTIVE` | Flag | pending PR01 |
| `PRIMARY` | Flag | sp2k |
| `WORD` | Flag | sp2k |
| `IS-LOCAL` | Flag | pending PR01 |
| `DESCRIPTION` | Quoted | pending PR01 |
| `INDEX-FIELD` | IndexField | sp2k |

The model drops `BUFFER-POOL` of an index.

### Sequence

| Keyword | Style | Place |
|---|---|---|
| `INITIAL`, `INCREMENT` | Number | sp2k |
| `CYCLE-ON-LIMIT` | YesNo | sp2k |
| `MIN-VAL` | Number | sp2k |
| `MAX-VAL` | Number | pending PR01 |

A limit that the model holds as `None` is not written.

### Pending rows

"sp2k" means that `crates/oxabl_schema/fixtures/sp2k.df` shows the place of the row in an `ADD` directive. "Pending PR01" means that it does not. Such a row has the place that the dump program is known to give it, and it waits for the dump of a synthetic schema that holds every attribute. A test (`the_pending_list_is_what_the_sp2k_fixture_does_not_show` in `layout.rs`) checks the list `PENDING_PR01` against the fixture. When the dump arrives, the owner puts each row in its place and removes it from the list.

These details wait for the same step:

- The order of the objects (the sequences first, then each table with its fields and its indexes), and the order of the fields (the model order, not `ORDER`).
- The two spaces of the indentation, and the space at the end of a header, an `INDEX-FIELD` line and a `TABLE-TRIGGER` line. The fixture shows no space at the end of the one `FIELD-TRIGGER` line, so a field trigger has none.
- The style of `CATEGORY`, `CIPHER-NAME`, `BUFFER-POOL` and `LOB-AREA` (a string), of `MULTITENANT` and `KEEP-DEFAULT-AREA` (`yes`), and of the order of `ABBREVIATED` and `UNSORTED`.
- That a limit that is `None` is not written.

Steps PR02, PR03 and PR04 test the printer against the dump: the dump of a dump is the same text, the `cpstream` line for each code page, and the count with a multi-byte character.

## The trailer

```text
.
PSC
cpstream=<code page>
.
0000058137
```

`trailer(codepage, count, line_end)` writes the five lines. The count has at least 10 digits. A control character in the code page name is left out. `trailer_count(text)` is the length of the text before the trailer, in bytes: the offset of the first `.` of the trailer.

The count is pending (steps TR01 to TR05). The fixture `sp2k.df` has `0000060070` for a text of 58,159 bytes before its trailer, so the count is not that length, or the fixture was edited after the dump. Until the dump says what it counts, the printer writes the length of the text. The reader of this crate ignores the count. Tests with the count carry the marker `pending OpenEdge confirmation`.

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

- A bare `?` and a quoted `"?"` are one value for every attribute but `INITIAL`.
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
| `LABEL ?` | `LABEL "?"` | one value for both |
| `INITIAL now` | `INITIAL "now"` | `INITIAL` is a string |
| the attributes of `UPDATE TABLE "Warehouse"` | in `ADD TABLE "Warehouse"` | the loader applies the update |
| `LOB-SIZE ?` | no line | no `LOB-SIZE` |
| the two `INDEX-FIELD` lines of `warehousename2` | a space at the end | the dump writes the space |
| `UPDATE INDEX … BUFFER-POOL`, `UPDATE TABLE`, `ADD CONSTRAINT` | no text | applied, dropped by the model, or not kept |
| the count of the trailer | the length of the text | pending |

The comparison with a real `dump_df.p` needs an OpenEdge scratch database. It is opt-in and is not part of this change.

## The directives of a delta

`print_directive` writes one directive of a delta file:

- `Add` writes an object: a table (its own attributes only), a field, an index or a sequence.
- `Drop` writes `DROP TABLE "t"`, `DROP FIELD "f" OF "t"`, `DROP INDEX "i" ON "t"` or `DROP SEQUENCE "s"`.
- `Rename` writes `RENAME TABLE "a" TO "b"`, `RENAME FIELD "a" OF "t" TO "b"`, `RENAME INDEX "a" TO "b" ON "t"` or `RENAME SEQUENCE "a" TO "b"`.
- `Update` writes the object and the attributes that `attribute_text` made.
- `UpdatePrimaryIndex` and `UpdateInactiveIndex` write `UPDATE PRIMARY INDEX "i" ON "t"` and `UPDATE INACTIVE INDEX "i" ON "t"`.

`attribute_text(kind, keyword, value)` writes one attribute with the style of its layout row, so a delta and a dump write one attribute in one way. `AttrValue::Unknown` writes `?`, which clears the attribute in an `UPDATE`. It gives `None` for what it cannot write: a keyword of another kind, an attribute that the model drops, a value of the wrong type, and a flag that is `false` where the grammar has no keyword for it (`FROZEN`, `HIDDEN`, `PRIMARY`, `UNIQUE`, `WORD`, `INACTIVE`, `IS-LOCAL`). `MANDATORY` and `CASE-SENSITIVE` write `NULL-ALLOWED` and `NOT-CASE-SENSITIVE` for `false`. The caller of such an attribute decides what to do; the delta writer refuses the change.

The order of the directives of a delta that OpenEdge accepts is pending (steps DL01 to DL08). `crates/oxabl_schema/fixtures/print/directives.df` is the golden text of one directive of each kind, and a test loads it onto a base schema.
