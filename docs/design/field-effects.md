# Field effects

An effect of `oxabl_effects` names a table and an operation. This document says what else the analysis keeps about the fields of a statement: the field uses, the record uses, the field set of each effect, and the table names as written. The rules that need to know which fields a statement reads or writes read these facts, and so does `explain`.

The facts come from `oxabl_effects::analyze_file`. The code is in `crates/oxabl_effects/src/fields.rs`.

## Field uses

A `FieldUse` is one reference to a field of a table that the file knows: a table of the loaded schema, or a temp-table of the file.

| Part | Meaning |
|---|---|
| `buffer`, `table` | The buffer of the reference and its table. |
| `at` | The field name as written: the last `.` segment of the reference, with no subscript. |
| `statement` | The statement that holds the reference. |
| `field` | The table's own spelling of the field. |
| `access` | `Read`, or `Write(kind)` for an assignment target, for the `VALUE` target of `GET-KEY-VALUE` (`assign`) and for `UPDATE`, `SET`, `IMPORT` and `INSERT` of the field. |
| `abbreviated` | The written name is a proper prefix of `field`. |

The scope analysis finds the references. The field is the exact name in the table, else the one field the name is a prefix of (`TableInfo::field_at`). The compiler does the same (the OpenEdge results for `customer.CustNa` and for `customer.CustN`, a prefix of two fields, which it refuses). A bare word takes the same rule against the buffers that the file names, with or without a record phrase or block around it (the OpenEdge result for `DISPLAY CustNa.` after `FIND FIRST customer`): the exact name of a field of one of those buffers wins, else the one field that the word abbreviates in one buffer. A name that is no field, or a prefix of two fields, gives no field use. The `LINT0003` rule reports an unknown name.

The targets of the `ASSIGN` clause of a `BUFFER-COPY` are writes of kind `Assign`. The scope analysis reads them as plain references, so the collection marks them.

## Record uses

A `RecordUse` is a statement that names a whole record or a list of its fields:

| Kind | Statement |
|---|---|
| `BufferCopySource`, `BufferCopyTarget` | `BUFFER-COPY a [USING f ... \| EXCEPT f ...] TO b` |
| `RawTransferSource`, `RawTransferTarget` | `RAW-TRANSFER a TO b` |
| `Export` | `EXPORT b` |
| `Import` | `IMPORT b` |
| `Input` | `UPDATE b`, `SET b`, `INSERT b`, `ASSIGN b.` (the screen form) |
| `Display` | `DISPLAY b [EXCEPT f ...]`, when `b` is a whole item of the list (`RECID(b)` is not) |
| `BufferCompare` | `BUFFER-COMPARE a [USING f ... \| EXCEPT f ...] TO b`: one use for each side, both reads. The list of each side is `Only` the fields that both records have by name, less the `EXCEPT` names or limited to the `USING` names (OpenEdge 12.8.9: the `ACCESS` rows are those fields on each side and no other). A side with no known table makes the statement unknown (`EffectUnknown::SkippedStatement`) and gives no use, never a read of every field |

The field list is `All`, `Except(names)` or `Only(names)`, in the table's own spelling. A name that the table does not have stays as written. The `EXCEPT` list of `UPDATE`, `SET`, `INSERT`, `EXPORT`, `IMPORT` and `ASSIGN` is read, and its names are neither reads nor writes of a field.

The names of a `BUFFER-COPY` or `BUFFER-COMPARE` list are fields of the source, as `f` or as `a.f` for the source `a`. OpenEdge 12.8.9 reads the list against the source, never against the target (R4-01 to R4-07):

- A `BUFFER-COPY` name may be an abbreviation. It is the unique field of the source that it is a prefix of, also when it is a prefix of two fields of the target (`Reg`). A `BUFFER-COMPARE` name must be a field written in full: OpenEdge was not asked about an abbreviation there.
- A name that is no field of the source does not compile (error 201). A prefix that two fields of the source share is no one field. Both leave the list not understood.
- `a.f` is the field `f` of the source.
- An `EXCEPT` name that the target of a `BUFFER-COPY` qualifies (`thing.Region`) compiles with warning 5378, "The EXCEPT phrase of the BUFFER-COPY statement only honors fields in the source buffer", and the field is copied. The name leaves the list, the list stays understood and the field is written. The name must be a field of a target that the model knows. OpenEdge was not asked about such a name in a `USING` list.
- A name qualified by any other record, and a second `EXCEPT`, leave the list not understood.

A list that is not understood gives no record use, and the unit gets `EffectUnknown::SkippedStatement`. The target field of a name is the one of the same full name.

A `BUFFER-COPY` goes by field name: a target field that the source does not have keeps its value. When the source is a schema table or a temp-table that the file declares, the list of the target is the target fields that the source has, less the `EXCEPT` list or limited to the `USING` list. It stays `All` or `Except` when the source has every one of them. When the source is not known (a temp-table with a `LIKE` of a table the schema lacks, a table parameter) the list is `Only` with no name, and the unit gets `EffectUnknown::SkippedStatement`: no field is a known write, and a rule that judges a window gives no answer.

An `EXCEPT` list goes on over every word, an unreserved keyword that is a field name (`date`) too, up to a token that ends a statement or its record part (`.`, `:`, `NO-ERROR`, `NO-LOBS`, a frame phrase, `WHEN`, `EDITING`, `GO-ON`). A list that ends at another token is not read, and neither is a list that holds a second `EXCEPT`, a name that another buffer qualifies (`ordhead.OrdDate` in the list of `customer`), or, when the table of the record is known, a name that is no field of it (an abbreviation of a field is one). Such a list gives no record use and the unit gets `EffectUnknown::SkippedStatement`. The scope analysis consumes none of its names, so the names stay references and a name of another record keeps its update.

A `RAW-TRANSFER` side that is not a buffer of the file (a variable, or a `FIELD` form) gives no record use. The unit gets `EffectUnknown::SkippedStatement`.

## The field set of an effect

`Effect::fields` is what the statement shows about its own buffer. It is not every field the statement reads.

- A read lists the fields of its own buffer that its record phrase names: the `WHERE` fields, the `BY` fields of the first phrase of a statement, and the fields of an `OF` join. A field of another buffer in the `WHERE` is a join (see below), not a field of this read. A `CAN-FIND` reads a buffer of its own, so no field reference of the file belongs to it: its `WHERE` is read for the names that are fields of its table (qualified by its buffer, or a bare exact name that no declaration hides).
- An assignment gives its one field in `written`.
- `UPDATE b`, `SET b`, `IMPORT b`, `INSERT b` and `ASSIGN b.` set `all_written`. With an `EXCEPT` list, `all_written` stays set and `except` holds the names of the list, in the table's own spelling: the statement writes every field but those. The names of the list are no field uses and make no write of their own, so the statement is one update effect.
- A `BUFFER-COPY` target sets `all_written` for no list and for `EXCEPT`, when the source has every field of the target. With `EXCEPT`, `except` holds the list. Else, and for `USING`, it gives the list, and the fields of its `ASSIGN` clause.
- A create and a delete give no fields.

`all_read` stays false in this version. A statement that reads a whole record (`EXPORT`, the source of a `BUFFER-COPY`) has no read effect. Its record use says it.

`Effect::buffer` is the buffer of the effect.

## Table names

A `TableNameUse` is a table name as written in a read, or in the `FOR` of a `DEFINE BUFFER` of a database table, with the schema's spelling. The abbreviated names of other statements are in it too: the qualifier of a field (`custo.CustName`), and the buffer of a `CREATE`, `DELETE`, `RELEASE` or other statement. The compiler accepts an abbreviation of a table name (`FIND FIRST cust`), so `abbreviated` says that the written name is shorter than the table name.

The scope analysis resolves a table name that the file does not define to the schema table of that name, else to the one schema table that it abbreviates (`oxabl_scope` `abbreviated_table`). So the effects, the field uses and the record uses of `custo` carry the table `customer`, and `customer` and `custo` are one buffer. A name that matches two tables, or none, stays `Table::Unknown`. It gives `EffectUnknown::UnplacedTable` when it can be a table of the schema that the analysis could not place: the name of a table or the leading part of one (`Schema::may_name_table`), so a name that matches two tables, and any name at all in an include file read on its own and in a class with a base class that is not read, because the includer or the base class may define a buffer of that name for a table (`RecordRead::unplaced`, the same rule for a read and for a write). It gives `EffectUnknown::UnknownTable` when the schema cannot have the table under that name and the file shows every definition: the name is no table and no leading part of one, as a table of another database is. The usage index makes a gap (`unknown-table`) from `UnplacedTable` only. A temp-table of the file, or a buffer, is never an abbreviation of a table, and a name written in full wins: only a schema table takes an abbreviation. A bare word never abbreviates a table, because it may be a field. A class with a base class, an include file read on its own, and a file with an include that did not arrive have no abbreviation: the file may define the name. A `DEFINE BUFFER b FOR t` is a table name only when the scope analysis makes the buffer of a database table.

A class that inherits from a class that is not read (it is on no include path, or the AVM supplies it) may define a temp-table or buffer of any name. A name that the schema has stays that table, and every use of it is uncertain: it is a use of the schema table only if the unread class defines no record of that name, so a count of uses of the table is an upper bound for such a class, and the index of a search of it is not known. The buffer (`Buffer::unread`) and the read (`RecordRead::unread`) are marked. The effect of a read has `Access::Unknown(IndexUnknown::UnplacedTable)`: it is listed apart and never counts for an index. A field of the buffer is a `FieldUse` with `unread` set, and a whole-record statement of it is a `RecordUse` with `unread` set (`BUFFER-COPY`, `EXPORT` and the others); the usage index keeps neither as a known use, and the joins of the read, or with the buffer on the other side, are not kept at all, so they are no evidence of a relation. The unit gets `EffectUnknown::UnplacedTable` at a read, a write or any reference of such a buffer, a field or a whole record. The default lock of such a read is `Lock::Unknown`, and the scopes of its buffer are unknown. A name that the schema lacks stays `Table::Unknown`. A name written with a database qualifier is the table and gives no unknown, with one exception.

`held.plain`, where `plain` is a table, is also a field `plain` of a record `held`. It is not established as the table when all of these hold: `held` is no logical database name (`Schema::names_database`: the `databases` list of `[workspace.preprocessor]`, else the `.df` file names, and `DICTDB`), the file can hide a definition (an include that did not arrive, an include file read on its own, a class with a base class that is not read, a parse that recovered from an error), and the position can take a field (`FIND`, `AVAILABLE`, `BUFFER` and the other record positions cannot). A read is then silent. A write gives `EffectUnknown::UnplacedTable`, and the usage index makes an `unknown-table` gap for both. A file that hides nothing still reads `held.plain` as the table of a database.

## Joins

`Effect::joins` lists the conditions of a search that compare a field of the searched table with a field of another buffer. Index selection does not use them. Join completion and the relations between tables read them.

| Part | Meaning |
|---|---|
| `field` | The searched table's spelling of its field. |
| `other_buffer`, `other_table`, `other_field` | The other side: the buffer as written, its table, and the table's spelling of the field. |
| `op` | `Eq`, `Ne`, `Lt`, `Le`, `Gt`, `Ge`, `Begins` or `Matches`, read as `field op other_field`. |
| `kind` | `Where` for a comparison, `Of` for an `OF` phrase. |
| `at` | The comparison, or the `OF name` phrase. |
| `conjunct` | The condition is a top-level `AND` of the phrase, so it holds for every record the search finds. A branch of an `OR` has `false`. |

A side is a field of another buffer when it is one name: `b.f` where `b` is a buffer of the file other than the phrase's own, or a bare word that the scope analysis resolved to a field of another buffer. A qualifier that abbreviates a table name (AB07) is the buffer that the scope analysis resolved it to, on either side. The access of the search stays Unknown (`unresolved-name`) for such a qualifier: index selection reads only a qualifier that is written in full. The field must resolve in that buffer's table, by its full name or as the one field the name is a prefix of. A value, a variable, an expression, a function call and a qualifier that is a variable are not joins. A comparison under `NOT` is not a join. A comparison with the field of the searched table on the right turns the operator round (`a.x < b.y` is `b.y > a.x`). `BEGINS` and `MATCHES` count only with the field of the searched table on the left.

An `OF` phrase gives one join for each field of the key that the compiler joins on. The rule is `oxabl_schema::of_join_fields`: the one unique index of the other table that the searched table has all fields of, else the one unique index of the searched table that the other table has all fields of. The compiler refuses a join with more than one such index (error 446, "More than one index found"), so the model gives no join, and the access of the search is Unknown (`of-join`). OpenEdge was asked about a covering unique index on one side only (OF01, OF02). A covering unique index on each side does not compile either (R4-08: error 446, with the tables in either order), and an inactive covering unique index counts (R4-09: 446). The model gives no join for these, and the same Unknown: no XREF exists for a program that does not compile, so the join evidence is not decided, and the model claims no key for it. The name after `OF` is a buffer of the file, else the default buffer of the one table that it abbreviates (AB06). The fields of an `OF` join are also in the field set of the read.

An unexpanded include in the phrase gives no joins.

## Dynamic access

A field named at run time is not a field use. `BUFFER-FIELD(`, `h::name` and `:BUFFER-VALUE` give the unit `EffectUnknown::DynamicField`, found by a token scan. So do the handle methods that copy, compare, transfer or serialize a whole record, whose record is the handle's: `:BUFFER-COPY(`, `:BUFFER-COMPARE(`, `:RAW-TRANSFER(`, `:WRITE-JSON(`, `:WRITE-XML(`, `:READ-JSON(`, `:READ-XML(` and `:SERIALIZE-ROW(`. `DISPLAY record` gives an `ACCESS` row for every field in the XREF, also with an `EXCEPT` list, which the XREF does not show (OpenEdge 12.8.9, R4-12 and R4-13): the model keeps the list, so the XREF oracle does not compare it. The text rendering `dump` does not show this reason, because its snapshots are older. `dump_fields` shows it.

The reason is about which field, not which table. A call summary is by table, so `summary::Node::of_unit` leaves this reason out: a callee that only reads fields by name keeps a complete summary, and a rule that asks whether the callee writes the database (TX004) gives the same answer as before the field facts existed. A consumer of the field facts (the usage index) reads the reason from `UnitEffects::unknown`.

## Cost

The field facts cost time in every file and memory for each file that a run keeps. `EffectOptions::detail` says how much `analyze_file` computes. `Detail::Fields` is the default and computes everything. `Detail::Tables` computes the table level only: the effects, their access shapes and the calls, with empty `Effect::fields` and `Effect::joins`, and no `DynamicField` reason. `FileEffects::field_uses`, `record_uses` and `table_name_uses` then panic, so an empty answer is never read as "no field is used".

A run of `oxabl check` uses `Detail::Tables` in two places:

- The summaries that the run keeps for every file it reaches (`LintPipeline::build_run_effect_summaries`). The run holds them to its end and asks nothing of the effects of a kept file: the call summaries are solved and kept apart. So the build frees the effects of each file (`FileEffects::drop_effects`) and keeps the units, with their calls and unknown reasons. `effect_lenses` and `routine_markdown` need the effects and panic on such a file. An `Effect` is 216 bytes, 88 of them for `buffer`, `fields` and `joins`, so keeping them for every file of a large workspace was most of the memory gain over the previous release. The files of these summaries also keep no table of line starts: only `explain` reports lines, and it needs the effects, so only the summaries with field facts make the table.
  A run asks only `TX004`'s question, what the callee of a `RUN` does. So the pass analyses the effects of the files that are run, and reads a file that nothing runs for the targets of its `RUN`s alone: it has no units and no summaries, and it is not parsed when it has no `RUN`. A scan for the word after each `RUN` in the file text picks how a file is read first. It misses a name that the preprocessor writes, and such a program is read again with its effects, so the scan changes the cost and no answer. The `effects.summary_analysis` tally of `oxabl_common::test_tally` counts the analyses.
- The effects of one file in a registry run (`RunShared::effects`). The registry computes the field facts only when an enabled rule says it reads them: a rule made with `FnRule::over_field_effects` or `FnRule::over_field_effects_semantic` (`Rule::reads_fields`). IG001, IG002, IG003 and ST001 are such rules, because IG001 and IG002 read a field with no write as not assigned and would report every `CREATE` over an empty list. A rule made with `FnRule::over_effects` that reads a field fact panics at the first read, so a run never reads an empty list as "no field is used". `crates/oxabl/tests/cli_tests/integrity_cli.rs` turns each of the four on alone and checks that it gets the facts. Rules that share a file share one analysis, with the field facts when any of them reads them.

Hover, `explain` and the usage pass of the daemon build the summaries with the field facts. `crates/oxabl_bench/tests/effects_fields_alloc.rs` holds the cost of a run with no rule over fields: the bytes that the run summaries keep for each file (the units only), and the allocations of the lint run for each field a file names.

## Bounds

A file has at most `MAX_FIELD_USES` (65,536) field uses. A reference past the limit is dropped, and every unit gets `EffectUnknown::TooComplex` at the first dropped reference. A rule must not read a missing field use as "the field is not used".

## Text rendering

`FileEffects::dump_fields` is a second text for snapshots, in `crates/oxabl_effects/tests/fields/`. The text of `dump` and the `.effects` snapshots do not change.

## Explain and the hover

`oxabl explain` shows the field set and the joins of each direct effect (`fields` and `joins` in the JSON, version 1; a `fields:` line and `join:` lines in the text). The effects of a summary have none. The hover of a procedure adds `Writes fields:` and `Reads fields:` lines from the direct effects of the unit, at most ten names in each, then `+N more`. A whole record shows as `table.*`. The keys are additive, so the document version stays 1. The file `crates/oxabl/skill/references/explain.md` has the keys.

## The oracle

The compiler writes the fields a program uses into its XREF: an `ACCESS` row, and an `UPDATE` row for a write. `oxabl_effects::xref` compares them with the model.

- `xref::fields` reads the `ACCESS` and `UPDATE` rows of an XREF file.
- `xref::model_fields` lists the rows the model expects. A field use gives an `ACCESS` row, and an `UPDATE` row too when it is a write. A `BUFFER-COPY` gives an `ACCESS` row for each field of a database source that its list leaves in (the names of the list are `REFERENCE` rows: R4-10 and R4-11), and an `UPDATE` row for each field of a database target that the list leaves in. An `OF` join gives an `ACCESS` row for the key field of each table. Temp-tables give no row. A `BUFFER-COMPARE` gives an `ACCESS` row for each field of its list on each database side (R4-14 to R4-16). The other record uses (`DISPLAY`, `EXPORT`, `IMPORT`, `RAW-TRANSFER`) give none: the XREF rows of `DISPLAY` do not show the list, and the others were not captured.
- `xref::compare_fields` matches the two sides by file, line, table (without its database), field and update flag, ASCII case ignored. It gives the matched count, the compiler's rows the model misses and the model's rows the compiler does not have. `recall` and `precision` are the shares of the compiler's rows that the model has and of the model's rows that the compiler has.

`crates/oxabl_effects/tests/xref/fields.p` and `fields.xref` are a program and the compiler's output for it (OpenEdge 12.8.9). The model has all ten rows. The compiler names an abbreviated field by its full name, and gives an assignment target an `ACCESS` row too.

To compare a source tree, with the XREF files that `scripts/gen-xref.sh` writes:

```sh
OXABL_EFFECTS_XREF_SRC=<source dir> OXABL_EFFECTS_XREF_FIELDS=1 \
  cargo run -p oxabl --release --example effects_xref
```

With `OXABL_EFFECTS_XREF_DETAIL` set, each row that the model misses is printed.

Recall: pending the corpus run.
