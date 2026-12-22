# `oxabl db check --against <base>`

`oxabl db check` answers one question for a schema change: what does the code of the workspace say about it. It compares the schema before the change (the base) with the schema after it (the configured `.df` files on disk), and reads the code against both. It is the command line twin of `oxabl/whatIf` (`docs/design/what-if.md`) and shares its logic. The code is `crates/oxabl/src/schema_cmd/{check.rs, base.rs, report.rs}`. The command is `db`, with `database` as an alias; `oxabl schema` is another command and does not change.

## The base

`--against <base>` is one of:

- a `.df` file: the whole base schema;
- a folder: its `.df` files, in the order of their names, as the loader merges them;
- a git revision: the schema files that the `oxabl.toml` at the revision names, as they were at the revision.

A name that is a file or a folder on disk is a path. Anything else is a revision. A revision is read with `git`, started as a process with no shell and no new dependency (`rev-parse` for the work tree, the top of it and the commit; `cat-file blob <commit>:<path>` for each file). Every file is read from one commit, so a branch that moves during the run does not mix two states. The text is decoded as `[workspace.sources].encoding` says and put in an in-memory file system at the configured path, so the loader sees the base as it sees the new schema.

The base is the configured schema of the base, not the files of today's configuration. A delta file that the change adds to `[workspace.schema].files` is not in the base, and its directives are the change. A folder in `files` is read at the revision too: its `.df` files at the revision, in the order of their names.

These are exit 2, each with its reason on stderr: a root that is not in a git work tree, a revision that git does not know, a revision with no `oxabl.toml`, a schema file that the `oxabl.toml` at the revision names and the revision does not hold, a base that did not load whole (a load error, or a directive that the loader does not apply, can hide a difference), a base of two or more databases that the check reads as one (the new schema has one) and whose files add a table, a sequence or a field twice (`SCHEMA0010`, `SCHEMA0011`: the last one would replace the others), and a configured schema that did not load whole.

## What it reads

1. The new schema: the files of `[workspace.schema]`, as `oxabl check` reads them.
2. The base schema, loaded as the workspace loads its own (with the built-in tables), so that the code resolves against it.
3. `diff(base, new, hints)` (`docs/design/schema-diff.md`), with `--renames FILE` as for `oxabl db diff`. A diff with no change ends the run: exit 0.
4. The usage index and the dependency graph of the workspace, **built against the base schema** (`usage_walk::build_walk`, the walk that `oxabl effects` makes with `build_index`). The code uses what the change drops. Against the new schema those uses no longer resolve, so a dropped field would have no use. The code is read as it is on disk. The whole workspace is read, whatever `PATH` is: a file or a subfolder only finds the workspace root, because a part of the code cannot say that an object is unused.

## The four reports

In this order:

1. **Findings.** The `.df` lint of the configured files with the `schema` group on (DF008 to DF013 and the rest), with the uses of step 4 as `SchemaUses`, so DF012 and DF013 name their places. A finding is kept when the directive that holds it names a changed object, by any name it holds (the old and the new name of a rename). A directive of an added or removed table counts for all its fields and indexes. A finding on an object that the change leaves alone is dropped.
2. **Uses.** For each table, field, index and sequence that the change drops or renames, under its name in the base, the places of the code that use it (`UsageUses::object_uses`, the answer DF013 reads, so the two cannot disagree). A table is used by a statement, a field or a table name (a table name is any place that binds the table, also one that reads and writes no record, `docs/design/schema-usage.md`); a field by a reference, a declaration or trigger header that names it, a statement that covers it as part of a record, an `EXCEPT` list, a `FORM`, a frame or a browse that names it, or a name through a temp-table that copies it with `LIKE` (`tt.hk`); an index by a search that chooses it (`USE-INDEX` included); a sequence by a `NEXT-VALUE` or `CURRENT-VALUE` that names it, counted by file (the graph has one edge for each file). A place is a line of a file, listed and counted one time however many names it holds. At most 20 places are listed; the count is of all of them. A name of a field through a copy is a use of its own kind, "a field that the temp-table copies": the text marks its place, and the JSON lists it in `copies` and not in `places`.
3. **Conflicts.** For each added table and field, the uses that its name makes `ambiguous` (the written part is a prefix of the old and of the new name: the compiler refuses it), `rebinds` (the written part is the new name: it silently means the new field) or `unsure` (an unqualified use of another table that can see the new name: the compiler's answer is not known). The source is `UsageIndex::abbreviation_conflicts`. With two or more databases, the added tables and sequences are judged by the lookup rows of the uses, and a conflict can also be `breaks`: the name means nothing after the change (`docs/design/schema-usage.md`).
3a. **Not known.** Each program that reads a field whose data type changes (`UsageIndex::field_roots`, on the usage of the base schema), with the field and the reason `the data type changes; oxabl does not type every expression`. The type check does not judge every expression, so no program is called unaffected. The list is printed and does not fail the run.
4. **Diagnostics.** The roots that the change can affect (`schema_impact::affected`: the dependents of each changed table and sequence, and the roots of the conflicts of step 3), each analysed twice with the same pipeline, once under the base schema and once under the new one (`what_if::compare`). The diagnostics that only the new schema gives are listed. A root whose comparison failed is listed with the reason and is never counted as unchanged. A file that the pass could not read in full is listed and is never counted as safe.

The work of step 4 is two analyses for each affected root, and none for any other. A walk of the workspace is made once.

## Three states

An object with no use found is `not used` only when the pass has no gap that can hide a use. With a gap it is `not known`. A gap is a dynamic query or buffer, a field named at run time, a statement that the parser skipped or did not keep in full, an include that did not expand, a parse that recovered, a file past the analysis limit, a table name that the analysis could not place, and a file that could not be analysed (an encrypted file, for example). For a sequence, a `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` with a computed name anywhere in the workspace is a gap; a plain `NEXT-VALUE` of another sequence is not, and neither is a dynamic call with the literal name of another sequence. An object that the pass does not have is `not known` too.

A count of uses leaves out the uses that a gap hides, so it can be too low. It can also be too high: a `USE-INDEX` that names an index with the name of a field is counted as a use of that field (see the known limits). So a count above 0 says that a place names the object, not that the place is a use.

## Two or more databases

A project whose schema files divide into databases (`docs/design/multi-database.md`, "The mode") is compared database by database:

- The base is divided by the `oxabl.toml` at the base revision, with the overrides of the command. A base with no configuration of its own (a file or a folder) is divided as the new schema is. A base file that then maps to no database is exit 2.
- The two schemas are paired by logical database name and diffed one database at a time. A database with files on one side only adds or removes all its objects. Every object in the report is named `database.name`.
- The classes of `[workspace.schema].classes` are resolved against each of the two schemas, so a table has the classes of its own database on each side (`docs/design/security-lint.md`, "Field classes").
- A change of the layout (the databases and their order, the aliases, which databases have files, the database of a file) can change what a name means with no change of an object. Each change is a `note: layout: ...` line. Every name that the layout can move is then `notKnown`, one row for each file with the reason `the database layout changed`, and each of those programs is compared. A name `db.t` is not one of them when `db` has schema files on both sides. A layout row does not fail the run.

See `docs/design/multi-database.md`, "How a schema change reaches a name".

## Exit codes and output

- `0`: nothing is reported.
- `1`: a finding on a changed object, an object that the change drops or renames and that the code uses (count above 0), an `ambiguous`, `rebinds` or `breaks` name, a new diagnostic, or a root that could not be compared.
- `2`: a usage or configuration error, no schema, or a base problem listed above.

An `unsure` conflict, a `not known` object, a program in `notKnown` (it reads a field whose data type changes), a gap and an unanalysed file are printed and do not fail the run.

The text has a section for each report that has rows, then the gaps, then one summary line. `--json` prints one document:

```text
{ base, changes, failed,
  findings:  [ { file, line, column, code, severity, message } ],
  uses:      [ { object, change, state, count, places, copies } ],
  conflicts: [ { name, kind, place, written, resolved } ],
  notKnown:  [ { path, field, reason } ],
  diagnostics: { affected, files: [ { path, failed, added: [ { place, code, severity, message } ] } ],
                 unanalysed: [ { path, reason } ] },
  gaps, hintProblems }
```

`state` is `used`, `not used` or `not known`. A place is `path:line`, the path relative to the workspace root when it is below it.

## What the compiler says

Each row is a change to a base schema of `customer` and `ordhead`, with a sequence and an index, and what `oxabl db check` says for it. The compiler's side is what OpenEdge 12.8.9 said to the programs of step WI after the same change was loaded into a copy of the database (the programs and the numbers are in `docs/design/what-if.md`). The test of each row says which refusal the compiler made.

| Row | Change | `oxabl db check` says | Compiler |
|---|---|---|---|
| WI01 | drop `customer.Region` | the field is `used` at each reader; each reader gets `LINT0003` (unknown field) | 201, unknown field |
| WI02 | rename the table `customer` (with a hint) | `table customer`, `renamed to client`, with its places | 725, unknown or ambiguous table, in each program that names it |
| WI03 | change a field to another data type | no use row; `LINT0004` (type mismatch) where the field is assigned; each program that reads the field is in `notKnown`, because the type check does not judge an expression such as `customer.CustName + "x"` | 223, incompatible data types, also for an expression |
| WI04 | add `CustNameAlt` beside `CustName` | a conflict, `ambiguous`, at each `customer.CustNam` | 3509, `CustNam` matches more than one field |
| WI05 | drop the sequence | the sequence is `used` at each `NEXT-VALUE`; `not known` when a dynamic call exists | 3588, sequence not found |
| WI06 | drop an index | the index is `used` at each search that chooses it, `USE-INDEX` included; the what-if comparison says nothing (known gap of `docs/design/what-if.md`), the uses report covers it | 229, could not find the index |
| WI07 | change a `FORMAT` and a `LABEL` | nothing: exit 0 | nothing refused |

## Known limits

- The uses are those of the analysis. A `USE-INDEX` name that is also a field name can be read as a use of the field (the analysis resolves the operand as an identifier), which makes a field `used` where only an index of its name is written.
- The code is read as it is on disk; the base is only the schema. A program that was changed together with the schema is read in its new form.
- A rename is only what `--renames` says. A rename with no hint is a drop and an add, and the uses of the old name are reported as uses of a dropped object.
- A change of a data type is reported as a new diagnostic only where the type check sees a mismatch (an assignment). A program that uses the field in an expression that the compiler refuses (error 223) gets no finding, so each program that reads a field whose data type changes is listed under `notKnown` and the summary does not say that nothing breaks. The list does not fail the run, as an `unsure` conflict does not.
- Many dropped fields of one big table walk the rows of that table once for each field.
- With two or more databases, one name that oxabl cannot place can make every dropped or renamed object `not known`. A table name that oxabl does not know the answer of is a gap that can hide a use of any table, field or index: a name that two databases hold and that a statement before it may have bound, an abbreviation that a database with no schema file could answer, an unknown qualifier, or a name past a limit of the analysis. Only `db.t` with a `db` that has no schema file, and a name that no database with a schema file holds or abbreviates, make no gap. So such a workspace gets `not known` rows more often than one database would. The rule is coarse on purpose: a row for each candidate table missed uses, and a gap cannot (`docs/design/multi-database.md`, "What stays unknown").
- A database that `[workspace.preprocessor] databases` lists and no file describes could hold any name. Give it a schema file to get exact answers.
- An alias that `CREATE ALIAS` makes at run time and that `[workspace.preprocessor] aliases` does not declare is an unknown qualifier: `alias.t` gives no finding and is a gap. `DICTDB` that a program moves with `CREATE ALIAS dictdb` is read as the first database unless `aliases` says otherwise.

## Tests

`crates/oxabl/tests/cli_tests/schema_check_cli.rs` runs the binary in a git repository that each test makes with two commits. It covers a dropped field, the usage built against the base schema, a renamed table with and without a hint, an added field that makes a prefix ambiguous, a dropped sequence with a dynamic call and with a plain read of another sequence, a dropped index, a changed data type, a change that breaks nothing, equal schemas, a `.df` file and a folder as base, a root outside a work tree, an unknown revision, a delta file that the change adds, a folder of the base configuration, a file that the configuration at the revision names and the revision lacks, a revision with no `oxabl.toml`, a path that is a file or a subfolder, a git that writes much to its error stream, a program that reads a field of a changed data type, DF012 and DF013 with their places, a finding on an unchanged object, a file that could not be analysed, and the JSON. It also covers each statement form that names a table or a field and has no effects row, alone in a workspace: a drop, a rename and a new table that makes the written prefix ambiguous, and the forms whose text oxabl does not keep, which are a gap. It covers the names in `EXCEPT` lists, forms and browses, and the names of fields that a temp-table copies. `crates/oxabl_lint/tests/integration/df_deltas.rs` and `crates/oxabl_pipeline/tests/integration/usage_uses.rs` test DF013 and `object_uses`.
