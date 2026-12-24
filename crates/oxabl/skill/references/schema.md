# oxabl db

Read this when you change a `.df` schema, or review a change of one, and need to know what changed, object by object. `oxabl db` is the command for the database that the `.df` files describe. The word `database` is an alias of `db`. It is not `oxabl schema`, which prints the JSON Schema of `oxabl.toml`.

## Diff

```sh
oxabl db diff db/old.df db/new.df
oxabl db diff db/old.df db/new.df --format json
oxabl db diff db/old db/new --renames renames.txt
```

- Each side is a `.df` file or a folder of `.df` files. A folder loads its `.df` files in the order of their names, and later files add to earlier ones as the loader merges them. The built-in OpenEdge tables are not part of either side.
- Exit codes: `0` the schemas are the same, `1` they differ, `2` a usage error, a path that cannot be read, a folder with no `.df` file, or a side that did not load whole. A load error, and a directive that the loader does not apply (`CHANGE`, an unknown form of `UPDATE`, `RENAME` or `DROP`), can hide a difference, so no diff is made. The reason goes to stderr.
- Objects are matched by name, ignoring case. A name that differs only in case is a change of the attribute `NAME`.
- A table, field, index or sequence that has another name is a removal and an addition, never a rename, unless `--renames` says so.

## Text output

One line for each change:

```text
+ table invoice
- field customer.fax
~ field customer.name: FORMAT "x(8)" -> "x(10)"
~ table customer: AREA "Data" -> "Archive" (physical)
> field customer.phone -> customer.tel
```

- `+` added, `-` removed, `~` an attribute changed, `>` renamed. A field or index is written as `table.name`.
- Values are `.df` texts: a quoted text, `yes` or `no`, a number. `(none)` is an attribute that a side does not set.
- An added or removed table is one line. Its fields and indexes are not listed.
- A physical attribute (areas, buffer pools, LOB storage, encryption) ends with `(physical)`. A dump of a database may differ from a project's `.df` in these only.
- The `LABEL-SA` and `VALMSG-SA` of a table are stored by OpenEdge and are not in the model, so no diff, delta or `--schema-drift` sees a change of them. The same holds for what `docs/design/schema-print.md` lists as not kept (`ADD CONSTRAINT`, `ADD DATABASE`, a table or index attribute that the grammar does not know).
- An index shows its field list as one attribute, `INDEX-FIELD`, in order. A field that a hint renames does not change the indexes that use it: OpenEdge keeps the field of an index by the field, so the diff shows `> field t.f -> t.g` and nothing for the index.

## JSON

`--format json` prints one object: `version` (1), `a` and `b` (the files of each side), `tables`, `sequences` and `hintProblems`. Each table and sequence has `name`, `change` (`added`, `removed`, `renamed`, `changed` or `same`), `from` (a renamed object) and `attributes`. Each attribute has `keyword`, `class` (`logical` or `physical`), `old` and `new` (a text, or `null`). A table also has `fields` and `indexes`, each a list of the same form. A table with the change `same` has only the fields and indexes that differ.

## Renames

A rename file has the form that `prodict/dump_inc.p` reads, one hint a line:

```text
T,old_table,new_table
F,table,old_field,new_field
I,table,old_index,new_index
S,old_sequence,new_sequence
```

- The table of an `F` or `I` line is the name that the table has in the first schema, or, as `prodict/dump_inc.p` reads it, the new name of a table that a `T` line renames. A name that is the old name of one `T` line and the new name of another is not applied.
- A hint that names an object that is not in the schema, or an object that another hint names too, is not applied. The diff lists it on stderr and in `hintProblems`, and the exit code does not change. The diff never guesses a rename.
- A sequence hint (`S`) renames the sequence, and the delta writes `RENAME SEQUENCE "old" TO "new"`.

## Format

```sh
oxabl format db/schema.df
oxabl format db/schema.df --check
oxabl format db/schema.df --stdout
```

- Name the `.df` file. A directory walk does not take `.df` files, so `oxabl format --check .` does not change when a `.df` file is in the folder.
- Each directive is written in the layout of the dump: the header on one line, one attribute on each line with two spaces, the attributes in the order of the dump, and one blank line between directives. A value is copied as written, so the format changes no value and no quoting. The count of the trailer is made again.
- A directive that holds a comment, an attribute the object does not know, or a value that the loader reads by its line layout stays as it is. A comment between directives stays on its own line. Keywords of the header and of the attributes are written in upper case.
- In place it prints nothing and exits 0. `--check` writes nothing, prints `<file>: would reformat` and exits 1 when the file would change. `--stdout` prints the new text and leaves the file alone.
- A file with a parse error is left as it is, with the message `not formatted: <reason>`, and the exit code stays 0. A text that mixes `\r\n` and `\n` line ends is left as it is.
- The check that guards the format reads the old and the new text with the loader. If the schema or its diagnostics would differ, the file is left as it is, with the message `not formatted: the formatted text would change the schema`, and the exit code stays 0.
- The file is read and written in the encoding of `[workspace.sources] encoding`, as an ABL file is.

## Delta

```sh
oxabl db diff db/old.df db/new.df --format df > delta.df
oxabl db diff db/old.df db/new.df --format df --reverse > undo.df
oxabl db diff db/old db/new --renames renames.txt --format df --codepage utf-8
oxabl db diff db/old.df db/new.df --format df --physical
```

`--format df` prints the delta `.df` that turns A into B. The directives are `ADD`, `UPDATE`, `RENAME` and `DROP`. A and the delta, loaded as two files, give B. `--reverse` swaps the two sides and reverses each rename hint, so it writes the delta that turns B into A.

- Exit codes: `0` the schemas are the same (the delta is empty), `1` they differ, `2` a usage error, a side that did not load whole, or a change that no directive can make.
- A rename needs a hint in `--renames`. Without it the delta drops the object and adds a new one, and the data of the old object is lost.
- The delta writes the changes of logical attributes. `--physical` adds the changes of physical attributes (an area, a buffer pool, LOB storage). OpenEdge loads an `UPDATE` of an area and keeps the old area, so such a delta does not move data. A cleared physical attribute is never written (no directive clears an area): it is a change that no directive can make. With no `--physical`, a pair that differs in physical attributes only has an empty delta and exit `0`.
- The order is: renames, new tables, the changes of each table, new sequences, and then the drops of tables and sequences. Inside a table a new primary index comes before the old one is dropped, and an index is dropped before the field that it uses.
- A field whose data type or extent changes is dropped and added again. This loses its data. Each such field is a line on stderr: `warning: data loss, t.f: the data type changes; the field is dropped and added`. `--format json` lists them in `dataLoss`.
- An index whose field list changes is dropped and added again. So is an index that gets `UNIQUE`, `WORD` or `IS-LOCAL`, or an inactive index that becomes active.
- A change that no directive can make is an error that names it, with exit 2 and no delta. Examples: a flag cleared that has no negative keyword (`FROZEN`, `HIDDEN`), a number or an unknown attribute removed from a field, and two tables that swap names. `--format json` lists them in `notWritable`.
- The writer checks its own result. It applies the delta to A with the loader and compares with B. A delta that does not give B is refused.
- The delta has no comments. With `--codepage NAME` it is written in that code page and ends with the trailer of a dump (`cpstream=NAME`, with the count of the bytes written); a name that oxabl does not know, or a character that the code page cannot hold, is an error with exit 2. The default writes UTF-8 and no trailer.
- `db diff` reads a side as UTF-8, or, when the file is not UTF-8, in the code page that its trailer names (`cpstream=NAME`), as a dump of a database writes it. It reads no `oxabl.toml`. A single-byte file with no such trailer is an error.
- OpenEdge has not confirmed every order and form yet. The rows that are open are in `docs/design/schema-diff.md`, "Delta". Load a delta into a scratch database before you trust it.

## Check

```sh
oxabl db check --against HEAD~1
oxabl db check --against db/old.df --renames renames.txt
oxabl db check . --against v1.4 --json
```

`oxabl db check` says what the code of the workspace has to say about a schema change. `--against` names the schema before the change: a `.df` file, a folder of `.df` files, or a git revision (the schema files that the `oxabl.toml` at the revision names, as they were at it, so a delta file that the change adds is not in the base; a revision with no `oxabl.toml` exits 2). The schema after the change is the `.df` files of `[workspace.schema]` on disk. The usage of the code is built against the base schema, because the code uses what the change drops.

- Four reports, in this order: the findings of the `schema` rules on the changed objects (DF012 and DF013 name the places of the uses); for each dropped or renamed table, field, index and sequence, the places of the code that use it; the uses that an added table or field name makes `ambiguous` (the compiler refuses it), `rebinds` (it silently means the new name) or `unsure`; and the diagnostics that the code gets under the new schema and did not have. A fifth list, `notKnown`, names each program that reads a field whose data type changes: the type check does not judge every expression, so none is called unaffected.
- An object with no use found is `not used` only when the pass has no gap. With a gap (a dynamic query, a skipped statement, an include that did not expand, a file that could not be analysed, a `DYNAMIC-NEXT-VALUE` with a computed name, for a sequence) it is `not known`. A count of uses leaves out what a gap hides, and counts a `USE-INDEX` that has the name of a field as a use of the field.
- Exit codes: `0` nothing is reported; `1` a finding, a use of a dropped or renamed object, an `ambiguous` or `rebinds` name, a new diagnostic, or a root that could not be compared; `2` a usage or configuration error, a base that cannot be read or did not load whole, a root that is not in a git work tree, or a revision that git does not know. An `unsure` conflict, a program in `notKnown` and a gap are printed and do not fail.
- `--json` prints one document with the lists `findings`, `uses`, `conflicts`, `notKnown` and `diagnostics`.
- `--renames` is a rename file as for `oxabl db diff`: without a hint a renamed table is a dropped table and an added one.

## Classify

```sh
oxabl db classify
```

`oxabl db classify` suggests the fields of the schema that hold sensitive data, from their names and descriptions. It prints a `[workspace.schema.classes]` table for `oxabl.toml` and writes nothing: check each entry before you add it. Fields that the configuration already classifies are left out. The rules of the `security` group read the table (`rules.md`). Exit codes: `0`, or `2` for a configuration error or no schema.

## Test databases

```sh
oxabl db up                 # databases named `default`
oxabl db up ci --replace    # remove `ci` and make it again
oxabl db list
oxabl db down               # or: oxabl db down ci, oxabl db down --all
```

`oxabl db up` makes empty databases that have the schema of the project, for tests and CI. They stay until `oxabl db down`. It needs `[build.scratch]` in `oxabl.toml` (`create` makes an empty database, `command` starts a worker that connects it) and the `.df` files of `[workspace.schema]`, and it is Unix only.

- The databases are in `<state>/db/<NAME>/` (`.oxabl/build/db/default/` by default). A project whose schema files divide into databases gets one for each name of `[workspace.preprocessor] databases`.
- `connect.pf` in that directory has the `-db` and `-ld` parameters: use `-pf <path>` in a test, and add `-1` for each database when no database server runs. `oxabl-db.json` has the logical names, the paths and a digest of the schema files; `--json` prints it.
- A second `up` with the same schema files does nothing. With other schema files it exits 2: use `--replace`. A change of `[build.scratch]` needs `--replace` too.
- There is no seed data: a test makes the rows that it needs.
- `down` removes only what `up` made. A database with a `.lk` file beside it is in use and stays: disconnect first. After a crash, remove a stale `.lk` file by hand.
- Exit codes: `0` done or nothing to do; `2` a usage or configuration error, a schema that does not load whole, other schema files without `--replace`, or a directory that `up` did not make; `3` a database cannot be made, the worker fails or the databases are in use; `130` cancelled.
