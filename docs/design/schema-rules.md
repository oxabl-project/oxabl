# Schema rules

The schema rules are lint rules that read a `.df` file. They tell a person that OpenEdge will refuse a schema file, or that a schema file has a design fault, before the file reaches a database. They need no OpenEdge installation.

This document says which files `oxabl check` lints, how a rule reads a file, which rules say what, and how the rules are kept honest.

## Which files `check` lints

- `oxabl check <dir>` lints each file that `[workspace.schema].files` names when the file is under `<dir>` and no `[workspace.sources].exclude` pattern covers it. A directory entry in the list expands to its `.df` files, as the analysis expands it.
- `oxabl check <file>.df` lints that file. It is not parsed as ABL, and it is linted also when no configuration names it. The extension `df` matches in any case.
- A `.df` file that a walk meets and nothing configures is never read. It can be an old dump. This holds also when `[workspace.sources].root_extensions` lists `df`.
- `oxabl check src/` reads no `.df` file when none of the configured files is under `src/`.
- `check --watch`, `oxabl analyze`, `oxabl explain` and the MCP `check` tool do not lint `.df` files.
- A directory that holds only a configured `.df` file is checked. The error "no ABL files found" is for a path with nothing to check.

The findings are lint findings of the `.df` file. The baseline, `--json`, `--summary`, `--no-lint` and `[workspace.features]` work for them as for the findings of an ABL file, and the exit code counts them. A `.df` file adds to `files_checked`. A rule has no fix, so `check --fix` leaves `.df` files alone.

The loader has its own codes (`SCHEMA0001` and the others). They stay configuration warnings on stderr and are not rows of the report.

A project that had a `.df` file with a fault now gets a new finding and can get exit code 1 where it got 0. The change is breaking for such a project (`feat(lint)!`).

## The engine

A `.df` rule is a `Rule` whose `RuleMeta::target` is `RuleTarget::Df`. `FnRule::over_df` makes one. `Registry::run_df` runs the `Df` rules that the configuration enables, and gives each finding the severity of its rule. `Registry::run_where` and `Registry::run` skip a `Df` rule. A consumer registers its own `.df` rule with `Registry::register`.

A rule reads a `DfInput`:

| Field | Meaning |
|---|---|
| `tree` | The file, read with `oxabl_schema::parse_df_tree`. |
| `file_id` | The id of the file in the fold. The model spans of the file carry it. |
| `schema` | The fold of the configured files before this file and this file. |
| `reads_earlier` | The file extends or changes objects of the earlier files. |
| `index` | The programs of the include paths, for a rule that looks one up. `None` when no search is possible. |
| `rcode` | Whether the r-code at a path relative to the include paths is in one of them. The index looks up source only. `None` when the paths cannot be asked. |
| `valexp` | The problems of the `VALEXP` texts of the file. Empty when the pipeline did not compute them. |
| `uses` | What a workspace pass knows about the use of the names of the schema (`SchemaUses`). `None` when there is no pass: a rule then gives its plain message, or stays silent (DF013). |
| `database` | With two or more databases, the database that `schema` is of. `None` with one database. |
| `all_databases` | Every database of the project, for a name that a program or a `VALEXP` reaches in any of them. With one database, `schema`. |

`oxabl_pipeline::schema_lint` builds the input. `lint_df_text` lints one text. When the path is a configured file, it first folds the files before it, so a delta file reads the objects that it changes. `lint_df_files` lints several configured files with one fold. Each gives the loader diagnostics apart from the findings, and each places every span in the root text. A file costs one extra parse, and only when `check` selects a `.df` file. The rules read the directives in one pass: DF008 groups the `ADD INDEX` directives by table, DF010 keeps a map of the dump names and a set of the tables, and DF011 finds the last `VALEXP` of each field in one reverse pass. A full-schema file therefore costs linear work in its directives.

### The judged state

A rule judges an object as it is in `DfInput::schema`: after the file, on top of the files before it. It judges an object only when a directive of the file names it. The finding sits on the last directive of the file that names the object (the `ADD TABLE` for a table that the file adds). The helpers `named_tables`, `named_fields`, `named_indexes` and `named_sequences` give these objects, and `value_span` and `name_span` give the places.

An object that a later directive of the file renames has no entry under its old name, so it gives no finding. A dropped object, and a table that the schema does not have, give none. A later file can drop or change an object and make an earlier finding stale. The editor and `check` agree on this: both judge a file after its own directives.

### Fail closed and open rows

A rule reports only what OpenEdge refuses (at load, at compile or at run time) or what its issue defines as a design rule. Each refusal case is a row in a table in the module of the rule. The row names the OpenEdge run that decided it.

- A row that an OpenEdge run confirmed gives a finding.
- A case with no row, or a row that no run decided, gives no finding. Its test asserts the silence.
- An unknown gives no finding: a table that the fold does not know, a name that the file renames, a value form that OpenEdge has not judged.

## Groups

A rule whose problem fails a load, or a compile, or a run is in `default` and reports at error. A design rule is in `schema` and reports at warning. The `schema` group is opt-in and in preview: `enable = ["schema"]` turns it on, and `enable = ["strict"]` does not.

## Names

### DF001 `reserved-schema-name`

DF001 reports a table, field, index or sequence name that OpenEdge refuses to load. The rows are in the module `oxabl_lint::df::names::reserved_schema_name`. OpenEdge 12.8.9 refused each of them in `prodict/load_df.p`:

- an ABL keyword or a legal abbreviation of one, for a table, a field, an index and a sequence: `OpenEdge keywords can not be object names.`
- a name of more than 32 characters (1700), a first character that is not a letter or `_` (257), a character that a name does not allow (274), for a table, a field, an index and a sequence. For a sequence OpenEdge says `Maximum number of sequences has been reached.`, which is misleading, so the help of the finding gives the rule and not that message.
- an empty table name (1700).
- the new name of a `RENAME TABLE` or a `RENAME FIELD` that is a keyword.

The finding sits on the quoted name. `UPDATE` and `DROP` name an object that exists, so they are not judged. A name that no row names, for example an empty field name, gives no finding.

### DF012 `name-shadows-abbreviation`

A field name that is a proper prefix of another field name of the same table, and a table name that is a proper prefix of another table name of the same database, are loaded as written. The cost is in the programs. OpenEdge reads a name that a program writes as the exact name when one has it, else as the one name that has the written text as a prefix (AB11, AB12). A new name that is a prefix of an old name therefore changes two things:

- a program that writes the new name for the old one now means the new object (AB11a, AB12a);
- a program that writes a shorter prefix of both stops compiling: the compiler refuses a field prefix with error 3509 (AB11c) and a table prefix with error 725 (AB12b).

A program that writes a longer prefix of the old name only (`CustNam`) still compiles (AB11b).

| Id | Schema | Result |
|---|---|---|
| NS01 | one table with fields `CustName` and `CustNa` | loads |
| NS02 | tables `cust` and `customer` | load |
| NS03 | a base with `CustName` and a delta that adds `CustNa` | loads |

The three load, so the rule is in the `schema` group (a design rule) and not in `default`.

The names of a table, or the tables of a database, are folded to ASCII lower case and sorted once. Each name then scans the names that follow it while they start with it, so the work is O(n log n) for n names plus the pairs. A name has at most 32 characters, so a name is the prefix of the names after it and has at most 31 prefixes among the others, and the pairs are at most 32 for each name. At most 100 pairs are reported for each table and for the database. The scaling test counts the comparisons at 2,000 and at 4,000 tables, and in a table of 2,000 and of 4,000 fields.

A pair is reported when a directive of the file adds a name of it (`ADD FIELD`, `ADD TABLE`) or renames to it (`RENAME FIELD ... TO`, `RENAME TABLE ... TO`). The finding sits on that name, on the shorter one when the file adds both. The names that the file adds are matched with the names that the schema holds after the file, so a name that a later directive renames or drops gives no finding, and neither does a pair that only earlier files make. The tables of a database are those that the file adds, plus every table of the fold when the file reads the files before it, as for DF010. With two or more databases, the table names are also compared with those of every other database (`DfInput::all_databases`), because an unqualified name reaches them all. The message writes such a table as `db.table`.

With the uses of the workspace (`DfInput::uses`, a `SchemaUses`), the message adds how many uses would break, with the first three places. `oxabl check` has no workspace pass, so it gives the plain message. The editor gives the uses when a workspace pass with usage exists (`docs/design/schema-usage.md`).

## Values

The rules about values read the attributes of a field or a table.

### DF002 `initial-type-mismatch`

DF002 reports an `INITIAL` value that OpenEdge refuses for the data type of its field. The load stops with `Invalid Initial value` and backs out the whole file. The rows are in the module `oxabl_lint::df::values::initial_type_mismatch`. The reading of the value is `oxabl_schema::parse_initial`, and the shape of the text decides whether an OpenEdge 12.8.9 run refused it:

- an integer or int64 with a letter in it, and one that is out of its range (2147483648 for an integer, 9223372036854775808 for an int64)
- a decimal with a letter in it (`abc`, `1e5`) and one with two or more of each of `.` and `,` (`1.2.3,4,5`; see the session rules below)
- a logical that is no prefix of a word of its format, `yes`, `no`, `true` or `false` (`maybe`, `1`, `x` under `SUPPLEMENT/`)
- a date with a month or a day that does not exist (`13/45/2020`, `2/30/2020`), and a date with the year first (`2020-12-31`) under a format that separates with `/`
- any text but `?` on a BLOB or CLOB field

A field is judged where the last directive of the file that names it sets `INITIAL`, or `FORMAT` for a logical or a date field, because the format decides which words and separators the value may use. The finding sits on the `INITIAL` value, or on the `FORMAT` value of a directive that sets no `INITIAL`. A format that does not fit the type is not this rule's finding (it is DF003's).

OpenEdge loads these values, so `parse_initial` reads them as valid and DF002 does not report them: a logical that abbreviates a word (a non-empty prefix of `yes`, `no`, `true`, `false` or a word of the format, with no regard to case), more decimals than `DECIMALS`, an integer with a plus sign, a leading blank, a thousands separator (`1,000`), no digits (stored as 0) or a quoted `?`, a date with `/` under a format that separates with `-`, and a date-time that stops after the minutes or has no zone. The logical runs, with the format `SUPPLEMENT/` unless the table says another, were:

| Id | FORMAT | INITIAL | Result |
|---|---|---|---|
| H01 | `SUPPLEMENT/` | `N` | loads |
| H02 | `SUPPLEMENT/` | `S` | loads |
| H03 | `SUPPLEMENT/` | `SUPP` | loads |
| H04 | `SUPPLEMENT/` | `y` | loads |
| H05 | `SUPPLEMENT/` | `x` | refused |
| H06 | `Y/N` | `n` | loads |
| L01 | `yes` | `maybe` | refused |

The date and decimal readings depend on the session that loads the file:

| Id | Shape | Default session | `-d dmy -E` |
|---|---|---|---|
| R01 | date `99/99/9999`, INITIAL `31/12/2020` | refused | refused |
| R02 | date `99.99.9999`, INITIAL `31.12.2020` | refused | refused |
| R03 | date `99-99-9999`, INITIAL `25-12-2020` | refused | refused |
| R04 | date `99/99/9999`, INITIAL `12/31/2020` | loads | loads |
| R05 | date `99/99/9999`, INITIAL `2020/12/31` | refused | refused |
| R06 | decimal INITIAL `1.234.567` | refused | loads |
| R07 | decimal INITIAL `1,5` | loads | loads |
| R08 | date INITIAL `13/45/2020` | refused | refused |
| R09 | date `99/99/99`, INITIAL `2/30/20` | refused | refused |
| R10 | trailer `dateformat=dmy-1950`, INITIAL `31/12/2020` | refused | refused |
| R11 | trailer `dateformat=dmy-1950`, INITIAL `12/31/2020` | loads | loads |
| R12 | trailer `numformat=46,44`, decimal `1.234.567` | refused | loads |
| R13 | trailer `numformat=44,46`, decimal `1.234.567` | refused | loads |
| R14 | trailer `dateformat=mdy-1950`, INITIAL `31/12/2020` | refused | refused |

The decimal group separator runs used the default session and a session with `-E`:

| Id | Decimal INITIAL | Default session | `-E` |
|---|---|---|---|
| R15 | `1.2.3` | refused | loads |
| R16 | `1.23.456` | refused | loads |
| R17 | `1234.567.890` | refused | loads |
| R18 | `1.234.56` | refused | loads |
| R19 | `1.234,56` | loads | loads |
| R20 | `1,234.56` | loads | loads |
| R21 | `1..2` | refused | loads |
| R22 | `1.2.3,4,5` | refused | refused |

The load reads a date as month, day and year whatever the `-d` of the session or the `dateformat` of the trailer, so DF002 judges a date as month, day and year. A decimal follows the `-E` startup parameter of the session only: the `numformat` of the trailer changes nothing. A `.df` does not say which session loads it, so DF002 reports a decimal text only when it is invalid with `.` as the decimal point and also invalid with `,` as the decimal point with the other mark as a group separator. A group separator may stand anywhere and any number of times (R15-R21 load under `-E`), so only a text with two or more of each mark is reported (R22). `1.234.567` and `1.2.3` are silent; `1.2.3,4,5` is reported.

FORMAT-only deltas are judged against the `INITIAL` of an earlier file. OpenEdge refuses them:

| Id | Shape | Result |
|---|---|---|
| U01 | delta `UPDATE FIELD` FORMAT `yes/no` only; base logical FORMAT `Active/Inactive` INITIAL `Active` | delta refused: 87 "Input value: Active should be yes/no.", 155 |
| U02 | delta `UPDATE FIELD` FORMAT `99/99` only on a date with INITIAL `12/31/2020` | delta refused: 154 |

No run decided an empty `INITIAL ""` on a logical, so it is not reported. A shape that `parse_initial` refuses and that no run decided, such as `1.0` for an integer or `02/29/2021` for a date, is silent: the rule has no row for it.

### DF003 `format-type-mismatch`

DF003 reports a `FORMAT` value that OpenEdge refuses for the data type of its field. The load stops and backs out the whole file. The rows are in the module `oxabl_lint::df::values::format_type_mismatch`. The reading of the format is `oxabl_schema::parse_display_format`, and the data type and the kind of problem decide whether an OpenEdge 12.8.9 run refused it:

- an integer with a literal character between its digit places (`99:99`, `9x9`) or a digit inside parentheses (`x(8)`, `x(8)9`), a sign or fill after the digits (`999-99-9999`), two signs (`->>9-`), no digit place (`$`) or an empty format (error 22 and 148)
- a decimal with fill after the digits (`(999) 999-9999`) or two decimal points (`>>9.99.99`)
- a date with no date part (`x(8)`) or with fewer than three parts (`99/99`, `9999`, error 154)
- a logical with two slashes (`yes/no/maybe`)
- a character format wider than 32000 (`x(32001)`, error 74)

A field is judged where the last directive of the file that names it sets `FORMAT`. The finding sits on the `FORMAT` value. A character field takes any text as its format, so `>>9` on a character field is valid and is not reported.

OpenEdge loads these formats, so `parse_display_format` reads them as valid and DF003 does not report them: a logical format with no slash (`yes`), a datetime format with no time, a datetime-tz format with no zone, a numeric format with an opening parenthesis and no closing one, and a number format with literal characters before its digit places (`xx9`, `xxx,xx9`, `ab9`, `#9`) or after them (`>>9 kg`, `zz9.99-%`, `zz9.99%`, `x9x`, `9-x`, `->>9.99 %`). The reading is a literal prefix, the digit part and a literal suffix; each literal character counts one column of the width. Only a literal between two digit places and a digit inside parentheses are refused (G05 `9x9` and G12 `x(8)9`, error 22). The runs, in an empty OpenEdge 12.8.9 database, were:

| Id | Type | FORMAT | Result |
|---|---|---|---|
| G01 | integer | `xx9` | loads |
| G02 | integer | `xxx,xx9` | loads |
| G03 | decimal | `zz9.99-%` | loads |
| G04 | integer | `ab9` | loads |
| G05 | integer | `9x9` | refused, 22 (character 2) |
| G06 | integer | `>>9 kg` | loads |
| G07 | decimal | `zz9.99%` | loads |
| G08 | integer | `x9x` | loads |
| G09 | integer | `9-x` | loads |
| G10 | decimal | `->>9.99 %` | loads |
| G11 | integer | `#9` | loads |
| G12 | integer | `x(8)9` | refused, 22 (character 3) |

A date format of `9`s with no separator loads when it has 8 or 6 digits, and is refused with 4:

| Id | Type | FORMAT | Result |
|---|---|---|---|
| F23 | date | `99999999` | loads |
| F24 | date | `999999` | loads |
| F25 | date | `9999` | refused, 154 |

DF003 reports a no-separator date format only at the length of F25. Other lengths are silent: no run decided them. The format of F06 (`99/99`, one separator) stays reported.

A literal and a digit place with another format character between them (`9x.9`, `9x,9`) is a shape that no run decided: it is read as valid. So is a digit from `0` to `8` outside parentheses, which is read as a literal. A refusal that no run decided is silent: the rule has no row for any refusal on an int64, a datetime or a datetime-tz field, or for a kind of problem that a row does not name for its type (`x(8)` on a decimal field).

### DF004 `sql-width-below-format`

DF004 reports a character field whose `MAX-WIDTH` is below the width of its `FORMAT`. `MAX-WIDTH` is the width of the column for SQL clients, in bytes. The format says how many characters an ABL program shows, so a value that fits the format can be too wide for an SQL client. OpenEdge 12.8.9 loads such a field without a message (`MAX-WIDTH 10` with `x(30)`), so DF004 is a design rule in the `schema` group at warning. The rule is in `oxabl_lint::df::values::sql_width_below_format`.

A field with no `MAX-WIDTH` gets twice the width of the format when the dictionary writes the file (`x(30)` gives 60), so the rule does not look at it. The rule does not report:

- a field of another type, because a numeric `MAX-WIDTH` is a storage width (`MAX-WIDTH 4` on an integer)
- a field with no `MAX-WIDTH` or no `FORMAT`, and a format that does not fit the type (that is DF003)
- a field with an `EXTENT`, because the dictionary counts `MAX-WIDTH` over the whole array (186 for three elements of `x(30)`)

A field is judged where the last directive of the file that names it sets `MAX-WIDTH` or `FORMAT`. The finding sits on the `MAX-WIDTH` value, or on the `FORMAT` value when the directive sets no `MAX-WIDTH`.

### DF005 `mandatory-unknown-initial`

DF005 reports a `MANDATORY` field whose `INITIAL` is the bare unknown value `?`. OpenEdge 12.8.9 loads such a field without a message and the dump keeps both attributes. A `CREATE` that does not assign the field then fails at run time with error 110 (`t.f is mandatory, but has unknown (?) value.`), and a `CREATE` that assigns it runs. So DF005 is a design rule in the `schema` group at warning. The rule is in `oxabl_lint::df::values::mandatory_unknown_initial`.

A field is judged where the last directive of the file that names it sets `MANDATORY` or `INITIAL`. The finding sits on the `INITIAL` value, or on the field name when the directive sets no `INITIAL`. A quoted `"?"` is a one-character string and is not reported. A field that a later `NULL-ALLOWED` makes optional is not mandatory in the schema, so it gives no finding.

### DF006 `missing-trigger-procedure`

DF006 reports a `TABLE-TRIGGER` or `FIELD-TRIGGER` whose `PROCEDURE` is on none of the include paths. OpenEdge 12.8.9 loads the file without a message. When the trigger fires, it fails with `"nosuch.p" was not found. (293)`. The run that decided it: the program at `trg/crt.p` on the `PROPATH` runs, and so does the r-code `trg/crt.r` when the source is gone. A file `trg/Crt.p` does not supply the name `trg/crt.p` on a case-sensitive file system. The programs that run are on the `PROPATH` of the session, which is not always the include paths of the workspace, so DF006 is a design rule in the `schema` group at warning. The rule is in `oxabl_lint::df::values::missing_trigger_procedure`.

A program counts as present when the include paths hold its source (`oxabl_index::calls::resolve_program`) or its r-code (`DfInput::rcode`: the same name with the extension `r`). The rule does not report:

- a `DELETE` trigger, which names no procedure
- a run with no include path, or with no `rcode` lookup: nothing was searched
- a name that starts with `..` or is absolute, a path into a directory that the OpenEdge install ships (the list that `unresolved-call` uses), a name that several files match, and a file that cannot be read
- a name that does not end in `.p`: no run decided it
- a trigger that a later directive of the file replaces for the same event or deletes, and a trigger of an object that a later directive renames or drops

The finding sits on the procedure name.

### DF011 `invalid-valexp`

DF011 reports the `VALEXP` of a field that is not valid ABL, or that names a field its table does not have. OpenEdge 12.8.9 loads such a field without a message (`VALEXP "nosuch > 0"`, `VALEXP "f >"`). Every program that updates or validates the field then fails to compile: `Unknown Field or Variable name - nosuch. (201)` or the syntax errors 247 and 250, each followed by `Unable to analyze dictionary validate expression for field f. (575)`. So DF011 is in the `default` group at error. The rule is in `oxabl_lint::df::values::invalid_valexp`.

A name can also be a system handle (`SESSION`, `SELF`, `THIS-PROCEDURE`, `FOCUS`, `ERROR-STATUS`, `SOURCE-PROCEDURE`, `CURRENT-WINDOW`, `LAST-EVENT`; the list is `oxabl_common::SYSTEM_HANDLES`), also as the object of a member access or a method call. OpenEdge compiled each of these (V06 to V14), and refused an unknown object name:

| Id | Shape | Result |
|---|---|---|
| V06-V14 | field VALEXP `SESSION:DATE-FORMAT = "mdy"`, `VALID-HANDLE(SESSION)`, `SELF:SCREEN-VALUE <> ""`, `ERROR-STATUS:ERROR = FALSE`, `CURRENT-WINDOW:TITLE <> ""`, `VALID-HANDLE(THIS-PROCEDURE)`, `VALID-HANDLE(FOCUS)`, `LAST-EVENT:LABEL <> ?`, `VALID-HANDLE(SOURCE-PROCEDURE)` | all compile |
| V15 | VALEXP `nosuch:x = 1` | compile refused, 201 and 575 |

The pipeline reads each `VALEXP` of the file as one ABL expression (`oxabl_pipeline::schema_valexp`) and gives the problems to the rule in `DfInput::valexp`, only when DF011 is enabled, because each one parses an expression. The table of the directive is read from the fold of the file. A table that the expression names can be one of any database, because a `VALEXP` compiles with all of them connected. Each problem of a field is one finding, on the place of the problem in the `.df` text. The rule does not report:

- the `VALEXP` of a table: no run decided how a bad table expression compiles
- a name qualified by another table and the record operands of `CAN-FIND`, which the pipeline does not check
- a `VALEXP` that a later directive of the file replaces, and a field that a later directive renames or drops

## Tables and indexes

The rules about tables and indexes read the indexes of a table and the tables of a file.

### DF007 `invalid-index-definition`

DF007 reports an index definition that OpenEdge refuses to load. It is in `default`, at error, because the load stops and backs out the whole file. The rows are in the module `oxabl_lint::df::indexes::invalid_index_definition`. OpenEdge 12.8.9 refused each of them in `prodict/load_df.p`:

- an index field that the table does not have (X04): `Cannot find field to index.`
- a BLOB or CLOB index field, also in a `WORD` index (X01, X02, X16): `Neither BLOB nor CLOB fields may participate in an index. (10889)`
- a `WORD` index with more than one component (X05): `A word index can only have one component. (5394)`
- an `INDEX-FIELD` with an empty name (X17): refused, error 7129
- an array field, one with `EXTENT`, in an index that is not `WORD` (X06): `Array fields cannot be Index-Fields. (370)`
- a `UNIQUE WORD` index (X07): `A word index cannot be unique. (5395)`
- an `ABBREVIATED` index field that is not the last one (X14), or that is not character (X09): `Abbreviate only allowed on last Index-Field which must be character. (362)`
- more than 16 components (X10): `The maximum number of index components is 16. (454)`
- an index with no `INDEX-FIELD` (X11): `Incorrect attempt to create an index x with 0 index keys. (8176)`

| Id | Shape | Result |
|---|---|---|
| X15 | `WORD` index on a character `EXTENT 5` field | loads |
| X16 | `WORD` index on a CLOB | refused, 10889 (and 8176) |
| X17 | `INDEX-FIELD ""` | refused, 7129 |

The rule judges each index that an `ADD INDEX` of the file declares, in the schema after the file. The finding sits on the field name of the `INDEX-FIELD`, on the second component of a word index, on the seventeenth component of a long index, and on the index name when there is no field. An index whose `INDEX-FIELD` list does not match the model, as after a later `UPDATE INDEX` that changes it, gives no finding.

A `WORD` index on a character array field loads (X15), so the array row skips a `WORD` index. A `WORD` index on a CLOB is still refused (X16). A `WORD` index on an integer field loads (X03), and an index that names the same field twice loads (X08). The table has no row for them and the rule stays silent. A `WORD` index on a character field (X12), an index on a `datetime-tz` field (X13), and the controls of the load are silent too.

### DF008 `redundant-index`

DF008 reports an index that another index of the same table makes redundant. It is a design rule in `schema`, at warning, in preview: OpenEdge loads the file.

Only an index that an `ADD INDEX` of the file declares can be reported, and only when an `ADD TABLE` or `UPDATE TABLE` of the file names its table. The table and its indexes are judged in the schema after the file, so the covering index can come from an earlier configured file. An index `X` is redundant to an index `Y` when both are active, neither is a `WORD` index, `X` has a field, and the fields of `X` are a leading prefix of the fields of `Y` with the same field name, direction and `ABBREVIATED` flag, and either `X` is not unique or `X` and `Y` have the same fields and `Y` is unique. Two indexes with the same fields and the same uniqueness: the later one in fold order is redundant. A primary `X` is never reported. The finding sits on the name of `X` and names `Y`. In the editor, when a workspace pass kept usage, the message adds whether a search of the workspace chooses `X` (`SchemaUses::index_chosen`; `docs/design/schema-usage.md`, "In the editor"): a search that does says to check the access before dropping the index, and no search, with no search that oxabl cannot place, says so. Without a pass, or when the pass cannot tell, the message is the plain one.

A unique index that is a proper prefix of another index still enforces its own uniqueness and is not reported. A word index, an inactive index, an empty index and a difference in direction are not reported.

### DF009 `table-without-unique-index`

DF009 reports a table that has no unique index. It is a design rule in `schema`, at warning, in preview.

Each table that an `ADD TABLE` of the file declares is judged in the schema after the file. It is reported when no index is both `UNIQUE` and active. An index that a later `ADD INDEX` or `UPDATE INDEX` of the same file adds or changes counts, and an inactive unique index does not. The finding sits on the table name.

A table that the file renames or drops gives no finding. A table that only an `UPDATE TABLE` names is not judged, because the rule is about the tables that the file declares.

### DF010 `duplicate-dump-name`

DF010 reports two tables of one database with the same `DUMP-NAME`. It is a design rule in `schema`, at warning, in preview: the load does not fail. OpenEdge 12.8.9 loads the file and renames the later dump name. With `DUMP-NAME "same"` on two tables, the second one becomes `same-------1` (D01). A dump file therefore does not have the name that the `.df` gives.

The tables of one database are the tables that an `ADD TABLE` of the file declares, plus every table of the schema when the file extends or changes the files before it (`reads_earlier`). Two independent `.df` files are two databases, as the schema browser says, and their dump names are never compared. The comparison is exact, because OpenEdge keeps `Same` and `same` as two names (D02). A table with no `DUMP-NAME` is skipped. The later table in fold order is reported when an `ADD TABLE` or `UPDATE TABLE ... DUMP-NAME` of the file sets its name, and the finding sits on that value. A delta that extends or changes an earlier file and adds a table with the dump name of a base table reports the delta table (D03). The message gives the name that OpenEdge makes for the second table; it does not guess a name after more than one collision.

## Deltas

### DF013 `delta-drops-used-object`

DF013 reports a `DROP` or a `RENAME` of a table, field, index or sequence that the code of the workspace uses. A delta is the change that a database gets after the programs were written, so the directive that removes or renames an object is where the programs break. It is a design rule in `schema`, at warning, in preview: OpenEdge loads the delta. The rule is in `oxabl_lint::df::deltas::drops_used_object`.

The rule reads the directives of the file, and asks `DfInput::uses` for the uses of the object that each `DROP` and `RENAME` names. The finding sits on the name of the object (the dropped name, or the old name of a rename). The message gives the count and the first three places: ``DROP FIELD "Region" OF "customer"` drops a field that 3 places of the code use, such as a.p:12, b.p:7, c.p:3`. A `DROP INDEX` counts the searches that choose the index. The forms are in the table of the module: `DROP` of a table, field, index and sequence, and `RENAME` of the same four. An `ADD`, an `UPDATE` and a `CHANGE` never fire.

`SchemaUses::object_uses(database, objects, limit)` takes every object that the file drops or renames at once, and gives one answer for each. It has a provided body that answers `None`, so an implementation that does not have it compiles and the rule stays silent. With two or more databases, a place that is not certain to use the object, or whose meaning the removal can move, ends with ` (not certain)`, and it counts (`docs/design/multi-database.md`, "Which changes reach each kind of name"). `None` is "not known": no pass has run, or the pass does not have the object. A `Some` with a count of 0 gives no finding either: a count of 0 with a gap in the pass is "not known", and a count of 0 without one is "not used", and the rule has nothing to say about either. The count leaves out the uses that a gap can hide (a dynamic query, a skipped statement, an include that did not expand, a file that could not be analysed), so it can be too low. It can be too high too: a `USE-INDEX` operand that has the name of a field is counted as a use of that field. For a sequence the calls `DYNAMIC-NEXT-VALUE` and `DYNAMIC-CURRENT-VALUE` with a computed name are such a gap and are not counted.

What a use is has one source, `UsageUses` (`oxabl_pipeline::usage`), so `oxabl db check` (`docs/design/schema-check.md`) and the rule list the same places:

| Object | A use |
|---|---|
| table | a statement on it, a field of it, a statement on a record of it, a table name that stands for it (`DEFINE BUFFER b FOR t`, `FIND t`) |
| field | a reference to it, a statement that covers it as part of a record (`BUFFER-COPY`, `EXPORT`), a name of it in an `EXCEPT` list, a `FORM`, a frame or a browse, and a name of it through a temp-table that copies it with `LIKE` |
| index | a search that chooses it, `USE-INDEX` included |
| sequence | a `NEXT-VALUE` or `CURRENT-VALUE` that names it: an edge of the dependency graph of the same pass |

A place is one file and one span: a use in an include that two programs expand is one place. A sequence is counted by file, because the graph keeps one edge for each file: two reads in one file are one, and the finding says `files`. A use in text that no file wrote has no place and is not counted. The work for one object is one walk of the rows of its table.

The uses are those of the last workspace pass, which ran on the schema as it was before the delta. A name that the pass does not have gives no finding: an object that the delta adds first and then drops, a table that an earlier directive of the delta renamed, and an object that the schema of the pass already lacks. The editor gives the uses after a pass has run, and only while the dropped object is still in the schema of that pass: for an unsaved delta, or a delta that is not one of the configured files. When the delta is saved and configured, the next pass loads it, the dropped object leaves the schema of the pass, and DF013 goes silent in the editor. Use `oxabl db check --against HEAD` for that case. `oxabl check` has no workspace pass, so DF013 is silent there. `oxabl db check --against <base>` builds the pass on the base schema and runs the rule over the configured files with it.

The rule does not say that the compiler refuses the places. What the compiler says for each change is in the table "What the compiler says" in `docs/design/schema-check.md`.
