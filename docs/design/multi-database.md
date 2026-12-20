# Projects with more than one database

oxabl merges every configured `.df` file into one name space today. The last declaration of a table wins, and a database qualifier is dropped: `ledger.customer` resolves as `customer`. A program that compiles against two databases is read as if it compiled against one, so references, effects, impact and rename can mix two tables of one name, and oxabl never reports the error that the compiler gives for a name that two databases hold.

This document is the design of milestone 5 of the schema tracker (#752): issues #760 (keep each database apart and resolve qualified names) and #806 (`database-ambiguous-table`), and the limits that milestone 4 put on a project with more than one database. It is a design only; the tasks at the end implement it.

The rule that holds the work together: **a project whose schema files describe one database gives the same output as before, byte for byte.** Every change below applies only to a project in the new multi-database mode, and the mode is chosen by configuration that a one-database project does not have.

## What the compiler does

Every fact in this section was decided on OpenEdge 12.8.9 with two databases made from the empty database, `dba` and `dbb`, loaded with synthetic `.df` files:

| Database | Tables (integer fields) | Sequences |
|---|---|---|
| `dba` | `acct` (`k`, `ka`), `onlya` (`x`), `invoice` (`n`), `item` (`i`) | `seqab`, `seqa` |
| `dbb` | `acct` (`k`, `kb`), `onlyb` (`y`), `invline` (`n`), `itemx` (`i`) | `seqab`, `seqb` |

Each program was compiled with `COMPILE ... NO-ERROR` in a session that connected both databases, once as `-db dba -db dbb` and once as `-db dbb -db dba`; the numbers are the messages of `COMPILER:GET-NUMBER`. A result is the same in both orders unless the row says otherwise. Where a row names `DBNAME`, the program also ran and printed `BUFFER acct:DBNAME`.

### Names

| Step | Program | Result |
|---|---|---|
| MN01 | `FIND FIRST acct.` | refused: 425 `Table acct is in database dba and dbb`, then 725 (unknown or ambiguous table). The same in both connection orders (the message names the databases in connection order) |
| MN02 | `FIND FIRST dbb.acct. DISPLAY dbb.acct.k.` | compiles |
| MN03 | `DEFINE BUFFER b FOR dbb.acct. FIND FIRST b. DISPLAY k.` | compiles: an unqualified field of a buffer `FOR db.t` |
| MN04 | `FIND FIRST dbc.acct.` | refused: 855 `Unknown database name dbc`, then 725 |
| MN05 | `FIND FIRST onl.` (`onlya` in `dba`, `onlyb` in `dbb`), `FIND FIRST inv.` | refused: 425 `Table onl is in database dba and dbb`: an abbreviation that matches tables of two databases |
| MN06 | `FIND FIRST invo.`, `FIND FIRST onlyb.`, `FIND FIRST dbb.onl.` | compile: an abbreviation of one table of all the databases, a name in one database, an abbreviation inside the named database |
| MN07 | `FIND FIRST item.` (`item` in `dba`, `itemx` in `dbb`) | compiles; `DBNAME` is `dba` in both orders: an exact name wins over an abbreviation in another database |
| MN08 | `DEFINE TEMP-TABLE tt LIKE acct.` | refused: 425, then 545. `LIKE dbb.acct` compiles and `tt` has `kb` |
| MN09 | `DEFINE VARIABLE v LIKE acct.k.` | refused: 425, then 725. `LIKE dbb.acct.kb` compiles |
| MN10 | `DEFINE BUFFER b FOR acct.`, `DEFINE QUERY q FOR acct.`, `DISPLAY CAN-FIND(FIRST acct).` | each refused with 425 |
| MN11 | `DEFINE TEMP-TABLE acct FIELD z AS INTEGER. FIND FIRST acct. DISPLAY acct.z.`; the same with `FIND FIRST dba.acct. DISPLAY dba.acct.ka.`; `DEFINE BUFFER acct FOR dbb.acct. FIND FIRST acct. DISPLAY acct.kb.` | each compiles: a temp-table or a buffer named `acct` wins over the schema in a record phrase |
| MN12 | `FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK: END.` | compiles: two buffers named `acct` in one phrase |
| MN13 | `DISPLAY dbb.acct.kb.` with no record; `DISPLAY dba.acct.kb.` | 232 (no record in scope, as with one database); 201 (no field `kb` in `dba.acct`) |

#760 says that an unqualified name resolves in the first connected database. That is wrong: MN01 and MN05 are compile errors in either order. This design follows the compiler.

### The default buffer of a qualified name

After a statement opens the default buffer of `dba.acct`, an unqualified `acct` names that buffer, so it is no longer ambiguous. This is the rule that decides most unqualified names in real code, and the runs show where it reaches.

| Step | Program | Result |
|---|---|---|
| MB01 | `FIND FIRST dba.acct. DISPLAY acct.k.` | compiles. `DISPLAY acct.kb` instead is 201: the buffer is the one of `dba` |
| MB02 | `FIND FIRST dba.acct. FIND NEXT acct.`, `FIND FIRST dba.acct. FIND FIRST acct.` | compile; `DBNAME` of `acct` is `dba` after both, and `acct.kb` is 201 |
| MB03 | `FIND FIRST dba.acct. FIND FIRST dbb.acct. DISPLAY acct.k.` (or `FIND FIRST acct.`) | refused: 425, then 200 (unknown table): two default buffers of one name |
| MB04 | `CREATE`, `DEFINE QUERY q FOR`, `OPEN QUERY q FOR EACH`, `DELETE`, `AVAILABLE`, `BUFFER-COPY ... TO`, `RELEASE`, `VALIDATE`, `RAW-TRANSFER ... TO`, `FIND ... WHERE ROWID(...)`, `TRIGGER PROCEDURE FOR WRITE OF`, each of `dba.acct`, then `FIND FIRST acct. DISPLAY acct.ka.` | each compiles: these statements open the default buffer. So does `dictdb.acct` (as `dba` when `dba` is first) and the abbreviation `dba.acc`, after which `acct` and `acc` both compile |
| MB05 | `CAN-FIND(FIRST dba.acct)`, `DEFINE BUFFER b FOR dba.acct`, `DEFINE NEW SHARED BUFFER x FOR dba.acct`, `DEFINE VARIABLE v LIKE dba.acct.k`, `DEFINE TEMP-TABLE tt LIKE dba.acct`, `ON WRITE OF dba.acct`, `DEFINE FRAME f dba.acct.ka`, `PROMPT-FOR dba.acct.ka`, a `DEFINE PARAMETER BUFFER pb FOR dba.acct` in a procedure, each then `FIND FIRST acct.` | each refused with 425: these statements do not open the default buffer |
| MB06 | `DO FOR dba.acct: END.`, `FOR FIRST dba.acct: END.`, `REPEAT PRESELECT EACH dba.acct: LEAVE. END.`, `FOR EACH dba.acct: FIND FIRST dbb.acct. END.`, each then `FIND FIRST acct.` (or `DISPLAY acct.k.`) in the main block | each refused with 425: the buffer ends with its block (a `FOR` or `REPEAT` block scopes the free references inside it). `DO: FIND FIRST dba.acct. END. FIND FIRST acct.` compiles: a `DO` block does not scope |
| MB07 | in one procedure: `FIND FIRST dba.acct. FIND NEXT acct. DISPLAY acct.ka.`; the same in one method of a class | compile |
| MB08 | main block `FIND FIRST dba.acct.`, then a procedure (or a function) with `FIND FIRST acct.`; a procedure with `dba.acct` and another with `acct`; two functions; two methods; a method and the constructor; two `ON CHOOSE` triggers | each refused with 425: a procedure, a function, a method or a trigger does not see the default buffers of the main block or of another one |
| MB09 | a procedure, a function or an `ON CHOOSE ... DO:` trigger with `FIND FIRST dba.acct.` (also `FOR EACH dba.acct: END.` or `DEFINE QUERY q FOR dba.acct.`), then `FIND FIRST acct. DISPLAY acct.ka.` in the main block after it | compiles, and `acct.kb` there is 201: the default buffer that a routine opens is known to the main block from that point on, also when the routine scoped it to a `FOR` block |
| MB10 | a procedure with `dba.acct` and another with `dbb.acct`, then `FIND FIRST acct.` in the main block; a function with `dba.acct`, then `FIND FIRST dbb.acct. DISPLAY acct.kb.` in the main block | refused with 425: two default buffers of one name |
| MB11 | `FIND FIRST dba.acct. DEFINE TEMP-TABLE tt LIKE acct.`, `... DEFINE VARIABLE v LIKE acct.ka.`, `... DEFINE BUFFER b FOR acct.` | compile: `LIKE` and `FOR` see the default buffer |
| MB12 | `DEFINE BUFFER acct FOR dba.acct. DEFINE TEMP-TABLE tt LIKE acct.` | refused: 425, then 545. `LIKE` does not see a buffer that `DEFINE BUFFER` names, although a record phrase does (MN11) |
| MB13 | `FIND FIRST _file.` | compiles; `DBNAME` is the first connected database (`dba`, then `dbb` in the other order). `dbb._file`, `dictdb._file`, `_field` and `_sequence` compile. After `FIND FIRST dbb._file.`, `_file` is `dbb`: a metaschema table follows the rule of MB02 |
| MB14 | `DEFINE BUFFER acct FOR dba.acct.` in the main block, then a procedure with `FIND FIRST acct. DISPLAY acct.ka.` | compiles: a buffer that the main block defines is visible in a routine, as `oxabl_scope` already assumes |

A statement that needs a record of the table in scope (`UPDATE dba.acct`, `IMPORT dba.acct`, `EXPORT dba.acct`, `ASSIGN dba.acct.ka = 1`, `DISPLAY dba.acct.ka`) was refused with 93 or 232 before it could show a binding. Its own binding never decides a name: the statement that put the record in scope opened the buffer first.

### Sequences

| Step | Program | Result |
|---|---|---|
| MS01 | `DISPLAY NEXT-VALUE(seqab).` | refused: 3589 `Sequence ambiquity for seqab. Exists in databases dba and dbb.` Also after `NEXT-VALUE(seqab, dbb)`: a sequence has no binding |
| MS02 | `NEXT-VALUE(seqab, dbb)`, `NEXT-VALUE(seqa)`, `NEXT-VALUE(seqb)` | compile |
| MS03 | `NEXT-VALUE(seqa, dbb)` | refused: 3587 `Sequence seqa not found in database dbb` |
| MS04 | `CURRENT-VALUE(seqab, dictdb)` | compiles |

### Aliases

| Step | Program | Result |
|---|---|---|
| MA01 | `FIND FIRST dictdb.acct. DISPLAY dictdb.acct.ka.` | compiles with `dba` first; 201 with `dbb` first: `DICTDB` is the first connected database |
| MA02 | `CREATE ALIAS xx FOR DATABASE dbb.` in the session, then `COMPILE` of `FIND FIRST xx.acct.` | compiles. Without the alias it is 855 |
| MA03 | `CREATE ALIAS dictdb FOR DATABASE dbb.` in the session, then `COMPILE` of MA01 | 201: a compile follows the aliases of its session |

### Steps left

These facts are not decided. Until one is, oxabl takes the conservative answer that the last column names: the name is not known, no finding is given, and every answer that lists candidates lists all of them.

| Step | Program | Outcome and meaning | Until then |
|---|---|---|---|
| MP01 | two tables `p` (unique index on `c`) and `q` (field `c`) in `dba`, `q` also in `dbb`; `FIND FIRST p. FIND FIRST dba.q OF p. FIND FIRST q.` | compiles: `FIND ... OF` opens the default buffer, as `FIND` does; 425: it does not | a `FIND ... OF` of a qualified table leaves the name unknown after it |
| MP02 | a class with `METHOD m: FIND FIRST dba.acct.` and a property getter, a destructor and a class-level `DEFINE QUERY q FOR acct` | 425 in each: a member never sees another member's buffers (as MB08); compiles: some do | each member is its own unit, as MB08 shows for methods and the constructor; a class-level definition with an unqualified ambiguous name is unknown |
| MP03 | `ON WRITE OF dba.acct DO: FIND FIRST acct. END.` | compiles: the trigger of a database event binds its table in its own block; 425: it does not | unknown in the trigger block |
| MP04 | a `.df` that holds a table named `_file` in `dbb`, then `FIND FIRST _file.` | the user table or the metaschema table of `DICTDB` | unknown when a database other than `DICTDB` declares a table of a metaschema name |

Each step needs only the two scratch databases of this section, plus a table pair for MP01. The programs and the driver are small enough to put in the opt-in real-compiler test of task T10, which turns each step of this section into a check (see "Tasks").

## The configuration

A project keeps one `.df` file for each database, named by the logical name of the database (`ledger.df`, `stock.df`), in `[workspace.schema] files`, and lists the logical names in connection order in `[workspace.preprocessor] databases`. A project with one database may name its files as it likes (`base.df`, `changes.df`), and that case must keep working as it does today. The mode follows from these two keys.

### The mode

| `databases` | The schema files | Mode |
|---|---|---|
| not set | any | single: one name space, as today, whatever the file stems are |
| `[]` or one name | any | single |
| two or more names | every file maps to a database (below), and the files map to one database | single |
| two or more names | every file maps to a database, and the files map to two or more | multi |
| two or more names | a file maps to no database | single, with the warning `SCHEMA0040` |

Single mode is the model of today in every detail: one name space, the last declaration wins, a qualifier is dropped, and the cache, the edges and every output are unchanged. Multi mode is the new model of this document. A project can only reach multi mode by listing two or more databases, which a one-database project does not do, so no existing one-database configuration changes mode. The resolved mode is a fact of the workspace (`SchemaLayout` in `oxabl_pipeline`, below) and every consumer reads it from there; no other code looks at file stems to find databases.

### A file's database

In multi mode each schema file belongs to exactly one database:

1. An entry of `[workspace.schema.database]` that names the file, or a folder of `files` that holds it, gives its database. The value must be a name of `databases`.
2. Otherwise the file stem names it, compared with ASCII case ignored: `schema/Ledger.df` belongs to `ledger`.
3. Otherwise the file maps to no database.

```toml
[workspace.schema]
files = ["schema/ledger.df", "schema/stock.df", "schema/ledger-changes.df"]
delta = "schema/ledger-changes.df"

[workspace.schema.database]
"schema/ledger-changes.df" = "ledger"

[workspace.preprocessor]
databases = ["ledger", "stock", "audit"]
```

- **A file with no database** in a project that lists two or more databases is a configuration error that must not give wrong answers. oxabl gives the warning `SCHEMA0040` (`schema/changes.df maps to no database of [workspace.preprocessor] databases; name it in [workspace.schema.database]`) and stays in single mode, so the project reads as it did before. A guess (the database of the file before it, say) would put a delta's `UPDATE` on the wrong table with no message.
- **An entry of `[workspace.schema.database]`** whose value is not a name of `databases`, or whose key is not a file or folder of `files`, gives the warning `SCHEMA0041` and is ignored. The table is read in every mode, so a one-database project may use it with no effect.
- **The load order.** The files of one database load in the order of `files`, with the merge rules of today (`SchemaLoader::load_file_after`), and only into that database: an `ADD FIELD "f" OF "t"` names `t` of the file's own database. The files of two databases never merge, so a table that two databases declare is two tables, and `SCHEMA0010` compares the files of one database only.
- **A database with no file** (`audit` above) is connected and its content is not known. A qualified name of it is not known (no finding), and an unqualified name that the known databases hold once is resolved there, as today, but `database-ambiguous-table` never says that a name is unique because of it: it only reports names that two known databases hold.
- **`UPDATE DATABASE` and `ADD DATABASE`** lines name a database and change nothing, as today. Their name is not checked against the file's database: a dump writes `"?"` there.
- **`[workspace.schema].delta`** takes a path, as today, or a list of paths with at most one for each database. A rename of a table or field appends its `RENAME` to the delta of the object's database, and edits the `ADD` directives in place for a database with no delta. In single mode only one path is allowed, as today.
- **`DICTDB`** is the first name of `databases` in multi mode (MA01). A database name is compared with ASCII case ignored everywhere.
- **Aliases.** `[workspace.preprocessor] aliases = { app = "ledger" }` declares the aliases that a session creates before it compiles (MA02, MA03): `app.customer` resolves in `ledger`, `DICTDB` may be one of them, and `LDBNAME("app")` answers `ledger`. Without the key an alias is not known (see "What stays unknown"). This key is question Q3.

`oxabl init` writes `files` as today. When it finds two or more dumps it writes `databases` as a comment with the stems in sorted order (`# databases = ["ledger", "stock"]  # in connection order`), because it cannot know the connection order and a wrong first name changes `DICTDB`. The person turns on multi mode by removing the `#`.

## The model

### `oxabl_schema`

The `Schema` type keeps one arena for the tables of all databases, so a `TableId` stays one key for one table in the whole workspace, and every holder of a `TableId` (symbols, usage rows, effects, relations) keeps its type.

- `Schema::databases()` lists the databases in connection order: `Database { name: Option<OxablAtom>, display_name, files: Vec<FileId>, has_files }`. Single mode has exactly one database with no name; multi mode has two or more, each with a name. The loader asserts both, and the codec asserts them after it reads an entry back.
- `DatabaseId(u8)` is the position in that list. At most 64 databases are allowed (`DATABASES_MAX`); more is a configuration error. `Table::database` and `Sequence::database` name the owner. Every table of single mode is in database 0, so single mode stores nothing new that changes an answer.
- A metaschema table (`_file`) exists in every database. Its `TableId` keeps the built-in bit and gains the database in bits 24 to 29, so `dba._file` and `dbb._file` are two ids that resolve to one shared definition through `get_by_id`. The built-in index fits in 24 bits (the catalog has fewer than 100 tables; a `const` assertion holds it). In single mode the database bits are 0 and the ids are those of today.
- The name maps are keyed by `(DatabaseId, folded name)`, and `by_name` is sorted by database and then by name, for the prefix search inside one database.
- The lookups:
  - `lookup_table(name, scope) -> TableLookup` with `scope` = `Any` or `In(DatabaseId)` and `TableLookup` = `One(TableId)`, `Ambiguous(SmallVec<[TableId; 2]>)` or `None`. With `Any`: an exact name in one database wins over abbreviations anywhere (MN07); an exact name in two databases is `Ambiguous` (MN01); with no exact name, an abbreviation of one table of all the databases is `One` (MN06) and of two or more is `Ambiguous` (MN05). A metaschema name with `Any` is the table of `DICTDB` (MB13). With `In(db)`: the rules of today inside that database.
  - `lookup_sequence(name, scope) -> SequenceLookup`, the same shape: two databases with the sequence is `Ambiguous` (MS01).
  - `database_named(name) -> Option<DatabaseId>`: a logical name, `DICTDB`, or a declared alias.
  - `qualified_name(id) -> Cow<str>`: the display name of the table in single mode, `db.table` in multi mode. Every output that names a table uses it, so single mode prints what it prints today.
  - `is_multi()`.
- The old lookups (`get`, `table`, `table_id`, `resolve_table`, `resolve_table_with_metaschema`, `may_name_table`, `get_sequence`, `sequence`) keep their meaning in single mode and give `None` for an ambiguous name in multi mode, so a consumer that is not yet changed loses answers in multi mode and never gives a wrong one. The last task removes them and adds them to clippy's `disallowed_methods`.
- `SchemaLoader::load_databases(&[DatabaseFiles], fs)` loads each database from an empty schema with the code of `load_files` and joins them into one arena. The loader's diagnostics (`SCHEMA0010` to `SCHEMA0031`) are those of each database. `load_files` stays the single-mode entry and gives the same schema and diagnostics as today.
- `oxabl_schema::diff` compares two schemas of one database, as today. `diff_databases(old, new)` pairs the databases by name and gives one `SchemaDiff` for each, plus the databases that one side does not have (each table of such a database is added or removed). In single mode it is one `diff` with no database name.

### The binding of a default buffer

The rule of MB01 to MB13 is one pure state machine, `oxabl_schema::Bindings`, with no AST. `oxabl_semantic` and `oxabl_scope` both drive it, so the two crates cannot read one name in two ways:

- `enter_unit(kind)` and `leave_unit()`, with `kind` = main block, procedure, function, method or trigger block;
- `enter_block(kind)` and `leave_block()`, with `kind` = `FOR`, `REPEAT`, `DO FOR` or plain;
- `open(TableId, at_block)` for a statement of MB04 that names a table, qualified or not;
- `lookup(name) -> Binding` = `Bound(TableId)`, `Two(TableId, TableId)` (MB03, MB10: a finding) or `Unknown` (a step left open said so).

The state is one map from a folded table name to its buffers for each open unit. In a unit other than the main block, a buffer lasts to the end of the unit (MB07). In the main block, a buffer that a `FOR`, `REPEAT` or `DO FOR` block opens, or a statement inside one, ends with that block (MB06); a buffer of a plain `DO` block lasts (MB06). A unit other than the main block starts empty (MB08), and each buffer that it opens is added to the main block's map from that point on (MB09). The map is bounded by the references of the file, which `oxabl_scope` already caps (`MAX_REFERENCES`).

A buffer that a `DEFINE BUFFER acct FOR ...` names is not a binding: it is a buffer of its own, and the record phrases find it before the schema as they do today (MN11). `LIKE` and `DEFINE TEMP-TABLE ... LIKE` skip it (MB12).

## Name resolution

The order for a table name in a record position (`FIND`, `FOR`, `CREATE`, `DEFINE BUFFER ... FOR`, `DEFINE QUERY ... FOR`, `CAN-FIND`, `LIKE`, a field qualifier):

1. **A qualified name** `q.t`: `q` is a database by `database_named` (a logical name, `DICTDB`, or a declared alias). Then `t` is looked up `In(q)`, with abbreviations (MN06). A `q` that is no database is not known (see below). A three-part field `q.t.f` follows the same rule for `q.t`.
2. **A buffer or temp-table** of the name in scope, as today (MN11), also a buffer that an enclosing unit defines (MB14). `LIKE` skips a `DEFINE BUFFER` name (MB12).
3. **A default buffer** that `Bindings::lookup` gives (MB01 to MB10).
4. **The schema**, `lookup_table(name, Any)`.

| Written | Resolution | Findings |
|---|---|---|
| a name in one database | that table | none, as today |
| a name in two databases, no binding | `Ambiguous` | `database-ambiguous-table` (425) |
| an abbreviation of tables of two databases | `Ambiguous` | `database-ambiguous-table` (425) |
| a name that two default buffers bind | `Ambiguous` | `database-ambiguous-table` (425) |
| a name in no database | none | `LINT0003` or `LINT0001`, as today |
| `dba.t` with `t` in `dba` | that table | none |
| `dba.t` with no `t` in `dba` but in another database | none | `LINT0003` (the compiler gives 725) |
| `q.t` with `q` no database, alias or `DICTDB` | not known | none |
| `q.t` with `q` a listed database with no file | not known | none |
| `_file` | the table of `DICTDB` | none |
| `NEXT-VALUE(s)` with `s` in two databases | `Ambiguous` | `database-ambiguous-table` (3589) |
| `NEXT-VALUE(s, db)` | the sequence of `db` | `LINT0003` when `db` does not have it (3587) |

A field of an ambiguous record (`acct.k` after MN01) gets no finding: the compiler stops at the table, and oxabl reports the table once. An unqualified field (`DISPLAY k.`) is resolved against the buffers in scope, which now carry their database (MN03); two buffers named `acct` of two databases that both have `k` are the ambiguity that `oxabl_scope` already reports as unknown.

Each crate applies this order:

- **`oxabl_semantic`** resolves every table name with it. `strip_db_qualifier` is used in single mode only. A reference carries a `TableResolution` (`One`, `Ambiguous` with the candidates, `NotKnown` with a reason), and a default-buffer symbol is minted for each `TableId`, so `dba.acct` and `dbb.acct` are two symbols named `acct`. The sequence functions read the database argument (`sequence.rs` already parses it).
- **`oxabl_scope`** drives `Bindings` over its units and blocks, which match those of MB06 to MB10, and keys default buffers by `TableId`. `Table::Database(String)` becomes `Table::Database { name: String, database: Option<String> }` (`None` in single mode). The units are those of `oxabl_flow`, so a trigger block is a unit (MB08, MB09).
- **`oxabl_effects`** and **`oxabl_nulls`** take the table of a buffer from `oxabl_scope` and name it with `qualified_name`.
- **`oxabl_index`** names the target of a `SchemaTable` and a `SchemaSequence` edge with `qualified_name`, so the key is `customer` in single mode and `ledger.customer` in multi mode. An ambiguous name gives an edge to each candidate, so a change of either table reaches the file.
- **Completion** offers the databases from `Schema::databases()` in multi mode (it reads file stems today, and keeps doing so in single mode, so its output does not change there). A table name that two databases hold is two items, each with the detail `Database table, <db>` and the insert text `<db>.<table>`, because the plain name does not compile. After `db.` the tables of `db` come, as today.
- **Hover** of a table names its database in multi mode (`Database table, ledger`); an ambiguous name shows each candidate and the line `ambiguous: compile error 425`.
- **Go to definition** of a qualified or bound name goes to the declaration in that database's files; of an ambiguous name to every candidate.
- **References** search by `TableId`, so a use of `dbb.acct` is never a use of `dba.acct`. An ambiguous use is a place of each candidate, marked as not certain, and is a gap of the usage index for both (see below).
- **Rename** of a table or field edits the files of its database and the uses that resolve to it. It refuses when a use of the object is ambiguous, when the new name is a table of another database and a use of the object or of that table is unqualified (it would become 425), and when the new name abbreviates or is abbreviated by a name of another database that an unqualified use writes (the conflicts of the usage index, which now look across databases).
- **Semantic tokens** give the qualifier of `db.t` the `namespace` token when it names a known database, in multi mode only.

### What stays unknown

- An alias that `CREATE ALIAS` makes at run time (MA02) and that `aliases` does not declare. `q.t` with an unknown `q` resolves to nothing, gives no finding, and is a gap of the usage index for every table named `t`.
- The content of a database that `databases` lists and no file describes.
- The steps left (MP01 to MP04).
- `DICTDB` when a program runs `CREATE ALIAS dictdb` (MA03) and `aliases` does not say so: oxabl takes the first database.
- A name in code that the preprocessor builds (`{&db}.customer`), as today: the expanded text is read.

## `database-ambiguous-table` (#806)

`LINT0009`, `database-ambiguous-table`, group `default`, severity error. It reports what the compiler refuses: an unqualified table name or abbreviation that two databases of the project hold and that no default buffer decides (425: MN01, MN05, MN08 to MN10), a name that two default buffers bind (425: MB03, MB10), and an unqualified sequence that two databases hold (3589: MS01). The finding sits on the name and lists the databases in connection order, as the compiler's message does. Each finding has one fix for each database, `Write ledger.customer`, which qualifies the name; `--fix` applies none, because the choice is the person's.

- It runs only in multi mode, so a one-database project never sees it.
- It is silent when `Bindings` says `Unknown` (a step left open), when the file has an include that did not expand before the name, and when only one known database has the name (a database with no file never makes a name ambiguous).
- An ambiguous name gives only this finding. `LINT0001` and `LINT0003` stay silent on it and on the fields of its record, as the compiler gives 425 and stops.
- The rule is in `crates/oxabl/skill/references/rules.md` (checked by `skill_rules`), with help text that names error 425 and 3589.

## Every place that keys by table name

Each row names what changes in multi mode and the contract or format that changes. Single mode keeps every row as it is today.

| Place | Today | Change | Contract or format |
|---|---|---|---|
| `oxabl_schema::Schema`, loader | one name space | databases, `DatabaseId`, `TableLookup`, `load_databases`, `qualified_name`, `diff_databases`, `Bindings` (above) | new public API; old lookups removed in the last task |
| Schema cache (`schema/codec.rs`) | `VERSION = 2`, one schema for the file list | the entry holds the database list and the database of each table and sequence; the entry name hashes the database name of each file too | `VERSION = 3`; an old entry is a miss and is replaced |
| `oxabl_workspace::SchemaConfig`, `PreprocessorConfig` | `files`, `delta` (one path), `databases` | `[workspace.schema.database]`, `delta` as a path or a list, `aliases` | the JSON Schema of `oxabl.toml` gains the keys: regenerate `clients/vscode/schemas/oxabl.schema.json` with `cargo run -p oxabl -- schema`, or the `schema-drift` CI job fails |
| `oxabl_pipeline::config` | `logical_database_names` from stems for the preprocessor | `SchemaLayout { Single(files) or Multi(Vec<DatabaseFiles>) }`, the warnings `SCHEMA0040` and `SCHEMA0041`; the preprocessor's inferred names stay as today | new config warnings |
| `oxabl_build` analysis identity (`refresh/identity.rs`) | the schema files | the layout too (a map change re-analyses) | none; `STORE_FORMAT` stays 8: the store keeps no schema edge (`refresh/convert.rs` drops them) |
| `oxabl_semantic` | `strip_db_qualifier`, one default buffer for each `TableId` | the order above, `TableResolution` on a reference | public `Reference` type gains the resolution |
| `oxabl_scope` | `Table::Database(String)` | `Table::Database { name, database }`, `Bindings` | public enum variant change |
| `oxabl_effects`, `oxabl explain`, `oxabl effects` | table display name | `qualified_name` in text and JSON | output in multi mode only |
| `oxabl_index` edges | `SchemaTable(customer)` | `SchemaTable(ledger.customer)` in multi mode, one edge for each candidate of an ambiguous name | none (the key is a string) |
| `oxabl/impact` `Subject::Table`, `Subject::Sequence` | `{ name }` | `{ name, database? }`; an unqualified name that two databases hold is `Unavailable` with the qualified names | contract 12 |
| Usage index (`oxabl_pipeline::usage`) | rows keyed by `TableId`; requests by name | rows unchanged; a request name may be `db.table`; an ambiguous use is a gap of each candidate; `abbreviation_conflicts` look across databases (MN05) | none in the index |
| `oxabl/tableUsage`, `fieldUsage`, `indexUsage` | `table` by name | `table` may be `db.table`; an ambiguous name is an error with the candidates; the answer's `table` is `qualified_name` | contract 12 |
| Relations, `oxabl-relations.toml` | `from`, `to` by table name | `db.table` in multi mode; an unqualified name that two databases hold is a warning and the entry is ignored; a relation may join tables of two databases (code can join them) | file format: qualified names accepted |
| DF rules (`oxabl_lint::df`) | "one database" = the files read so far | the earlier schema of a `.df` document is that of its own database (`schema_document.rs`, `schema_database`): DF010, DF012 and DF009 see one database; DF011 names a table of any database | none |
| `SchemaUses`, `SchemaObject`, DF013 | `table: &str` | `SchemaObject` and `breaking_uses` carry the database (`Option<&str>`) | public type change in `oxabl_lint` |
| `.df` references and lenses | the file's declaration by table name | the document's database comes from the layout; the search key is the `TableId` of that database | none |
| What-if (`oxabl/whatIf`) | `delta` read after every file | `WhatIfRequest { delta_database? }`: the database of the delta, required in multi mode (`-32602` without it); `changed_names` keyed by `TableId` | contract 12 |
| `oxabl db check` | one base, one name space | the base layout comes from the `oxabl.toml` at the revision; `diff_databases`; uses and conflicts by `TableId`; a database on one side only adds or removes all its objects; `object` in the JSON is `qualified_name` | output in multi mode only |
| `oxabl db diff <a> <b>` | two merged schemas | unchanged by default (it reads no `oxabl.toml`); a new flag `--databases` pairs the `.df` files of two folders by stem, one database each, and prints a section for each | new flag |
| `oxabl build --schema-drift` | two unions; exit 2 for an object in two databases | multi mode compares each dump of `ldb` with the files of `ldb`, and the exit 2 for an object in two databases is gone; a database with files that the worker does not connect is exit 2; a connected database with no file is a `note:` | output in multi mode only |
| `oxabl build --check-delta` | one scratch database; exit 2 for more than one database | multi mode makes one scratch database for each database with files, loads each with its files and the delta into its database (`--database <ldb>` when the delta's database does not follow from the layout), and compiles against all of them | worker protocol `HELLO 2` (below) |
| `[build.scratch]` | `{db}` | `create` runs once for each database with `{db}` = `<state>/scratch/<id>/<ldb>` and `{ldb}`; `command` names each database with `{db:<ldb>}` | config keys unchanged, new placeholders |
| Worker protocol, fake AVM | `SCRATCH <id> <path>`; a scratch worker connects one database | `SCRATCH <id> <ldb> <path>...` with a pair for each database; the worker checks `NUM-DBS` and each `LDBNAME(i)` and `PDBNAME(i)` against the pairs | `HELLO` version 2 |
| MCP and language model tools | `table` by name | `effects`, `table_usage`, `field_usage`, `index_usage`: `table` may be `db.table` (description only); `what_if`: `deltaDatabase`; `schema_diff`: `databases` (boolean, as `--databases`) | the tool schemas and `clients/vscode/package.json` (`vscode_lm_tools` checks them) |
| Schema browser (`oxabl/schemaTree`, VS Code) | one database for each file | `SchemaTreeDatabase` gains `database: Option<String>`, the logical name; the extension groups the files of one database under it in multi mode | contract 12 |
| Completion, hover, definition, references, rename, semantic tokens | one name space | above | none beyond contract 12 |
| `oxabl init` | `files` | the commented `databases` line | output of `init` with two or more dumps |
| Preprocessor `LDBNAME`, `DBTYPE`, `CONNECTED` | `databases` | `aliases` answers too (Q3) | none |
| Compile key and schema images | one image for each connected database | none: already one for each database | none |

The daemon contract goes from 11 to 12 once, in task T6a, for every row that names it.

## One database: the same output

A one-database project is in single mode by the table of "The mode". Single mode runs the code of today: `load_files`, `strip_db_qualifier`, the stem-based database list of completion, the union of `--schema-drift` and the refusals of `--check-delta`. The new code is reached only through `SchemaLayout::Multi`.

A test shows it. Task T0 adds `crates/oxabl/tests/cli_tests/one_database_parity.rs` and `lsp_tests/one_database_parity_lsp.rs` with golden outputs that the binary of master (`0feab92b`) wrote, before any change of this milestone, over a fixture workspace `tests/fixtures/one-database/` in three configurations:

1. `base.df` and `changes.df`, no `databases`: two stems, one database.
2. `databases = ["ledger"]` and `ledger.df`.
3. `databases = ["ledger", "audit"]` and `ledger.df` only: two names, the files of one.

The code uses qualified names (`ledger.customer`, `dictdb._file`, an unknown qualifier `other.customer` that single mode drops today), abbreviations, a sequence with and without its database, and a delta. The outputs: `oxabl check --json`, `oxabl effects` (JSON, `--index-report`, `--relations`), `oxabl explain`, `oxabl db diff`, `oxabl db check --against HEAD` in a git repository the test makes, `oxabl rename --check`, and through `oxabl lsp` hover, definition, references, completion, semantic tokens, the lenses of a `.df` document, `oxabl/schemaTree` and the `table_usage` tool. Each output is compared byte for byte after the test's temporary root is replaced by a fixed name. The JSON Schema of `oxabl.toml` gains keys by design and is not compared.

The test is green before the milestone and must stay green. It is shown to catch a regression once: with the mode decision changed to read every stem as a database, configuration 1 fails (its `UPDATE` directives no longer apply); the pull request names that run.

## Tasks

Each task names its scope, what it needs first and the tests that show it. A test is black-box where it can be, and is seen to fail before the code it checks exists. Tasks in one wave touch different files and run in parallel; a task changes the docs of its area in the same diff.

| Task | Scope | Needs | Tests (red first) |
|---|---|---|---|
| T0 | The parity test and its fixtures; goldens from master | none | `one_database_parity.rs`, `one_database_parity_lsp.rs` (green on master; the forced-stem run above fails) |
| T1 | `oxabl_schema`: databases, `DatabaseId`, built-in ids with a database, `lookup_table`, `lookup_sequence`, `database_named`, `qualified_name`, `load_databases`, `diff_databases`, `Bindings`, codec `VERSION 3` | none | `crates/oxabl_schema/tests/databases.rs`: one case for each MN, MS and MA row that is a lookup; `bindings.rs`: one event script for each MB row and MP default; `cache.rs`: a version 2 entry is a miss, a multi entry round-trips; single mode gives the schema of `load_files` for every fixture |
| T2 | Configuration and layout: `oxabl_workspace` keys, `oxabl_pipeline::config` `SchemaLayout`, `SCHEMA0040`, `SCHEMA0041`, `aliases` (if Q3), analysis identity, JSON Schema, `oxabl init` | T1 | `cli_tests/schema_layout_cli.rs`: each row of "The mode" and each rule of "A file's database" through `oxabl check --json`; `init_cli.rs`: the commented line |
| T3 | `oxabl_semantic`: the resolution order, `TableResolution`, default buffers by `TableId`, `Bindings` driver, sequences with a database | T1 | `crates/oxabl_semantic/tests/` `multi_database.rs`: each program of MN, MB, MS and MA verbatim, with the resolution the compiler implies |
| T4 | `oxabl_scope`, `oxabl_effects`, `oxabl_nulls`: `Table::Database`, `Bindings` driver, qualified output | T1 | scope tests of MB06 to MB10 with two databases; `effects_cli.rs` with a two-database fixture; a parity test that the table of each record name is the same in `oxabl_semantic` and `oxabl_scope` over the MN and MB programs |
| T5 | `LINT0009`, the silence of `LINT0001` and `LINT0003` on ambiguous names, the fixes, `rules.md`, help | T3 | `crates/oxabl_lint/tests/integration/database_ambiguous_table.rs`: a case that fires and one that does not for each 425 and 3589 row, each silent case of the rule; a `cli_tests` case of `oxabl check --json` with the finding and its fixes |
| T6a | `oxabl_daemon_protocol` contract 12 (`Subject`, usage requests, `WhatIfRequest`, `SchemaTreeDatabase`), `oxabl_index` edge keys, `oxabl/impact` | T3 | `crates/oxabl_index/tests/deps.rs` (qualified keys, an edge for each candidate), `oxabl_daemon/tests/integration` impact by qualified name and the ambiguous refusal |
| T6b | Usage index name entry points, ambiguous gaps, cross-database conflicts, relations and `oxabl-relations.toml`, `SchemaUses` and DF013, DF010, DF012 by database | T3, T6a | `usage_index.rs`, `usage_uses.rs`, `relations.rs` with two databases; `df_deltas.rs` with a database; `schema_usage_lsp.rs` with `db.table` |
| T7a | Completion, hover, definition, semantic tokens | T3, T6a | `completion_*_lsp.rs`, the hover and definition LSP tests and `semantic_tokens_lsp.rs`, each with a two-database case |
| T7b | References, rename, `.df` references and lenses | T3, T6b | `references` and `schema_rename_lsp.rs`, `schema_rename_cli.rs` (each new refusal with a control that goes through), `df_references_lsp.rs` with two databases |
| T7c | Schema tree and the VS Code schema browser | T2, T6a | `schema_lsp.rs` with the logical name; the extension's tree tests |
| T8 | `oxabl db check`, `oxabl db diff --databases`, what-if, the MCP and language model tool schemas, `package.json` | T2, T6a, T6b | `schema_check_cli.rs`, `schema_diff_cli.rs`, `what_if_lsp.rs`, `mcp_stdio.rs`, `vscode_lm_tools.rs` with two databases |
| T9 | `--schema-drift` by database, `--check-delta` with several scratch databases, `[build.scratch]` placeholders, `SCRATCH` pairs and `HELLO 2`, the worker program, the fake AVM | T2 | `build_tests/schema_drift.rs` (two databases with one table now compare), `check_delta.rs` (two scratch databases, a delta of each), `schema_scratch.rs` (a pair that does not match is refused by the worker) |
| T10 | The opt-in real-compiler test: each program of "What the compiler does" against two scratch databases, compared with oxabl's resolution and `LINT0009` | T5, T9 | `crates/oxabl/tests/build_openedge/schema/multi_database.rs` (`#[ignore]`); the steps left are its pending cases |
| T11 | Remove the old lookups, `disallowed_methods`, `docs/overview.md`, the limits of milestone 4 in `schema-check.md`, `what-if.md`, `schema-diff.md`, `build-tool/config.md`, `rename.md`, `schema-browser.md`, `completion.md` | all | `cargo xtask ci --changed`; the parity test |

The waves, with the files that keep them apart:

1. T0 (`crates/oxabl/tests` fixtures) and T1 (`crates/oxabl_schema`).
2. T2 (`oxabl_workspace`, `oxabl_pipeline/src/config.rs`, `oxabl_workspace/src/init`), T3 (`oxabl_semantic`), T4 (`oxabl_scope`, `oxabl_effects`, `oxabl_nulls`).
3. T5 (`oxabl_lint/src/rules`, `rules.md`), T6a (`oxabl_daemon_protocol`, `oxabl_index`, `oxabl_daemon/src/methods.rs`), T9 (`crates/oxabl/src/{schema_drift,check_delta}.rs`, `oxabl_build/src/worker`, `oxabl_fake_avm`).
4. T6b (`oxabl_pipeline/src/{usage,relations}`, `oxabl_lint/src/df`, `oxabl_daemon/src/usage.rs`), T7a (`oxabl_pipeline/src/completion`, `navigate`, `oxabl_lsp` completion and tokens), T7c (`oxabl_pipeline/src/schema_view.rs`, `oxabl_lsp/src/schema.rs`, `clients/vscode/src/schema*`).
5. T7b (`oxabl_daemon/src/{references,rename}`, `oxabl_pipeline/src/rename`, `oxabl_lsp/src/df_lens.rs`), T8 (`crates/oxabl/src/schema_cmd`, `oxabl_daemon/src/{what_if,tools}`, `clients/vscode/package.json`), T10.
6. T11.

T5 and T6b both touch `crates/oxabl_lint/src/lib.rs` (the registry and the exports): they are in different waves for that reason.

### Review chunks

1. Model and configuration: T0, T1, T2. Check the mode table, the single-mode path and the parity goldens.
2. Resolution: T3, T4, T5. Check each MN, MB, MS and MA row against the tests, and that `oxabl_semantic` and `oxabl_scope` agree.
3. Workspace facts and the daemon: T6a, T6b, T8. Check contract 12, the qualified keys and that an ambiguous use is a gap and never a count of 0.
4. The editor: T7a, T7b, T7c. Check each refusal of rename with its control.
5. Build workers: T9, T10. Check that no load reaches a database of the project (both checks of `SCRATCH` with pairs) and the real-compiler run.

## Questions

Q1. **Multi mode needs `databases` with two or more names.** A project that lists no databases stays in one name space, whatever its file stems are. The alternative, a database for each stem, breaks every one-database project that keeps a base and a delta in two files. Recommendation: as designed.

Q2. **A file that maps to no database turns multi mode off.** With `SCHEMA0040`, the project reads as it does today until the file is named in `[workspace.schema.database]`. The alternatives are to leave the file out (its tables vanish and every use becomes `LINT0003`) or to stop with an error (`oxabl check` gives nothing). Recommendation: as designed.

Q3. **Declared aliases.** `[workspace.preprocessor] aliases = { app = "ledger" }` lets oxabl resolve `app.customer` for code that runs after `CREATE ALIAS`, and answers `LDBNAME("app")`. Without it such a name is a gap and never a finding. It is small (T2, and one line of `database_named`). Recommendation: add it in this milestone.
