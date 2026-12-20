# Projects with more than one database

oxabl merges every configured `.df` file into one name space today. The last declaration of a table wins, and a database qualifier is dropped: `ledger.customer` resolves as `customer`. A program that compiles against two databases is read as if it compiled against one, so references, effects, impact and rename can mix two tables of one name, and oxabl never reports the error that the compiler gives for a name that two databases hold.

This document is the design of milestone 5 of the schema tracker (#752): issues #760 (keep each database apart and resolve qualified names) and #806 (`database-ambiguous-table`), and the limits that milestone 4 put on a project with more than one database. It is a design only; the tasks at the end implement it.

The rule that holds the work together: **a project whose schema files describe one database gives the same output as before, byte for byte.** Every change below applies only to a project in the new multi-database mode, and the mode is chosen by configuration that a one-database project does not have, or that maps all its schema files to one database.

## What the compiler does

Every fact in this section was decided on OpenEdge 12.8.9 with two databases made from the empty database, `dba` and `dbb`, loaded with synthetic `.df` files:

| Database | Tables (integer fields) | Sequences |
|---|---|---|
| `dba` | `acct` (`k`, `ka`), `onlya` (`x`), `invoice` (`n`), `item` (`i`), `p` (`c`, unique index on `c`), `q` (`c`) | `seqab`, `seqa` |
| `dbb` | `acct` (`k`, `kb`), `onlyb` (`y`), `invline` (`n`), `itemx` (`i`), `q` (`c`) | `seqab`, `seqb` |

Each program was compiled with `COMPILE ... NO-ERROR` in a session that connected both databases, once as `-db dba -db dbb` and once as `-db dbb -db dba`; the numbers are the messages of `COMPILER:GET-NUMBER`. A result is the same in both orders unless the row says otherwise. Where a row names `DBNAME`, the program also ran and printed `BUFFER x:DBNAME`. A class (`.cls`) was compiled the same way. The tables `p` and `q` and the steps MN14 to MN16, MB15 to MB24 and MD01 to MD02 come from a second round of runs.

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
| MN14 | `FIND FIRST dba.onlyb.` (`onlyb` only in `dbb`) | refused: 725: a qualified name looks only in its database |
| MN15 | with a table `dbb` (fields `acct`, `fa`) added to `dba`: `FIND FIRST dbb.acct. DISPLAY dbb.acct.kb.`; `FIND FIRST dbb. DISPLAY dbb.fa.`; `FIND FIRST dbb. DISPLAY dbb.acct.` | the first two compile; the third is 93 (`Missing FOR, FIND or CREATE for table acct`): `dbb.acct` is read as the table `acct` of the database `dbb`, not as the field `acct` of the table `dbb`. A qualifier that names a database is a database first |
| MN16 | a `.df` that adds a table `_file` to `dbb` | the load refuses it: `TABLE already exists with name _file`. A database cannot hold a user table with a metaschema name |

#760 says that an unqualified name resolves in the first connected database. That is wrong for the compiler: MN01 and MN05 are compile errors in either order. This design follows the compiler. A name built at run time does follow the first connected database (MD01).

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
| MB12 | `DEFINE BUFFER acct FOR dba.acct. DEFINE TEMP-TABLE tt LIKE acct.` | refused: 425, then 545. `DEFINE TEMP-TABLE ... LIKE` does not see a buffer that `DEFINE BUFFER` names, although a record phrase does (MN11). `DEFINE BUFFER acct FOR dba.acct. DEFINE VARIABLE v LIKE acct.ka.` compiles: the `LIKE` of a field does see it |
| MB13 | `FIND FIRST _file.` | compiles; `DBNAME` is the first connected database (`dba`, then `dbb` in the other order). `dbb._file`, `dictdb._file`, `_field` and `_sequence` compile. After `FIND FIRST dbb._file.`, `_file` is `dbb`: a metaschema table follows the rule of MB02 |
| MB14 | `DEFINE BUFFER acct FOR dba.acct.` in the main block, then a procedure with `FIND FIRST acct. DISPLAY acct.ka.` | compiles: a buffer that the main block defines is visible in a routine, as `oxabl_scope` already assumes |
| MB15 | `FIND FIRST dba.acct. FIND FIRST acc. DISPLAY acc.ka.`; `FIND FIRST dba.onlya. FIND FIRST onl. DISPLAY onl.x.` | compile: a binding answers an abbreviation of the bound name, also one that would be 425 without it (MN05) |
| MB16 | `FIND FIRST dbb.itemx NO-ERROR. FIND FIRST item NO-ERROR.`, run | `DBNAME` of `item` is `dba` and its table is `item`, in both orders: an exact table name of the schema wins over a binding that it only abbreviates |
| MB17 | `DEFINE BUFFER acct FOR dbb.acct. FIND FIRST dba.acct. FIND FIRST acct. DISPLAY acct.kb.` | compiles; `acct.ka` instead is 201: a buffer that `DEFINE BUFFER` names wins over a default buffer of the same name |
| MB18 | `FIND FIRST dba.acct. FOR EACH dba.acct: END. FIND FIRST acct. DISPLAY acct.ka.` | compiles: a `FOR` block that names a bound table again does not end the binding of the block around it |
| MB19 | `INSERT dba.acct.`, `FIND CURRENT dba.acct NO-ERROR.`, `DEFINE DATA-SOURCE ds FOR dba.acct.`, `BUFFER-COMPARE dba.acct TO tt.` (`tt` is `LIKE dba.acct`), each then `FIND FIRST acct. DISPLAY acct.ka.`; `FIND FIRST p. FIND FIRST dba.q OF p. FIND FIRST q.` | each compiles: these statements open the default buffer too, `FIND ... OF` included |
| MB20 | `DO PRESELECT EACH dba.acct: END.`; `REPEAT: FIND FIRST dba.acct. LEAVE. END.`, each then `FIND FIRST acct.` in the main block | refused with 425: a `DO PRESELECT` block ends the buffer as `DO FOR` does, and a `REPEAT` block ends the buffer of a `FIND` inside it |
| MB21 | in one procedure: `FOR EACH dba.acct: END.` (or `REPEAT: FIND FIRST dba.acct. LEAVE. END.`), then `FIND FIRST acct. DISPLAY acct.ka.` | compiles: inside a routine a block does not end the binding; it lasts to the end of the routine |
| MB22 | `DEFINE BUTTON bt. DEFINE FRAME fr bt.`, then the main block's `FIND FIRST dba.acct NO-ERROR.` (or `DO FOR dba.acct: ... END.`) and an `ON CHOOSE OF bt IN FRAME fr DO: FIND FIRST acct NO-ERROR. END.` after it or before it; the same with `DISPLAY acct.ka.` in the trigger | each refused with 425: a trigger does not see the default buffers of the main block |
| MB23 | `ON WRITE OF dba.acct DO: FIND FIRST acct. DISPLAY acct.ka. END.` | compiles: the trigger of a database event binds its table inside its own block (and not after it, MB05) |
| MB24 | classes: a method with `FIND FIRST dba.acct.`, then a property getter with `FIND FIRST acct.`; the same with a destructor; a class-level `DEFINE QUERY qq FOR dba.acct.` and a method with `FIND FIRST acct.`; a class-level `DEFINE QUERY qq FOR acct.`; one getter with `FIND FIRST dba.acct. FIND FIRST acct.` | each refused with 425 but the last, which compiles: each member is its own unit, a class-level definition binds no name for the members, and a class-level definition with an ambiguous name is refused |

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

### Names built at run time

| Step | Program | Result |
|---|---|---|
| MD01 | `CREATE BUFFER h FOR TABLE t NO-ERROR.` with `t` = `"acct"`, `"dba.acct"`, `"dbb.acct"`, `"acc"`, run | `"acct"` is the table of the first connected database (`dba`, then `dbb` in the other order); a qualified string is the table of its database; `"acc"` fails with 7334: a name built at run time takes no abbreviation |
| MD02 | `CREATE BUFFER h FOR TABLE "dba.acct"`, a query with that buffer, then `QUERY-PREPARE("FOR EACH acct")` and `QUERY-PREPARE("FOR EACH dbb.acct")`, run | the first succeeds (the name is the buffer's); the second fails with 7327: a prepared query names the buffers it was given |

### Steps left

These facts are not decided. Until one is, oxabl takes the conservative answer that the last column names: the name is not known, no finding is given, and every answer that lists candidates lists all of them. The second round of runs decided the first steps of this table (`FIND ... OF`: MB19; class members: MB24; a database event trigger: MB23; a user table `_file`: MN16), so they are gone.

| Step | Program | Outcome and meaning | Until then |
|---|---|---|---|
| MP05 | a statement that names a qualified table and is in neither MB04, MB05 nor MB19: `GET`, `DEFINE BROWSE ... QUERY`, `DISPLAY` of a whole record, and any statement added to the grammar later | compiles: the statement opens the default buffer; 425: it does not | the name is `Unknown` from that statement to the end of the binding's scope (see "The binding of a default buffer") |
| MP06 | `REPEAT: FIND FIRST dba.acct. LEAVE. END. DISPLAY dba.acct.ka. FIND FIRST acct.` in the main block: a later reference that raises the scope of the record out of the block | compiles: the raised scope keeps the binding; 425: it does not | after a main-block block that ended a binding, a later qualified reference to the same table in the main block makes the name `Unknown` |

Each step needs only the two scratch databases of this section. The programs and the driver are small enough to put in the opt-in real-compiler test of task T10, which turns each step of this section into a check (see "Tasks").

## The configuration

A project keeps one `.df` file for each database, named by the logical name of the database (`ledger.df`, `stock.df`), in `[workspace.schema] files`, and lists the logical names in connection order in `[workspace.preprocessor] databases`. A project with one database may name its files as it likes (`base.df`, `changes.df`), and that case must keep working as it does today. The mode follows from these two keys.

### The mode

| `databases` | The schema files | Mode |
|---|---|---|
| not set | any | single: one name space, as today, whatever the file stems are |
| `[]` or one name | any | single |
| two or more names | every file maps to a database (below), and the files map to one database | single |
| two or more names | every file maps to a database, and the files map to two or more | multi |
| two or more names | a file maps to no database, and the files that do map name at most one database | single, with no warning |
| two or more names | a file maps to no database, and the files that do map name two or more databases | single, with the warning `SCHEMA0040` |
| more than `DATABASES_MAX` (64) names | any | single, with the warning `SCHEMA0043` |

Single mode is the model of today in every detail: one name space, the last declaration wins, a qualifier is dropped, and the cache, the edges and every output are unchanged. Multi mode is the new model of this document. A project can only reach multi mode by listing two or more databases whose files map to two or more of them. A one-database project does neither. `oxabl init` already writes `databases` from the `dbConnections` of an `openedge-project.json`, so a project can list two databases and keep one schema file whose stem names neither (`databases = ["ledger", "audit"]` with `db/main.df`), or a base and a delta (`databases = ["ledger", "audit"]` with `base.df` and `changes.df`). Those files map to no database or to one, so the project stays in single mode with no new warning, as the fifth row says. The resolved mode is a fact of the workspace (`SchemaLayout` in `oxabl_pipeline`, below) and every consumer reads it from there; no other code looks at file stems to find databases.

Until the last consumer is converted (task T11), `SchemaLayout` gives `Multi` only when the test-only variable `OXABL_TEST_MULTI_DATABASE=1` is set in the environment of the process; without it, a layout that would be multi is single, with no warning. The sub-branches of this milestone land one by one, and a consumer that is not yet converted reads a multi schema wrong (see "The model"). T11 removes the gate.

### A file's database

In multi mode each schema file belongs to exactly one database:

1. An entry of `[workspace.schema.database]` that names the file, or a folder of `files` that holds it, gives its database. The value must be a name of `databases`; an alias of `aliases` is not accepted.
2. Otherwise the file stem names it, compared with ASCII case ignored: `schema/Ledger.df` belongs to `ledger`. A stem is compared with the names of `databases` only, never with an alias.
3. Otherwise the file maps to no database.

The keys of `[workspace.schema.database]` are paths relative to the project, written as in `files`. They are compared with the entries of `files` with `oxabl_common::windows_path_key` on Windows (case, `\` and `/`, the verbatim prefix), and "a folder that holds it" is `oxabl_common::path_starts_with_os`. No code compares them as strings.

```toml
[workspace.schema]
files = ["schema/ledger.df", "schema/stock.df", "schema/ledger-changes.df"]
delta = "schema/ledger-changes.df"

[workspace.schema.database]
"schema/ledger-changes.df" = "ledger"

[workspace.preprocessor]
databases = ["ledger", "stock", "audit"]
```

- **A file with no database** in a project whose other files name two or more databases is a configuration error that must not give wrong answers. oxabl gives the warning `SCHEMA0040` (`schema/changes.df maps to no database of [workspace.preprocessor] databases; name it in [workspace.schema.database]`) and stays in single mode, so the project reads as it did before. A guess (the database of the file before it, say) would put a delta's `UPDATE` on the wrong table with no message. When the files that map name at most one database, the project is a one-database project as far as the schema knows, and single mode gives no warning: that is today's reading.
- **An entry of `[workspace.schema.database]`** whose value is not a name of `databases`, or whose key is not a file or folder of `files`, gives the warning `SCHEMA0041` and is ignored. The table is read in every mode, so a one-database project may use it with no effect.
- **More than 64 databases** (`DATABASES_MAX`) give the warning `SCHEMA0043` and single mode.
- **The load order.** The files of one database load in the order of `files`, with the merge rules of today (`SchemaLoader::load_file_after`), and only into that database: an `ADD FIELD "f" OF "t"` names `t` of the file's own database. The files of two databases never merge, so a table that two databases declare is two tables, and `SCHEMA0010` compares the files of one database only.
- **A database with no file** (`audit` above) is connected and its content is not known. A qualified name of it is not known (no finding). An unqualified exact name that the known databases hold once is resolved there, as today: code that compiles cannot make it ambiguous. An unqualified abbreviation that the known databases resolve is resolved too, but is marked not certain (a gap of the usage index), because an exact name in the unknown database would win over it (MN07). `database-ambiguous-table` never says that a name is unique because of a database with no file: it only reports names that two known databases hold.
- **`UPDATE DATABASE` and `ADD DATABASE`** lines name a database and change nothing, as today. Their name is not checked against the file's database: a dump writes `"?"` there.
- **`[workspace.schema].delta`** takes a path, as today, or a list of paths with at most one for each database. A rename of a table or field appends its `RENAME` to the delta of the object's database, and edits the `ADD` directives in place for a database with no delta. In single mode a list with one path is that path; a list with two or more gives the warning `SCHEMA0042` and the project has no delta (a rename edits the `ADD` directives, what-if refuses as it does with no delta), because a choice among them could be wrong. Two deltas of one database in multi mode are `SCHEMA0042` too, and that database has no delta.
- **`DICTDB`** is the first name of `databases` in multi mode (MA01). A database name is compared with ASCII case ignored everywhere.
- **Aliases.** `[workspace.preprocessor] aliases = { app = "ledger" }` declares the aliases that a session creates before it compiles (MA02, MA03): `app.customer` resolves in `ledger`, `DICTDB` may be one of them, and `LDBNAME("app")` answers `ledger`. Without the key an alias is not known (see "What stays unknown"). This key is question Q3.

`oxabl init` has two sources:

- From `openedge-project.json` it already writes `databases` from `dbConnections[i].name`, in the order of the array, which is the connection order. It now also reads `dbConnections[i].schemaFile` and `dbConnections[i].aliases`, which it reports as skipped today. When two or more connections have a schema file, it writes a `[workspace.schema.database]` entry for each schema file whose stem is not its connection's name, and (with Q3) `aliases` from `dbConnections[i].aliases`. With one schema file or none it writes neither, so the output of `init` for a one-database project does not change.
- From a folder of dumps, it writes `files` as today. When it finds two or more dumps it writes `databases` as a comment with the stems in sorted order (`# databases = ["ledger", "stock"]  # in connection order`), because a folder does not give the connection order and a wrong first name changes `DICTDB`. The person turns on multi mode by removing the `#`.

## The model

### `oxabl_schema`

The `Schema` type keeps one arena for the tables of all databases, so a `TableId` stays one key for one table in the whole workspace, and every holder of a `TableId` (symbols, usage rows, effects, relations) keeps its type.

- `Schema::databases()` lists the databases in connection order: `Database { name: Option<OxablAtom>, display_name, files: Vec<FileId>, has_files }`. Single mode has exactly one database with no name; multi mode has two or more, each with a name. The loader asserts both, and the codec asserts them after it reads an entry back.
- `DatabaseId(u8)` is the position in that list. At most 64 databases are allowed (`DATABASES_MAX`); the configuration refuses more (`SCHEMA0043`). `Table::database` and `Sequence::database` name the owner. Every table of single mode is in database 0, so single mode stores nothing new that changes an answer.
- A metaschema table (`_file`) exists in every database. Its `TableId` keeps the built-in bit and gains the database in bits 24 to 29, so `dba._file` and `dbb._file` are two ids that resolve to one shared definition through `get_by_id`. The built-in index fits in 24 bits (the catalog has fewer than 100 tables; a `const` assertion holds it). In single mode the database bits are 0 and the ids are those of today. A `.df` cannot declare a user table with a metaschema name (MN16); an unqualified metaschema name is always the metaschema table of `DICTDB`, or of the database that a binding names (MB13).
- Sequences gain `SequenceId`, the position in one arena for all databases, as tables have. `qualified_sequence_name(id)`, `sequence_source(id)` and the usage and impact keys of a sequence use it.
- The name maps:
  - one global map from a folded table name to its tables, `SmallVec<[TableId; 2]>` in connection order, and one global prefix index sorted by name and then by database. `lookup_table(name, Any)` costs one probe and one binary search, whatever the number of databases;
  - for each database, its own sorted slice of that index (`by_name` sorted by database and then by name), for `In(db)`;
  - a small folded map from a database name, `DICTDB` and each alias to its `DatabaseId`, for `database_named`.
  
  T1 adds a bench in `crates/oxabl_schema/benches` (`docs/agents/benchmarks.md`) of `lookup_table(Any)` with 2 and 64 databases against the single-mode lookup of today.
- Each `Table` stores its qualified display name (`ledger.customer` in multi mode, its display name in single mode) at load, so `qualified_name(id) -> &str` borrows and the per-symbol, per-effect and per-row callers allocate nothing.
- The lookups:
  - `lookup_table(name, scope) -> TableLookup` with `scope` = `Any` or `In(DatabaseId)` and `TableLookup` = `One(TableId)`, `Ambiguous(SmallVec<[TableId; 2]>)` or `None`. With `Any`: an exact name in one database wins over abbreviations anywhere (MN07); an exact name in two databases is `Ambiguous` (MN01); with no exact name, an abbreviation of one table of all the databases is `One` (MN06) and of two or more is `Ambiguous` (MN05). A metaschema name with `Any` is the table of `DICTDB` (MB13). With `In(db)`: the rules of today inside that database.
  - `lookup_sequence(name, scope) -> SequenceLookup`, the same shape with `SequenceId`: two databases with the sequence is `Ambiguous` (MS01).
  - `lookup_runtime_table(name) -> TableLookup` for a name built at run time (MD01): exact names only, a qualified name in its database, an unqualified name in the first database of `databases` that holds it. A database with no file before that one makes the answer `None` (not known).
  - `database_named(name) -> Option<DatabaseId>`: a logical name, `DICTDB`, or a declared alias.
  - `qualified_name(id) -> &str` and `qualified_sequence_name(id) -> &str`: the display name in single mode, `db.name` in multi mode. Every output that names a table or a sequence uses them, so single mode prints what it prints today.
  - `is_multi()`.
- The old lookups (`get`, `table`, `table_id`, `resolve_table`, `resolve_table_with_metaschema`, `may_name_table`, `get_sequence`, `sequence`) keep their meaning in single mode. In multi mode a consumer that still calls one can give a wrong answer, because some callers read `None` as "no such table" (an existence test). The gate of "The mode" keeps multi mode out of reach until T11. T1 converts the existence tests at once, so no gate is needed for them:
  - `oxabl_pipeline/src/rename.rs` `schema_clash` and `rename/schema.rs` `is_schema_name`: a name that `lookup_table(Any)` gives as `One` or `Ambiguous` is a schema name;
  - `oxabl_semantic/src/resolve.rs`, the two `table_id(&first).is_some()` tests of a qualified field: an ambiguous first part is a table part, so `acct.k` never falls through to a receiver;
  - `oxabl_scope/src/resolve.rs` `may_name_table`: `true` for an ambiguous name;
  - `oxabl_pipeline/src/schema_valexp.rs`: as the rename tests.
  
  T11 removes the old lookups and adds them to clippy's `disallowed_methods`.
- `SchemaLoader::load_databases(&[DatabaseFiles], fs)` loads each database from an empty schema with the code of `load_files` and joins them into one arena. A `FileId` is the position of the file in the global `files` list, plus one, as today: `DatabaseFiles` carries each file's global `FileId`, the per-database ingest uses it instead of numbering from 1, and the join keeps `source_files` in global order without renumbering. `has_sources`, `table_source`, `sequence_source`, diagnostics, `.df` lenses and go to definition keep mapping a `FileId` to one path. The loader's diagnostics (`SCHEMA0010` to `SCHEMA0031`) are those of each database and name the file by that id. `load_files` stays the single-mode entry and gives the same schema and diagnostics as today.
- The schema cache key covers the layout. `SchemaCache::key` takes the sources and a `SchemaLayoutKey`: the ordered list of database names, whether each has files, the database of each file and the aliases. `Schema::has_layout(&SchemaLayoutKey)` checks a cached entry the same way. A reordered `databases` list, a new database with no file, a changed alias or a file moved to another database is a miss. In single mode the key is the one of today, so a warm single-mode cache stays warm until `VERSION 3` replaces it once.
- `oxabl_schema::diff` compares two schemas of one database, as today. `diff_databases(old, new)` pairs the databases by name and gives one `SchemaDiff` for each, plus the databases that one side does not have (each table of such a database is added or removed). In single mode it is one `diff` with no database name.

### The binding of a default buffer

The rule of MB01 to MB24 is one pure state machine, `oxabl_schema::Bindings`, with no AST. `oxabl_semantic` and `oxabl_scope` both drive it, so the two crates cannot read one name in two ways:

- `enter_unit(kind)` and `leave_unit()`, with `kind` = main block, procedure, function, method, property accessor, constructor, destructor or trigger block (a user-interface trigger or a database-event trigger);
- `enter_block(kind)` and `leave_block()`, with `kind` = `FOR`, `REPEAT`, `DO FOR`, `DO PRESELECT` or plain;
- `open(TableId, at_block)` for a statement of MB04 or MB19 that names a table, qualified or not, and for the table of a database-event trigger at the start of its block (MB23);
- `taint(TableId)` for a statement of MP05: a statement that names a qualified table of a name that two databases hold and is in neither MB04, MB05 nor MB19. T1's `bindings.rs` holds the table of statement kinds (opens, does not open, not known), and the drivers take each statement's kind from it, so a statement the table does not list is `taint`, never "does not open";
- `lookup(name, schema) -> Binding` = `None` (no buffer of that name is bound: the caller goes on to the schema), `Bound(TableId)`, `Two(TableId, TableId)` (MB03, MB10: a finding) or `Unknown` (a step left open or a `taint` said so). `None` and `Unknown` are two variants because only `None` lets the schema report 425.

The state, for each open unit, is a map from a folded table name to a stack of its buffers. `lookup` answers in this order:

1. The written name is a bound name: its buffers decide (`Bound`, `Two` or `Unknown`).
2. The written name is an exact table name of the schema, in any database: `None`. The exact schema name wins over a binding that it abbreviates (MB16, MN07). A test of `bindings.rs` and a step of T10 hold this.
3. The written name abbreviates one bound name: that name's buffers decide (MB15). It abbreviates two or more bound names of different tables: `Unknown`.
4. Otherwise `None`.

The names are matched by prefix with the folding of `Schema::prefix_matches`, so `acc` after `dba.acct` is `Bound`, not `Ambiguous`.

In a unit other than the main block, a buffer lasts to the end of the unit, whatever block opened it (MB07, MB21). In the main block, a buffer that a `FOR`, `REPEAT`, `DO FOR` or `DO PRESELECT` block opens, or a statement inside one, ends with that block (MB06, MB20); a buffer of a plain `DO` block lasts (MB06). A block that opens a name that is already bound pushes onto that name's stack, and leaving it pops only its own entry, so the outer binding stays (MB18). A main-block block that ended a binding, followed by a qualified reference to the same table in the main block, makes the name `Unknown` (MP06). A unit other than the main block starts empty (MB08, MB22, MB24): a trigger sees no default buffer of the main block, and a member of a class sees none of the class-level definitions or of another member. Each buffer that a procedure, function or trigger opens is added to the main block's map from that point on (MB09). A database-event trigger binds its table inside its own block only (MB23, MB05). A `taint` makes the name `Unknown` until the end of the binding's scope that the same rules give.

The state is bounded by its own constant, `BINDINGS_MAX` (the names bound in one unit, and the depth of each stack), with an assertion; past it, every later `lookup` in the file is `Unknown`. `oxabl_scope`'s `MAX_REFERENCES` does not bound it, because `oxabl_semantic` drives it too.

A buffer that a `DEFINE BUFFER acct FOR ...` names is not a binding: it is a buffer of its own, and the record phrases find it before the schema and before a default buffer, as they do today (MN11, MB17). `DEFINE TEMP-TABLE ... LIKE` skips it (MB12); the `LIKE` of a field (`DEFINE VARIABLE v LIKE acct.ka`) does not (MB12).

## Name resolution

The order for a table name in a record position (`FIND`, `FOR`, `CREATE`, `DEFINE BUFFER ... FOR`, `DEFINE QUERY ... FOR`, `CAN-FIND`, `LIKE`, a field qualifier):

1. **A qualified name** `q.t`: `q` is a database by `database_named` (a logical name, `DICTDB`, or a declared alias). Then `t` is looked up `In(q)`, with abbreviations (MN06). A `q` that is no database is not known (see below). A qualifier that names a database is a database first, also where a table or buffer of that name has a field `t` (MN15). A three-part field `q.t.f` follows the same rule for `q.t`.
2. **A buffer or temp-table** of the name in scope, as today (MN11), also a buffer that an enclosing unit defines (MB14). It wins over a default buffer of the same name (MB17). `DEFINE TEMP-TABLE ... LIKE` skips a `DEFINE BUFFER` name (MB12).
3. **A default buffer** that `Bindings::lookup` gives (MB01 to MB24). `None` goes on to step 4.
4. **The schema**, `lookup_table(name, Any)`.

| Written | Resolution | Findings |
|---|---|---|
| a name in one database | that table | none, as today |
| a name in two databases, no binding | `Ambiguous` | `database-ambiguous-table` (425) |
| an abbreviation of tables of two databases, no binding | `Ambiguous` | `database-ambiguous-table` (425) |
| an abbreviation of a bound name (MB15) | the bound table | none |
| an exact name of one database that abbreviates a bound name of another (MB16) | the exact table | none |
| a name that two default buffers bind | `Ambiguous` | `database-ambiguous-table` (425) |
| a name in no database | none | `LINT0003` or `LINT0001`, as today |
| `dba.t` with `t` in `dba` | that table | none |
| `dba.t` with no `t` in `dba` but in another database (MN14) | none | `LINT0003` (the compiler gives 725) |
| `q.t` with `q` a database and also a table with a field `t` (MN15) | the table `t` of `q` | as for `dba.t` |
| `q.t` with `q` no database, alias or `DICTDB` | not known | none |
| `q.t` with `q` a listed database with no file | not known | none |
| `_file` | the table of `DICTDB`, or of the database a binding names | none |
| `NEXT-VALUE(s)` with `s` in two databases | `Ambiguous` | `database-ambiguous-table` (3589) |
| `NEXT-VALUE(s, db)` | the sequence of `db` | `LINT0003` when `db` does not have it (3587) |
| a string table name (`CREATE BUFFER h FOR TABLE "t"`, `BUFFER-FIELD` of it) | `lookup_runtime_table` (MD01) | none |

A field of an ambiguous record (`acct.k` after MN01) gets no finding: the compiler stops at the table, and oxabl reports the table once. An unqualified field (`DISPLAY k.`) is resolved against the buffers in scope, which now carry their database (MN03); two buffers named `acct` of two databases that both have `k` are the ambiguity that `oxabl_scope` already reports as unknown.

A name built at run time (MD01) takes no abbreviation and no binding; `lookup_runtime_table` resolves a literal. A literal in `QUERY-PREPARE` names the buffers of its query (MD02), which the code of today already reads as buffer names. A dynamic name that is not a literal stays a gap, as today.

Each crate applies this order:

- **`oxabl_semantic`** resolves every table name with it. `strip_db_qualifier` is used in single mode only. A reference carries a `TableResolution` (`One`, `Ambiguous` with the candidates, `NotKnown` with a reason and the written table part), and a default-buffer symbol is minted for each `TableId`, so `dba.acct` and `dbb.acct` are two symbols named `acct`. Its `ScopeTree` keys the buffers of a scope by `(DatabaseId, folded name)` for default buffers, and by name for a named buffer or temp-table, so two default-buffer symbols named `acct` never shadow each other. The sequence functions read the database argument (`sequence.rs` already parses it).
- **`oxabl_scope`** drives `Bindings` over its units and blocks, which match those of MB06 to MB24, and keys default buffers by `TableId`. Its `ByName` maps and the `schema_table` and `abbreviated_table` caches (`resolve.rs`) key by `(DatabaseId, name)` or by the `TableId`, and `opened_with` compares a written `db.t` with the buffer's `TableId`, not with the last segment of its name, so `dba.acct.k` and `dbb.acct.k` in one phrase (MN12) are two buffers. `Table::Database(String)` becomes `Table::Database { name: String, database: Option<String>, id: TableId }` (`database` is `None` in single mode). An ambiguous name is `Table::Ambiguous { name, candidates }`, never `Table::Unknown`, and the effects map it to the usage gap `ambiguous-table` (below). The units are those of `oxabl_flow`, so a trigger block is a unit (MB08, MB22).
- **`oxabl_effects`** and **`oxabl_nulls`** take the table of a buffer from `oxabl_scope` and name it with `qualified_name`. `TableNameUse` gains `database` and the `TableId` resolved under the same schema revision; `oxabl_effects::fields` (`table_name_use`, `schema_spelling`) reads the table from the resolution and never re-resolves the written text with `written_name`. The `LIKE` and index-choice lookups (`oxabl_effects/src/lib.rs`, `s.table(last(name))`) take the `TableId` from scope too. `oxabl_nulls/src/fields.rs` (NL004) does the same.
- **`oxabl_index`** names the target of a `SchemaTable` and a `SchemaSequence` edge with `qualified_name` and `qualified_sequence_name`, so the key is `customer` in single mode and `ledger.customer` in multi mode. An ambiguous name gives an edge to each candidate, so a change of either table reaches the file. A `NotKnown` name with a written table part `t` (an unknown qualifier, a run-time alias, a database with no file) gives an edge to every table that `t` names or abbreviates in every database, as an ambiguous name does: `oxabl/impact`, what-if and `db check` find their roots through these edges, and a file that compiles against `dbb.acct` through `CREATE ALIAS xx FOR DATABASE dbb` (MA02) must not read as unaffected.
- **Completion** offers the databases from `Schema::databases()` in multi mode (it reads file stems today, and keeps doing so in single mode, so its output does not change there). A table name that two databases hold is two items, each with the detail `Database table, <db>` and the insert text `<db>.<table>`, because the plain name does not compile; where `Bindings` binds the name at the cursor, the item of the bound table inserts the plain name. After `db.` the tables of `db` come, as today.
- **Hover** of a table names its database in multi mode (`Database table, ledger`); an ambiguous name shows each candidate and the line `ambiguous: compile error 425`.
- **Go to definition** of a qualified or bound name goes to the declaration in that database's files; of an ambiguous name to every candidate.
- **References** search by `TableId`, so a use of `dbb.acct` is never a use of `dba.acct`. An ambiguous use is a place of each candidate, marked as not certain, and is a gap of the usage index for both (see the usage-index row).
- **Rename** of a table or field edits the files of its database and the uses that resolve to it. It refuses when a use of the object is ambiguous, when the new name is a table of another database and a use of the object or of that table is unqualified and unbound (it would become 425), and when the new name abbreviates or is abbreviated by a name of another database that an unqualified, unbound use writes (the conflicts of the usage index, which now look across databases).
- **Semantic tokens** give the qualifier of `db.t` the `namespace` token when it names a known database, in multi mode only.
- **The rules that read tables by name** take the `TableId` from the resolution: ST001 `abbreviated-schema-name` puts its fix span on the table part of `dba.acc` and inserts the full name of that database's table; IG001 to IG003 (`integrity_support.rs`) match `ON CREATE OF t` and the trigger table by `TableId`; DB005, DB006 and the other effect rules read `qualified_name`; DF006, DF007, DF011 and `schema_valexp.rs` read a `VALEXP`, which compiles at run time with every database connected, so its unqualified names follow MN01 and an ambiguous one is not checked.

### What stays unknown

- An alias that `CREATE ALIAS` makes at run time (MA02) and that `aliases` does not declare. `q.t` with an unknown `q` resolves to nothing and gives no finding. It is a gap of the usage index for every table that `t` names or abbreviates, and it has a dependency edge to each (see `oxabl_index` above).
- The content of a database that `databases` lists and no file describes; an abbreviation that might be decided by it is not certain.
- The steps left (MP05, MP06).
- `DICTDB` when a program runs `CREATE ALIAS dictdb` (MA03) and `aliases` does not say so: oxabl takes the first database.
- A name in code that the preprocessor builds (`{&db}.customer`), as today: the expanded text is read.
- A table name built at run time from something other than a literal, as today.

## `database-ambiguous-table` (#806)

`LINT0009`, `database-ambiguous-table`, group `default`. It reports what the compiler refuses: an unqualified table name or abbreviation that two databases of the project hold and that no default buffer decides (425: MN01, MN05, MN08 to MN10, MB24), a name that two default buffers bind (425: MB03, MB10, MB20, MB22), and an unqualified sequence that two databases hold (3589: MS01). The finding sits on the name and lists the databases in connection order, as the compiler's message does. A table finding has one fix for each database, `Write ledger.customer`, which qualifies the name. A sequence finding has one fix for each database, `Write NEXT-VALUE(seq, ledger)` (or `CURRENT-VALUE`), which adds the database argument. `--fix` applies none, because the choice is the person's.

- It runs only in multi mode, so a one-database project never sees it.
- It is silent when `Bindings` says `Unknown` (a step left open or a `taint`), when the file has an include that did not expand before the name, and when only one known database has the name (a database with no file never makes a name ambiguous).
- An ambiguous name gives only this finding. `LINT0001` and `LINT0003` stay silent on it and on the fields of its record, as the compiler gives 425 and stops.
- The binding rules encode compile rules that only the opt-in test T10 checks against a real compiler. So T5 ships the rule with `Stability::Preview` and severity `warn`. T11 makes it stable with severity `error`, in a pull request that records a green T10 run on a real AVM. A project that already lists two databases whose stems match its files changes mode when the gate goes (T11): the milestone's pull request is a breaking change (`feat!`), and `docs/overview.md` says so.
- The rule is in `crates/oxabl/skill/references/rules.md` (checked by `skill_rules`), with help text that names error 425 and 3589.

## Every place that keys by table name

Each row names what changes in multi mode and the contract or format that changes. Single mode keeps every row as it is today.

| Place | Today | Change | Contract or format |
|---|---|---|---|
| `oxabl_schema::Schema`, loader | one name space | databases, `DatabaseId`, `SequenceId`, `TableLookup`, `load_databases` with global `FileId`s, `qualified_name`, `lookup_runtime_table`, `diff_databases`, `Bindings` (above) | new public API; old lookups removed in the last task |
| Schema cache (`schema/codec.rs`, `crates/oxabl/src/schema_cache.rs`) | `VERSION = 2`, a key from the paths and texts | the entry holds the database list and the database of each table and sequence; the key and `has_layout` cover the ordered database names, which have files, the database of each file and the aliases | `VERSION = 3`; an old entry is a miss and is replaced |
| `oxabl_workspace::SchemaConfig`, `PreprocessorConfig` | `files`, `delta` (one path), `databases` | `[workspace.schema.database]`, `delta` as a path or a list, `aliases` | the JSON Schema of `oxabl.toml` gains the keys: regenerate `clients/vscode/schemas/oxabl.schema.json` with `cargo run -p oxabl -- schema`, or the `schema-drift` CI job fails |
| `oxabl_pipeline::config` | `logical_database_names` from stems for the preprocessor | `SchemaLayout { Single(files) or Multi(Vec<DatabaseFiles>) }`, the gate `OXABL_TEST_MULTI_DATABASE` until T11, the warnings `SCHEMA0040` to `SCHEMA0043`; the preprocessor's inferred names stay as today | new config warnings |
| The earlier fold of a `.df` (`schema_lint.rs` `earlier_fold`, `schema_view.rs` `schema_view_until` and `schema_view_table`) | every earlier file of `files` | one helper in `oxabl_pipeline`, `earlier_files_of(file, layout)`: the earlier files of the file's own database. Both callers use it; the earlier-fold cache is keyed by database | none |
| `oxabl_build` analysis identity (`refresh/identity.rs`) | the schema files | the layout too (a map change re-analyses) | none; `STORE_FORMAT` stays 8: the store keeps no schema edge (`refresh/convert.rs` drops them) |
| `oxabl_semantic` | `strip_db_qualifier`, one default buffer for each `TableId` | the order above, `TableResolution` on a reference, `ScopeTree` buffers by database | public `Reference` type gains the resolution |
| `oxabl_scope` | `Table::Database(String)` | `Table::Database { name, database, id }`, `Table::Ambiguous`, `Bindings`, caches by `(DatabaseId, name)` | public enum variant change |
| `oxabl_effects`, `oxabl explain`, `oxabl effects` | table display name; `TableNameUse::table: String` | `qualified_name` in text and JSON; `TableNameUse` gains `database` and the `TableId`; no re-resolution of written text | output in multi mode only |
| `oxabl_nulls` (NL004) | a table by name | the `TableId` from scope | none |
| `oxabl_index` edges | `SchemaTable(customer)` | `SchemaTable(ledger.customer)` in multi mode, one edge for each candidate of an ambiguous name, and of a `NotKnown` name with a table part | none (the key is a string) |
| `oxabl/impact` `Subject::Table`, `Subject::Sequence` | `{ name }` | `{ name, database? }`; an unqualified name that two databases hold is `Unavailable` with the qualified names | contract 12 |
| Usage index (`oxabl_pipeline::usage`) | rows keyed by `TableId`; the builder re-resolves table names (`build.rs` `table_id`, `named_table`) | the builder takes the `TableId` that the effects carry and never resolves a name again; `TableNameRow` and the record rows gain `how: Qualified, Bound or Unqualified`; a new gap kind `ambiguous-table` holds the candidate `TableId`s, and `tableUsage` of each candidate reports it; the gap of a `NotKnown` name lists every candidate; `abbreviation_conflicts` gain the cross-database rules below; a request name may be `db.table` | a new gap kind on the wire (contract 12); `STORE_FORMAT` unchanged (the index is in memory) |
| `oxabl/tableUsage`, `fieldUsage`, `indexUsage` | `table` by name | `table` may be `db.table`; an ambiguous name is an error with the candidates; the answer's `table` is `qualified_name` | contract 12 |
| Relations, `oxabl-relations.toml` | `from`, `to` by table name | `db.table` in multi mode; an unqualified name that two databases hold is a warning and the entry is ignored; a relation may join tables of two databases (code can join them) | file format: qualified names accepted |
| DF rules (`oxabl_lint::df`) | "one database" = the files read so far | the earlier schema of a `.df` document is that of its own database (the helper above, `schema_document.rs`, `schema_database`): DF010, DF012 and DF009 see one database; DF011 names a table of any database | none |
| `SchemaUses`, `SchemaObject`, DF013 | `table: &str` | `SchemaObject` and `breaking_uses` carry the database (`Option<&str>`) | public type change in `oxabl_lint` |
| `.df` references and lenses | the file's declaration by table name | the document's database comes from the layout; the search key is the `TableId` of that database | none |
| What-if (`oxabl/whatIf`, `schema_impact.rs`) | `delta` read after every file; `changed_names` by name | `WhatIfRequest { delta_database? }`: the database of the delta, required in multi mode (`-32602` without it); `changed_names` keyed by the qualified folded name (`qualified_name` of the current or the proposed schema), the key that the edges and `Subject` use, because a `TableId` of the proposed schema is not one of the current schema | contract 12 |
| `oxabl db check` | one base, one name space | the base layout comes from the `oxabl.toml` at the revision; `diff_databases`; uses and conflicts by `TableId`; a database on one side only adds or removes all its objects; `object` in the JSON is `qualified_name`. When the base and the head are in different modes (the pull request that turns on multi mode, or a base with no `oxabl.toml`), the head layout is applied to the base files with the head's rules, and the report says so in a `note:`; a base file that does not map under the head layout is a refusal with exit 2 and a message | output in multi mode only |
| `oxabl db diff <a> <b>` | two merged schemas | unchanged by default (it reads no `oxabl.toml`); a new flag `--databases` pairs the `.df` files of two folders by stem, one database each, and prints a section for each | new flag |
| `oxabl build --schema-drift` | two unions; exit 2 for an object in two databases | multi mode compares each dump of `ldb` with the files of `ldb`, and the exit 2 for an object in two databases is gone; a database with files that the worker does not connect is exit 2; a connected database with no file is a `note:` | output in multi mode only |
| `oxabl build --check-delta` | one scratch database; exit 2 for more than one database | multi mode makes one scratch database for each database with files, loads each with its files and the delta into its database (`--database <ldb>` when the delta's database does not follow from the layout), and compiles against all of them | worker protocol `HELLO 2` (below) |
| `[build.scratch]` | `{db}` | `create` runs once for each database with `{db}` = `<state>/scratch/<id>/<ldb>` and `{ldb}`; `command` names each database with `{db:<ldb>}` | config keys unchanged, new placeholders |
| Worker protocol, fake AVM | `SCRATCH <id> <path>`; a scratch worker connects one database | `SCRATCH <id> <ldb> <path>...` with a pair for each database; the worker checks `NUM-DBS` and each `LDBNAME(i)` and `PDBNAME(i)` against the pairs | `HELLO` version 2 |
| MCP and language model tools | `table` by name | `effects`, `table_usage`, `field_usage`, `index_usage`: `table` may be `db.table` (description only); `what_if`: `deltaDatabase`; `schema_diff`: `databases` (boolean, as `--databases`) | the tool schemas and `clients/vscode/package.json` (`vscode_lm_tools` checks them) |
| Schema browser (`oxabl/schemaTree`, `oxabl/schemaTable`, `oxabl_daemon/src/schema_tree.rs`, VS Code) | one database for each file; usage pages ask by plain table name | `SchemaTreeDatabase` gains `database: Option<String>`, the logical name; `oxabl/schemaTable` reads the table through the per-database fold and answers `database` as the logical name; the extension groups the files of one database under it in multi mode and sends `db.table` to `tableUsage`, `fieldUsage` and `indexUsage` | contract 12 |
| Completion, hover, definition, references, rename, semantic tokens | one name space | above | none beyond contract 12 |
| Lint rules that read tables by name (ST001, IG001 to IG003, DB005, DB006, DF006, DF007, DF011, NL004), `schema_hover.rs`, inlay hints | by name | by `TableId` or `qualified_name` (above) | none |
| `oxabl_wasm` | `load_schema_from_fs` | single mode always: it has no `databases`, so it never gets `SCHEMA0040` and its `table_count` is that of today | none |
| `oxabl init` | `files`; `databases` from `dbConnections` | the commented `databases` line from dumps; `[workspace.schema.database]` and `aliases` from `dbConnections` with two or more schema files | output of `init` with two or more dumps or schema files |
| Preprocessor `LDBNAME`, `DBTYPE`, `CONNECTED` | `databases` | `aliases` answers too (Q3) | none |
| Compile key and schema images | one image for each connected database | none: already one for each database | none |

The daemon contract goes from 11 to 12 once, in task T6a, for every row that names it, the new gap kind included.

### Cross-database conflicts of the usage index

`conflicts.rs` assumes that a use written in full never conflicts. In multi mode two rules are added, and both read the new `how` of a row; a qualified or bound use is never affected:

- **A new exact name in another database.** Adding a table `acct` to `dbb` when `dba` has `acct` makes every unqualified, unbound use of `dba.acct` 425 (`Ambiguous`).
- **A new exact name equal to a written abbreviation.** Adding `ite` to `dbb` makes every unqualified, unbound `ite` that resolved to `dba.item` resolve to `dbb.ite` (MN07), with no compiler error (`Rebinds`).

Rename, what-if and `db check` report both. `usage_index.rs` has a case for each, with a qualified and a bound use as controls.

## One database: the same output

A one-database project is in single mode by the table of "The mode". Single mode runs the code of today: `load_files`, `strip_db_qualifier`, the stem-based database list of completion, the union of `--schema-drift` and the refusals of `--check-delta`. The new code is reached only through `SchemaLayout::Multi`.

A test shows it. Task T0 adds `crates/oxabl/tests/cli_tests/one_database_parity.rs` and `lsp_tests/one_database_parity_lsp.rs` with golden outputs that the binary of master (`0feab92b`) wrote, before any change of this milestone, over a fixture workspace `tests/fixtures/one-database/` in four configurations:

1. `base.df` and `changes.df`, no `databases`: two stems, one database.
2. `databases = ["ledger"]` and `ledger.df`.
3. `databases = ["ledger", "audit"]` and `ledger.df` only: two names, the files of one.
4. `databases = ["ledger", "audit"]` and `base.df` and `changes.df`: two names, and no file stem names either (the shape that `oxabl init` writes from an `openedge-project.json`).

The code uses qualified names (`ledger.customer`, `dictdb._file`, an unknown qualifier `other.customer` that single mode drops today), abbreviations, a sequence with and without its database, and a delta. The outputs: `oxabl check --json` (with a cold and then a warm schema cache, so a `VERSION 3` single-mode entry is shown to give the same answer), `oxabl effects` (JSON, `--index-report`, `--relations`), `oxabl explain`, `oxabl db diff`, `oxabl db check --against HEAD` in a git repository the test makes, `oxabl rename --check`, `oxabl build --schema-drift` and `oxabl build --check-delta` with the fake AVM (so `HELLO 2` keeps the single-mode output), and through `oxabl lsp` hover, definition, references, completion, semantic tokens, the lenses of a `.df` document, `oxabl/schemaTree`, `oxabl/schemaTable`, `oxabl/impact`, `oxabl/whatIf` and the `table_usage` tool. A request that contract 12 changes is sent in its single-mode form, which contract 11 also accepts. Each output is compared byte for byte after the test's temporary root is replaced by a fixed name. The JSON Schema of `oxabl.toml` gains keys by design and is not compared.

The test is green before the milestone and must stay green. It is shown to catch a regression once: with the mode decision changed to read every stem as a database, configurations 1 and 4 fail (their `UPDATE` directives no longer apply); the pull request names that run. A later pull request that changes an output for a reason outside this milestone (a new hover line, say) regenerates the goldens with `OXABL_PARITY_BLESS=1 cargo test -p oxabl --test cli_tests one_database_parity` (and the same for `lsp_tests`), and its body names the change. The goldens are never edited by hand.

## Tasks

Each task names its scope, what it needs first and the tests that show it. A test is black-box where it can be, and is seen to fail before the code it checks exists. Tasks in one wave touch different files and run in parallel; a task changes the docs of its area in the same diff.

| Task | Scope | Needs | Tests (red first) |
|---|---|---|---|
| T0 | The parity test and its fixtures (four configurations); goldens from master; `OXABL_PARITY_BLESS` | none | `one_database_parity.rs`, `one_database_parity_lsp.rs` (green on master; the forced-stem run above fails) |
| T1 | `oxabl_schema`: databases, `DatabaseId`, `SequenceId`, built-in ids with a database, the global name map and prefix index, `lookup_table`, `lookup_sequence`, `lookup_runtime_table`, `database_named`, `qualified_name` (stored), `load_databases` with global `FileId`s, `diff_databases`, `Bindings` (prefix match, stacks, `None`, `taint`, the table of statement kinds, `BINDINGS_MAX`), codec `VERSION 3`, the cache key of the layout; the existence-test sites (`rename.rs` `schema_clash`, `rename/schema.rs` `is_schema_name`, the two tests in `oxabl_semantic/src/resolve.rs`, `oxabl_scope` `may_name_table`, `schema_valexp.rs`) | none | `crates/oxabl_schema/tests/databases.rs`: one case for each MN, MS, MA and MD row that is a lookup; a table of `dbb` from the second file names that file, and a `SCHEMA0010` of `dbb` names `dbb`'s file; `bindings.rs`: one event script for each MB row and MP default, `acc` after `dba.acct` (MB15), `item` after `dbb.itemx` (MB16), a re-opened name inside a `FOR` (MB18), a statement of MP05; `cache.rs`: a version 2 entry is a miss, a multi entry round-trips, the same files with a reordered `databases` list are a miss; single mode gives the schema of `load_files` for every fixture; a bench of `lookup_table(Any)`; a rename to a name that two databases hold is refused |
| T2 | Configuration and layout: `oxabl_workspace` keys, `oxabl_pipeline::config` `SchemaLayout` and its gate, `SCHEMA0040` to `SCHEMA0043`, Windows path keys, `aliases` (if Q3), analysis identity, JSON Schema, `oxabl init` (both sources); the helper `earlier_files_of` and its use in `schema_lint.rs` and `schema_view.rs` | T1 | `cli_tests/schema_layout_cli.rs`: each row of "The mode" and each rule of "A file's database" through `oxabl check --json`, with the gate set; a Windows-text unit test of the path keys (`docs/design/windows.md`); `init_cli.rs`: the commented line, and from `openedge-project.json` the database entries and aliases with two schema files and no change with one; a DF rule and the schema tree of a `dbb` delta see `dbb`'s tables only |
| T3 | `oxabl_semantic`: the resolution order, `TableResolution`, default buffers by `TableId`, `ScopeTree` by database, `Bindings` driver, sequences with a database, run-time literals | T1 | `crates/oxabl_semantic/tests/` `multi_database.rs`: each program of MN, MB, MS, MA and MD verbatim, with the resolution the compiler implies |
| T4 | `oxabl_scope`, `oxabl_effects`, `oxabl_nulls`: `Table::Database`, `Table::Ambiguous`, `Bindings` driver, caches by database, qualified output, `TableNameUse` with its `TableId`, the `ambiguous-table` gap kind and the usage builder that takes the `TableId`; and every caller that the variant change breaks: `oxabl_lint/src/hints.rs`, `oxabl_lint/src/rules/{default_lock,find_in_loop,find_not_unique,integrity_support,lock_outlives_transaction,lock_support,scope_widened,unknown_use_index,whole_index_scan}.rs`, `oxabl_pipeline/src/{effects,explain}.rs`, `oxabl_pipeline/src/usage/build.rs`, `crates/oxabl/examples/effects_*.rs` | T1 | scope tests of MB06 to MB24 with two databases; `effects_cli.rs` with a two-database fixture; a parity test that the table of each record name is the same in `oxabl_semantic` and `oxabl_scope` over the MN and MB programs; a two-database fixture whose only use is `dba.acct`, where the usage index counts it for `dba.acct` and not for `dbb.acct`; an ambiguous use gives an `ambiguous-table` gap for each candidate |
| T5 | `LINT0009` (preview, `warn`), the silence of `LINT0001` and `LINT0003` on ambiguous names, the fixes (table and sequence), ST001, IG001 to IG003, `rules.md`, help | T3 | `crates/oxabl_lint/tests/integration/database_ambiguous_table.rs`: a case that fires and one that does not for each 425 and 3589 row, each silent case of the rule, `acc` after `dba.acct` silent; a `cli_tests` case of `oxabl check --json` with the finding and its fixes |
| T6a | `oxabl_daemon_protocol` contract 12 (`Subject`, usage requests, `WhatIfRequest`, `SchemaTreeDatabase`, `oxabl/schemaTable`, the gap kind), `oxabl_index` edge keys (candidates of ambiguous and `NotKnown` names), `oxabl/impact` | T3, T4 | `crates/oxabl_index/tests/deps.rs` (qualified keys, an edge for each candidate, `xx.acct` has edges to `dba.acct` and `dbb.acct`), `oxabl_daemon/tests/integration` impact by qualified name, the ambiguous refusal and a change of `dbb.acct` that reaches a file through `xx.acct` |
| T6b | Usage index name entry points, `how` on the rows, the cross-database conflicts, relations and `oxabl-relations.toml`, `SchemaUses` and DF013, DF006, DF007, DF011 | T3, T4, T6a | `usage_index.rs` (each conflict rule with its controls), `usage_uses.rs`, `relations.rs` with two databases; `df_deltas.rs` with a database; `schema_usage_lsp.rs` with `db.table` |
| T7a | Completion (`completion/joins.rs` included), hover (its usage line and `schema_hover.rs` included), inlay hints, definition, semantic tokens | T3, T6a, T6b | `completion_*_lsp.rs`, the hover and definition LSP tests (`schema_usage_hover_lsp.rs` included) and `semantic_tokens_lsp.rs`, each with a two-database case; a bound name completes plain |
| T7b | References, rename, `.df` references and lenses | T3, T6b | `references` and `schema_rename_lsp.rs`, `schema_rename_cli.rs` (each new refusal with a control that goes through), `df_references_lsp.rs` with two databases |
| T7c | Schema tree, `oxabl/schemaTable`, `oxabl_daemon/src/schema_tree.rs`, and the VS Code schema browser (logical names, `db.table` in the usage requests) | T2, T6a | `schema_lsp.rs` with the logical name; the extension's tree tests; an extension test that a table in two databases opens each usage page |
| T8 | `oxabl db check` (mixed modes included), `oxabl db diff --databases`, what-if and `schema_impact.rs`, the MCP and language model tool schemas, `package.json` | T2, T6a, T6b | `schema_check_cli.rs` (a single-mode base with a multi-mode head gives the `note:`; an unmappable base file is exit 2), `schema_diff_cli.rs`, `what_if_lsp.rs` (an added table of `dbb` reaches the uses of `dbb`'s name only), `mcp_stdio.rs`, `vscode_lm_tools.rs` with two databases |
| T9 | `--schema-drift` by database, `--check-delta` with several scratch databases, `[build.scratch]` placeholders, `SCRATCH` pairs and `HELLO 2`, the worker program, the fake AVM | T2 | `build_tests/schema_drift.rs` (two databases with one table now compare), `check_delta.rs` (two scratch databases, a delta of each), `schema_scratch.rs` (a pair that does not match is refused by the worker) |
| T10 | The opt-in real-compiler test: each program of "What the compiler does" against two scratch databases, compared with oxabl's resolution and `LINT0009`; MP05 and MP06 as pending cases; also `dba.t` with `t` only in another database (MN14) and the `LIKE` of a field through a `DEFINE BUFFER` (MB12) | T5, T9 | `crates/oxabl/tests/build_openedge/schema/multi_database.rs` (`#[ignore]`) |
| T11 | Remove the gate and the old lookups, `disallowed_methods`, `LINT0009` stable and `error` (with the T10 record), `docs/overview.md` (the breaking change), the limits of milestone 4 in `schema-check.md`, `what-if.md`, `schema-diff.md`, `build-tool/config.md`, `rename.md`, `schema-browser.md`, `completion.md` | all | `cargo xtask ci --changed`; the parity test |

The waves, with the files that keep them apart:

1. T0 (`crates/oxabl/tests` fixtures) and T1 (`crates/oxabl_schema`, and the existence-test sites in `oxabl_pipeline/src/rename*`, `oxabl_pipeline/src/schema_valexp.rs`, `oxabl_semantic/src/resolve.rs`, `oxabl_scope/src/resolve.rs`).
2. T2 (`oxabl_workspace`, `oxabl_pipeline/src/{config,schema_lint,schema_view}.rs`, `oxabl_workspace/src/init`), T3 (`oxabl_semantic`), T4 (`oxabl_scope`, `oxabl_effects`, `oxabl_nulls`, the callers it names in `oxabl_lint`, `oxabl_pipeline` and `crates/oxabl/examples`).
3. T5 (`oxabl_lint/src/rules` other than T4's, `rules.md`), T6a (`oxabl_daemon_protocol`, `oxabl_index`, `oxabl_daemon/src/methods.rs`), T9 (`crates/oxabl/src/{schema_drift,check_delta}.rs`, `oxabl_build/src/worker`, `oxabl_fake_avm`).
4. T6b (`oxabl_pipeline/src/{usage,relations}`, `oxabl_lint/src/df`, `oxabl_daemon/src/usage.rs`), T7c (`oxabl_lsp/src/schema.rs`, `oxabl_daemon/src/schema_tree.rs`, `clients/vscode/src/schema*`).
5. T7a (`oxabl_pipeline/src/completion`, `navigate`, `oxabl_lsp` completion, hover and tokens), T7b (`oxabl_daemon/src/{references,rename}`, `oxabl_pipeline/src/rename`, `oxabl_lsp/src/df_lens.rs`), T8 (`crates/oxabl/src/schema_cmd`, `oxabl_pipeline/src/schema_impact.rs`, `oxabl_daemon/src/{what_if,tools}`, `clients/vscode/package.json`), T10.
6. T11.

T5 and T6b both touch `crates/oxabl_lint/src/lib.rs` (the registry and the exports): they are in different waves for that reason. T7a runs after T6b because both would touch `completion/joins.rs` (it reads relations) and the usage line of hover.

### Review chunks

1. Model and configuration: T0, T1, T2. Check the mode table, the single-mode path, the gate and the parity goldens.
2. Resolution: T3, T4, T5. Check each MN, MB, MS, MA and MD row against the tests, and that `oxabl_semantic` and `oxabl_scope` agree.
3. Workspace facts and the daemon: T6a, T6b, T8. Check contract 12, the qualified keys, that an ambiguous or unknown use is a gap and an edge and never a count of 0.
4. The editor: T7a, T7b, T7c. Check each refusal of rename with its control.
5. Build workers: T9, T10. Check that no load reaches a database of the project (both checks of `SCRATCH` with pairs) and the real-compiler run.

## Questions

Q1. **Multi mode needs `databases` with two or more names, and files that map to two or more of them.** A project that lists no databases stays in one name space, whatever its file stems are. The alternative, a database for each stem, breaks every one-database project that keeps a base and a delta in two files. Note that `oxabl init` from an `openedge-project.json` already writes `databases`, so a project with two schema files whose stems are their connection names switches to multi mode when the gate goes (T11); that is why the milestone is a breaking change. Recommendation: as designed.

Q2. **A file that maps to no database turns multi mode off.** The project reads as it does today until the file is named in `[workspace.schema.database]`. The warning `SCHEMA0040` comes only when the files that do map name two or more databases, so a one-database project that lists a second database (as `init` writes it) gets no new warning. The alternatives are to leave the file out (its tables vanish and every use becomes `LINT0003`) or to stop with an error (`oxabl check` gives nothing). Recommendation: as designed.

Q3. **Declared aliases.** `[workspace.preprocessor] aliases = { app = "ledger" }` lets oxabl resolve `app.customer` for code that runs after `CREATE ALIAS`, and answers `LDBNAME("app")`. Without it such a name is a gap and an edge to every candidate, never a finding. It is small (T2, and one entry of the `database_named` map), and `oxabl init` can fill it from `dbConnections[i].aliases`. Aliases are part of the cache key and of the analysis identity. Recommendation: add it in this milestone.
