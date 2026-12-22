# What-if analysis of a proposed schema

`oxabl/whatIf` answers one question: which findings of the code change if the
schema changes this way. A client proposes new texts for configured `.df`
files and a delta. The daemon loads the proposed schema, lists the differences
from the current one, finds the root files that the change can affect, and
analyses each of them twice, under the current schema and under the proposed
one. The answer lists, for each root, the findings that exist on one side only.

The method is in contract 11 (`oxabl_daemon_protocol`). The code is
`oxabl_pipeline::{schema_impact, what_if}` (the logic, with no session),
`oxabl_daemon::what_if` (the method) and `oxabl_lsp::what_if` (the language
server request).

## The request

```text
WhatIfRequest { files: [ProposedFile { path, text }], delta?: text, deltaDatabases?: [name], limit?: u32 }
```

- `files` replace the configured schema files of the same paths. A path that
  `[workspace.schema]` does not name is `-32602`. Files that are not named stay
  as they are on disk (or in an open buffer).
- `delta` is the text of a `.df` of changes (`ADD`, `UPDATE`, `DROP`,
  `RENAME`), read after every configured file.
- `deltaDatabases` are the databases that `delta` changes, with two or more
  databases (`docs/design/multi-database.md`). The text of `delta` does not say
  its database, so a `delta` without them is `-32602`, and so is a name that the
  project does not have. A new text in `files` needs none: its path says its
  databases. With one database the field is not read.
- The texts are at most 64 MiB together (`-32602` beyond).
- `limit` is the most roots to analyse: 500, at most 5000.

Only texts are taken. A wire form of the edit engine's edits can come when a
client needs one.

## The answer

`Sourced<WhatIfResponse>`, with the `SchemaIdentity` of the **current** schema,
the `Freshness` and the `Provenance` of the stored workspace pass.

| Field | Meaning |
|---|---|
| `proposed` | the number of tables and sequences of the proposed schema. A proposal that does not load has no answer: it is `Unavailable` with the load errors in its reason |
| `changes` | the differences, at most 1000 (`changesTruncated`): removed objects first, then renamed, changed and added ones, so a cut drops the added ones |
| `files` | one entry for each analysed root: `added`, `removed`, `failed` |
| `unanalysed` | files the pass could not read in full: they can use a changed name |
| `dynamic` | the gaps of the usage rows that can hide a use of a changed table, the files that call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` when a sequence changes, and each program that reads a field whose data type changes (the reason names the field: `the data type changes; oxabl does not type every expression`) |
| `notAnalysed` | roots over `limit`: no analysis covers them |
| `affected`, `analysed` | the roots the change affects, and the ones in `files` |

A proposed schema that does not load (a load diagnostic of severity error, or a
directive that the loader does not apply, such as the drop of a field that an
index uses, which would leave the schema as it was) is
`Unavailable("the proposed schema does not load: …")`. A schema that does not
load cannot say what breaks. With no schema configured the answer is
`Unavailable("no schema is loaded")`.

A finding is a code, a severity, a message and a span. A finding in an include
file has the include's `path` and its span in that file. The language server
writes each file as `uri`, each span as `range` in the position encoding of the
session, each place as `location` and each root as `rootUri`.

## Two or more databases

The proposed schema loads database by database, with the `delta` text as the
last file of each database of `deltaDatabases`. The diff is per database
(`diff_databases`), never a diff of two joined schemas, which would pair the
tables of different databases by name. The names of `changes`, and the names
that reach the roots, are `database.name`. A removed or renamed table or
sequence is probed in the usage index as a new one is, because a removal can
free a use for another object or make it ambiguous. With no usage index the
lookup keys of the graph find the uses of an added or removed name.

## The affected roots

`schema_impact::changed_names` reads the diff (`oxabl_schema::diff`, with no
rename hints: a rename is a removed and an added name) and lists the names of
the current schema that the change touches:

- a table is **changed** when it is changed, removed, renamed (under its old
  name), or holds a field or an index that is added, removed, renamed or
  changed. A new field can add a finding to a file that never names it (a
  `CREATE` that now misses a mandatory field), so every dependent of the table
  is analysed;
- a sequence is changed when it is changed, removed or renamed;
- an added or renamed table, and an added or renamed field, are **new names**.

`schema_impact::affected` takes the roots from the dependency graph of the
stored pass. Each subject below gives its dependents and the files that depend
on those, through an include, a `RUN` or a class (`ReverseGraph::rebuild_set_of`,
the set that `oxabl/impact` answers as `rebuildSet`), all in one walk:

- each changed table;
- each changed sequence: the files that read it by name (`SchemaSequence`
  edges), and the files that call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`
  with a computed name, whose operand can be read at run time
  (`Subject::any_sequence`; only these two functions make that edge, and a call
  with a literal name does not: a plain `NEXT-VALUE` of another sequence does
  not either);
- for the new names, the uses that they make ambiguous or rebind: the files of
  the `abbreviation_conflicts` of the usage index (the daemon always has it),
  and, with no index, each table whose name starts with the first character of
  a new table name. A use is also a name that reads and writes no record, such
  as a data source or `LIKE` (`docs/design/schema-usage.md`).

`by_name` counts the direct dependents of each changed name, not the transitive
set.

The set of roots is an **upper bound** of the roots whose findings change: it
holds roots whose findings stay the same. It can be **short** (a lower bound
for the findings that it shows) in these cases, and the answer says so:

- a file that the pass could not read, or whose edges are incomplete (a parse
  that recovered, an include that did not resolve, text that the preprocessor
  dropped) is in `unanalysed`, never counted as safe;
- a dynamic query, a field named at run time or a skipped statement can use a
  changed table with no edge: the gaps are in `dynamic`. A call of
  `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` with a computed name reads a
  sequence at run time, so its file is in `dynamic` when a sequence changes;
- roots over `limit` are in `notAnalysed`;
- an added table or sequence can only remove findings (a name that was unknown
  is known now). Those removals are shown only for roots that the change
  affects for another reason.

## The comparison

`what_if::compare` analyses each root twice with the same pipeline code
(`LintPipeline::run`), once with the current configuration and once with the
proposed schema in its place, outside the session's salsa database. A
difference of findings therefore comes only from the schema. The two sides use
one `SharedFacts` each, so a file that many roots reach is indexed once for a
side. The threads are half of the cores, at least one. The cancel flag is read
before each root, and a cancelled request gives no partial answer.

A finding is the same on both sides when its code, file, span and message are
the same. A root that cannot be read, or whose analysis fails on either side,
has `failed` set and empty lists: it is never "no change".

Both sides run without the map of `SHARED` producers of the whole workspace: a
`SHARED` name that only a producer defines is unknown on both sides, so it
cannot make a difference.

## Cost

The affected set is the transitive one: one walk for all subjects, so the cost
does not grow with the number of changed names times the files. On the
generated `medium` workspace of the spike below (1,040 roots, 200 tables, a
release build), the table with the most dependents, `tbl0049`, has 781 direct
dependents and 821 roots in the transitive set; the walk takes about 0.5 ms
against 0.25 ms for the direct dependents alone, and a change of all 200 tables
at once takes 14 ms and gives 1,033 roots. The 5% more roots (40) are the
files that reach the table through another file; each is analysed twice, so the
comparison costs about 5% more for that change.

| Step | Where | Cost |
|---|---|---|
| the pass and the usage index | the workspace pass | built once for each pass, not for the request |
| the proposed schema | request thread | one load of the configured files |
| the diff | request thread | linear in the objects and the attributes |
| the affected roots | request thread | graph lookups, one lookup of the index for each new name |
| the comparison | worker threads | two analyses for each root, at most `limit` roots |

The request waits for the pass through the cancellable wait of the usage
requests. The language server runs one what-if request at a time for each
workspace and refuses a second (`RequestFailed`).

## The spike: two analyses, or a second session

The issue asked to compare this design (A) with a temporary second session in
the daemon (B): a second `Session` whose configuration has the proposed schema,
with the `check` of each root asked of both sessions. The design stays unless B
is at least 2× faster for the same memory.

Setup: the generated `medium` workspace (`scripts/bench/gen-workspace --preset
medium`: 1,502 files, 1,040 roots, 200 tables), a release build, a machine
with 24 cores. The change drops one field of `tbl0049`, the table with the most
dependents (781 roots). The pass and the usage index are built before the
timing in both designs (about 0.5 to 1 s, a peak of 400 to 425 MiB). B starts
its session cold, as a request would: the schema differs for each request.

| Design | Time | Peak memory of the process |
|---|---|---|
| A, 1 thread | 4.0 to 4.8 s | 419 to 422 MiB |
| A, 12 threads (the default here) | 0.46 to 0.79 s | 411 to 440 MiB |
| B, one thread (the `check` tool) | 5.7 to 8.7 s | 398 to 410 MiB |

Three runs of B and two or three of A for each row. B was never faster than A
on one thread and was 8 to 15 times slower than A on 12 threads. The peaks are
inside the run to run noise of the pass alone (398 to 425 MiB): the second
session did not raise the peak of the process, and A raised it by up to about
20 MiB. B's loop is serial because each tool call holds its session; running B
on threads would need a second session for each thread. So A stays.

## What the analysis says, row by row

Each row is a change to a base schema of two tables (`customer`, `ordhead`)
and two sequences, and what `oxabl/whatIf` answers for it, next to what the
OpenEdge 12.8.9 compiler says to five small programs after the same change was
loaded into a copy of the database (step WI: `a.p` reads `customer.CustName`
and `customer.Region`, `b.p` reads `customer.CustNam`, `c.p` takes
`NEXT-VALUE(NextCust)`, `d.p` is `FOR EACH customer USE-INDEX CustName`, `e.p`
displays `customer.CustName + "x"`).

| Row | Change | `oxabl/whatIf` says | Compiler |
|---|---|---|---|
| WI01 | drop a field that a program reads (`customer.CustName` in the daemon test, `customer.Region` in the compiler run) | `LINT0003` unknown field in each reader, also through an include | `a.p` refused, 201: unknown field or variable name `Region`; the others compile |
| WI02 | rename a table | `LINT0001` and `LINT0003` in each reader of the old name | `a.p`, `b.p`, `d.p` and `e.p` refused, 725: unknown or ambiguous table `customer`; `c.p`, which names only the sequence, compiles |
| WI03 | change a field to another data type (drop and add) | `LINT0004` type mismatch where the field is assigned; each program that reads the field is in `dynamic`, not known to compile, because the type check does not judge an expression | `e.p` refused, 223: incompatible data types in expression or assignment; the others compile |
| WI04 | add `CustNameAlt` beside `CustName` | `LINT0003` unknown field in a file that writes `CustNam` (the message says unknown, the compiler says ambiguous) | `b.p` refused, 3509: `CustNam` matches more than one field in `customer` |
| WI05 | drop a sequence | `LINT0003` unknown sequence in each reader and no finding for a reader of another sequence | `c.p` refused, 3588: sequence `NextCust` not found |
| WI06 | drop an index | nothing: no rule that runs reports a `USE-INDEX` of an index that is gone. A **known gap** | `d.p` refused, 229: could not find the index `CustName` in `customer` |
| WI07 | change a `FORMAT` and a `LABEL` | nothing, in every analysed root | nothing refused |

One row is a known gap, where oxabl says nothing and the compiler refuses:

- WI06. The effects model has the fault (`UseIndexFault`), and `oxabl db check`
  reads it; the what-if comparison shows only the findings that the configured
  rules emit.

One row is answered as not known. The type check reports a mismatch where a
field is assigned to a variable of another type (`LINT0004`) and not for an
operator (`customer.CustName + "x"` with an integer field), so a changed data
type can break a program with no finding. Each program that reads a field whose
data type changes is listed in `dynamic`, with the field and the reason, and the
answer is never "no new finding, nothing hides one" while one exists. The
programs are the roots with a usage row of the field (a reference, or a record
statement that covers it), from the same index as the other answers. `oxabl db
check` lists them in `notKnown`.

## Tests

- `crates/oxabl_pipeline/tests/integration/schema_impact.rs`: the affected set
  for a changed table, a dropped sequence (with a dynamic caller and a plain
  reader of another sequence), a new table with and without the usage index, a
  file the pass could not read; `compare` for a dropped field and for a change
  of no name; the cancel before the next file; the proposed schema from texts
  and from a delta; the roots of two databases with no usage index.
- `crates/oxabl_index/tests/deps.rs` and `crates/oxabl_pipeline/tests/integration/reverse.rs`:
  the sequence edges.
- `crates/oxabl_daemon/tests/integration/what_if.rs`: each case of the table
  above through `Dispatch`, the schema identity, a proposal that does not load,
  a path that is no schema file, the limit, a cancel, a text over the bound.
- `crates/oxabl/tests/lsp_tests/what_if_lsp.rs`: the answer with URIs and
  ranges (also in an include), one request at a time, `RequestCanceled`. A text
  with `OXABL-TEST-HOLD:daemon.what-if@<ms>` holds a request before it asks for
  the pass, in test builds only.
