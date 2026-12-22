# Security rules

The `security` group holds rules about what a program may do to the database: switch off its triggers, write a metaschema table, or write a table that the project reserves for some of its programs. Issue #942 is the plan for the whole group, which also has sink, taint and reachability rules. This document records what the group does now.

## The group

- Every rule of the group is opt-in and in preview. `enable = ["security"]` turns the group on. `enable = ["strict"]` does not: a strict rule finds a defect in any program, and a security rule asks for a decision that the project has to make.
- One rule can be set alone, by code or name, as in every group.
- Every rule has a help text and a security severity in its metadata (`RuleMeta::help`, `RuleMeta::security_severity`). The severity is the value of the SARIF property `security-severity`: critical 9.5, high 8.0, medium 5.5, review 3.0. `oxabl check --format sarif` writes both, and code scanning then shows the finding as a security alert. `crates/oxabl/skill/references/rules.md` shows the value of each rule.
- Every rule reports at `warning` until it is measured on real code. A rule that reports at `error` and is often wrong makes every project that adopts it record thousands of findings first.

## Codes

#942 gives the code ABLSEC017 and the name `integrity-bypass` to the two statements of #812 and #813. They are two issues with different facts and silence conditions, so each has its own rule and code: a project can turn one off and keep the other.

| Code | Name | security-severity |
|---|---|---|
| ABLSEC017 | `triggers-disabled` | medium |
| ABLSEC018 | `metaschema-write` | medium |
| ABLSEC019 | `table-write-policy` | medium |

## Include files

A security rule judges a statement by the file that holds it. For a statement in an include file, that is the include, whichever program includes it: the include is the code that a reviewer changes, and one policy entry then covers every includer. The finding is reported once, in the include.

The include is also checked alone. Where it cannot show the finding alone (the table name is an include argument), `oxabl check` reports it at the `{...}` site of the includer. `oxabl lsp` and the daemon do not run includes, so they do not show that second case. This is the same for every rule that uses this route.

## ABLSEC017 `triggers-disabled` (#812)

`DISABLE TRIGGERS FOR LOAD OF` or `FOR DUMP OF` switches off the schema triggers of a table for the rest of the session's run of the procedure. A check or an audit that lives in a trigger then does not run.

It reports the statement when the loaded schema gives the table a trigger that the statement switches off:

| Statement | Triggers that count |
|---|---|
| `FOR DUMP OF` | `FIND` |
| `FOR LOAD OF` | `CREATE`, `WRITE`, `DELETE`, `ASSIGN` of a field, `REPLICATION-CREATE`, `REPLICATION-WRITE`, `REPLICATION-DELETE` |
| `FOR LOAD OF ... ALLOW-REPLICATION` | `CREATE`, `WRITE`, `ASSIGN` of a field |

With two or more databases the name is looked up as a record name is: `db.table` (a logical name, an alias or `DICTDB`) in that database, and a bare name in each of them. The finding names `db.table`. A default buffer does not decide a bare name.

It is silent:

- with no schema, and for a table that the schema does not show;
- with two or more databases, for a name that is ambiguous or that names no table of its database, and beside a database with no `.df`, for an abbreviation without its database;
- for a table with no trigger that the statement switches off;
- in a file that the policy allows.

The policy is one list for the workspace. A directory override cannot change it:

```toml
[workspace.lint.security]
disable-triggers = ["load/**"]
```

A glob is relative to the `oxabl.toml` directory, `*` stays in one directory, `**` crosses directories, letter case does not matter, and a directory that matches selects every file below it. Source with no file, or with a file outside the workspace, is not allowed. A pattern that is not a glob gives a warning and is ignored.

## ABLSEC018 `metaschema-write` (#813)

It reports a statement that creates, updates or deletes a record of a table of the OpenEdge metaschema (`crates/oxabl_schema/METASCHEMA.md`), such as `_User` or `_File`. The writes come from `oxabl_effects`, so a buffer, a `db._User` name, `BUFFER-COPY`, `IMPORT` and field assignment are all covered by one analysis. The finding is on the statement, one for each statement, operation and table.

It needs no schema of the project, because the metaschema is built in.

With two or more databases each one has a metaschema, and the finding names the database (`dba._User`). A bare `_User` is the table of `DICTDB`, as the compiler reads it (MB13 and MB30 of `multi-database.md`). Where oxabl cannot say which database a bare name means, the finding names `_User`: each table that the name may be is a metaschema table, so the write is one in every case. One statement that writes `_User` of two databases has two findings.

It is silent:

- for a temp-table, also one that is `LIKE _User`;
- for a table of the loaded schema that has the name of a metaschema table, which is the project's own table;
- for a write through a dynamic buffer (`CREATE BUFFER h FOR TABLE "_User"`), also when the name is a literal: the effects do not record the table of a dynamic buffer, and this rule has no analysis of its own;
- for `RAW-TRANSFER` into a record, which the effects do not model;
- with no schema, for a write whose table no other statement names, where the effects cannot tell that the name is a table (`IMPORT _User.`, or one assignment to `_User._Userid`);
- for the two misreadings that ABLSEC019 names below: a whole record at `name = value`, and a statement where a `{...}` reference qualifies a name.

The rule has no policy. A project turns it off for the directory of its administration programs with a `[[workspace.lint.overrides]]` entry.

## ABLSEC019 `table-write-policy` (#811)

It reports a statement that creates, updates or deletes a record of a table whose writers the policy lists, in a file that the list does not name. The writes are those of `oxabl_effects`, as for ABLSEC018.

```toml
[workspace.lint.security.writers]
AccountEntry = ["ledger/**"]
"Account*" = ["ledger/**", "admin/**"]
AuditLog = []
```

The decisions:

| Case | Decision | Reason |
|---|---|---|
| An include file that holds the write | The include is judged, by its own path, not the root that includes it | The statement has one verdict, whichever program includes it. An include alone, in `oxabl check` and `oxabl lsp`, has no root. |
| A table named with its database (`db.AccountEntry`), one database | It is the table `AccountEntry`. A key with a `.` is rejected with a warning | The effects give a table with no database, so a key with one could not be judged |
| Two or more databases | A key is `table`, the table of that name in each database, or `db.table`, that one, with a logical name or a declared alias. A key with a `.`, a pattern included, is matched against `db.table`; one without against the table name. The finding names `db.table` | Two databases can hold one name, with different programs that may write each |
| An alias and the logical name both as keys | The lists are joined | They name one table |
| `dictdb.table` as a key | It matches no table and gives the warning, unless the project declares `dictdb` as an alias | What `DICTDB` is can change in a session |
| Two or more databases, a name that is ambiguous or whose table is not known | Silent | The statement may write a table that the list does not cover |
| Letter case | It does not matter, in a key, in the code and in a path | ABL names are not case sensitive |
| A key that matches no table of the schema | One warning when the configuration is loaded with a schema. No warning with no schema | A misspelled name protects nothing, and only a schema can tell |
| A table with an empty list | No file may write it | It freezes a table. A table with no entry is the one that every file may write |
| A trigger procedure | It is a file like any other. A write of the trigger's own record is judged too | A trigger that writes is code that writes. A project adds its trigger directory to the list |
| A table with a name entry and a pattern entry | The name entry replaces the patterns, and a `db.table` entry replaces a `table` entry. Without one, the lists of the matching patterns are joined | One table can be closed inside an open family, and the result does not depend on the order of the keys |

It is silent:

- for a table with no entry, so also when there is no `writers` table;
- for a temp-table;
- with a schema, for a table that the schema does not show;
- with no schema, for a table that only a pattern covers: nothing shows that the name is a table. An entry that names the table applies, because the project says there that it is one;
- for a write that the effects do not show, as ABLSEC018 (a dynamic buffer, `RAW-TRANSFER`, and with no schema a table that only the write names);
- for a whole record that the effects show at `name = value`. No statement assigns a record that way, so the name is a field of a record that the analysis did not see (an include that did not arrive);
- for a statement where a `{...}` reference qualifies a name (`{1}.Balance`), when the include is checked alone or the reference gives no text. The statement then reads as `.Balance`. The includer, which has the argument, reports the write at the `{...}` site.

An abbreviated table name in the code is resolved by the schema. With no schema it is not, so an entry does not apply to it. A list whose globs are all invalid allows no file, and each bad glob gives a warning.

An include that takes the table as an argument (`CREATE {1}.`) is judged by its own path too. The finding is then at the `{...}` site, and it is allowed only when the list names the include.

## Lessons that bind later rules

These come from the first attempt at the group (#942).

- Do not guess types from names. A web response found by its variable name gave most of the false positives of three rules. Use the class of the receiver that `oxabl_semantic` gives.
- Map every position of a finding, related locations too, from the expanded text to the source. A location that is not mapped points past the end of its file, or the finding is dropped.
- Test each sink through the `oxabl` binary. A finding that the library produces and the CLI drops is not reported.
- A project must be able to adopt the group without a baseline of thousands of findings. Measure a rule on real code before it gets a higher default severity, and give it silence conditions rather than guesses.
- A rule that the model cannot judge stays silent.
