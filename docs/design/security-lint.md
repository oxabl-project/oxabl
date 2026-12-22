# Security rules

The `security` group holds rules about what a program may do to the database: switch off its triggers, write a metaschema table, or write a table that the project reserves for some of its programs. Issue #942 is the plan for the whole group, which also has sink, taint and reachability rules. This document records what the group does now.

## The group

- Every rule of the group is opt-in and in preview. `enable = ["security"]` turns the group on. `enable = ["strict"]` does not: a strict rule finds a defect in any program, and a security rule asks for a decision that the project has to make.
- One rule can be set alone, by code or name, as in every group.
- Every rule has a help text and a security severity in its metadata (`RuleMeta::help`, `RuleMeta::security_severity`). The severity is the value of the SARIF property `security-severity`: critical 9.5, high 8.0, medium 5.5, review 3.0. oxabl writes no SARIF yet (#904). `crates/oxabl/skill/references/rules.md` shows the value of each rule.
- Every rule reports at `warning` until it is measured on real code. A rule that reports at `error` and is often wrong makes every project that adopts it record thousands of findings first.

## Codes

#942 gives the code ABLSEC017 and the name `integrity-bypass` to the two statements of #812 and #813. They are two issues with different facts and silence conditions, so each has its own rule and code: a project can turn one off and keep the other.

| Code | Name | security-severity |
|---|---|---|
| ABLSEC017 | `triggers-disabled` | medium |
| ABLSEC018 | `metaschema-write` | medium |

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

It is silent:

- with no schema, and for a table that the schema does not show;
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

It needs no schema of the project, because the metaschema is built in. It is silent:

- for a temp-table, also one that is `LIKE _User`;
- for a table of the loaded schema that has the name of a metaschema table, which is the project's own table;
- for a write through a dynamic buffer (`CREATE BUFFER h FOR TABLE "_User"`), also when the name is a literal: the effects do not record the table of a dynamic buffer, and this rule has no analysis of its own;
- for `RAW-TRANSFER` into a record, which the effects do not model;
- with no schema, for a write whose table no other statement names, where the effects cannot tell that the name is a table (`IMPORT _User.`, or one assignment to `_User._Userid`).

The rule has no policy. A project turns it off for the directory of its administration programs with a `[[workspace.lint.overrides]]` entry.

## Lessons that bind later rules

These come from the first attempt at the group (#942).

- Do not guess types from names. A web response found by its variable name gave most of the false positives of three rules. Use the class of the receiver that `oxabl_semantic` gives.
- Map every position of a finding, related locations too, from the expanded text to the source. A location that is not mapped points past the end of its file, or the finding is dropped.
- Test each sink through the `oxabl` binary. A finding that the library produces and the CLI drops is not reported.
- A project must be able to adopt the group without a baseline of thousands of findings. Measure a rule on real code before it gets a higher default severity, and give it silence conditions rather than guesses.
- A rule that the model cannot judge stays silent.
