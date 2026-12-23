# Security rules

The `security` group holds rules about what a program may do to the database and its sensitive data: switch off its triggers, write a metaschema table, write a table that the project reserves for some of its programs, send a classified field out of the database, or store a credential as it is given. Issue #942 is the plan for the whole group, which also has sink, taint and reachability rules. This document records what the group does now.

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
| ABLSEC020 | `sensitive-field-logged` | medium |
| ABLSEC021 | `sensitive-field-serialized` | medium |
| ABLSEC022 | `credential-stored-plain` | high |

## Field classes

`[workspace.schema].classes` says which fields of the schema hold sensitive data. The rules about such data read it and nothing else: oxabl guesses no class from a name.

```toml
[workspace.schema]
files = ["db/app.df"]

[workspace.schema.classes]
pii = ["Customer.Email*", "Employee.BirthDate"]
credential = ["*.Password"]
```

- The classes are `pii`, `secret`, `financial` and `credential`. A field can have more than one. Any other key is a configuration error with its line.
- A pattern is `Table.Field`. Each part is a name or a glob, as a key of `writers` is, and letter case does not matter. A pattern of another form gives a warning and is ignored. With two or more databases a pattern can also be `db.Table.Field`, with a logical name or a declared alias ("Two or more databases" below); with one database that form is ignored with the same warning.
- A pattern is matched against the fields of the loaded schema and of the metaschema, so `_User._Password` can be named. A pattern that matches no field gives a warning. With no schema nothing is classified, with one warning.
- The key can instead name a TOML file that holds the same keys at its top: `classes = "classes.toml"`, relative to `oxabl.toml`. A file that is missing, is not valid TOML, or holds an unknown key or a value of the wrong type is a configuration error: the command line stops with exit code 2, and `oxabl lsp` shows a warning, judges no field and applies the rest of the configuration. The message gives the place and the kind of the error and quotes nothing from the file, because the path can name any file. `oxabl lsp` reads the configuration again when the file changes; its client watches `*.toml`, so keep that ending. A client watches the files of its workspace folders only: after a change to a classes file outside them, restart the server.
- The patterns are resolved once, when the schema is loaded, into one table of field to classes. Every rule reads that table.

`oxabl db classify` prints a `classes` table of the fields whose name or description suggests a class (a `Password`, `CreditCardNo` or `EmailAddr`), leaving out the logical fields, the names that describe a value (`PasswordRequired`, `EmailFormat`) and the fields that already have that class. It writes nothing: a person checks each entry.

### Two or more databases

Each table has its own classes. Two tables of one name in two databases are never one table.

- `Table.Field` classifies the field in each database that has it. `db.Table.Field` classifies it in that database only. Each database has a metaschema, so both forms reach `_User._Password`.
- A record has the classes of the table that its name resolves to, a default buffer that a statement bound included. A temp-table `LIKE` a table, and a field `LIKE` a field of a table, take the classes of that table.
- A name that two databases hold and that nothing bound, and a name whose table is not known, have no class.
- A field trigger of a `credential` field counts for the table that the statement writes.
- A finding names `db.table.field`.
- `oxabl db classify` writes `Table.Field` where each table of that name has the field with the class or gets it, and `db.Table.Field` where one of them does not.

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

## ABLSEC020 `sensitive-field-logged` (#808)

It reports a statement that writes a classified field to a log, a message or a file. With no classes it does nothing.

The sinks are `MESSAGE`, `PUT`, `EXPORT`, `LOG-MANAGER:WRITE-MESSAGE`, and a `DISPLAY` that names a stream or follows an `OUTPUT TO` or `OUTPUT THROUGH` on every path of its routine. `OUTPUT TO` itself takes a destination, not data, so it only opens the sink. `PUT SCREEN` and `PUT CURSOR` write the terminal.

`PUT` and `EXPORT` are reported when no `OUTPUT TO` is in sight, because the redirect is often in another routine. A `PUT`, `EXPORT` or `DISPLAY` is silent when its stream, named or unnamed, is proven to be the terminal: `OUTPUT [STREAM s] TO TERMINAL` is on every path of the routine to the statement, and no `RUN`, method call, `APPLY`, `PUBLISH` or `WAIT-FOR` comes after it. `OUTPUT CLOSE` proves nothing, because the stream returns to what the caller had. A user-defined function that redirects a stream inside an expression is not seen.

What is written is judged by form:

| The value | Reported |
|---|---|
| The field, a field of a temp-table that is `LIKE` the table or the field, a whole record at `EXPORT` or `DISPLAY` | Yes |
| What a built-in function gives of the value: a part (`SUBSTRING`, `ENTRY`), another form (`STRING`, `TRIM`, `CAPS`, `BASE64-ENCODE`), or a concatenation. `ENCODE` and a message digest give no part of the value | Yes, and not for a digest |
| A comparison, `LENGTH`, `INDEX`, or a call of a routine of the project | No: the result is not the value, and the routine can be the one that masks it |
| A local variable that every path to the sink gives the field, or a value made of it as above | Yes, and the message names the variable |

"Every path" is about the statements of the routine, not about an expression: after `v = IF x THEN cust.email ELSE "n/a"` the variable holds the field, because the value does leave the program on that path.

A variable is followed only when the flow facts show what it holds: it is `NO-UNDO`, has no extent, is not shared, and one routine alone names it. A statement that can change it in a way the analysis does not read (an `OUTPUT` argument, `UPDATE`, `IMPORT`, a partial assignment) ends what it holds. A statement that can raise an error gives the value from before it too.

A `RUN`, a call, `APPLY`, `PUBLISH` or `WAIT-FOR` may close an output, so after one a `DISPLAY` with no stream is not reported. A value that leaves the routine first (a parameter, a shared variable, a field of a record) is not followed: that is taint analysis, which #942 plans.

`PUT` options and the items after them are not in the syntax tree, so every classified field that the statement names after its first values is taken as written.

### Text that oxabl did not see

An include that was not found and a `{&name}` with no value leave no text, but the compiler may see text there. Where such text stands, every fact of the flow ends: what each variable holds and where each stream goes. So after `v = cust.email. {mask.i v}.` the variable holds nothing that the rule knows, a `DISPLAY` with no stream is not reported, and a `PUT` is reported again although the routine sent the output to `TERMINAL` before. A field that the sink names itself is still reported. ABLSEC020, ABLSEC021 and ABLSEC022 use the same facts.

A file whose parse recovered from an error gets no finding of these three rules. The analysis records that the parse recovered, not where, so the whole file is left unjudged, also an include that is checked alone.

## ABLSEC021 `sensitive-field-serialized` (#809)

It reports `WRITE-JSON`, `WRITE-XML` and `SERIALIZE-ROW` on a buffer, temp-table or dataset that holds a classified field. With no classes it does nothing.

The object is `BUFFER b:`, `TEMP-TABLE t:` or `DATASET d:`, or a handle variable that holds the `HANDLE`, `DEFAULT-BUFFER-HANDLE` or `TABLE-HANDLE` of one of these on every path, followed as ABLSEC020 follows a variable. The fields are those of the database table of a buffer, the fields that a temp-table takes with `LIKE` (the table or a field), and all of them for the buffers of a dataset.

It is silent:

- for a field that the temp-table hides (`SERIALIZE-HIDDEN`, or `XML-NODE-TYPE "HIDDEN"`), and for a temp-table, buffer or dataset that is hidden as a whole;
- for a whole file that sets `SERIALIZE-HIDDEN` or `XML-NODE-TYPE` through a handle, because the field is not known, and for a whole file with an include that was not found, which can do the same;
- for a handle from elsewhere (a parameter, `CREATE`, a property), and a temp-table that the file does not define;
- for a temp-table with two different definitions of its name, which the AVM does not compile: the rule does not guess which one is meant. ABLSEC020 and ABLSEC022 give such a temp-table no class too;
- for a JSON or XML object of the program, whose `WRITE-JSON` writes what the program put there.

The issue also asks which entry point returns the data. That needs reachability across files, which the group does not have yet (#942), so a record that an entry point returns as an `OUTPUT` parameter is not reported.

## ABLSEC022 `credential-stored-plain` (#810)

It reports a statement that stores a value in a field of the database that has the class `credential`, where the source of the value is known and no digest or encryption function made it. The severity is high: who reads the database, a dump or a backup then has the credential. With no `credential` field it does nothing.

The rule reports only a source that it knows, and reports a field of a statement once, however often the statement names it:

| Source | Forms |
|---|---|
| A literal | A string or a number. `""`, `?` and zero (also `0.0`) clear the field and are not reported |
| A value from the screen | `UPDATE` and `SET` of the field, `UPDATE`, `SET`, `INSERT` and `ASSIGN` of a whole record that holds it, `ASSIGN field.`, `INPUT name`, `INPUT FRAME f name`, `INPUT BROWSE b name`, `SCREEN-VALUE` and `INPUT-VALUE` |
| A parameter | An `INPUT` or `INPUT-OUTPUT` parameter of the routine, and a field of a temp-table that is an input parameter |
| Another field | A field of the database that has a class which is not `credential`, and a temp-table field that the file fills with one of the sources above |

The source stays the source through a built-in function that gives a part or another form of it (as for ABLSEC020, so also `HEX-ENCODE` and `BASE64-ENCODE`), through a concatenation and `IF ... THEN ... ELSE`, and through a local variable or parameter that holds it on every path. A screen `UPDATE`, `SET` or `ASSIGN` of a variable makes the variable a screen value.

Every other value is silent. The rule keeps no list of digest and encryption functions: what `ENCODE`, `MESSAGE-DIGEST`, `SHA1-DIGEST`, `ENCRYPT`, a function or a method of the project, or any other call returns is a value that the rule does not know. A concatenation or an `IF` with one such part is silent too.

It is also silent:

- for a temp-table target, which stores nothing;
- for a whole record that the effects show at `name = value`, and for a statement where a `{...}` reference qualifies a name, as ABLSEC019: a variable or a field can have the name of a table, and an include that is checked alone does not have its declaration;
- for a source field that is a `credential` itself: it is stored already, as in a password history;
- for a source field of the database with no class: the rule cannot know that it holds a digest;
- for a source field that the same file fills with a value that the rule does not know, and for every temp-table source of a file with an include that was not found, which can fill it;
- for a variable after text that oxabl did not see (above);
- for a field with an `ASSIGN` schema trigger, which can change the value before it is stored. A `WRITE` trigger is not read;
- for `IMPORT`, `BUFFER-COPY` without an `ASSIGN` clause, and a dynamic write.

A screen value and a parameter are reported although a trigger of the widget, or the caller, can have changed them: the file does not show that. A project turns the rule off for a directory with a `[[workspace.lint.overrides]]` entry.

## Lessons that bind later rules

These come from the first attempt at the group (#942).

- Do not guess types from names. A web response found by its variable name gave most of the false positives of three rules. Use the class of the receiver that `oxabl_semantic` gives.
- Map every position of a finding, related locations too, from the expanded text to the source. A location that is not mapped points past the end of its file, or the finding is dropped.
- Test each sink through the `oxabl` binary. A finding that the library produces and the CLI drops is not reported.
- A project must be able to adopt the group without a baseline of thousands of findings. Measure a rule on real code before it gets a higher default severity, and give it silence conditions rather than guesses.
- A rule that the model cannot judge stays silent.
