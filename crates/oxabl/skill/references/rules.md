# oxabl rule codes

Read this when `oxabl check` reports a code you do not know, or when you set a rule's severity in `oxabl.toml`. Codes, names, groups and default severities come from the oxabl source (`oxabl_lint` rule registry).

## Configure a rule

Name a rule by code or by kebab name in `[workspace.lint]`:

```toml
[workspace]
name = "acme"

[workspace.lint]
enable = ["strict.locks"]      # a group; "strict" turns on every strict.* group
unused-variable = "info"       # by name
LINT0006 = "off"               # or by code

[[workspace.lint.overrides]]
files = ["legacy/**"]          # globs relative to the oxabl.toml directory
disable = ["strict"]
```

Severities: `off`, `hint`, `info`, `warn` (or `warning`), `error`. Any finding that is reported, `hint` included, makes `oxabl check` exit 1. An unknown rule or group name is a warning and that entry is ignored; a value that is not a severity is a config error (exit 2). The `default` group cannot be toggled, but each of its rules can be set to `off`.

## Core rules (group `default`, always on)

| Code | Name | Default | Reports |
|---|---|---|---|
| LINT0001 | `undefined-symbol` | error | A name that resolves to nothing in scope; the `EXCEPT` list of a `DISPLAY` is `LINT0003`'s. This includes a class name in `NEW Name()`, in a `USING`, and in the type of a declaration (`DEFINE ... AS Name`, `VAR`, `RETURNS`, `CATCH ... AS`). A class name is silent when oxabl cannot rule out a class it does not see: an incomplete class listing (also r-code with no source beside it in a workspace include path), assemblies (`-assemblies`, a `-pf` file that names `-assemblies` or cannot be read, or `assemblies.xml`), a `USING ... FROM ASSEMBLY`, a `$LIB:` procedure library that `[workspace.libraries]` does not declare (a declaration names the packages it holds and makes them external; an empty or blank package entry stays undeclared), a `$DLC` include path with no `dlc` directory, an external package, or a name from the preprocessor. A class name with no `.` has the fix ``Add `USING pkg.Name.` `` when exactly one class of that simple name is under the include paths or among the built-in classes (not when two classes or a `USING` of the file have the name, or when an include or a directive comes before the first statement). The finding can carry a hint: that the name is defined in another routine or ends with a `CATCH` block, else a clearly near name that the use can see, with the quick fix ``Change to `x` `` when there is one (`--fix` does not apply it). |
| LINT0002 | `unused-variable` | warning | A variable or parameter that nothing references. Silent when an `&IF` branch that the preprocessor did not take names it, because another compile (another includer, `OPSYS`, a defined name) can take that branch. Has a fix for a variable: it deletes the declaration when that is a statement of its own on its own lines, a `PRIVATE` or local variable, and nothing in an `&IF` branch can read it. `--fix` applies it, so `oxabl check --fix` removes code: limit it with `--fix-only`. |
| LINT0003 | `unknown-table-or-field` | warning | A field or sequence the loaded schema does not declare, also in the `EXCEPT` list of a `DISPLAY` that names one record: an entry that is no field of it, or that is qualified with another table, a temp-table or an unknown name. A `DISPLAY` with several records before `EXCEPT` is silent (the compiler refuses it with error 1496; oxabl does not report that). Needs a schema. The finding names a field or sequence that is clearly near the written one, with the quick fix ``Change to `x` `` when there is one (`--fix` does not apply it). |
| LINT0004 | `type-mismatch-assignment` | warning | An assignment whose value type does not fit the target. |
| LINT0005 | `block-var-used-outside` | info | A block-defined variable read outside its block before it is set. |
| LINT0006 | `assigned-but-never-read` | warning | A variable that is written but never read. Silent when an `&IF` branch that the preprocessor did not take names it. |
| LINT0007 | `extent-out-of-range` | error | A constant subscript of a database field that is 0, negative, above its `EXTENT` (compile error 367), or on a field with no `EXTENT` (compile error 13809). A non-constant subscript and a dynamic extent are not judged. Needs a schema. |
| LINT0008 | `lob-field-misuse` | error | A BLOB or CLOB field used where the compiler refuses it: a CLOB compared (`=`, `>`, `BEGINS`, `MATCHES`) to a character value, joined with `+`, or given to `SUBSTRING`; a character value assigned to a BLOB; a BLOB assigned to a CLOB; a large object in the `WHERE` of `FOR EACH` or `FIND`; one shown with `DISPLAY`, `MESSAGE` or `PUT`. Each context was refused by an OpenEdge compile. Move the data with `COPY-LOB`. Database fields; a temp-table field only when written without its table name. |
| LINT0009 | `class-name-mismatch` | error | A `CLASS`, `INTERFACE` or `ENUM` name that the path of its file does not end with (`CLASS ap.Other` in `ap/Thing.cls`). The compiler refuses it: errors 12629, 12855 and 17951. Letter case does not count. Judged only for a `.cls` file that an include path holds. |
| LINT0010 | `class-missing-package` | warning | A `CLASS`, `INTERFACE` or `ENUM` name with no package, in a file below a directory of an include path (`CLASS Thing` in `ap/Thing.cls`). The compiler refuses the relative name, and accepts the file only with its own directory on the PROPATH. A class that the runtime loads that way is legal: add its directory to `[workspace.sources].include_paths`, list its file in `[build].entry_classes` when no code names it (the rule is then silent for it), or turn the rule off for it. |
| LINT0011 | `database-ambiguous-table` | error | In a project with two or more databases: a table name or abbreviation without its database that two of them hold and no default buffer decides, or that two default buffers bind (compile error 425), and a `NEXT-VALUE` or `CURRENT-VALUE` sequence that two of them hold (compile error 3589). Silent wherever a name that oxabl cannot know could change the answer. Has one fix for each database (`Write ledger.customer`, `Write NEXT-VALUE(seq, ledger)`); `--fix` applies none. |

`LINT0001` from symbols an include declares usually means the include was not found: look for `PREPROC007` on the same file first.

## Strict rules (opt-in, preview, default warning; a row that starts with `Info:` is default info)

| Code | Name | Group | Reports |
|---|---|---|---|
| TX001 | `implicit-transaction` | `strict.transactions` | A block that becomes a transaction only because it updates the database. |
| TX002 | `procedure-wide-transaction` | `strict.transactions` | A main block that is a transaction block, so the transaction spans the procedure. |
| TX003 | `transaction-spans-ui` | `strict.transactions` | A statement that waits for the user inside a transaction. |
| TX004 | `transaction-spans-call` | `strict.transactions` | A RUN inside a transaction whose callee is not in the file. |
| TX005 | `scope-widened` | `strict.transactions` | A reference outside a FOR block that raises the block's buffer scope to the procedure. |
| TX006 | `missing-no-undo` | `strict.transactions` | A variable, parameter, temp-table or property without NO-UNDO. Has a fix (not for a shared definition). |
| LK001 | `default-lock` | `strict.locks` | A database read with no lock phrase, which takes SHARE-LOCK. Has two fixes, `Add NO-LOCK` and `Add EXCLUSIVE-LOCK`; `--fix` applies the one that the help names, and neither when the help names no lock. A `CAN-FIND` has `Add NO-LOCK` only. |
| LK002 | `lock-outlives-transaction` | `strict.locks` | A record still locked after its transaction, because the buffer scope is wider: the main block, or in a class the class (a method's default buffer). |
| LK003 | `lock-upgrade-in-loop` | `strict.locks` | A NO-LOCK read upgraded to EXCLUSIVE-LOCK on every iteration of a loop. |
| LK004 | `locked-never-true` | `strict.locks` | A LOCKED test after a FIND that takes a lock without NO-WAIT, which waits and so is never locked. |
| DB001 | `find-in-loop` | `strict.access` | A FIND or CAN-FIND that runs once per row of a FOR EACH or query loop, or once per iteration of a counted loop whose counter it searches by (N+1). The finding says when the key is invariant in the loop and when it is keyed on a row. |
| DB002 | `whole-index-scan` | `strict.access` | A search with a condition that brackets no index, so it reads the whole index. |
| DB005 | `find-not-unique` | `strict.access` | A FIND with no FIRST, LAST, NEXT or PREV whose condition does not match a unique index in full. |
| DB006 | `unknown-use-index` | `strict.access` | A USE-INDEX that names no index of the table, or an inactive index. |
| DB007 | `break-group-skipped` | `strict.access` | A FIRST-OF or LAST-OF test in a BREAK BY loop that a NEXT or a condition on the row can skip, so the group's work never runs. |
| DB008 | `class-buffer-moved` | `strict.access` | In a class, a record a method found in the default buffer is read or written after a call of a method of the class that positions the same buffer. |
| DB009 | `class-buffer-unpositioned` | `strict.access` | A method tests AVAILABLE or reads a field of a class default buffer before it positions it, so it answers from an earlier call on the object. |
| DB010 | `condition-always-false` | `strict.access` | An IF or WHILE condition is never true: AVAILABLE of a buffer that every path released, or a FALSE written by hand. |
| DB011 | `first-with-by` | `strict.access` | A FOR FIRST or FOR LAST with a BY that its index does not give: the BY sorts nothing, and the record is the first of the index. |
| DB012 | `walked-index-changed` | `strict.access` | A FOR EACH that assigns a field of the index it walks, when the value adds a positive number to the field (`b = b + 10`, which never ends) or is a constant and the body does more than assign constants: the record moves ahead of the cursor and is read again. Silent when the WHERE fixes the field by equality, when the same loop also changes a field the WHERE fixes, for a sort, a descending walk, a PRESELECT and an index the model does not pick with certainty. |
| DB013 | `where-fails-early` | `strict.access` | A WHERE term that converts or calls a variable (INTEGER, INT64, DECIMAL, LOGICAL, ENTRY, a subscript, a method of an object) behind a test of that variable that cannot guard it: the term is computed before the search. A conversion is reported for a character subject only. |
| DB014 | `preselect-never-ends` | `strict.access` | A REPEAT over a PRESELECT with FIND NEXT NO-ERROR and no way out: the loop never reaches the end of the list. |
| DB015 | `descending-inherited` | `strict.access` | Info: a temp-table index component with no direction after a DESCENDING one: it is descending too. It has a fix that writes DESCENDING after each such component of the index. |
| DB016 | `for-without-each` | `strict.access` | A FOR with a WHERE and no EACH, FIRST or LAST whose condition does not match a unique index in full: the block runs once, for the first match. |
| DB017 | `not-on-indexed-logical` | `strict.access` | NOT f or f <> YES on a logical field that an index starts with: a negation brackets no index, f = NO does. |
| HD001 | `handle-not-deleted` | `strict.handles` | A dynamic object that some path loses without deleting it. |
| HD002 | `delete-not-in-finally` | `strict.handles` | A delete that an error between the create and the delete skips. |
| HD003 | `persistent-procedure-leak` | `strict.handles` | A persistent procedure that nothing deletes, or that a public method runs into the same private field again on every call. |
| HD004 | `memptr-not-freed` | `strict.handles` | A MEMPTR given a size and never set back to 0. |
| HD005 | `missing-widget-pool` | `strict.handles` | Dynamic objects created with no widget pool scoped to the procedure. |
| HD006 | `memptr-not-resized` | `strict.handles` | `SET-SIZE(m) = n` on a local MEMPTR that every path reaches already sized and not set to 0, which does nothing (OpenEdge keeps the old size). Silent when both sizes are the same constant or the same identifier, or when a call, `COPY-LOB`, an assignment or an `OUTPUT` argument touches the variable between. |
| NL001 | `unknown-in-comparison` | `strict.nulls` | A possibly unknown variable in an ordering comparison or condition. |
| NL002 | `unknown-propagation` | `strict.nulls` | A possibly unknown variable in arithmetic that is stored or displayed. |
| NL003 | `field-after-failed-find` | `strict.nulls` | A buffer field used after a FIND ... NO-ERROR that may have failed, with no AVAILABLE test. |
| NL004 | `nullable-db-field` | `strict.nulls` | A database field that starts at `?` and is not mandatory, used without a test for `?`. |
| NL005 | `missing-return` | `strict.nulls` | A method, function or property getter with a return type that has a path to its end with no RETURN, or a `RETURN.` with no value, so it returns `?`. |
| CL001 | `run-value` | `strict.calls` | RUN VALUE(...), also with a literal name and after PERSISTENT in a trigger, and CREATE CALL. A rename of a procedure does not edit them: it warns of a computed name, and of a literal name that is the renamed one. A rename of a program edits a `RUN VALUE` that writes its path. |
| CL002 | `dynamic-invoke` | `strict.calls` | DYNAMIC-FUNCTION, DYNAMIC-INVOKE, DYNAMIC-NEW, DYNAMIC-PROPERTY and CALL objects. |
| CL003 | `signature-mismatch` | `strict.calls` | A RUN whose arguments differ from the callee's parameters in count, kind, mode or type. For a wrong count, the finding names the first argument or parameter that does not fit. |
| CL004 | `unresolved-call` | `strict.calls` | A RUN of a name that is neither a procedure of the file nor a program on the search paths. |
| CL005 | `shared-state` | `strict.calls` | NEW SHARED and SHARED definitions. |
| CL006 | `member-call-mismatch` | `strict.calls` | A call of a method of a built-in class, or a NEW of a built-in class, that no overload takes. Only a built-in class that the catalog has whole is judged. The finding names the numbers of arguments that the overloads take, or the first argument that none of them takes. |
| CL007 | `unknown-member` | `strict.calls` | A member name that a built-in class or a class of the workspace does not have. Only a class whose whole chain is read is judged; a level that did not parse, is encrypted or has an include that did not expand keeps the rule silent. `CL006` and `CL007` are silent when `proversion` is later than 12.8. The finding names a member that is clearly near the written one and that the use can reach, with the quick fix ``Change to `x` `` when there is one (`--fix` does not apply it); a near `PROTECTED` member is named as one and gets no fix. |
| CL008 | `missing-interface-member` | `strict.calls` | A method, property or event of an interface that the class does not implement. An `ABSTRACT` class needs them too. Has a fix that adds a stub, which `--fix` does not apply. |
| CL009 | `missing-abstract-member` | `strict.calls` | An `ABSTRACT` member of a superclass that a concrete class does not implement. Has a fix that adds a stub, which `--fix` does not apply. |
| CL010 | `missing-override` | `strict.calls` | A method with the signature of an inherited method and no `OVERRIDE`. Has a fix that adds `OVERRIDE`. |
| CL011 | `override-without-base` | `strict.calls` | `OVERRIDE` on a method that no superclass has, with those parameters. |
| CL012 | `computed-event-name` | `rename` | An event statement or a callback that names its procedure with an expression. A rename of a procedure or a class member warns of it. |
| CL013 | `unfollowed-handle-call` | `rename` | A call that oxabl cannot follow to a program: RUN name IN a handle that is not set by RUN program PERSISTENT SET of one program, RUN SUPER or SUPER(...) outside a class, and the calls past the limit of one file. A rename of that name, or of any routine for SUPER and the limit, refuses. |
| CL014 | `super-procedure` | `rename` | ADD-SUPER-PROCEDURE. A rename of a routine refuses when a RUN of its name has no declaration in its program. |
| CL015 | `output-overwritten` | `strict.calls` | An OUTPUT argument is overwritten on every path before anything reads it. |

Rules on database tables skip temp-tables, and skip every table when no schema is loaded (for example LK001, LK002, TX001, DB001, DB002, DB005, DB006, NL003, NL004, IG001, IG002, IG003, ST001). The `strict.transactions`, `strict.locks`, `strict.access` and `strict.integrity` rules also report nothing in a file with a recovered parse or an include that did not expand, because the missing text can hold a block, a buffer, a transaction or a temp-table. In a class whose base class the index cannot read, they report nothing for a table that the base class may shadow with a temp-table.

### Code rules that read the schema

These rules compare the fields that a statement reads and writes with the schema. They report only on tables of the loaded schema.

| Code | Name | Group | Default | Reports |
|---|---|---|---|---|
| IG001 | `create-misses-mandatory` | `strict.integrity` | warning | A `CREATE` of a record of a table with a mandatory field that starts at `?`, when no statement before the record is written assigns the field. OpenEdge fails the write with error 110. Silent when the window of the record holds a call, a `WAIT-FOR`, `APPLY` or `PROCESS EVENTS` (they run the triggers of the file), a `DELETE` or an `UNDO`, when the table has a `CREATE` trigger, in the schema or as `ON CREATE OF t` in the file (a `WRITE` trigger does not silence it: the check runs before it), when the window assigns the field of an `ON ASSIGN OF t.f` trigger of the file, when the unit has a dynamic access or a skipped statement, and when the file has an include that did not expand or a parse that recovered from an error (also for IG002 and IG003). `RELEASE` and `VALIDATE` of the buffer end the window. An assignment on any branch counts. `INSERT t` reads every field from the user and is silent; `INSERT t EXCEPT f` leaves `f`. The finding sits on the `CREATE` or `INSERT`. |
| IG002 | `create-misses-unique-key` | `strict.integrity` | warning | A `CREATE` of a record of a table with an active unique index, when no statement before the record is written assigns a field of the index and every field of the index starts at a value other than `?`. A second such record fails with error 132. Silent when any field of the index is assigned (a partial key collides only on equal data), when a field starts at `?` (records with `?` in a unique index do not collide), for a word or an inactive index, when the table has a `CREATE` trigger, and in the cases that make IG001 silent. The finding sits on the `CREATE`. |
| IG003 | `valexp-bypassed` | `strict.integrity` | warning | An assignment (`t.f = x`, `ASSIGN`), a `BUFFER-COPY` or `RAW-TRANSFER` into the record, or an `IMPORT` of a field or of a whole record, that writes a field that has a `VALEXP` in the schema. OpenEdge runs a field `VALEXP` only for `UPDATE`, `SET` and `PROMPT-FOR`; the other statements store any value with no message. A later `VALIDATE` does not run it, so it does not silence the finding. Silent for `UPDATE`, `SET` and `PROMPT-FOR`, for the screen form `ASSIGN t.f.` (no `=`; pending OpenEdge confirmation), for the `VALEXP` of a table (the validation of a `DELETE`), and for a temp-table. The finding sits on the field, or on the buffer of a `BUFFER-COPY`, a `RAW-TRANSFER` or an `IMPORT` of a record. |
| ST001 | `abbreviated-schema-name` | `style` | warning | A database table or field name written as a proper prefix of its schema name (`customer.CustNa` for `CustName`, `FIND FIRST cust` for `customer`). The compiler accepts it while one name has the prefix, and a new field or table with the same prefix makes it ambiguous. Has a preferred fix, `Write CustName`, so `--fix` writes the full name. With two or more databases, a table name written with no qualifier gets one (`Write ledger.customer`) where the plain full name would give another table or none. No fix for a name in an include file or in text that a preprocessor value wrote. Silent for a temp-table and its fields, for a table name when the file declares a temp-table, work-table or buffer with the full name of the table, for a name that the scope analysis does not resolve to one field or table, and for a bare word that is only a prefix of a field. |

## Pitfall rules (group `strict.pitfalls`, opt-in, preview)

Statements that compile and do not do what they show. Each row came from a program that OpenEdge 12.8.9 ran. `enable = ["strict.pitfalls"]` turns the group on, and so does `enable = ["strict"]`.

| Code | Name | Group | Default | Reports |
|---|---|---|---|---|
| PF001 | `assign-when-order` | `strict.pitfalls` | warning | A `WHEN` of an `ASSIGN` that reads a variable, field, array element with a constant subscript or member (`o:Prop`) which an earlier pair of the same `ASSIGN` assigns. The statement evaluates every `WHEN` before it assigns, so the `WHEN` sees the old value. Write the dependent assignment as a separate statement. Silent for the `WHEN` of the pair itself (`ASSIGN i = 5 WHEN i = 0`), a name read as a record (`AVAILABLE t`, `ROWID(t)`), another subscript and a field written without its buffer. |
| PF002 | `json-write-output` | `strict.pitfalls` | warning | `Write(OUTPUT lc)` of a `JsonObject`, `JsonArray` or `JsonConstruct` (static type) with a `LONGCHAR`. For a document of about 100,000 characters it fails with error 9324 and leaves the `LONGCHAR` empty. `Write(lc)` and `Write(INPUT-OUTPUT lc)` write all of it. `WriteFile` and `WriteStream` are silent. |
| PF003 | `empty-then` | `strict.pitfalls` | warning | An `IF` with a `THEN` or `ELSE` that no statement follows before `END`. The `END` closes the enclosing block, and the statements meant for the branch are outside it. An empty statement (`THEN .`) or `DO: END.` is silent. |
| PF004 | `run-surplus-parenthesis` | `strict.pitfalls` | error | A `RUN` whose argument list is followed by text that starts with `)`. The compiler reads it as a compile-time argument: an internal procedure then stops with error 5534 and nothing after the `RUN` runs. An external program runs only while its source is there (the session compiles it); with r-code and no source it stops with error 14427. Real compile-time arguments (`RUN x.p ("a") arg1`) and a `)` in a string or comment are silent. |
| PF005 | `app-error-without-number` | `strict.pitfalls` | info | `NEW Progress.Lang.AppError("msg")` with one `CHARACTER` argument: it sets `ReturnValue` and no message, so a handler that reads `GetMessage(1)` or `NumMessages` sees nothing (also in `THROW NEW`). Silent for `RETURN ERROR NEW`, which the caller reads through `RETURN-VALUE`, and when the file reads `:ReturnValue` or `RETURN-VALUE`. A subclass is not judged. |
| PF006 | `buffer-compare-mode` | `strict.pitfalls` | warning | `BUFFER-COMPARE` of a buffer or a `HANDLE` with a string literal in the second place that is none of `binary`, `case-sensitive` and the empty string, as when the list of fields to leave out is written in the place of the mode. OpenEdge writes message 20921 and returns NO for records that differ only in those fields. `?` and a variable are silent. |
| PF007 | `set-parameter-output` | `strict.pitfalls` | error | `SET-PARAMETER` with the mode `OUTPUT` or `INPUT-OUTPUT` and a value that is an attribute or member (`TEMP-TABLE tt:HANDLE`, `o:Prop`) or a method call, error 12777, or a literal or a function call, error 10060. A variable, a field, `h::field` and `:BUFFER-VALUE` work and are silent. Put the handle in a variable first. |
| PF008 | `find-next-not-caught` | `strict.pitfalls` | warning | A `FIND NEXT` or `FIND PREV` with no `NO-ERROR` in a routine that has a `CATCH`, when no `REPEAT` or `FOR EACH` of the routine and no `ON ENDKEY` phrase handles the end of the records. At the end of the records it raises ENDKEY, not ERROR: no `CATCH` runs and the routine ends silently. `FIND FIRST`, a unique `FIND` and a `FIND` in a `REPEAT` are silent. Write `NO-ERROR` and test `AVAILABLE`. |
| PF009 | `import-dynamic-extent` | `strict.pitfalls` | error | `IMPORT` (also with `STREAM` and `DELIMITER`) of a whole variable, parameter or property declared with `EXTENT` and no number. Every element gets the first value of the line (`A B C` gives `A A A`) and no message is written. A fixed extent, `IMPORT v[1] v[2]` and `IMPORT UNFORMATTED` are silent. Declare a fixed extent, or import the elements one by one. |
| PF010 | `time-format-decimal` | `strict.pitfalls` | error | `STRING(x, fmt)` with a literal format that starts with `HH:` (`HH:MM`, `HH:MM:SS`, `HH:MM AM`, in any letter case) when `x` is a `DECIMAL` for sure, also `i / 1` of integers. OpenEdge raises error 148 and gives a blank. Write `INTEGER(TRUNCATE(x, 0))`: `INTEGER` rounds. |

## Security rules (opt-in, preview, default warning)

`enable = ["security"]` turns the group on; `enable = ["strict"]` does not. `security-severity` is the SARIF property: 9.5 critical, 8.0 high, 5.5 medium, 3.0 review.

| Code | Name | Group | security-severity | Reports |
|---|---|---|---|---|
| ABLSEC017 | `triggers-disabled` | `security` | 5.5 | `DISABLE TRIGGERS FOR LOAD OF` or `FOR DUMP OF` a table with a schema trigger that the statement switches off, in a file that `disable-triggers` does not allow. Silent with no schema or for a table that the schema does not show. Needs a schema. |
| ABLSEC018 | `metaschema-write` | `security` | 5.5 | A statement that creates, updates or deletes a record of `_User` or another metaschema table, also through a buffer or with a database name. With no schema, some writes of a table that no other statement names are not seen. A write through a dynamic buffer is not seen. |
| ABLSEC019 | `table-write-policy` | `security` | 5.5 | A statement that creates, updates or deletes a record of a table that `[workspace.lint.security.writers]` lists, in a file that the list does not name. Silent with no list. With no schema, only an entry that names the table applies, not a pattern. |
| ABLSEC020 | `sensitive-field-logged` | `security` | 5.5 | A classified field (`[workspace.schema].classes`) that `MESSAGE`, `PUT`, `EXPORT`, `LOG-MANAGER:WRITE-MESSAGE`, or a `DISPLAY` to a stream or after an `OUTPUT TO` writes: the field, a part or form of it, or a local variable that holds it on every path. Silent with no classes. A `DISPLAY` to the screen and a value that leaves the routine first are not reported. |
| ABLSEC021 | `sensitive-field-serialized` | `security` | 5.5 | `WRITE-JSON`, `WRITE-XML` or `SERIALIZE-ROW` of a buffer, temp-table or dataset that holds a classified field, also through a handle variable that holds it on every path. A field that the temp-table hides (`SERIALIZE-HIDDEN`) is left out, and a file that hides fields through a handle is not judged. Which entry point returns the data is not followed. |
| ABLSEC022 | `credential-stored-plain` | `security` | 8.0 | A `credential` field of the database stored from a literal, a screen value, a parameter or another field, with no digest or encryption function between, also through a built-in function and a local variable. A value from a routine or a method, or one the rule cannot follow, is silent, and so is a field with an `ASSIGN` schema trigger. |

The policy of the group is in `[workspace.lint.security]`. Its paths are globs, relative to the `oxabl.toml` directory. They name the file that holds the statement, which for an include is the include:

```toml
[workspace]
name = "acme"

[workspace.lint.security]
disable-triggers = ["load/**"]

[workspace.lint.security.writers]
AccountEntry = ["ledger/**"]
"Account*" = ["ledger/**", "admin/**"]
AuditLog = []
```

A key of `writers` is a table name or a pattern, and letter case does not matter. With two or more databases a key may also be `db.table`, with a logical name or an alias: a key with a `.` is matched against `db.table`, one without against the table name, so `Account` covers `Account` of each database. With one database a key with a `.` is ignored with a warning. An entry that names the table replaces the patterns, and `db.table` replaces `table`. Without one, the lists of the patterns that match are joined. An empty list allows no file. A key that matches no table of the schema gives a warning.

`[workspace.schema].classes` names the fields that hold sensitive data, as `pii`, `secret`, `financial` or `credential`. A pattern is `Table.Field`, each part a name or a glob. The key can also name a TOML file with the same keys (`classes = "classes.toml"`). An unknown class is a configuration error, and a pattern that matches no field is a warning. `oxabl db classify` suggests entries from the names and descriptions of the fields; check each one before you add it.

```toml
[workspace]
name = "acme"

[workspace.schema.classes]
pii = ["Customer.Email*"]
credential = ["*.Password"]
```

## Schema rules (.df files)

These rules read a `.df` schema file, not ABL. `oxabl check <dir>` lints the `.df` files that `[workspace.schema].files` names (a directory entry expands to its files) when they are under `<dir>` and no `[workspace.sources].exclude` pattern covers them. `oxabl check <file>.df` lints that file, also when no configuration names it. A `.df` that the walk meets and nothing names is never read: it can be an old dump. Each file is judged as it is after its own directives, on top of the files named before it.

A rule in group `default` is always on and reports what OpenEdge refuses when it loads the file, or what a program that uses the file cannot compile. A rule in group `schema` is a design rule: it is off until you enable it (`enable = ["schema"]`), in preview, and reports at warning. A case that no OpenEdge run decided gives no finding. The loader's own codes (`SCHEMA0001` and the others below) stay configuration warnings on stderr and are not rows of the report. `check --fix` makes no fix for a `.df` file.

### Names and values

| Code | Name | Group | Default | Reports |
|---|---|---|---|---|
| DF001 | `reserved-schema-name` | `default` | error | A table, field, index or sequence name that OpenEdge refuses to load: an ABL keyword or an abbreviation of one (`ADD TABLE "for"`: `OpenEdge keywords can not be object names.`), a name of more than 32 characters (1700), a first character that is not a letter or `_` (257), a character other than a letter, a digit, `#`, `$`, `%`, `&`, `-` or `_` (274), and an empty table name. Also the new name of a `RENAME TABLE` or `RENAME FIELD` that is a keyword. The finding sits on the quoted name. |
| DF002 | `initial-type-mismatch` | `default` | error | An `INITIAL` value that OpenEdge refuses for the data type of its field (`Invalid Initial value` at load): an integer or int64 that is not a number or is out of range, a decimal with a letter or with two or more of each of `.` and `,` (`1.2.3,4,5`; `1.234.567` and `1.2.3` load in a session with `-E` and are not reported), a logical that is no prefix of one of its words (`"maybe"`, `"1"`; `"N"` or `"SUPP"` is an abbreviation and loads), a date with a month or day that does not exist or with the year first under a `/` format, and any value but `?` on a BLOB or CLOB field. A value that OpenEdge loads is not reported: more decimals than `DECIMALS`, an integer with a plus sign, a leading blank, a thousands separator, no digits or a quoted `?`, a date with `/` under a `-` format, and a time that stops after the minutes. A shape that no OpenEdge run decided is not reported. The load reads a date as month, day and year in every session. A decimal text follows the `-E` of the session, so it is reported only when it is invalid with `.` and with `,` as the decimal point. The finding sits on the `INITIAL` value. |
| DF003 | `format-type-mismatch` | `default` | error | A `FORMAT` value that OpenEdge refuses to load for the data type of its field: an integer with a literal character between its digit places (`99:99`, `9x9`) or a digit inside parentheses (`x(8)`), a sign or fill after the digits (`999-99-9999`), two signs, no digit place or an empty format, a decimal with fill after the digits (`(999) 999-9999`) or two decimal points, a date with no date part (`x(8)`) or fewer than three parts (`99/99`, and `9999`; the no-separator formats `99999999` and `999999` load), a logical with two slashes, and a character format wider than 32000. A format that OpenEdge loads is not reported: any format on a character field (`>>9`), a logical format with no slash, a datetime format with no time, a datetime-tz format with no zone, an opening parenthesis with no closing one, and literal characters before or after the digit places (`xx9`, `>>9 kg`, `zz9.99-%`). A refusal that no OpenEdge run decided (any refusal on an int64, a datetime or a datetime-tz field) is not reported. The finding sits on the `FORMAT` value. |
| DF004 | `sql-width-below-format` | `schema` | warning | A character field whose `MAX-WIDTH` is below the width of its `FORMAT`: a value that fits the format can be too wide for an SQL client. OpenEdge loads the field without a message. A field of another type (a numeric `MAX-WIDTH` is a storage width), a field with no `MAX-WIDTH` or no `FORMAT`, an invalid format and a field with an `EXTENT` are not reported. The finding sits on the `MAX-WIDTH` value, or on the `FORMAT` value when the directive sets no `MAX-WIDTH`. |
| DF005 | `mandatory-unknown-initial` | `schema` | warning | A `MANDATORY` field whose `INITIAL` is the bare unknown value `?`. OpenEdge loads the field without a message, and each `CREATE` that does not assign it fails at run time with error 110 (`t.f is mandatory, but has unknown (?) value.`). A quoted `"?"`, a field with no `INITIAL`, and a field that a later `NULL-ALLOWED` makes optional are not reported. The finding sits on the `INITIAL` value, or on the field name when the directive sets no `INITIAL`. |
| DF006 | `missing-trigger-procedure` | `schema` | warning | A `TABLE-TRIGGER` or `FIELD-TRIGGER` whose `PROCEDURE` (a name that ends in `.p`) is on none of the include paths, as source or as r-code (`trg/crt.p` is supplied by `trg/crt.p` or `trg/crt.r`; the names are compared as the file system compares them). OpenEdge loads the file without a message, and the trigger fails when it fires with error 293 (`"nosuch.p" was not found.`). The program may be on the `PROPATH` of the session and on no include path, so this is a design rule. Not reported: a `DELETE` trigger, a run with no include path, a name that starts with `..` or is absolute, a path into a directory the OpenEdge install ships (as `unresolved-call`), a name that several files match, a trigger that a later directive replaces or deletes. The finding sits on the procedure name. |
| DF011 | `invalid-valexp` | `default` | error | The `VALEXP` of a field that is not one valid ABL expression (a syntax error, such as `f >`), or that names a name that is not a field of its table, a built-in function, a system handle (`SESSION`, `SELF`) or a table of the schema (`nosuch > 0`; a name qualified by the table itself is checked). OpenEdge loads the field without a message, and every program that updates or validates it then fails to compile (201 or 247 and 250, then 575). Not reported: the `VALEXP` of a table (no OpenEdge run decided it), a name qualified by another table, the record operands of `CAN-FIND`, a `VALEXP` that a later directive of the file replaces, and a field that a later directive renames or drops. The finding sits on the problem in the expression. |
| DF012 | `name-shadows-abbreviation` | `schema` | warning | A field name that is a proper prefix of another field name of the same table, or a table name that is a proper prefix of another table name of the same database, when a directive of the file adds or renames one of the two names. OpenEdge loads the file and keeps the name (NS01 to NS03). The change is in the programs: a program that writes the shorter name for the longer now means the shorter, and one that writes a shorter prefix of both no longer compiles (compile errors 3509 for a field and 725 for a table). The names are compared with ASCII case ignored. The finding sits on the name that the file adds or renames, on the shorter one when the file adds both, and names both. In the editor it adds how many programs would break when a workspace pass has run. At most 100 pairs for each table and for the database. A pair that only earlier files make gives no finding. |

### Tables and indexes

| Code | Name | Group | Default | Reports |
|---|---|---|---|---|
| DF007 | `invalid-index-definition` | `default` | error | An index that OpenEdge refuses to load: an index field that the table does not have (`Cannot find field to index.`), a BLOB or CLOB field (10889, also in a WORD index), a WORD index with two components (5394), an array field in an index that is not WORD (370), a UNIQUE WORD index (5395), an ABBREVIATED field that is not last or not character (362), more than 16 components (454), an INDEX-FIELD with an empty name (7129), and an index with no INDEX-FIELD (8176). A WORD index on an integer or on a character array field and an index that names one field twice load, so they are not reported. The finding sits on the field name, or on the index name when it has no field. |
| DF008 | `redundant-index` | `schema` | warning | An index whose fields are a leading prefix of another index of the same table, with the same field, direction and ABBREVIATED flag, when it is not unique. Two indexes with the same fields and the same uniqueness: the later one. A unique index that is a proper prefix, a primary, word, inactive or empty index, and a difference in direction are not reported. The finding names the index that covers it. In the editor, when a workspace pass has run, it adds whether a search of the workspace chooses the index (no message when the pass cannot tell, for example with a dynamic query). |
| DF009 | `table-without-unique-index` | `schema` | warning | A table that an `ADD TABLE` of the file declares and that has no active unique index in the schema after the file. An inactive unique index does not count. The finding sits on the table name. |
| DF010 | `duplicate-dump-name` | `schema` | warning | Two tables of one database with the same `DUMP-NAME`, compared exactly: the later one, when an `ADD TABLE` or `UPDATE TABLE` of the file sets its dump name. OpenEdge loads the file and renames the later dump name (`same` becomes `same-------1`), so a dump does not use the name that the `.df` gives. Two independent `.df` files are two databases, and a table with no `DUMP-NAME` is not reported. |

### Deltas

| Code | Name | Group | Default | Reports |
|---|---|---|---|---|
| DF013 | `delta-drops-used-object` | `schema` | warning | A `DROP` or `RENAME` of a table, field, index or sequence that the code of the workspace uses (a table by a statement, a field or a table name, a field by a reference or a record statement that covers it, an index by a search that chooses it, a sequence by `NEXT-VALUE` or `CURRENT-VALUE`, counted by file). The finding sits on the name of the object, gives the count of the places and the first three. It needs a workspace pass: it is silent in `oxabl check`, which has none, and in the editor until a pass has run. The editor reports only while the dropped object is still in the schema of the last pass (an unsaved delta, or a delta that is not configured): once a configured delta is saved the next pass loads it and the rule is silent, so use `oxabl db check --against HEAD` for that case. `oxabl db check --against <base>` runs it with the uses of the base schema. The count leaves out what a gap hides (a dynamic query, a skipped statement, an include that did not expand or a file that could not be analysed can use the object), so it can be too low; a `USE-INDEX` that names an index with a field's name counts as a use of that field, so it can be too high. An object with a count of 0 gives no finding. An `ADD` and an `UPDATE` never fire. |

## Project rules (group `rcode`, opt-in, default warning)

| Code | Name | Group | Reports |
|---|---|---|---|
| BL001 | `shadowed-file` | `rcode` | A source or include file that a file of an earlier entry of `[workspace.sources].include_paths` hides: the same name, or the r-code of that name. A copy with the same bytes is not reported, and neither is a file that only `root_relative_include_paths` puts first. |
| BL002 | `orphan-rcode` | `rcode` | A `.r` file with no source of its name, beside it or on the PROPATH. |
| BL003 | `stale-rcode` | `rcode` | A `.r` file that is older than its source or an include file of it, by modification time. A checkout sets the times of its files, so they can be wrong. |

They judge the files of a project, so only `oxabl check <dir>` runs them, after the files. A check of one file, `--watch`, the editor and the MCP server do not. Each finding is on line 1 of the file that it names. They read no r-code content and need no OpenEdge.

r-code that cannot be judged gives no finding: a source of an unknown extension, a `.r` file below no entry of the PROPATH, an include that is not found, a source that is encrypted or does not parse. `[workspace.sources].rcode_only` names the directories of delivered r-code (r-code with no source by design); `$DLC` is always one. The r-code that `oxabl build` owns is not judged.

```toml
[workspace]
name = "acme"

[workspace.sources]
rcode_only = ["lib/vendor"]

[workspace.lint]
enable = ["rcode"]
```

## Deprecation rules (group `deprecation`, opt-in, preview, default warning)

| Code | Name | Group | Reports |
|---|---|---|---|
| DP001 | `deprecated-use` | `deprecation` | A use of a declaration whose doc comment says `@deprecated`: a class, a member, a routine, a variable, a table, a field, a program that `RUN` names or an include name. The message has the version and the text of the tag. |

`enable = ["deprecation"]` turns the group on; `enable = ["strict"]` does not. A use of a member inside its own class is not reported, and neither is a use in a declaration or a program that is itself deprecated. A name with more than one declaration, such as an overload, is reported only when every one says `@deprecated`.

## Other codes

These are not lint rules: `[workspace.lint]` does not configure them.

| Code | Meaning |
|---|---|
| PARSE001 | Syntax error. `oxabl format` leaves the file unchanged until it parses. |
| SEM0001 | Duplicate declaration in the same scope. |
| SEM0002 | SHARED / NEW SHARED declarations that do not match. |
| SEM0003 | BLOB or CLOB used as a local variable type. |
| SEM0004 | A member that a .NET type of the catalog (`[dotnet] catalog`), and every base type and interface of it, does not declare. A warning; only when the catalog holds the whole chain. |
| SEM0005 | A reserved word as the name of a definition. OpenEdge refuses it, but accepts it for a procedure, a method, a property and a variable member of a class. Silent where a preprocessor value or an `&IF` branch writes the name, in an include fragment, and in a file with a parse error or an include that did not arrive. |
| PREPROC002 | Unclosed `&IF` block. |
| PREPROC003 | Include depth limit exceeded. |
| PREPROC005 | Include file found but could not be read. |
| PREPROC006 | Cyclic include. |
| PREPROC007 | Unresolvable include: its symbols cannot be checked. Add its directory to `include_paths` or pass `-I`. |
| PREPROC008 | Unterminated include reference `{...`. |
| PREPROC009 | A predefined name without a value used in a condition (set it in `[workspace.preprocessor]`). |
| PREPROC010 | A part of an `&IF` condition the evaluator does not model. |
| PREPROC011 | Preprocessor expansion limit exceeded; nothing more is expanded. |
| PREPROC012 | A `~{` in an include argument that is never closed, or an argument that moves the end of an include reference when it fills a `{N}` there: it ends with `~` or holds an unclosed `{` (the compiler stops with error 374), or it holds a `}` that ends the reference early (the compiler reads the rest as code). |
| PREPROC013 | A substituted value that ends with `~`: the compiler joins it with the text after it, which oxabl does not model. |
| SCHEMA0001 | A `.df` file that does not parse. |
| SCHEMA0010 | Duplicate table across merged `.df` files (last one wins). |
| SCHEMA0011 | Duplicate field within a table. |
| SCHEMA0012 | A field type that conflicts across merged `.df` files. |
| SCHEMA0020 | An `UPDATE`, `CHANGE`, `DROP` or `RENAME` directive in a `.df` that cannot apply: an object that is not there, a rename onto a name that is taken, a drop of a field that the primary index uses or of the last index that is not a word index, a `CHANGE`, or a form the loader does not read. The directive changes nothing. |
| SCHEMA0021 | A `.df` path that is not UTF-8 (schema browser). |
| SCHEMA0030 | A schema path outside the workspace root. |
| SCHEMA0031 | Too many tables or fields (resource cap). |
| SCHEMA0040 | A schema file that maps to no database of `[workspace.preprocessor] databases` while the other files name two or more. The schema is read as one database. Name the file in `[workspace.schema.database]`. |
| SCHEMA0041 | An entry of `[workspace.schema.database]` whose key is not a file or folder of `[workspace.schema] files`, or whose value is not a listed database. The entry, or the name, is ignored. |
| SCHEMA0042 | `[workspace.schema] delta` lists two or more files for one database. That database has no delta. |
| SCHEMA0043 | Schema files of two or more databases, and `databases` lists more than 240 names, the most that OpenEdge connects. The schema is read as one database. |
| SCHEMA0044 | A name of `[workspace.preprocessor] databases`, or an alias of `aliases`, that OpenEdge refuses as a logical name: empty, more than 32 characters, no letter first, or with `.`, `/`, `\`, `{`, `}`, white space or a control character. The entry is ignored. |
| SCHEMA0045 | A name listed twice (case is ignored), an alias that is also a database name, or an alias of a name that `databases` does not list. The later or bad entry is ignored. |

The coverage warnings `PREPROC002`, `PREPROC007`, `PREPROC008`, `PREPROC009`, `PREPROC010` and `PREPROC013` do not change the exit code of `oxabl check`: a file whose only problem is a missing include exits 0. They print on stderr, also with `--json`, where they are in the `preproc` array, not in `diagnostics`.

Docs: https://docs.oxabl.org/toolchain/commands/check/
