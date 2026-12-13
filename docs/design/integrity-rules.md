# Integrity and style rules

These rules read the fields that each statement of a program reads and writes (`oxabl_effects`, `docs/design/field-effects.md`) and compare them with the loaded schema. They find records that break the schema at run time, and names that a schema change can break.

| Code | Name | Group | Default | Reads |
|---|---|---|---|---|
| IG001 | `create-misses-mandatory` | `strict.integrity` | warning, preview | a `CREATE` that leaves a mandatory field at `?` |
| IG002 | `create-misses-unique-key` | `strict.integrity` | warning, preview | a `CREATE` that leaves every field of a unique index at its initial value |
| IG003 | `valexp-bypassed` | `strict.integrity` | warning, preview | an assignment, `BUFFER-COPY` or `IMPORT` that skips the `VALEXP` of a field |
| ST001 | `abbreviated-schema-name` | `style` | warning, preview | a table or field name written as a proper prefix of its schema name (has a fix) |

Every rule here is opt-in. `enable = ["strict"]` turns on `strict.integrity`. The `style` group is separate, as the `schema` group is: `enable = ["strict"]` does not turn it on.

A rule fails closed. A fact that the model cannot see gives no finding: a dynamic access, a call, an unexpanded include, a skipped statement, a recovered parse, a table that the schema does not have, a trigger that the schema does not show. The rules report only on tables of the loaded schema, never on temp-tables, and are silent when no schema is loaded.

How a rule asks for the field facts: it reads `FileEffects::field_uses()` and `FileEffects::record_uses()` through the public API of `oxabl_effects` and nothing else.

## The window of a created record

IG001 and IG002 judge a record from its `CREATE` to the point where the database checks it. This span is the window (`rules/integrity_support.rs`).

- The window starts at the end of the `CREATE` statement.
- An `INSERT t` is a `CREATE` that also reads the fields of the record from the user: its window includes the statement itself, so `INSERT t` assigns every field and `INSERT t EXCEPT f` leaves `f`. A finding for it names `INSERT t`.
- It ends at the first of: the end of the block that holds the scope of the buffer, the next `CREATE` of the buffer, `RELEASE` of the buffer, `VALIDATE` of the buffer.
- It is not path-sensitive. An assignment on any branch of the window counts. The rule can miss a case. It never reports a field that the window assigns on some path.
- The fields that the window assigns are: each assignment target of the buffer (`t.f = 1`, `ASSIGN`, `UPDATE`, `SET`), the list of a `BUFFER-COPY` or `IMPORT` into the buffer (`EXCEPT` and `USING` lists are read), and an `UPDATE t`, `SET t` or `ASSIGN t.` of the whole record (its `EXCEPT` list is read). A `BUFFER-COPY` assigns the fields that its source has: a target field that the source lacks is not assigned. A `BUFFER-COPY` from a source that the model does not know makes the unit unknown, and the rules give no answer. An assignment of `?` counts. A table written as an abbreviation (`thin.f` for `thing.f`) is that table's buffer.

A window gives no answer, and the rule is silent, when:

| Cause | Why |
|---|---|
| the file is not judged: a recovered parse, an include that did not expand (the scope analysis gives no unknown for it, so the rule reads `AnalysisContext::elided_includes`), past the work budget | a statement that the model does not see may assign the field |
| the unit has a dynamic access to a table or a field, a skipped statement, an unexpanded include, a recovered parse, or is past the work budget | the same |
| the window holds a call (`RUN`, a function or a method) | the callee may assign the buffer (MM02) |
| the window holds a `WAIT-FOR`, `APPLY` or `PROCESS EVENTS` | these run the triggers of the file, and a trigger can assign the buffer, as a callee can |
| the window holds a `DELETE` of the buffer | the record is gone before it is written (MM05) |
| the window holds an `UNDO` | the create is undone (MM06) |
| the scopes of the buffer are not known | the end of the window is not known; this includes a buffer that goes to a call as a `BUFFER` argument |
| the table has a `CREATE` trigger | the trigger may assign the fields (UK04). A `WRITE` trigger is no cause: the mandatory and unique checks run before it (WT01, WT02) |
| the file has an `ON CREATE OF t` trigger for the table (`t` is the table, a buffer of it, or an abbreviation) | a session trigger is the same unknown as a schema `CREATE` trigger |
| the file has an `ON ASSIGN OF t.f` trigger, and the window assigns `f` | the trigger runs at that assignment and may assign any other field. A window that leaves `f` alone does not run it |
| the file is an include that is read alone, and the buffer has the scope of its main block | the including file decides where the scope ends |

The record is checked at `RELEASE` and `VALIDATE`: they end the window, and they do not make it silent (MM07, MM10).

The rules do not see a trigger that another procedure defines, such as `ON CREATE OF t` in a persistent procedure, and an `UNDO` that a called routine does. A trigger that the file itself defines is seen. They are in preview for this reason.

## OpenEdge results

The rows come from OpenEdge 12.8.9, each on a fresh empty database. The test of a rule asserts each row. A case that no run decided gives no finding, and its test says `pending OpenEdge confirmation`. No row of the integrity rules is pending.

### IG001 `create-misses-mandatory`

A table `t` has a field `f` that is mandatory and has `INITIAL ?`.

| Id | Program | Result | Rule |
|---|---|---|---|
| MM01 | `CREATE t. t.g = 1.` in a transaction | 110 at the end of the transaction | reports |
| MM02 | `CREATE t. RUN setf.` (the procedure assigns `t.f`) | runs | silent |
| MM03 | `BUFFER-COPY src TO t` | runs | silent |
| MM04 | `BUFFER-COPY src EXCEPT f TO t` | 110 | reports |
| MM05 | `CREATE t. DELETE t.` | runs | silent |
| MM06 | `CREATE t. UNDO, LEAVE.` | runs | silent |
| MM07 | `CREATE t. RELEASE t.` | 110 at the `RELEASE` | reports |
| MM08 | `CREATE t. ASSIGN t.f = ?.` | 275 at the `ASSIGN` | silent: another error |
| MM09 | a loop of `CREATE t`; only the second run assigns `f` | 110 at the end of the first iteration | silent: an assignment on one branch counts |
| MM10 | `CREATE t. VALIDATE t. t.f = "x".` | 110 at the `VALIDATE` | reports |
| WT01 | `t` has a `WRITE` trigger that sets `f` when it is `?`; `CREATE t.` | 110 at the end of the transaction: the check runs before the `WRITE` trigger | reports |
| WT03 | as WT01 with `VALIDATE t.` | 110 at the `VALIDATE` | reports |

The finding sits at the `CREATE` statement. It names up to 5 fields and the count of the rest.

### IG002 `create-misses-unique-key`

| Id | Program | Result | Rule |
|---|---|---|---|
| UK01 | two transactions each `CREATE u1.` (`k` integer `INITIAL "0"`, unique) | 132 at the end of the second | reports |
| UK02 | the same, `k` has `INITIAL ?` | runs | silent: records with `?` in a unique index do not collide |
| UK03 | `u3` unique `(a, b)`, `b` has `INITIAL "0"`: `a = 1`, `a = 2`, `a = 1` | 132 only for the equal `a` | silent when any field of the index is assigned |
| UK04 | as UK01, a `CREATE` trigger assigns `k = NEXT-VALUE(s)` | runs | silent: the table has a `CREATE` trigger |
| UK05 | `c` character `INITIAL ""`, unique | 132 | reports |
| WT02 | `u` has a `WRITE` trigger that sets `k = NEXT-VALUE(s)` when it is 0; two `CREATE u.` | 132 at the second | reports: a `WRITE` trigger does not silence the rule |

The rule reports an index when every field of it is left, and every field of it starts at a stated value other than `?`. A field whose initial value the `.df` does not state is not judged: the default depends on the data type, and the model does not guess it. An inactive index and a word index are not judged. The finding sits at the `CREATE` statement and names up to 3 indexes with their fields. The data decides whether a second record exists, so a program that makes one record of a kind is reported too: the rule is in preview.

### IG003 `valexp-bypassed`

A table `v` has an integer field `f` with `VALEXP "f > 0"` and `VALMSG "f must be positive"`. A table `w` has the table `VALEXP "w.g > 0"`.

| Id | Program | Result | Rule |
|---|---|---|---|
| VX01 | `ASSIGN v.f = -1.` | runs, no message | reports |
| VX02 | `v.f = -1.` | runs, no message | reports |
| VX03 | `BUFFER-COPY src TO v` (`src.f = -1`) | runs, no message | reports |
| VX04 | `v.f = -1. VALIDATE v.` | runs, no message: `VALIDATE` does not run the field `VALEXP` | reports: a later `VALIDATE` does not silence it |
| VX05 | `SET v.f.` from a file holding `-1` | the `VALMSG` | silent: the statement validates |
| VX06 | `ASSIGN w.g = -1.` then `DELETE w.` | no message at the assign; at the delete the `VALMSG` and the delete is undone | silent: a table `VALEXP` is the validation of a `DELETE` |
| VX07 | `IMPORT v.f.` from a file holding `-1` | runs, no message | reports |
| VX08 | `RAW-TRANSFER src TO r.` then `RAW-TRANSFER r TO v.` (`src.f = -1`) | runs, `v.f = -1` | reports |
| VX09 | `RAW-TRANSFER src TO v.` (buffer to buffer) | runs, `v.f = -1` | reports |
| VX10 | `IMPORT v.` (whole record) from a file holding `-1` | runs, `v.f = -1` | reports |

The rule judges the `VALEXP` of fields only. `UPDATE` and `PROMPT-FOR` are silent as `SET` is. The screen form of `ASSIGN` (`ASSIGN v.f.`, a field with no `=`) is silent too: it moves the value that a `PROMPT-FOR` read and checked. No run decided it: pending OpenEdge confirmation. `ASSIGN v.f = x` stays VX01. The finding of a field sits on the field. The finding of a `BUFFER-COPY`, a `RAW-TRANSFER` into a record or an `IMPORT` of a whole record sits on the buffer and names up to 3 fields. The rule reads `FieldUse` writes of kind assign, and the `BUFFER-COPY` target, `RAW-TRANSFER` target and `IMPORT` of `RecordUse` with its field list. It needs no window and no other statement of the unit: the write is the finding.

### ST001 `abbreviated-schema-name`

A name that the program writes as a proper prefix of the schema name compiles while one name has the prefix. A new field or table with the same prefix makes it ambiguous, and the program fails to compile or means another field. The rule reports each such name and offers one preferred fix, `Write <name>`, which replaces the written name with the schema spelling. `oxabl check --fix` applies it.

| Id | Program | Result | Rule |
|---|---|---|---|
| AB01 | `DISPLAY customer.CustNa.` | compiles | reports |
| AB02 | `DISPLAY customer.CustN.` (a prefix of two fields) | refused, 3509 | no finding: the name resolves to no field |
| AB03 | `DISPLAY CustNa.` (unqualified) | compiles | no finding yet: the scope analysis does not resolve a bare word that is only a prefix of a field |
| AB04 | `DISPLAY Cust.` | compiles, but decides nothing: `Cust` is also an abbreviation of the table `customer` | no case |
| AB05 | `DISPLAY customer.R.` | compiles: any proper prefix is an abbreviation | reports |
| AB06 | `FIND FIRST cust NO-LOCK.` | compiles | reports the table |
| AB07 | `FIND FIRST custo NO-LOCK. DISPLAY custo.CustNa.` | compiles | reports the field and the table |
| AB08 | `DEFINE BUFFER b FOR cust.` | compiles | reports the table |
| AB09 | `FIND FIRST customer WHERE customer.CustNa = "x" NO-LOCK NO-ERROR.` | compiles | reports |
| AB10 | `ASSIGN customer.CustNa = "x"` in a transaction | compiles | reports |
| AB13 | a temp-table field `CustName`; `DISPLAY tt.CustNa.` | compiles | silent: a temp-table is not a schema name |

AB11 and AB12 (a delta that adds a field or a table) are the cases that the usage index and DF012 judge: the exact name wins over a longer one, and a name that stays a prefix of one field still compiles.

A table name is reported where the file writes it as a table: a read, a `DEFINE BUFFER b FOR t`, the qualifier of a field, and the buffer of `CREATE`, `DELETE`, `RELEASE` and the other statements that name a record. It is not reported for a name that the file declares as a temp-table or a buffer (`DEFINE BUFFER bc FOR cust` of a temp-table `cust` is a buffer of the temp-table, and the fix would change the program), and not for a qualifier that is the name of a buffer. It is not reported as a table name when the file declares a temp-table, a work-table or a buffer with the full name of the table (`DEFINE TEMP-TABLE customer`, `DEFINE BUFFER customer FOR ordhead`): the declared name hides the table, nothing says which of the two `cust` means, and the fix would write a name that the file defines. This is not decided by an OpenEdge run, so the rule stays silent.

The rule reads `FieldUse::abbreviated` and `TableNameUse::abbreviated` of the effects of the file, through the public API. It needs a loaded schema and a file that is judged: the same gate as IG001 to IG003 (no scope unknown, no recovered parse, no include that did not arrive, because the missing text may define the name as a temp-table, and the fix would then change the program). The fix has one edit, in the own text of the file that holds the name. There is no fix for a name in an include file or in text that a preprocessor value wrote, and none for a bare word when the file declares the full name (a variable of that name wins over the field). The finding stays in both cases.

## Cost

A rule reads the effects of the file once. `Facts` collects the stops, the deletes, the calls, the `UNDO` tokens and the assignments of the file in one pass, and sorts them. Each window is a binary search and a walk over the entries of its own window. The windows of one buffer do not overlap, so a file of N creates costs O(N log N). The scope of a buffer is found with a sorted list of its scopes and the scope around each one, so a buffer with many scopes costs a lookup for each `CREATE`. The scaling test of `crates/oxabl_lint/tests/integration/integrity.rs` counts the entries that a window walks and the scopes that a lookup meets, at 1,000 and at 2,000 creates.
