# Refactorings: extract variable and inline variable

Status: design of record for the `refactor.*` code actions.

A refactoring never changes what a program does. A refactoring that oxabl cannot show to be safe is not offered. A wrong edit is much worse than a refusal, so each rule below is an allow-list: a form that the list does not name is refused.

| Action | Kind |
| --- | --- |
| Extract variable | `refactor.extract.variable.oxabl` |
| Inline variable | `refactor.inline.variable.oxabl` |

There is no `oxabl` command for them yet.

## Layers

- `oxabl_pipeline::refactor` holds all the logic. It takes a `LintPipeline`, the text of one file and a byte range, and gives edits, a reason, or nothing ("this is not a place for the action").
- `oxabl_lsp` holds one provider in the code action handler (`docs/design/code-actions.md`). It turns the edits into a `CodeAction` and logs a reason. It works only for a request that names a kind or that the person invoked, so a light bulb request does no analysis.
- The client has no text rule.

Both actions read one compile unit: the expanded text, its tree and its semantic model. No workspace index is read. A name that only another file declares has no type here, so it is refused.

## Both actions

| Rule | Reason |
| --- | --- |
| No include file (`.i`), no preprocessing failure, no parse error | Another file can use the text, or the tree is not the program |
| Each statement that is read or edited is the same text in the file and in the expansion | An include or a preprocessor name can write a part of it |
| No edited statement is inside `&IF` | The other branch is not analysed |
| The new text has no finding that the old text did not have | A last guard against a change that the other rules miss |

## Where an expression can move

Extract moves an expression to the line before its statement. Inline moves the value of a variable to the places that read it. Both use this table.

| Rule | Reason |
| --- | --- |
| The statement is directly in a block: the main block, `DO`, `REPEAT`, `FOR`, a routine, a trigger, `CATCH` or `FINALLY` | A `THEN`, `ELSE`, `WHEN` or `OTHERWISE` statement needs a new `DO` block to take a second statement |
| The expression is in: the value of an assignment, the value of an `ASSIGN` of one pair, the condition of `IF`, the value of `CASE`, the value of `RETURN`, an `INPUT` argument of `RUN`, or an argument of a call statement | The statement evaluates these once, when it starts. `WHILE`, `DO ... TO`, `BY` and `WHERE` run again. `DISPLAY`, `MESSAGE` and `PUT` choose a format from the written expression |
| No `NO-ERROR`, no `WHEN`, no `+=` or `-=` | An error would no longer be caught, or the value is not evaluated in each run |
| Not below `AND`, `OR`, a branch of `IF ... THEN ... ELSE`, or `CAN-FIND` | oxabl does not assume that ABL evaluates these |
| No call, method call, attribute, `NEW` or `CAN-FIND` in any other part of the statement | It can change a value that the moved expression reads. oxabl assumes no evaluation order, so a part after the expression counts too |
| If the moved expression has a call: each other part is a literal, and an assignment target is a plain variable | The call can change what another part reads, or which record a target names |
| A bare name or field is not moved into or out of the argument of a call, and neither is an element or an attribute that is the whole argument | The parameter can be `OUTPUT`, or the argument can be a name and not a value |
| A value that can raise an error is not moved into or out of an argument, at any depth, of a call, unless each call above it is of a built-in function that oxabl knows, a method or `NEW`. `RUN` is allowed. `DYNAMIC-FUNCTION`, `SUPER` and a name that does not resolve are not | An error in an argument of a user-defined `FUNCTION` does not leave the block |
| A value that calls a `FUNCTION` with an argument that can raise moves only from or to the value of an assignment, the condition of `IF` or the value of `CASE`, and not below a call or an index | OpenEdge goes on after such an error, and only these places were measured |

A call is each function call, built-in or not.

An error of an expression leaves the block: the statement after it in the same block never runs, so a value that can raise can move to the line before its statement. OpenEdge 12.8.9 showed this for 67 programs with 5 kinds of error (`MODULO 0`, an element outside its array, a failed conversion, `ENTRY` out of range, a field with no record), in the main block, `DO`, `REPEAT`, `FOR EACH`, `DO TRANSACTION`, each `ON ERROR` phrase, a procedure, a function, a method, a trigger, `CATCH` and `FINALLY`, also when the caller has `NO-ERROR`, with and without `BLOCK-LEVEL` and `ROUTINE-LEVEL`.

An argument of a user-defined `FUNCTION` is the exception. With `n[i]` outside its array, the next statement runs after `q(n[i]).`, `x = q(n[i]).` and `x = q(n[i]) + 1.` (`x` is `?`), also in a `DO`. In `x = q(q(n[i])).` the outer call runs with `?`. `IF q(n[i]) = 1 THEN` and `CASE q(n[i]):` run the rest of the statement with `?`, and `x = n[q(n[i])].` gives `?`. The error does leave the block from `o:m(n[i]).`, `x = o:m(n[i]).`, `NEW K():v(n[i]).`, a method of the own class by its bare name, `RUN p (n[i]).`, `h:FIND-FIRST(...)`, `LENGTH(STRING(n[i]))` and `o:P = n[i].`.

Some calls print a message and raise nothing (`THIS-PROCEDURE:NUM-FIELDS`, a `DYNAMIC-FUNCTION` that is not there, `SQRT(-1)`): the value in place and the value in a variable gave the same result. When two parts of one statement can raise, a move can change which error comes first. The statement fails in both forms.

The type that the semantic pass gives to an operator or to `IF` can come from one operand. Each operand of arithmetic and each branch of `IF` must have a type, and the two branches the same type.

## Types

The type of the variable is the type that the semantic pass gives. No type, an array, `HANDLE`, `COM-HANDLE`, a class, `LONGCHAR`, `CLOB`, `BLOB`, `RAW` and `MEMPTR` are refused.

| Type | Rule | Reason |
| --- | --- | --- |
| `INTEGER` arithmetic | Declared `INT64`; refused anywhere in an argument of a method, `NEW`, `RUN` or a call that is not of a `FUNCTION`, except in the index of an element | The arithmetic can be wider than `INTEGER`; a different static type can select another overload |
| `DECIMAL` | Refused when the result of a function or method is the value or an operand of it | A `DECIMAL` variable keeps 10 decimal places. OpenEdge rounds a literal and the result of each operation to 10 places too, also inside an expression (12.8.9). What a function or method gives is not measured |
| `CHARACTER` | Refused when the file or the schema declares a case-sensitive value that can reach it, and when the value reads a `LONGCHAR` or `CLOB`. `+` is allowed only when the statement stores the result, joined with other text or not, in a `CHARACTER`. A `SHARED` variable, or a field in a file with `SHARED`, is refused | A new variable compares without case; the result of `+` can be longer than a `CHARACTER` value holds; another file declares what a `SHARED` name is |
| `LOGICAL`, `DATE`, `DATETIME`, `DATETIME-TZ`, `INT64`, `ROWID`, `RECID` | Declared as is | |

## Extract variable

The selection, without white space at its ends, is one whole expression. A selection inside one pair of parentheses of an expression counts as that expression. A selection that is not one expression gives no action and no reason.

The edit puts two lines directly before the statement, with its indentation, and the new name at the selection:

```
DEFINE VARIABLE newVariable AS INT64 NO-UNDO.
newVariable = a + b.
x = newVariable.
```

The declaration goes directly before the statement, not in a declaration block: one rule, no search for a block, and the value is next to its use. The keywords follow `[format] keyword_case`. The name is `newVariable`, then `newVariable2` and so on: the first that the file does not write and that no field of the schema has.

LSP has no standard way for a code action to start a rename, so the person starts it.

A statement that holds `ACCUM` or `ACCUMULATE` gets no extract: `ACCUM` names an expression of an `ACCUMULATE` by its text.

## Inline variable

The cursor is on a local variable or in its declaration.

| Rule | Reason |
| --- | --- |
| A `DEFINE VARIABLE` in the main block or a routine: not `SHARED`, not a class member, no `EXTENT`, `LIKE`, `DECIMALS` or `CASE-SENSITIVE` | Other code reaches it, or its type is not the type of the value |
| Each place in the file that writes the name is a reference that the model resolves to this variable | An include, a preprocessor branch or a text that the model does not read would keep the name |
| One assignment, of the whole variable, and each read in a later statement of the same block | Each path to a read passes the assignment |
| The type of the value is the type of the variable, by the table above | Else the assignment converts the value |
| Between the assignment and the last read: only declarations and assignments of call-free values to other variables that the value does not read | Nothing else can be shown to keep the value |
| No declaration between them has a name that the value writes | A new name can change what the value means |
| No `&IF` around a read or between the assignment and a read | The other branch is not analysed |
| The overload rule of the table "Types" holds at each read | A value has a static type of its own, which can differ from the type of the variable |
| A value that can raise an error has one read, and only declarations before it | It runs once, it reads the same data, and no other assignment comes before its error |
| The declaration and the assignment are alone on their lines, with no comment | A comment would lose its subject |
| At least one read | With no read, inline is a removal of code, which is another action |

A value can raise an error when it has a call, a field, an element or arithmetic (`+ - * / MODULO` and unary minus: a division by 0, an overflow of `INT64` or `DECIMAL`, a `CHARACTER` over 32,000 bytes, a date out of range). The one exception is `+`, `-` or `*` of two `INTEGER` names or literals, which cannot overflow an `INT64`.

The value replaces each read, in parentheses unless it is a literal, a name, a field, a subscript or a call. The declaration and the assignment are removed.

## Left for later

Each other refactoring of issue #452 needs its own issue and design: extract procedure, function or method; inline a routine; change a signature. Possible wider forms of these two actions: a `DO` block for a `THEN` statement, `DISPLAY` and `MESSAGE` items, a list of built-in functions with no side effect, and a `DECIMAL` result of a function or method once a compiler run records how many places it has.

`crates/oxabl/tests/build_openedge/refactor.rs` holds the facts of this document as pairs of programs, one with the value in its statement and one with the value in a variable. The statements that go on after an error in the argument of a `FUNCTION` run alone, so that the test tells when a later OpenEdge changes this. It is opt-in and needs a real AVM (`docs/overview.md`, "Testing against a real AVM").
