# Hints on findings

A hint says what the author of a finding probably meant: the name they misspelled, the routine that holds the name, the parameter that does not fit. It is a guess or an added fact. It never changes the finding, its code, its severity or its place.

The inlay hints of the database (`docs/design/inlay-hints.md`) are another feature.

## Where the hint is

`Diagnostic::hint` holds the hint. `Diagnostic::with_hint` also puts it at the start of `help`, so every client that shows `help` shows the hint: the text output, `oxabl check --format json`, the MCP `check` tool and the VS Code tools that call it, and the playground. The language server does not send `help`, so it adds the hint to the message on a line of its own.

A hint is never part of `message`. A baseline entry of a finding in an include file is found by its message, and findings of one include line are folded by message, so a hint in the message would make an old baseline entry stale.

Two expansions of one include line can see different names. When their hints differ, the folded finding has none.

## Which names are clearly near

This is the rule for every hint that names a spelling. A wrong hint is worse than none, so each step drops a candidate or the whole hint.

Names are compared as ABL folds them: without case. The distance is the number of single-character insertions, deletions, replacements and swaps of two neighbours. A hyphen and an underscore are characters like any other.

| Shorter of the two names | Largest distance |
| --- | --- |
| 1 to 3 characters | none: no hint |
| 4 to 7 characters | 1 |
| 8 to 64 characters | 2 |

A candidate is not near when:

- the two names do not have the same digits in the same order (`row1` and `row2` are two names);
- the first characters differ (`iCount` and `cCount` differ by the type prefix that many projects write), unless the two names have the same length and their first two characters are swapped;
- a name is longer than 64 characters.

There is no hint at all when the written name is the start of two or more candidates: it is an ambiguous abbreviation, not a typing error.

Among the near candidates only those at the smallest distance count. One gives "did you mean `x`?". Two give "did you mean `x` or `y`?" and no fix. Three or more give no hint.

## Cost

A hint is made by the rule that makes the finding, so a rule that is off costs nothing.

A search compares at most 5,000 names. A larger set of candidates gives no hint, because a search that stops early can miss a second name at the same distance. One run of a rule compares at most 500,000 names; findings after that have no hint. The answer of a search is kept, so a name that a file misspells a thousand times is searched once. The names of the last four sets are kept too, folded, so findings that see the same names read them once. No search reads another file.

## The hints

### `undefined-symbol` (LINT0001)

First, a fact: the name is declared in this file, in a routine that does not see the use. "`cOut` is defined in procedure `p1`, not here". The variable of a `CATCH` block ends with the block: "`e` is the variable of a `CATCH` block and ends with it".

Else a near spelling, from the names that the use can see:

| Use | Candidates |
| --- | --- |
| A name in an expression | variables, parameters, properties and buffers declared before the use, in the scopes around it, and the system handles |
| The record before a field (`x.field`) and of `CAN-FIND` | buffers and temp-tables in those scopes, and the tables of the schema |
| A function call | the functions of the file |

A name that is spelled as a declaration of the file, but that the use does not see, gets no near spelling: only the fact above, when there is one.

A class name and a file name (`RUN x.p`) get no hint: their candidates are in the workspace, and a hint does not walk it. There is no hint in a file with an include that did not arrive or in a file with a parse error, because a declaration can be missing. An include file that is checked alone reports no unresolved local name, so it has no hint.

### `unknown-table-or-field` (LINT0003)

The fields of the table of the record, and for `NEXT-VALUE` and `CURRENT-VALUE` the sequences of the schema.

A table name that only a record phrase writes (`FIND FIRST custmer`) has no finding, so it has no hint. A misspelled table before a field is `undefined-symbol`'s.

### `unknown-member` (CL007)

The members of the built-in type and of its supertypes of the same kind: a method for a call with parentheses, else a property, event or enum member. A near member that is `PROTECTED` is named with that word and gets no fix, because the use cannot reach it.

For a class of the workspace, the near name is one of the members of the chain, of any kind and access.

### `signature-mismatch` (CL003)

The messages for kind, mode and type already name the argument. A count that differs names the first argument that does not fit its parameter, else the first parameter with no argument or the first argument with no parameter.

### `member-call-mismatch` (CL006)

A mode is already in the message. For types, the first argument that no overload with that number of arguments takes, with its type and the types they take there; no hint when the overloads stop at different arguments. For a count, the numbers of arguments that the overloads take.

### Handle attributes and compiler messages

No finding reports an attribute that a handle type does not have, so there is no hint. Messages of the OpenEdge compiler get no hint.

## The fix "Change to `x`"

A spelling hint with exactly one candidate has the quick fix "Change to `x`" (`docs/design/quick-fixes.md`). It goes through the fix engine and its token guard like every fix. It is not preferred: it is a guess, so `oxabl check --fix` never applies it and an editor applies it only when the person chooses it. A fix never edits an include file.
