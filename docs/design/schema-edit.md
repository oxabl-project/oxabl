# The `.df` edit engine

`oxabl_schema::plan_edits` changes a `.df` text with the smallest text edits that make a change. A tool that sets an attribute, renames a table or removes a field must not rewrite the file: a comment, a blank line and an attribute the tool does not name stay as they were. The engine works on the lossless tree (`docs/design/schema-tree.md`) and writes with the layout of the printer (`docs/design/schema-print.md`).

The code is in `crates/oxabl_schema/src/edit/`:

| File | Content |
|---|---|
| `mod.rs` | The types: `DfEdit`, `ObjectRef`, `TextEdit`, `EditPlan`, `Untouched`, `EditError` |
| `plan.rs` | `plan_edits`, `apply_text`, the trailer count |
| `index.rs` | The index of the tree: the directive of each object, the places that name it, the text that holds a name |
| `text.rs` | Where a line ends, which bytes a removal takes, the line end of a file |
| `model.rs` | `apply_model`, the same edits on a loaded model |

The formatter is in `crates/oxabl_schema/src/format.rs`.

## The edits

Each edit names its objects as the text the tree was read from names them. The edits of one plan do not depend on each other: the plan is made over the original bytes.

| Edit | Text edit |
|---|---|
| `SetAttribute` | Replaces the attribute with the keyword, from its keyword to its last token. When the directive has none, adds `\n  KEYWORD value` at the end of the line of the last attribute. A comment on that line stays in front of the new line. The same text makes no edit. |
| `RemoveAttribute` | Removes each attribute with the keyword. An attribute alone on its lines takes its lines. A comment after it stays. An attribute that shares its line takes itself and the white space around it. |
| `AddDirective` | Inserts the text after the `ADD` of `after`, with a blank line before it. With `None` it goes before the trailer, after a blank line. The text must be whole directives with no trailer and no parse error. |
| `RemoveDirective` | Removes the `ADD` of the object with the blank lines after it. A table also removes the `ADD FIELD` and `ADD INDEX` of the table. An `UPDATE` or `DROP` that names only the object goes too. |
| `Rename` | Replaces each quoted name that names the object (see the table below). |

An object is found through the names of the header of its `ADD` directive. A name matches in any ASCII case. A file with no `ADD` of the object is `NotFound`, and one with more than one is `Ambiguous`. A text with a `SCHEMA0001` error is `Unparsed`: its directives are not certain.

Two keywords that write one attribute (`MANDATORY` and `NULL-ALLOWED`, `CASE-SENSITIVE` and `NOT-CASE-SENSITIVE`) are one attribute for a set and a remove. A keyword that may repeat (`INDEX-FIELD`, `TABLE-TRIGGER`, `FIELD-TRIGGER`) has no one value to set, so a set of it is `RepeatedKeyword`; a remove takes each line of it.

The attribute that a set writes is checked first: read after the header of an object of its kind, it must give one attribute with the keyword, and nothing else.

## The places of a name

The table is `roles` in `index.rs`. Each name of a header has a role.

| Directive | Names |
|---|---|
| `ADD`, `UPDATE`, `DROP` `TABLE "t"` | `t` is the table |
| `ADD`, `UPDATE`, `DROP` `FIELD "f" OF "t"` | `f` is a field of `t`, `t` is the table |
| `ADD`, `UPDATE`, `DROP` `INDEX "i" ON "t"` | `i` is an index of `t`, `t` is the table |
| `ADD`, `UPDATE`, `DROP` `SEQUENCE "s"` | `s` is the sequence |
| `ADD CONSTRAINT "c" ON "t"` | `t` is the table |
| `RENAME TABLE "a" TO "b"` | `a` and `b` are the table |
| `RENAME FIELD "a" OF "t" TO "b"` | `a` and `b` are fields of `t`, `t` is the table |
| `RENAME INDEX "a" TO "b" ON "t"` | `a` and `b` are indexes of `t`, `t` is the table |
| `RENAME SEQUENCE "a" TO "b"` | `a` and `b` are the sequence |
| `INDEX-FIELD "f"` of an `ADD` or `UPDATE` `INDEX` of `t` | `f` is a field of `t` |

A rename edits every token of the table that names the object. So a rename of a field of `Customer` changes the `INDEX-FIELD` lines of the indexes of `Customer` and no line of another table. The `TO` name of a `RENAME` is a name like the others: it is edited when it is the name of the object, and it is not when the object has the name before the rename.

Two kinds of text can hold a name and are never edited. They are listed in `EditPlan::untouched` with the reason, and a caller shows them:

- The value of a `VALEXP`, a `VALMSG` or a `VALMSG-SA`, and the procedure name of a trigger. They are ABL text or file names. The engine does not read them, so it reports each one that has the name as a word, in any case. A `VALEXP` is also reported when it holds a proper start of the name, because ABL takes an abbreviated name. Each place has a reason that tells a `VALEXP` from a `VALMSG` (`VALEXP_REASON`, `VALMSG_REASON`), and `untouched_names` reads the places of a tree that has no directive of the object.
- An annotation (`@name(...)`), and the header names of a directive that no row of the table lists (`CHANGE`, `ADD DATABASE`).

A removal lists the other places that still name the removed object: the `INDEX-FIELD` lines of other indexes, a `RENAME` of it, and the same words in text. They are not edited, because the right change depends on what the caller wants.

A rename to a name that is not a schema name (`check_schema_name`) is `InvalidName`. A rename to the name of another object of the same table (or of the same kind, for a table and a sequence) is `NameTaken`. A change of case only is allowed.

`NameTaken` reads the `ADD`, `UPDATE` and `DROP` directives. A file with `RENAME` or `UPDATE` directives names an object through the names that the file gives it in turn (`RENAME TABLE "t" TO "u"`, then `UPDATE FIELD "f" OF "u"`), and the index of objects links a name to the object that its `ADD` makes, not to these. So a plan that holds a rename is checked by the loader: the text before and the text after are loaded, and when the new text gives a diagnostic that the old one did not (counted by code), the plan is `ChangesTheLoad` with the message of the diagnostic. The check costs two loads of the text of the file. A plan with no rename is not loaded, because the other edits are made on the `ADD` of the object and change nothing that a later directive names.

## The plan

- `plan_edits` sorts the edits by their start. Two edits that share a byte are `Overlap`, and the engine never merges them. Insertions at one place do not overlap: they keep the order of the edits that made them, except that a line added to a directive goes before a directive added after it. A plan of more than 10,000 edits, in the list or after the expansion of a rename, is `TooMany`.
- `apply_text` makes the new text. An edit that does not fit the text (the plan of another text) is not made, so a wrong plan never panics.
- A file with CRLF line ends gets CRLF in what the engine writes. A line feed inside a quoted value is a value and stays as it is.

## The trailer

When the text has a trailer whose count was right for the text before it, the plan adds one edit of the count: the count of the text before the trailer, after the edits, in the width the count had. The rule is the one of the printer (`trailer_count`): the bytes of the file through the first `.` of the trailer and its line feed (step TR01). A count that was not right before the edits stays as it is, and the plan lists it in `untouched`. OpenEdge loads a file with a wrong count (steps TR02 and TR04: `load_df.p` never reads it), so leaving it loses nothing and hides nothing. A text with no trailer gets none, and OpenEdge loads such a text too (step TR03). The formatter (see "Format" below) makes the count again, because a format is a request for the canonical file.

## The model side

`apply_model` makes the same edits on a loaded `Schema`. It is the oracle of the property test, and it takes its values from the parser:

- A set is read as an `UPDATE` directive of the object, through the loader's own patch.
- A remove gives the value of an object that has no such attribute. A keyword that the grammar does not know is an extra of a field.
- An added directive is read by `parse_df`, and each object goes in the place that its directive has in the file: after the objects of its list whose directive is at or before the anchor.
- A rename changes the object and the `INDEX-FIELD` names of its table.

An `ADD` reads an empty text (`LABEL ""`) as an empty value and an `UPDATE` as a cleared one. The oracle reads the `UPDATE` form, so the property test leaves the empty text out.

## Tests

- `tests/edit.rs`: a golden for each kind of edit, the places of a rename, the errors, the trailer, the line end.
- `tests/edit_property.rs`: 500 seeds. Each picks a printed schema (the Sports2000 fixture, the printer's fixtures and a small schema), makes one to four random edits, and checks that the text loads to the model of `apply_model` (through the printer and, with the `test-support` feature, `model_text`), that the new text loads with no diagnostic, and that the trailer count is right. A failure prints the seed and the edits; `OXABL_EDIT_SEED=<n>` runs one seed. The test fails when fewer than 300 seeds give a plan or a kind of edit is rare.

## Format

`oxabl_schema::format_df` makes a `.df` text canonical: the layout of the printer, from the tokens of the text. The CLI is `oxabl format x.df`; the editor part is in the language server (`docs/design/df-documents.md`).

```text
pub enum DfFormat { Unchanged, Formatted(String), Refused(String) }
pub fn format_df(text: &str) -> DfFormat
pub fn df_parse_problem(text: &str) -> Option<String>
```

### What is reprinted

Each directive of the table below is printed again. The header is on one line, with its words in upper case, and a field or an index ends its header with a space, as the dump does. Each attribute is on its own line with two spaces. A value is copied as written, token by token: the format changes no value and no quoting. A blank line separates two directives.

| The directive | What the formatter does |
|---|---|
| `ADD`, `UPDATE`, `DROP` or `RENAME` of a table, field, index or sequence, with a header of the known shape and attributes that the object knows | Reprinted |
| It has a comment inside, or a comment at the end of its last line | Kept byte for byte |
| An attribute has a value of no form (`Other`), a keyword the object does not know, or a keyword that takes a value and has none | Kept |
| A value goes on in the next line, two tokens touch with no white space between them, or the header has a word that no form of the header has | Kept |
| `CHANGE`, `ADD DATABASE`, `ADD CONSTRAINT`, an annotation, text before the first directive | Kept |

The last three rows hold what the loader reads by its line layout: it reads a value only to the end of its line, a text attribute with no value takes the word at the start of the next line, and `"a"TABLE-TRIGGER` is not two tokens to it. A reprint of such a directive would change what it means.

The attributes are in the order of the printer. The order is read from the printer itself, from an object that sets each attribute the model keeps, so the two cannot disagree. A keyword that repeats (`INDEX-FIELD`, `TABLE-TRIGGER`, `FIELD-TRIGGER`) keeps its order, and so do two attributes of the same keyword. `NULL-ALLOWED` and `MANDATORY`, `NOT-CASE-SENSITIVE` and `CASE-SENSITIVE` are one attribute: they keep their order, because the last one wins. An attribute that the printer never writes (the ones the model drops) goes after the others.

The trailing space of an `INDEX-FIELD` line and of a `TABLE-TRIGGER` line of an `ADD` is the dump's, and the Sports2000 dump has two lines without it. The formatter writes it on every such line.

### The lines between directives

A comment between directives stays on lines of its own, at the start of its line. Runs of blank lines are one blank line. A comment that sits directly under a directive or directly above one stays there. The text before the first directive has no blank line at its start. A text with no trailer ends with one blank line, as the printer's text does.

A text that mixes `\r\n` and `\n` line ends is left as it is: a directive that is kept holds its own, so no one line end would make a second format give the same text. A text with a byte that no token reads between two directives (a `'`) is left as it is too.

### The trailer

The count is made again by the rule of the printer (`trailer_count`, step TR01): the bytes through the first `.` of the trailer and its line feed, in the width it had. The rest of the trailer is copied. A trailer with no count that is a number is copied as it is. With CRLF line ends the count is still the length of the text plus 2; OpenEdge never reads the count (step TR05), and a dump made on Windows has not been measured. The plan counts the bytes of the UTF-8 text; a file in another encoding is counted again by `oxabl format` with `recount_trailer`.

### The guard

The model of the output must be the model of the input. The check reads both texts with the loader, and compares the printed schema, the directives of a delta (each with the attributes it sets, without its place) and the diagnostics (code and message, without their places). If they differ, the answer is `Refused("the formatted text would change the schema")` and nothing changes. A `SCHEMA0001` error in the input gives `Unchanged` before any of this: `df_parse_problem` gives its message, and the CLI prints it.

The unit test in `format.rs` shows that the guard refuses a changed value of an `ADD`, of an `UPDATE` and of a `RENAME`, and a text that the loader would read with another diagnostic, and that it does not refuse a change of white space.

### The CLI

`oxabl format x.df` formats a file named on the command line, with `--check` and `--stdout` as for ABL. The file is read and written through the same decoding as an ABL file, so a single-byte encoding set in `oxabl.toml` keeps its bytes. A directory walk does not take `.df` files: `oxabl format --check .` in a CI does not change.

`format_df` is checked by:

- `tests/format_df.rs`: the golden `fixtures/format/messy.input` and `messy.formatted` (named with no `.df` extension, so that no list of the repository's `.df` files takes them), the printer's own fixtures unchanged, the Sports2000 dump (two trailing spaces and the count), a fixed point and the same model for every `.df` file of the repository, each row of the table above, the line ends, and 300 damaged texts that never panic and give a fixed point with the same model when they format.
- `fuzz/fuzz_targets/df_format.rs`: the same, on any bytes.
- `crates/oxabl/tests/cli_tests/format_df_cli.rs`: the command.
