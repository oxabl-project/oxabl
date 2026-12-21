# The lossless `.df` tree

`oxabl_schema::parse_df_tree` reads a `.df` text into a tree that keeps every byte. The model that `parse_df` gives (tables, fields, indexes, sequences) drops the comments, the white space, the triggers, the delta directives and every attribute it does not know. A tool that changes one attribute of a `.df` must keep all the rest. The tree gives it the places to change.

The tree is built only for a caller that asks. `parse_df` stays the fast path and its allocation budget does not move (`crates/oxabl_bench/tests/alloc_budget.rs`).

## One tokenizer, one model parser

- The tokenizer is `Tokenizer<const TRIVIA: bool>` in `src/token.rs`. `Tokenizer<false>` is the tokenizer of `parse_df`. It drops white space, comments and the byte order mark. `Tokenizer<true>` also gives them as tokens, so the tokens cover the text with no gap.
- The model parser is the one parser in `src/parser.rs`. The tree does not parse the model a second time. `DfTree::outcome` is the model that `parse_df` gives for the same text.
- `parse_df_tree` runs `parse_df`, then tokenizes with trivia, then builds the directives over the second token vector. The text is tokenized twice on this path. No hot path calls it.
- The parser and the tree share two facts in `src/grammar.rs`, so they cannot disagree. The first is where a directive starts (`starts_directive`). The second is the list of attribute keywords of each kind of object. A test in `grammar.rs` checks the `read` flag of each keyword against the parser: a keyword marked read changes the model, and a keyword not marked read changes no typed record.
- The decoding of a quoted string (`""` is one `"`) is one function, `quoted_contents`, for the parser and for `Attribute::decoded`. It replaces a loop that pushed each byte of the string as a `char`, which damaged a non-ASCII character next to a `""`.

## Tokens

`TreeTokenKind` has the kinds of the model and six kinds of trivia.

| Kind | Text |
|---|---|
| `Word` | a run of characters that no delimiter ends |
| `QuotedString` | `"…"` with the quotes. A doubled quote is inside the string. It can span lines. |
| `Annotation` | `@name` |
| `LParen`, `RParen`, `Equals`, `Comma`, `Dot` | one character |
| `Whitespace` | a run of spaces, tabs and carriage returns |
| `Newline` | one line feed |
| `LineComment` | `#` to the end of the line, the line feed excluded |
| `BlockComment` | `/* … */`, or to the end of the text when it has no end |
| `Bom` | the UTF-8 byte order mark at the start of the text |
| `Error` | a byte that starts no token (a `'`). The model drops it. |

Both tokenizers give the same non-trivia tokens with the same `line_start` flags. `Token` stays 12 bytes (a compile-time assertion).

## Directives

A directive starts at the first token that is not trivia, and at each token that `starts_directive` accepts: an annotation, a `.` at the start of a line, or one of `ADD`, `UPDATE`, `CHANGE`, `DROP` and `RENAME` at the start of a line. It ends before the next such token.

- A `.` at the start of a line starts the footer. The footer holds every token to the end of the text, as the model reads it. Text after the footer is in the footer.
- An annotation reads its parentheses with a counter, as the model does (`skip_annotation`), and one `.` after it. There is no recursion in the tree.
- A directive keyword starts a directive only at the start of a line, in the tree and in the model. After other text on its line, such as `"x"ADD TABLE "a"` or an annotation followed by `ADD` on the same line, it is part of that text, and the model reads no table there.
- An attribute that has no value does not take the next directive as its value. When a text attribute (`FORMAT`, `LABEL`, `INITIAL`, `CATEGORY` and the other texts of a field or table) is followed by a directive keyword at the start of a line, the model gives it no value, reports `SCHEMA0001` on the attribute keyword (`attribute `FORMAT` has no value`), and reads the next directive as a directive. The same holds for the data type after `AS`, the word after `TYPE`, the object keyword after `UPDATE`, `DROP` or `RENAME`, and a lone `ADD`. A footer or an annotation after a lone `ADD` is not part of it.
- The `navigate` fuzz target (`fuzz/fuzz_targets/navigate.rs`) holds the two views to each other: the `ADD TABLE` directives of the tree that have a name are the tables of the model, with the same names in the same order.
- A directive has a `Verb` and an `ObjectKind`. A text that starts with no directive keyword has `Verb::Unknown`. An object keyword that the grammar does not know gives `ObjectKind::Unknown`. Both keep their tokens and have no attributes.
- The header grammar reads the object keyword, the names and the words `OF`, `ON`, `TO`, `AS` and `TYPE`, with no regard for line breaks, as the model does. `names` holds the token index of each quoted name in file order.

| Directive | Names |
|---|---|
| `ADD TABLE "t" [TYPE w]` | `t` |
| `ADD FIELD "f" OF "t" AS type` | `f`, `t` |
| `ADD [UNIQUE] INDEX "i" ON "t"` | `i`, `t` |
| `ADD SEQUENCE "s"` | `s` |
| `ADD DATABASE "d" TYPE w` | `d` |
| `ADD CONSTRAINT "c" ON "t"` | `c`, `t` |
| `UPDATE TABLE "t"`, `UPDATE FIELD "f" OF "t"`, `UPDATE SEQUENCE "s"` | as `ADD` |
| `UPDATE [PRIMARY\|INACTIVE] INDEX "i" (ON\|OF) "t"` | `i`, `t` |
| `RENAME TABLE "a" TO "b"` | `a`, `b` |
| `RENAME FIELD "a" OF "t" TO "b"` | `a`, `t`, `b` |
| `RENAME INDEX "a" TO "b" ON "t"` | `a`, `b`, `t` |
| `RENAME SEQUENCE "a" TO "b"` | `a`, `b` |
| `DROP TABLE "t"`, `DROP FIELD "f" OF "t"`, `DROP INDEX "i" ON "t"`, `DROP SEQUENCE "s"` | the names in file order |

## Attributes

The tokens after the header are the attributes. An attribute starts at a word that is a known attribute keyword of the object (`TABLE_ATTRIBUTES`, `FIELD_ATTRIBUTES`, `INDEX_ATTRIBUTES`, `SEQUENCE_ATTRIBUTES`), or at any word at the start of a line. It ends before the next attribute. An unknown keyword at the start of a line is an attribute with the value `Other`.

`AttributeValue` says what follows the keyword.

| Value | When |
|---|---|
| `Flag` | no token |
| `Quoted(i)` | one quoted string and nothing else |
| `Word(i)` | one word and nothing else |
| `Trigger(…)` | `TABLE-TRIGGER` and `FIELD-TRIGGER`: the token indexes of the event, `OVERRIDE` or `NO-OVERRIDE`, the procedure and the CRC, and whether it is `DELETE` |
| `IndexField(…)` | `INDEX-FIELD`: the field, its direction, `ABBREVIATED` and `UNSORTED` |
| `Other` | any other value: read `Attribute::tokens` |

`Attribute::decoded` gives a quoted value with its quotes removed and each `""` read as `"`, and a word as written. `Attribute::source_offset` maps a byte of the decoded value to the byte of the file that holds it. A tool that reports a problem inside a `VALEXP` uses it to put the mark in the file. An offset in the middle of a `""` gives the first quote.

## Linking the model to the tree

A model node keeps its `source` span, and the tree does not add a field to it. `DfTree::directive_at(node.source.span.start)` gives the directive of the node by binary search over the directive spans. So the types of the model, and the binary form of the schema cache (`schema/codec.rs`), do not change.

## Invariants

`parse_df_tree` asserts these at its end, and each one is a panic when broken:

- The tokens cover `0..len` with no gap, no overlap and no empty token.
- Each token that is not trivia is in exactly one directive or in the footer. The directives and the footer are ordered and disjoint.
- Each attribute is inside its directive, and the attributes do not overlap.

`DfTree::print` is the concatenation of the text of the tokens. It is not a copy of the text, so `print(parse(x)) == x` shows that the tokens lose nothing.

The text is bounded by `u32::MAX` bytes, because spans are `u32`. A longer text panics at the start. The tree adds no recursion.

## Cost

The fast path is unchanged: the same tokens, the same allocations. A callgrind run of 50 parses of `fixtures/sp2k.df` counts 134.4 million instructions before this change and 135.6 million after it (+0.9 %).

The tree path tokenizes a second time. Trivia raises the token count: `sp2k.df` has 14,725 tokens for 58,198 bytes, 6,026 of them not trivia. The tokenizer vector, the tree's copy of it and the list of positions need about 8 bytes for each byte of text, so a 12 MB `.df` needs about 100 MB of transient memory on this path. Only an explicit caller pays it. The bench `parse_df_tree:sp2k` measures it.

## The inventory

`oxabl_schema::inventory` counts directives by verb and object, and attributes by verb, object and keyword. `Inventory::unread` lists the attributes whose value the model does not keep. The model keeps the attributes of `ADD` and `UPDATE` directives of tables, fields, indexes and sequences that the grammar marks as read (the triggers, the LOB attributes, the column label and the `-SA` texts of a field, and the storage attributes of a table included). It keeps no attribute of a `CHANGE`, and none of `ADD DATABASE` and `ADD CONSTRAINT`. An attribute of a field that the model does not know goes to `Field::extras` as text, and the inventory still lists it as unread.

The example prints the counts:

```sh
cargo run -p oxabl_schema --example df_inventory -- $(git ls-files '*.df')
```

### The repository's `.df` files

The inventory ran on the eight `.df` files of the repository:

- `crates/oxabl/tests/fixtures/explain/schema.df`
- `crates/oxabl/tests/fixtures/inlay_hints/schema.df`
- `crates/oxabl_effects/tests/fixtures/schema.df`
- `crates/oxabl_lsp/tests/fixtures/effect_lenses/schema.df`
- `crates/oxabl_nulls/tests/fixtures/schema.df`
- `crates/oxabl_schema/fixtures/sp2k.df`
- `crates/oxabl_schema/resources/metaschema.df`
- `crates/oxabl_scope/tests/fixtures/schema.df`

They hold 2,442 directives: 176 `ADD TABLE`, 1,983 `ADD FIELD`, 267 `ADD INDEX`, 13 `ADD SEQUENCE`, 1 `ADD CONSTRAINT`, 1 `UPDATE TABLE` and 1 `UPDATE INDEX`. The attributes that the model does not read (object, keyword, count):

| Object | Attribute | Count |
|---|---|---|
| FIELD | `LENGTH` | 42 |
| FIELD | `VIEW-AS` | 9 |
| INDEX | `BUFFER-POOL` (`UPDATE`) | 1 |
| CONSTRAINT | `ACTIVE`, `CONSTRAINT-INDEX`, `PRIMARY` | 1 each |

The triggers (20 table triggers and 1 field trigger), the 16 column labels, the `LOB-SIZE` and `LOB-BYTES` values and the encryption of the table of the `UPDATE` are read: the model keeps them (`docs/design/schema-browser.md`).
