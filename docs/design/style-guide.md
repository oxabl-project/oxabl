# ABL Style Guide

The `oxabl_style` crate provides a typed, configurable ABL style guide that
serves as the single source of truth for both the future oxabl formatter and
the existing `oxabl_lint` linter.

## Rules Model

Every style rule lives in the [`StyleGuide`] struct. Each rule is tagged with
one of two [`Scope`] values:

- **`Formatting`** — can be mechanically enforced from the token stream or
  AST. Changes to formatting never alter program semantics.
- **`Diagnostic`** — requires semantic analysis. A lint tool must check these.
  These rules involve renaming, inserting/removing constructs, or reasoning
  about runtime behavior.

The `StyleGuide` struct holds ALL rules regardless of scope. Consumers
filter by scope at use sites.

## Baselines: safe default vs. strict preset foundation

There are two baselines, and the distinction is deliberate:

- **`StyleGuide::default_base()` — the safe, non-mangling default.** This is
  what a user gets with no configuration. The guiding principle is *preserve
  what the author already wrote* for anything that touches their identifiers,
  keywords, or intent, and only fix pure layout (whitespace, indentation, line
  length). So keyword casing is `Preserve`, abbreviations are
  `KeepAbbreviations`, comment style is `Either`, and opinionated
  "required construct" rules (`require_no_undo`, `require_file_headers`,
  `end_with_type`, `variable_type_prefix`, `blank_lines_between_sections`)
  default to off. A first pass over an existing codebase must not rewrite
  keywords or inject constructs.
- **`StyleGuide::strict_base()` — the opinionated preset foundation.** Layers
  the values *both* standards agree on (uppercase unabbreviated keywords,
  `END <type>`, `NO-UNDO`, file headers, type-prefixed variables, block
  comments, section spacing) back on top of `default_base()`.

## Named Presets

Two reference standards ship as first-class profiles:

| Preset | Source |
|---|---|
| `StyleGuide::oestandards()` | alextrs/oestandards |
| `StyleGuide::consultingwerk()` | consultingwerk/ABL-Coding-Standards |

Both build on `StyleGuide::strict_base()` (not the safe default), so they keep
their strictness while the user-facing default stays non-mangling.

## Rule Catalog

### Formatting Rules (19 rules)

Rules a formatter can mechanically enforce.

| Rule | oestandards | consultingwerk |
|---|---|---|
| `keyword_case` | Uppercase | Uppercase |
| `keyword_abbreviation` | AbbreviateNothing | AbbreviateNothing |
| `indent_size` | 4 | 4 |
| `indent_style` | Spaces | Spaces |
| `do_placement` | SameLine | SameLine |
| `dot_colon_same_line` | true | false |
| `period_placement` | SameLine | SameLine |
| `where_placement` | NewLine | NewLine |
| `and_or_placement` | EndOfLine | EndOfLine |
| `first_param_same_line` | true | true |
| `multi_param_threshold` | 3 | 3 |
| `max_line_length` | 120 | 120 |
| `wrap_long_lines` | true | true |
| `blank_lines_between_sections` | true | true |
| `end_with_type` | true | true |
| `using_sort` | false | true |
| `comment_style` | BlockComment | BlockComment |
| `class_structure_order` | Specified | Unspecified |
| `procedure_structure_order` | Specified | Unspecified |

### Diagnostic Rules (26 rules)

Rules requiring semantic analysis — lint tool territory.

| Rule | oestandards | consultingwerk |
|---|---|---|
| `require_symbolic_operators` | true | false |
| `require_block_labels` | true | false |
| `disallow_unnecessary_blocks` | true | false |
| `require_assign_statement` | true | false |
| `prefer_substitute` | Always | ThreeOrMore |
| `run_in_this_procedure` | true | false |
| `require_if_parentheses` | true | false |
| `variable_case` | CamelCase | LowerCase |
| `method_case` | Unspecified | PascalCase |
| `variable_type_prefix` | true | true |
| `global_prefix` | Some('g') | None |
| `parameter_prefix` | IpOpIop | PLowercase |
| `buffer_naming` | BPrefix | RoleTable |
| `temp_table_prefix` | TtBiPdsDs | TtE |
| `class_naming` | Unspecified | SuffixBaseClass |
| `interface_prefix` | None | Some('I') |
| `file_name_casing` | Unspecified | LowerCamelCase |
| `require_no_undo` | true | true |
| `require_this_object` | false | true |
| `static_member_ref` | Unspecified | ClassName |
| `require_file_headers` | true | true |
| `require_widget_pool` | false | true |
| `temp_table_in_include` | false | true |
| `named_events_on_prefix` | false | true |
| `disallow_commented_code` | true | false |
| `variable_decl_alignment` | None | Tabular |

### Data-Access & Performance Rules (not in StyleGuide)

These are pure semantic conventions with no layout component. They map to
`oxabl_lint` rule configurations in a follow-up.

| Rule | oestandards | consultingwerk |
|---|---|---|
| prefer_no_share_lock | true | true |
| prefer_can_find | true | false |
| prefer_rowid | true | false |
| require_table_name_qualification | true | false |
| prefer_for_first_last | true | false |
| require_define_buffer | true | false |
| require_by_reference | true | false |
| allow_like_on_db | false | false |
| prefer_forward_slash | true | true |
| cleanup_in_finally | true | true |
| require_catch_throw | true | true |
| error_handling_mode | BlockLevel | Either |
| delete_dynamic_objects | true | true |
| memptr_deallocate | true | true |

## Formatter: white space before punctuation

`oxabl format` removes the white space before a period that ends a statement, before a comma and before the colon of a block header or a label: `NO-UNDO .` becomes `NO-UNDO.`. It is not a setting: no style keeps the space. Runs of spaces at other places stay, so aligned columns stay.

The change is inside one line. A period, comma or colon on a line of its own stays there. `oxabl_formatter::format_ranges` removes the space inside the lines of the selection only. The code is `crates/oxabl_formatter/src/punctuation.rs`.

A colon is a block colon when the tree shows it as the end of a header: the first colon that white space follows between the start of a block or label and the first statement of its body, and the colon of a property `GET` or `SET`. `ENUM` headers count too.

OpenEdge 12.8.9 reads the joined form as it reads the spaced form:

- A period after a name, a number (`1 .`, `1.5 .`, a date), a string (`"a" .`, `"a":U .`), `?`, `)`, a comment, or an include reference (`{x.i} .`, also when the include ends in a period, `~` or a `//` comment).
- A comma after the same, and after a `{&name}` reference.
- A block colon after a name, a number, a comment or a `{&name}` reference.

These stay spaced, because the join changes the text or is not established:

- A period after `{&name}` or `{1}`. The value can end in a period, and then `{&name} .` compiles and `{&name}.` does not (error 247).
- A period after a period: `. .` compiles and `..` does not.
- A period or colon that no white space follows. It ends no statement: `.field` reads a field, `h :NAME` reads an attribute.
- A period or comma after `~` or a `\` escape, and a period after a preprocessor directive such as `&THEN`.
- The text of `&SCOPED-DEFINE`, `&GLOBAL-DEFINE`, `&MESSAGE` and `&UNDEFINE`, which a program can read.
- A comma in `OS-COMMAND`, `UNIX`, `DOS` and `INPUT`/`OUTPUT THROUGH`. The command gets the text as written: `echo a , b` prints `a , b`. The period that ends the statement is not part of the command and joins.
- A space before a TAB inside a string on the same line, because the value of the string depends on the column of the TAB.

The guard of the formatter compares the tokens before and after, so a join that made one token of two would leave the file unchanged.

## Formatter: known limits

`oxabl format` changes indentation, blank lines and the white space above. These layouts stay as they are, or get a wrong indent:

- **`EDITING :` and `TRIGGERS :`.** The tree has no block for these phrases, so their colon keeps its space.

- **Property accessors inside a preprocessor conditional.** The formatter reads the source with no preprocessing, and the parser keeps only one accessor of a `&IF ... &THEN ... &ELSE ... &ENDIF` in a `DEFINE PROPERTY`. The formatter does not align the accessors of such a property: their bodies and `END GET.` / `END SET.` can stay at the wrong column. The output is stable. Example:

  ```abl
  DEFINE PROPERTY P AS INTEGER NO-UNDO
  &IF DEFINED(x) &THEN GET(): RETURN 1. END GET. &ELSE GET():
      RETURN 2.
      END GET. &ENDIF
  ```

## API

```rust
use oxabl_style::{StyleGuide, Scope, KeywordCase};

// Presets
let oes = StyleGuide::oestandards();
let cw = StyleGuide::consultingwerk();

// TOML round-trip
let toml = oes.to_toml()?;
let parsed = StyleGuide::from_toml(&toml)?;

// Partial TOML overrides fall back to default_base()
let partial = r#"keyword_case = "Lowercase""#;
let guide = StyleGuide::from_toml(partial)?;
assert_eq!(guide.keyword_case, KeywordCase::Lowercase);
assert_eq!(guide.indent_size, 4); // from default_base()

// Scope lookup
assert_eq!(StyleGuide::scope("keyword_case"), Some(Scope::Formatting));
assert_eq!(StyleGuide::scope("variable_case"), Some(Scope::Diagnostic));
assert_eq!(StyleGuide::scope("nonexistent"), None);
```

## The `preset` key of `[workspace.style]`

`oxabl.toml` can name a preset in the style table:

```toml
[workspace.style]
preset = "oestandards"   # or "consultingwerk"
indent_size = 2          # a field set here overrides the preset
```

- The preset is the base. A field that the table does not set comes from the preset, not from `default_base()`.
- With no `preset`, the fields come from `default_base()` as before.
- An unknown preset name is a config error, as an unknown key is. The message names the valid presets.
- `oxabl format --style` still replaces the whole table.
- A style file for `--style <file.toml>` is a plain `StyleGuide`: it takes no `preset` key. Name a preset on the command line instead (`--style oestandards`).
- The code is `deserialize_style` and `WorkspaceConfig::apply_style_preset` in `crates/oxabl_workspace/src/config.rs`. `deserialize_style` checks the name and every key, at its own line in the file, and reads the table without `preset`. `apply_style_preset` then writes the preset to a table, lays the keys that the file states over it and reads the result as a `StyleGuide`, so `deny_unknown_fields` and the value errors stay those of `StyleGuide`. `WorkspaceConfig::from_toml` and the layered load of `oxabl build` both call it, so `oxabl format`, `oxabl check`, the language server, the daemon and `--config-overlay` read the same style.

## CLI

```
$ oxabl-style preset oestandards     # Print oestandards preset as TOML
$ oxabl-style preset consultingwerk  # Print consultingwerk preset as TOML
$ oxabl-style validate path/to/custom.toml  # Validate TOML config
$ oxabl-style diff path/to/custom.toml      # Diff against default_base()
```
