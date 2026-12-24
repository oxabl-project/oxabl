# The API model (`oxabl_apimodel`, `oxabl doc --json`)

The model is one description of the surface of ABL code. A tool outside this repository reads its JSON form; it does not read the internal crates. Issue #879 is the specification. This document records the decisions that the code holds.

## Format policy

The JSON has a `format_version` (now 1). An added optional field keeps the version. A removed or changed field, and a removed or changed value of an enumeration, increases it. A reader ignores fields that it does not know. The Rust API is pre-1.0 and can change. The JSON Schema of the format is `crates/oxabl_apimodel/schema/api-model.schema.json`; the test `schema::` of the crate fails when a type changes and the file does not (`OXABL_BLESS=1` writes it again).

A field is absent when it has nothing to say: `false`, an empty list and an absent value are not written.

## Top level

| Field | Holds |
| --- | --- |
| `format_version` | The version above. |
| `units` | Each file: `path`, `kind` (`class`, `interface`, `enum`, `procedure`, `window`, `include`), `parse` (`parsed`, `errors`, `unreadable`, `encrypted`, `failed`). |
| `includes` | Each `.i` file as an item: the positional arguments it reads, the `{&name}` references it reads, the names it defines, the files that include it. |
| `types` | Classes, interfaces and enums with their members. |
| `programs` | Each procedure and window file that declares no class: `unit`, `parameters`, `routines`, `shared`, `data`, `annotations`. |

`parse` is `failed` when oxabl itself stopped on the file (a panic). The other files are still in the model.

## Items

A type has its `name` as declared, its `unit`, its `place`, `inherits` and `implements` (each `name` as written and `resolved` when the index resolves it to a type of the model), modifiers, `annotations`, `members` in declaration order, and for an enum `values`.

A member has a `kind` (`constructor`, `method`, `property`, `event`, `variable`, `buffer`, `temp_table`, `dataset`), its `name`, `access`, modifiers, `type`, `extent`, `parameters`, `annotations` and `place`. A member with no access word is `public` for a method, constructor, property and event, and `private` for the data kinds. A property has `get` and `set`, each with its own access.

A routine of a program is an internal procedure or a function (`kind`), with `name`, `access` (`public` or `private`), `parameters`, `annotations`, `place`, and for a function `type` and `extent`. `external` (`library`, `ordinal`) is a `PROCEDURE ... EXTERNAL` declaration; its parameter types are the types of the library (`LONG`, `DOUBLE`) as `data_type`. `declared_in` is what follows `IN`, and `maps_to` is the name after `MAP TO`. A `FORWARD` declaration and the definition of a function are one routine: the definition, with the parameters, extent and `PRIVATE` that it leaves to the declaration.

`shared` holds each `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definition of the main block: `kind` (`variable`, `buffer`, `temp_table`, `work_table`, `dataset`, `data_source`, `stream`, `query`, `browse`, `frame`), `name`, `scope` (`new`, `new_global`, `shared`), `type`, `extent`, `buffer_for`.

`data` of a program holds the temp-tables and datasets of its main block, shared ones included, each in the form of a member.

The `annotations` of a program are those of its main block that are on no routine and no shared definition. ABL has no annotation of a whole procedure: tools write it before the first statement.

## Temp-tables and datasets

A member of the kind `temp_table` has `table`, and one of the kind `dataset` has `dataset`.

`table` has `like` (as written), `serialization`, `fields` and `indexes`. `serialization` holds `namespace_uri`, `namespace_prefix`, `xml_node_name`, `xml_node_type`, `serialize_name` and `serialize_hidden`. A field has `name`, `type`, `extent`, `format`, `label`, `initial` (a list, one value for each element that is written), `serialize_name`, `serialize_hidden`, `xml_node_type`, `xml_node_name`, `like`, `from` and `place`. A string value is given without its quotes. An index has `name`, `primary`, `unique`, `word`, `inactive`, `fields` (`name`, `descending`) and `from`.

`dataset` has `is_serializable`, `is_non_serializable`, `reference_only`, `serialization`, `buffers`, `relations` and `parent_id_relations`. A relation has `name`, `parent`, `child`, `fields` (pairs of `parent` and `child`), `nested`, `foreign_key_hidden`, `reposition`, `recursive` and `not_active`. A parent-id relation has `name`, `parent`, `child`, `id_field`, `fields_before` and `fields_after`. The names are as written.

### `LIKE`

The source of a table `LIKE` is, in this order, a temp-table declared before it in the same class or main block, the temp-table behind such a buffer, or a table of the workspace's database schema. With two or more databases, only an exact name that one of them has (or that names its database) is a source. In a class with a parent, an abbreviated table name is not a source, because the parent can declare a temp-table of that name.

The fields of the source come first, each with `from` set to the name of the source, then the declared fields. A field of a database table has no `place`, and its fields are in the order of their `ORDER`. The indexes follow the rules of `oxabl_schema::EffectiveTable` (`USE-INDEX`, own `INDEX`, which one is primary); an inherited index has `from`. With a source that is not found, the table has only what it declares.

The source of a field `LIKE` is a `table.field` of such a source, or a variable or value parameter declared before it in the same class or main block. The field takes the type, extent, format, label, initial value and serialization names of its source, and its own options replace them.

An annotation is raw: `name`, `qualifier`, and `attributes` in order. Annotations are on the statement that follows them.

## Places and paths

A `place` is `file`, `line` and `column`, from 1. The column counts characters. A member that an include adds has the include as its file. A path is relative to the root with `/` on every system. A file outside the root is named relative to the include path that holds it.

## Where the facts come from

| Fact | Source |
| --- | --- |
| Declarations, spellings, modifiers | The tree of `oxabl_parser`. |
| Include expansion, `&IF` branches, references | `oxabl_preprocessor::Preprocessor` with the workspace's include paths and predefined names. |
| Temp-table and dataset options | The tree, and for the options of a field its tokens. The tree does not keep `FORMAT`, `LABEL` and the serialization names of a field. |
| `LIKE` sources | `oxabl_schema::Schema` of the workspace and `EffectiveTable`, and the declarations before. |
| `SERIALIZABLE`, `FLAGS`, enum values, `GET`/`SET` access, `BY-REFERENCE`, the access, extent, `IN` and `MAP TO` of a routine, `EXTERNAL` options, the `SHARED` words of a stream, query or frame | The tokens of the declaration. The tree does not hold them. |
| `resolved` | `ImportContext::resolve_class` over `oxabl_index::BatchIndex`. |

A file with no preprocessor reference is read from its text as written. Any other file is read from its expanded text, and each place maps back to the file and line that hold it.

## Completeness

An item that the model cannot see whole has `complete: false` and `incomplete`, a sorted list of reasons. The model does not guess.

| Reason | When |
| --- | --- |
| `parse_errors` | The unit, or its expanded text, has a parse error. |
| `include_not_read` | The expansion could not read an include: not found, unreadable, encrypted, cycle, or a limit. |
| `conditional_member` | An `&IF` is around a member declaration, in the file or in an include outside every body. Another compile may declare other members. An include that does not parse alone counts when an `&IF` of it is around a word that declares or a reference. In a procedure file, a variable or buffer that is not shared does not count. |
| `preprocessor_reference` | The name, type or parameters of a member, or the header of a type, come from a `{...}` reference. The model shows the value of this compile. A reference that gives only modifier words (`NEW`, `SHARED`, an access word, `TEMP-TABLE`) does not count. |
| `undefined_reference` | A `{&name}` or `{N}` outside every body has no definition, expanded to nothing, and could have held a declaration: it stands after a `.` or `:`, and a `.`, the end of the file, `DEFINE` or a word on a later line follows it. A member, parameter or definition whose header has a `{&name}` with no definition, other than as a modifier word, has it too. |
| `unread_clause` | The parser skipped a part of a dataset, or the `LIKE` of a temp-table. |
| `unresolved_like` | The source of a table or field `LIKE` is not found, or the model does not see all of it. |

A program takes the same reasons as a type, and `preprocessor_reference` when a parameter of it comes from a reference. An internal procedure holds its parameters in its body, so it is also marked for `include_not_read` when its body has an include that was not read, and for `conditional_member` when an `&IF` of its body is around a parameter.

A type is incomplete when the type itself has a reason. A member is incomplete when the member has one. `conditional_member`, `parse_errors`, `include_not_read` and `undefined_reference` are reasons of the type, because a member may be missing.

## Order

`units`, `includes` and every path list are sorted by path. `types` are sorted by the lower-case name, then the path. `programs` are sorted by unit. Members, parameters, routines, shared definitions, enum values and annotations keep their declaration order. The same input gives the same bytes: no map is written in hash order, and the threads return their results by file index.

## Limits

The crate depends on library crates only; the CI job `check` (`cargo xtask ci check`) fails when it depends on `oxabl_daemon`, `oxabl_pipeline`, `oxabl_build`, `oxabl_dap`, `oxabl_lsp` or `oxabl`.
