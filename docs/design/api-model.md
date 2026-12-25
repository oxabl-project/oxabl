# The API model (`oxabl_apimodel`, `oxabl doc --json`)

The model is one description of the surface of ABL code. A tool outside this repository reads its JSON form; it does not read the internal crates. Issue #879 is the specification. This document records the decisions that the code holds.

## Format policy

The JSON is one line with no indentation; a person pipes it through a formatter. `ApiModel::write_json` writes it as it is made, so no second copy of the whole output is in memory. The JSON has a `format_version` (now 1). An added optional field keeps the version. A removed or changed field, and a removed or changed value of an enumeration, increases it. A reader ignores fields that it does not know. The Rust API is pre-1.0 and can change. The JSON Schema of the format is `crates/oxabl_apimodel/schema/api-model.schema.json`; the test `schema::` of the crate fails when a type changes and the file does not (`OXABL_BLESS=1` writes it again).

A field is absent when it has nothing to say: `false`, an empty list and an absent value are not written.

## Top level

| Field | Holds |
| --- | --- |
| `format_version` | The version above. |
| `units` | Each file: `path`, `kind` (`class`, `interface`, `enum`, `procedure`, `window`, `include`), `parse` (`parsed`, `errors`, `unreadable`, `encrypted`, `failed`). |
| `includes` | Each `.i` file as an item: `path`, `positional_arguments`, `named_references`, `defines`, `included_by`. |
| `types` | Classes, interfaces and enums with their members. |
| `programs` | Each procedure and window file that declares no class: `unit`, `parameters`, `routines`, `shared`, `data`, `annotations`. |
| `routes` | Each HTTP route to a class or a program, see "Routes". |
| `route_problems` | What a file that lists routes holds and the model does not read. |

`parse` is `failed` when oxabl itself stopped on the file (a panic). The other files are still in the model.

The arguments of an include come from its own tokens, because each includer gives other values. `named_references` holds the `name` of each `{&name}` that the file reads and does not set itself. It has `optional: true` when each definition of the name in the file is in a `&IF DEFINED(name) = 0` (or `NOT DEFINED(name)`) branch: the file uses its default when the includer gives no value. A predefined name is not an argument.

## Items

A type has its `name` as declared, its `unit`, its `place`, `inherits` and `implements` (each `name` as written and `resolved` when the index resolves it to a type of the model), modifiers, `annotations`, `members` in declaration order, and for an enum `values`.

A member has a `kind` (`constructor`, `method`, `property`, `event`, `variable`, `buffer`, `temp_table`, `dataset`), its `name`, `access`, modifiers, `type`, `extent`, `parameters`, `annotations` and `place`. A member with no access word is `public` for a method, constructor, property and event, and `private` for the data kinds. A property has `get` and `set`, each with its own access. An `extent` has the `size` of the array; a dynamic array has no `size`.

A routine of a program is an internal procedure or a function (`kind`), with `name`, `access` (`public` or `private`), `parameters`, `annotations`, `place`, and for a function `type` and `extent`. `external` (`library`, `ordinal`) is a `PROCEDURE ... EXTERNAL` declaration; its parameter types are the types of the library (`LONG`, `DOUBLE`) as `data_type`. `declared_in` is what follows `IN`, and `maps_to` is the name after `MAP TO`. A `FORWARD` declaration and the definition of a function are one routine: the definition, with the parameters, extent and `PRIVATE` that it leaves to the declaration.

`shared` holds each `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definition of the main block: `kind` (`variable`, `buffer`, `temp_table`, `work_table`, `dataset`, `data_source`, `stream`, `query`, `browse`, `frame`), `name`, `scope` (`new`, `new_global`, `shared`), `type`, `extent`, `buffer_for`.

`data` of a program holds the temp-tables and datasets of its main block, shared ones included, each in the form of a member.

The `annotations` of a program are those of its main block that are on no routine and no shared definition. ABL has no annotation of a whole procedure: tools write it before the first statement.

## Doc comments

The language server and the rule `deprecated-use` read these comments with the same code (`doc-comments.md`).

A type, a member, an enum value, a field of a temp-table, a parameter, a routine, a shared definition, a program and an include can have `doc`.

| Field | Holds |
| --- | --- |
| `raw` | The comment with its delimiters, or the run of comments. Lines end with `\n`. |
| `summary` | The first paragraph of `body` whose first line is no copyright notice (it has `copyright`, `all rights reserved` or `©`). Absent when there is none. |
| `body` | The text without delimiters, frame, common indentation and tags, as Markdown (CommonMark). |
| `params`, `returns`, `throws` | `@param`, `@return` (or `@returns`) and `@throws` (or `@exception`). A mode word, a parameter kind (`TABLE`, `BUFFER`, `DATASET` and their like), `[in]` or `{type}` before the name of a `@param` is dropped. |
| `deprecated` | `since` and `message`, from the `@Deprecated` annotation or the `@deprecated` tag. The annotation wins; an annotation with no comment gives a `doc` with only this. |
| `tags` | Every other tag, in order. A line in a code block is no tag. |
| `links` | `[name]` with no URL, and `{@link name label}`: `text`, and `type` and `member` when the model finds the target. |
| `findings` | `kind` and `name`, see below. |

The model keeps text only. It makes no HTML, and a consumer that renders `body` must treat it as text that anyone could have written.

### Which comment

Comments on following lines are one comment: `///` lines, or block comments such as a stack of banner lines. A `/** */` comment is not part of a run. In a run, a comment that only draws or divides is a paragraph break.

- The comment before the declaration, above or below its annotations. A `///` run or a `/** */` block, and a comment with tags or headings, can have blank lines after it. Any other block comment counts only with no blank line after it. A `//` comment that is not `///` does not count there.
- The comment at the end of the line of a temp-table field, a parameter, a property or an enum value. It can be `//`.
- The first comment in the body of a method, constructor, procedure or function, before its first statement. A declaration that ends with `.` has no body.
- With a comment before and one in the body (or at the end of the line), the one that is written as a doc wins (`///`, `/**`, tags or headings), else the one before.
- The first comment of a file is its header when a blank line, `USING`, `BLOCK-LEVEL`, `ROUTINE-LEVEL` or the end of the file follows it, or when it has a `File:` or `Syntax:` heading. The header documents the program of a procedure file, or the type of a class file that has no doc of its own. The first comment of an include file is the doc of the include.
- A comment documents only a declaration of the same file, and none when a preprocessor directive stands between them.
- A field that `LIKE` copies keeps the doc of its source; its own comment replaces it.

A line that is a divider (`/* **** Definitions **** */`), a `_UIB` mark, an empty template, or a plain comment with no word in it (a change mark, as `/* 112233 */`) gives no doc. A block with a `Purpose:`, `Description:` or `File:` heading is read as the header of the OpenEdge tools: the purpose and then the description are the start of `body`, the text before the first heading and of other headings follows as paragraphs, `Author` and `Syntax` become `tags`, and an empty heading or `<none>` is left out. Another heading stays before its text as a label; a code block or a list starts on the line below it.

### Links and findings

A link names a type (`[Order]`, `[acme.Order]`), a member of its own type or of a supertype (`[Save]`), or a member of another type (`[Order:Save]`, `[Order#Save]`). In a program, `[name]` can also name a routine or a definition of the program. The type part is resolved as `resolved` of a supertype is.

| Finding | When |
| --- | --- |
| `unknown_param` | A `@param` names no parameter of the item. Not on an item that is not complete. |
| `return_on_void` | A `@return` on a `VOID` method. |
| `unresolved_link` | A link in a `///` or `/**` comment has no target and the model knows that there is none. In a type, that needs every supertype in the model and complete; an enum is never known so. |
| `too_long` | The comment has more than 64 KiB. It is not read, and `doc` has only the finding. |

`[in]`, `[out]`, `[returns]` and their like are no links. A comment with `///` or `/**` keeps each link, with or without a target. Another comment keeps only the links that have one, because `[x]` in an old comment is mostly no link. A doc keeps at most 256 links.

## Temp-tables and datasets

A member of the kind `temp_table` has `table`, and one of the kind `dataset` has `dataset`.

`table` has `like` (as written), `serialization`, `fields` and `indexes`. `serialization` holds `namespace_uri`, `namespace_prefix`, `xml_node_name`, `xml_node_type`, `serialize_name` and `serialize_hidden`. A field has `name`, `type`, `extent`, `format`, `label`, `initial` (a list, one value for each element that is written), `serialize_name`, `serialize_hidden`, `xml_node_type`, `xml_node_name`, `like`, `from` and `place`. A string value is given without its quotes. An index has `name`, `primary`, `unique`, `word`, `inactive`, `fields` (`name`, `descending`) and `from`.

`dataset` has `is_serializable`, `is_non_serializable`, `reference_only`, `serialization`, `buffers`, `relations` and `parent_id_relations`. A relation has `name`, `parent`, `child`, `fields` (pairs of `parent` and `child`), `nested`, `foreign_key_hidden`, `reposition`, `recursive` and `not_active`. A parent-id relation has `name`, `parent`, `child`, `id_field`, `fields_before` and `fields_after`. The names are as written.

### `LIKE`

The source of a table `LIKE` is, in this order, a temp-table declared before it in the same class or main block, the temp-table behind such a buffer, or a table of the workspace's database schema. With two or more databases, only an exact name that one of them has (or that names its database) is a source. In a class with a parent, an abbreviated table name is not a source, because the parent can declare a temp-table of that name.

The fields of the source come first, each with `from` set to the name of the source, then the declared fields. A field of a database table has no `place`, and its fields are in the order of their `ORDER`. The indexes follow the rules of `oxabl_schema::EffectiveTable` (`USE-INDEX`, own `INDEX`, which one is primary); an inherited index has `from`. With a source that is not found, the table has only what it declares.

The source of a field `LIKE` is a `table.field` of such a source, or a variable or value parameter declared before it in the same class or main block. The field takes the type, extent, format, label, initial value and serialization names of its source, and its own options replace them.

An annotation is raw: `name`, `qualifier`, and `attributes` in order. Annotations are on the statement that follows them.

## Routes

A route says which URL reaches which ABL code of a PASOE web application over the WEB transport. The model reads files and classes; it starts no server.

### Where routes come from

| Source (`source.kind`) | What is read |
| --- | --- |
| `handlers` | `<service>.handlers` files, JSON with `"version": "2.0"`: `serviceName` and `handlers`, each entry with `uri`, `class`, `enabled` and optional `methods`. |
| `openedge_properties` | The `handlerN=Class : /uri` and `defaultHandler=Class` lines of each `[<instance>.<app>.WEB]` section. |
| `convention` | The `[[routes.convention]]` tables of `oxabl.toml`. |

The `[routes]` table of `oxabl.toml` names the files. Every path is relative to the directory of `oxabl.toml`.

```toml
[routes]
handlers = ["web/handlers"]                  # directories, at any depth
instances = ["pas/dev"]                      # PASOE instance directories
properties = ["pas/dev/conf/openedge.properties"]

[[routes.convention]]
class = "app.api.{name}Handler"
uri = "/api/{name}"
methods = ["GET", "POST"]

[[routes.convention]]
program = "web/{path}.p"
uri = "/cgi/{path}"
```

- With no `handlers` and no `instances`, the model reads the `.handlers` files under each `PATH` that is a directory. The walk skips `[workspace.sources].exclude` and hidden directories, as it does for ABL files.
- `instances` reads `webapps/<app>/WEB-INF/adapters/web/<service>/*.handlers`.
- A properties file is read only when `properties` names it, because it can hold passwords. The model copies no value of another key and no text of a line.
- A file that is named twice is read once.
- A route file is a regular file, not a link, of at most 1 MiB and UTF-8. At most 4096 files, and 4096 entries of a file or section, are read. A directory of an instance that cannot be listed is an `unreadable` problem. The walk of a `handlers` directory or of a `PATH` skips what it cannot list, as it does for ABL files.

### A route

| Field | Holds |
| --- | --- |
| `path` | The URL path below the web application: `/web`, `/<service>` for a named service, and the URI with `{name:pattern}` written as `{name}`. Absent for the default handler and for a URI that is not understood. |
| `uri` | The URI template as the source writes it. |
| `is_default` | The `defaultHandler` of a section: the requests that no URI matches. |
| `parameters` | `name` and `pattern` of each `{name}` and `{name:pattern}`. |
| `class`, `program` | What serves the route: a class, or for a program convention the path of its unit. |
| `operations` | `method`, and the `class` and `member` that serve it. |
| `web_app`, `service` | From the section name, `serviceName` and the deployment directory. |
| `order` | The `N` of `handlerN`. |
| `is_disabled` | The entry says `"enabled": false`. An entry with no `enabled` is enabled. |
| `source` | `kind` and `place`: the entry, the line, or the declaration that a convention matched. |
| `complete`, `incomplete` | As for a type, with the reasons below. |

A URI is relative to the WEB transport, starts with `/` and holds `{name}` and `{name:regex}` parameters (the same talk, and the Progress documentation, "Use a WebHandler"). A pattern is kept as written and is not checked as a regular expression.

`serviceName` gives the service. A file with none takes the service of its deployment directory, else its file name. `ROOT` and an empty name are no service. `web_app` of a `.handlers` file is known only from its deployment directory.

The model lists what the sources state. It does not merge two sources that give one URL, and it does not say which of two entries of `.handlers` files PASOE tries first: the documentation of Progress does not say enough to state that order. PASOE tries `handlerN` lines in the order of `N`, the first match wins, and each matches the start of a URL (Progress knowledge base, "Wrong WebHandler request called after changing sequence", and the PUG Challenge 2017 talk of Progress, "Web handlers: a deep dive"). The place and the form of `.handlers` files are those of the Progress documentation, "Deploy web handler services".

Progress does not document what PASOE does with `methods` or with `"enabled": false`, or which source wins when both give one URL. The model reports what each file says and concludes nothing more.

### Methods

`OpenEdge.Web.WebHandler:HandleRequest` calls `Handle<Verb>` (`HandleGet`, `HandlePost`, `HandlePut`, `HandlePatch`, `HandleDelete`, `HandleHead`, `HandleOptions`, `HandleTrace`) for the verb of a request, and each of these answers "method not allowed" until a class overrides it (`netlib/OpenEdge/Web` of the `progress/ADE` sources). The model reads the superclass chain of the class through the index and the built-in class catalog, and stops at `OpenEdge.Web.WebHandler`. The nearest override of a verb serves it.

- An entry with `methods` has one operation for each method that it lists. A listed method that no class overrides has no `member`.
- With no `methods`, the operations are the methods that a class of the chain overrides.
- `class` and `member` are spelled as declared. A class is found by its file, as the compiler finds it, so its case counts unless `case_insensitive_lookup` is set.

### Conventions

A convention gives a route for each class or program of the workspace that its pattern matches. It is for code that picks its target at run time: a handler that builds a class name from a path parameter, or a program that WebSpeed runs by its path.

- Give `class` or `program`, one of them. The pattern is literal text with one `{name}`; `*`, `?`, `[` and `\` are refused. `uri` starts with `/` and holds that `{name}` once. A table that breaks a rule is a configuration error with its place.
- A `class` pattern matches the full names of the classes that are not abstract. The capture holds no `.`.
- A `program` pattern matches the names that `RUN` finds on the PROPATH, with `/`. The capture can hold `/`. A name that two PROPATH entries hold is the file of the first.
- Names match in any case.
- A matched class need not be a `WebHandler`. With no `methods` it then has no operations and the reason `methods_unknown`, as has a program.

### Reasons and problems

| Reason | When |
| --- | --- |
| `class_not_found` | No file declares the class. The route is kept with the name as written. |
| `class_unreadable` | A file that would declare the class, or a superclass, cannot be used. |
| `class_reference` | The class is a `${name}` reference to another property. The model does not resolve it. |
| `superclass_not_found` | A class of the chain has a parent that no file declares. |
| `class_incomplete` | The members of a class of the chain are not all known, or the chain does not end. |
| `not_a_web_handler` | A class that a file lists does not inherit `OpenEdge.Web.WebHandler`. |
| `own_dispatch` | A class of the chain overrides `HandleRequest`, so a method can be served elsewhere. |
| `methods_unknown` | A method name of `methods` is not understood, or a convention route has nothing that says its methods. |
| `uri_pattern` | The URI is not literal text with `{name}` or `{name:pattern}` parameters. The route has no `path`. |
| `unknown_key` | The entry has a key that the model does not read. |
| `handler_order` | A gap or a repeat in the numbers of `handlerN`: PASOE may not try the line. |

A `route_problems` entry has `kind` and `place`, and no text of the file. `unreadable`, `not_utf8`, `not_json` and `unsupported_version` mean that a whole file is not read; `oxabl doc` then says so and exits 1. `invalid_entry`, `unknown_key`, `line_not_understood` and `too_many` mean that a part is not read.

## Places and paths

A `place` is `file`, `line` and `column`, from 1. The column counts characters. A member that an include adds has the include as its file. A path is relative to the root with `/` on every system. A file outside the root is named relative to the include path that holds it, else by its file name.

## Where the facts come from

| Fact | Source |
| --- | --- |
| Declarations, spellings, modifiers | The tree of `oxabl_parser`. |
| Include expansion, `&IF` branches, references | `oxabl_preprocessor::Preprocessor` with the workspace's include paths and predefined names. |
| Temp-table and dataset options | The tree, and for the options of a field its tokens. The tree does not keep `FORMAT`, `LABEL` and the serialization names of a field. |
| `LIKE` sources | `oxabl_schema::Schema` of the workspace and `EffectiveTable`, and the declarations before. |
| `SERIALIZABLE`, `FLAGS`, enum values, `GET`/`SET` access, `BY-REFERENCE`, the access, extent, `IN` and `MAP TO` of a routine, `EXTERNAL` options, the `SHARED` words of a stream, query or frame | The tokens of the declaration. The tree does not hold them. |
| `resolved` and the type of a link | `ImportContext::resolve_class` over `oxabl_index::BatchIndex`. |
| Routes | The route files, and `ImportContext::resolve_class` and the members of the index along the superclass chain. |
| Doc comments | The comment tokens of the lexer around a declaration; `pulldown-cmark` for paragraphs and links. |

A file with no preprocessor reference is read from its text as written. Any other file is read from its expanded text, and each place maps back to the file and line that hold it.

## Completeness

An item that the model cannot see whole has `complete: false` and `incomplete`, a sorted list of reasons. The model does not guess.

The model describes one compile: the files and the workspace configuration that it read. An `&IF` or a reference is a reason only when another compile of the same files can give another result. Nothing outside a compile unit can define a preprocessor name, so a condition on the unit's own definitions, on include arguments or on a name that the unit never defines takes the same branch in each compile. So `{&prefix}name` with no definition of `prefix` is `name` in each compile.

A value can differ, and then a branch or a reference "can differ", when:

- it reads a predefined name: `OPSYS`, `WINDOW-SYSTEM`, `WINDOW-SYSTEM-VERSION`, `BATCH-MODE`, `PROCESS-ARCHITECTURE`, `PROVERSION`, `FILE-NAME`, `LINE-NUMBER` or `SEQUENCE`, also when the configuration states its value (`LINE-NUMBER` and `SEQUENCE` are here because the preprocessor does not hold its value of them safe for a cache key);
- it calls `OPSYS`, `PROVERSION`, `DBTYPE`, `CONNECTED` or `LDBNAME`;
- it orders two strings, because the order depends on the collation of the session;
- oxabl cannot evaluate it;
- it reads a name that an include that was not read, or read in part, could have defined;
- it reads a name that has one of these values.

`oxabl_preprocessor` decides this (`Preprocessor::with_varying_environment`). The text of the expansion is the same as without it.

| Reason | When |
| --- | --- |
| `parse_errors` | The unit, or its expanded text, has a parse error. |
| `include_not_read` | The expansion could not read an include: not found, unreadable, encrypted, cycle, or a limit. |
| `conditional_member` | A branch that can differ is around a member declaration, in the file or in an include outside every body, so another compile may declare other members. A reference that can differ and stands where a statement starts counts too. An include that does not parse alone counts when such a branch in it holds a word that declares or a reference. In a procedure file, a variable or buffer that is not shared does not count. |
| `preprocessor_reference` | The name, type or parameters of a member, or the header of a type, come from a reference or an include that can differ. The model shows the value of this compile. A reference that gives only modifier words (`NEW`, `SHARED`, an access word, `TEMP-TABLE`) does not count. |
| `undefined_reference` | A `{&name}` or `{N}` that can differ and has no definition expanded to nothing where it could have held a declaration: outside every body, after a `.` or `:`, with a `.`, the end of the file, `DEFINE` or a word on a later line after it. A member, parameter or definition whose header has such a reference, other than as a modifier word, has it too. |
| `unread_clause` | The parser skipped a part of a dataset, or the `LIKE` of a temp-table. |
| `unresolved_like` | The source of a table or field `LIKE` is not found, or the model does not see all of it. |

A program takes the same reasons as a type, and `preprocessor_reference` when a parameter of it comes from a reference. An internal procedure holds its parameters in its body, so it is also marked for `include_not_read` when its body has an include that was not read, and for `conditional_member` when a branch that can differ is around one of its parameters.

A type is incomplete when the type itself has a reason. A member is incomplete when the member has one. `conditional_member`, `parse_errors`, `include_not_read` and `undefined_reference` are reasons of the type, because a member may be missing.

## Order

`units`, `includes` and every path list are sorted by path. `types` are sorted by the lower-case name, then the path. `programs` are sorted by unit. `routes` are sorted by path, URI, class, program, source kind and place, and `route_problems` by place. Members, parameters, routines, shared definitions, enum values and annotations keep their declaration order. The same input gives the same bytes: no map is written in hash order, and the threads return their results by file index.

## Limits

The crate depends on library crates only; the CI job `check` (`cargo xtask ci check`) fails when it depends on `oxabl_daemon`, `oxabl_pipeline`, `oxabl_build`, `oxabl_dap`, `oxabl_lsp` or `oxabl`.
