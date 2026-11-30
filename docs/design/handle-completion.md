# Code completion after handles and built-in classes

After `receiver:`, code completion lists the members of the receiver. For a class of the workspace, `completion.md` ("Members") describes it. This document describes the other receivers: a system handle (`SESSION:`), a variable `AS HANDLE`, a static object (`BUFFER Customer:`), and a value or a type name of a documented built-in class (`Progress.Lang.AppError`).

## Data source and generated tables

The data comes from the ABL Reference of Progress, and oxabl_codegen compiles it into static tables. Nothing is written by hand, except the two small typing tables named below.

| Data | Resource (checked in) | Crawl | Generated table | Codegen target |
| --- | --- | --- | --- | --- |
| Handle types, attributes, methods | `resources/progress_handles.json` | `cargo run -p oxabl_codegen -- handles` | `crates/oxabl_pipeline/src/handle_table.rs` | `handle-table` |
| Built-in classes and their members | `resources/progress_builtin_classes.json` | `cargo run -p oxabl_codegen -- builtin-classes` | `crates/oxabl_semantic/src/builtin_classes.rs` | `builtin-class-table` |

- **The crawl.** `handles` reads the list of handle pages from the checked-in `resources/abl_keyword_index.json` (the sections "Handle Reference" and "Widget Reference": 52 handle pages and 22 widget pages). It fetches each page from `docs-be.progress.com` (bundle `abl-reference`) and each attribute and method page that a handle page links. It is single-threaded, waits 80 ms after each request, keeps the pages in `$XDG_CACHE_HOME/oxabl/progress-docs/`, and stops after five failed requests in a row. The page cache is not committed. The resource records the bundle, the docs version (`zoomin:product`), the newest page date (`zoomin:lastMod`) and the day of the crawl, so a second crawl can be compared with the first.
- **What the crawl reads.** A handle page lists its members in the sections titled `Attributes` and `Methods`. A link is an attribute or a method by its text (`BATCH-MODE attribute`, `GET-MESSAGE( ) method (Handle)`), because some pages list an attribute under `Methods`. A page that says that the handle has "all the attributes of" another type (`THIS-PROCEDURE`, `ACTIVE-WINDOW`) gets `same_as`. A page that says that the attributes "depend on the type" of the object (`SELF`, `FOCUS`) gets `any_type`. An attribute page gives its summary (the first paragraph), `Data type:` and `Access:`. A method page gives its summary, `Return type:` and its first syntax block.
- **The tables.** `handle_table.rs` holds `HANDLE_TYPES` (sorted by name: `SESSION`, `BUFFER`, `BUFFER-FIELD`, `PRODATASET`, `BUTTON`, ...), `HANDLE_ATTRIBUTES` and `HANDLE_METHODS` (sorted by page key: two pages can share a name). Each handle type lists the keys of its members. `builtin_classes.rs` holds, for each built-in type, the range of its own members in `BUILTIN_MEMBERS`: one line of ABL-like text for each method overload, property, event and enum member (`METHOD AddMessage(ErrorMessage AS CHARACTER, MessageNumber AS INTEGER) AS VOID`). `oxabl_semantic::BuiltinMember::parse` reads a line.
- **Drift.** A test in oxabl_codegen compares each generated file with the generation from its resource, and the CI job `Grammar drift` generates both tables again and fails on a difference.
- **Data that the crawl of the class pages misses.** The page of `Progress.Lang.AppError` states its parent in a form that the class crawl does not read. `builtin_class_table.rs` adds it (`SUPERTYPE_FIXES`).
- **The docs version.** The crawl reads the current ABL Reference, which is the documentation of a newer release than the compiler that the grammar follows. A handle attribute that is new in that release is listed.

## How the type of a receiver is known

The receiver is read from the tokens of the current text, as for a class (`completion.md`, "Members"). A class of the workspace is tried first; the forms below come only when that gives nothing.

| Receiver | Type |
| --- | --- |
| A system handle name, also an abbreviation that the lexer reads as the same keyword (`SESSION`, `ERROR-STAT`) | That system handle |
| `BUFFER b`, `QUERY q`, `TEMP-TABLE tt`, `DATASET ds`, `DATA-SOURCE s`, `FRAME f`, `BROWSE b`, `MENU m`, `SUB-MENU m`, `MENU-ITEM m`, `STREAM s` before the colon | The object handle or widget of that keyword (`DATASET` is the ProDataSet object handle) |
| A variable or parameter `AS HANDLE` (also `WIDGET-HANDLE`) | From the statements that store into it (below) |
| `recv:member` or `recv:member(...)` after a handle receiver | When the data type of the member is a handle: the type in `HANDLE_RESULTS` (`DEFAULT-BUFFER-HANDLE` and `GET-BUFFER-HANDLE` give a buffer, `BUFFER-FIELD` a buffer-field, `TABLE-HANDLE` a temp-table, ...), else a handle of unknown type. A member whose data type is no handle gives `null`. |
| A variable, parameter or property of a built-in class type (`AS Progress.Lang.AppError`, `AS AppError` under `USING Progress.Lang.*`, `AS Object` through the implicit `Progress.Lang` import) | That class, instance members |
| A built-in type name (`Progress.Lang.Class`, `Progress.IO.ByteOrder`) | That class, static members |

A handle type whose page names another type (`same_as`) has the members of that type: `THIS-PROCEDURE`, `SOURCE-PROCEDURE` and `TARGET-PROCEDURE` have those of the procedure object handle, and `ACTIVE-WINDOW`, `CURRENT-WINDOW` and `DEFAULT-WINDOW` those of the window widget. `SELF` and `FOCUS` (`any_type`) are handles of unknown type. A type with no members and no `same_as` (`COM-SELF`, a COM object) gives `null`.

**The statements that store into a handle variable.** The engine reads each place where the base names the variable (the navigation sites of its symbol) and the expanded tokens around it:

| Statement | Type |
| --- | --- |
| `CREATE BUFFER h ...`, `CREATE QUERY h`, `CREATE TEMP-TABLE h`, `CREATE DATASET h`, `CREATE BUTTON h`, ... | The type of the keyword after `CREATE` |
| `RUN p PERSISTENT SET h` | Procedure object handle |
| `RUN p ASYNCHRONOUS SET h` | Asynchronous request object handle |
| `h = BUFFER b:HANDLE` and the other keywords of the table above | That type |
| `h = b:HANDLE` where `b` is a buffer, a temp-table, a dataset, a data-source, a frame or a stream | That type (a temp-table name gives its default buffer) |
| `h = x:DEFAULT-BUFFER-HANDLE`, `h = x:GET-BUFFER-HANDLE(1)`, ... | The type in `HANDLE_RESULTS` |
| `h = THIS-PROCEDURE` and the other system handles | That system handle |
| `h = h2`, where `h2` is another handle variable | The type of `h2`, at most four variables deep |
| `h = ?`, `DELETE OBJECT h` | Nothing: the statement stores no object |
| Any other write (`OUTPUT h`, `h = f()`, a value that the table does not read) | Not known |

Every statement of the unit counts, before and after the cursor: the inference does not follow the control flow. When all statements that store an object store one type, the handle has that type. When they store two types, or one store is not known, or nothing stores into it (a parameter), the handle type is not known. An assignment is read in the expanded text, so a macro in it is read as the compiler reads it.

## What a handle of unknown type lists

The union of the attributes and methods of every handle type, one item for each name, and `isIncomplete: true`. The list is longer than the limit of an answer (200), so it is cut after ranking: the items that match the word come first, and the client asks again at each key. The documentation of each item names the handle types that have it ("Applies to"). The intersection of all types is close to empty, so it would help nobody.

## Items

- **Attributes** are items of kind `Property`, with the name in the keyword case of the file (`keyword_case`). The detail is the data type; a read-only attribute has `, read-only` after it (`LOGICAL, read-only`). Read-only means that the `Access:` line of the page says only `Read-only`; an attribute that is read-only for some handle types only is not marked.
- **A read-only attribute is marked, not hidden.** The left side of an assignment is not hidden either: the person can read the attribute in the same statement (`x = SESSION:BATCH-MODE`), and the context finder does not know which side of `=` the receiver is on.
- **Methods** are items of kind `Method`. The detail is `METHOD <return type>`. The syntax block of the page is in the documentation.
- **Built-in class members** follow the rules of user-class members (`completion.md`, "Members"): one item for each name with the first overload in the detail and ` (+N overloads)`, the name as documented, `METHOD [STATIC] <return type> (INPUT <type>, ...)`. A static property of an enum is an `EnumMember`. The surface walks the parent class and the interfaces in the built-in table, nearest first; a class with no documented parent inherits `Progress.Lang.Object`. A supertype that is not in the table (a .NET type) makes the list incomplete.
- **Documentation.** `completionItem/resolve` gives, for an attribute: the summary, the data type, the access, the handle types that have it and the link to the page; for a method: the syntax, the summary, the return type, the handle types and the link; for a built-in class member: each overload of the name in the class and the link to the class page. The item carries a key (`ItemData::Reference`, `attribute:<page>`, `method:<page>`, `member:<class>:<line>`), not a base, because the tables are static.

## Cost

The tables are `&'static` data. Nothing reads them on the lex, parse or analysis path: only a completion request after a colon reads them. The resolve pass records, for a declaration of a built-in class type, the class (`SymbolTable::builtin_type`); this is one map entry, made where the pass already looks the class up. The inference of a handle type reads the navigation sites of the base once for each variable, and the expanded tokens, which the base keeps (or makes once).

The tables add about 0.55 MB of Rust source for the handles (about 1,000 attribute and method pages) and about 1 MB for the built-in class members (about 12,000 lines).

## Out of scope, and the seams left

- **User classes that inherit a built-in class.** The members of `Progress.Lang.Object` and of a built-in parent are not in the surface of a user class yet: that needs the built-in table as a `ClassSource` (`completion.md`, "The class source"), so every user-class list stays incomplete.
- **Built-in class names in type positions** (`AS`, `NEW`): the type collector of `completion.md`, "Types", asks `classes_in`. The built-in table can answer it when that collector is in.
- **Chains through a built-in class member** (`oErr:GetClass():`) give `null`.
- **Widgets of a frame** (`hFrame:FIRST-CHILD:`) are handles of unknown type: the docs give `HANDLE` for every widget link.
- **Browse columns.** The browse widget lists its attributes for the browse, its columns and its cells together.
