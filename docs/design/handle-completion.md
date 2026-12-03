# Code completion after handles and built-in classes

After `receiver:`, code completion lists the members of the receiver. For a class of the workspace, `completion.md` ("Members") describes it. This document describes the other receivers: a system handle (`SESSION:`), a variable `AS HANDLE`, a static object (`BUFFER Customer:`), and a value or a type name of a documented built-in class (`Progress.Lang.AppError`).

## Data source and generated tables

The data comes from the ABL Reference of Progress, and oxabl_codegen compiles it into static tables. Nothing is written by hand, except four small tables: `HANDLE_RESULTS` and `STATIC_OBJECTS` (the typing tables named below), `FULL_NAMES` (the system handles whose page names an abbreviation) and `SUPERTYPE_FIXES` (parents that the class pages hide).

| Data | Resource (checked in) | Crawl | Generated table | Codegen target |
| --- | --- | --- | --- | --- |
| Handle types, attributes, methods | `resources/progress_handles.json` | `cargo run -p oxabl_codegen -- handles` | `crates/oxabl_pipeline/src/handle_table.rs` | `handle-table` |
| Built-in classes and their members | `resources/progress_builtin_classes.json` | `cargo run -p oxabl_codegen -- builtin-classes` | `crates/oxabl_semantic/src/builtin_classes.rs` | `builtin-class-table` |

- **The crawl.** `handles` reads the list of handle pages from the checked-in `resources/abl_keyword_index.json` (the sections "Handle Reference" and "Widget Reference": 52 handle pages and 22 widget pages). It fetches each page from `docs-be.progress.com` (bundle `abl-reference`) and each attribute and method page that a handle page links. It is single-threaded, waits 80 ms after each request, keeps the pages in `$XDG_CACHE_HOME/oxabl/progress-docs/`, and stops after five failed requests in a row. The page cache is not committed. The resource records the bundle, the docs version (`zoomin:product`), the newest page date (`zoomin:lastMod`) and the day of the crawl, so a second crawl can be compared with the first.
- **What the crawl reads.** A handle page lists its members in the sections titled `Attributes` and `Methods`. A link is an attribute or a method by its text (`BATCH-MODE attribute`, `GET-MESSAGE( ) method (Handle)`), because some pages list an attribute under `Methods`. A page that says that the handle has "all the attributes of" another type (`THIS-PROCEDURE`, `ACTIVE-WINDOW`) gets `same_as`. A page that says that the attributes "depend on the type" of the object (`SELF`, `FOCUS`) gets `any_type`. An attribute page gives its summary (the first paragraph), `Data type:` and `Access:`. A method page gives its summary, `Return type:` and its first syntax block.
- **The tables.** `handle_table.rs` holds `HANDLE_TYPES` (sorted by name: `SESSION`, `BUFFER`, `BUFFER-FIELD`, `PRODATASET`, `BUTTON`, ...), `HANDLE_ATTRIBUTES` and `HANDLE_METHODS` (sorted by page key: two pages can share a name). Each handle type lists the keys of its members. `builtin_classes.rs` holds, for each built-in type, the range of its own members in `BUILTIN_MEMBERS`: one line of ABL-like text for each method overload, property, event and enum member (`METHOD AddMessage(ErrorMessage AS CHARACTER, MessageNumber AS INTEGER) AS VOID`). `oxabl_semantic::BuiltinMember::parse` reads a line.
- **One crawl of the classes.** `builtin-classes --refresh` fetches every page of both bundles in one run, so the index never mixes two crawls. The index holds one record in `crawls` for each bundle: the docs version (`zoomin:product`), the newest page date (`zoomin:lastMod`) and `crawled_at`, the fetch time of the oldest page (with `--refresh`, the start of the crawl). A crawl that reads pages from the cache gives the time that the cache file was written. `builtin-class-table` refuses an index where a bundle has no record, or a record has no version, date or crawl time. The last crawl is from 2026-12-03: 1,253 types and 13,638 members. The API reference is version 12.8 (last modified 2026-08-18) and the ABL Reference is version 13.1 (last modified 2026-11-11).
- **No literal of the bundles.** The generators write the bundle ids, the docs host and the docs versions from `ABL_REFERENCE_BUNDLE_ID`, `DEFAULT_BUNDLE_ID` and `DOCS_HOST` of `progress_docs.rs` and from the crawl records of the index. A change of one of them changes the generated files, so the drift check sees it. A codegen test for each generator fails when a header or a page URL keeps an old value.
- **Drift.** A test in oxabl_codegen compares each generated file with the generation from its resource, and the CI job `Grammar drift` generates both tables again and fails on a difference.
- **Data that the crawl of the class pages misses.** The page of `Progress.Lang.AppError` states its parent in a form that the class crawl does not read. `builtin_class_table.rs` adds it (`SUPERTYPE_FIXES`).
- **The name of a member.** A member page of the ABL Reference can open with an example or a syntax diagram, and then the signature that the crawl reads is text of that example (`file-name at line line-number` for `CallStack`). The crawl takes the name from the link on the class page (`CallStack property`) and keeps the signatures of the page only when they carry that name; a page of the API reference can write the type arguments of a return type in the anchor (`&ltFile> Files`), and the crawl moves them to the return type (`IList<File>`). The generator refuses to write a table with a member name that is not an ABL identifier (a letter or `_`, then letters, digits, `_` and `-`), after it strips a `Type:` prefix (`EnumHelper:Add`). The text of a type that is no type name (`Enum type`, `The type of the data member`) is written as `?`, and the words `class`, `interface`, `enumeration` and `CLASS` that the pages add to a type are removed.
- **A page in two lists.** A few handle pages list one page under both `Attributes` and `Methods` (`BUFFER-VALUE`, `STRING-VALUE`). The crawl keeps it in one list: the page of an attribute has an `Access:` line and the page of a method has none. The generator refuses a handle type that lists a page twice, and a page that was not crawled. Each table is written in the order of the key that the lookups search.
- **The docs version.** The handle tables and the `Progress.*` classes come from the ABL Reference as it is today, the documentation of OpenEdge 13.1. The grammar follows the 12.8 compiler, so an attribute, a method or a member that is new in 13.x is listed (for example the annotation methods of `Progress.Lang.Class`). The `OpenEdge.*` and `Ccs.*` classes come from the 12.8 API reference. The headers of both generated files say this.

## How the type of a receiver is known

The receiver is read from the tokens of the current text, as for a class (`completion.md`, "Members"). A class of the workspace is tried first; the forms below come only when that gives nothing.

| Receiver | Type |
| --- | --- |
| A system handle name, also an abbreviation that the lexer reads as the same keyword (`SESSION`, `ERROR-STAT`), and the full name where the page names an abbreviation (`FILE-INFORMATION` for `FILE-INFO`) | That system handle |
| `BUFFER b`, `QUERY q`, `TEMP-TABLE tt`, `DATASET ds`, `DATA-SOURCE s`, `FRAME f`, `BROWSE b`, `MENU m`, `SUB-MENU m`, `MENU-ITEM m`, `STREAM s` before the colon | The object handle or widget of that keyword (`DATASET` is the ProDataSet object handle). Not when the keyword is `FRAME`, `BROWSE` or `STREAM` straight after `WITH`, `IN` or `DOWN` in the header of a `DO`, `REPEAT` or `FOR` block: there the colon ends the header (`DO WITH FRAME f:`, `FOR EACH c WITH 5 DOWN FRAME f:`) and the answer is `null`, as for any block colon. Any other keyword in a header is part of an expression and lists its members (`DO WHILE QUERY q:`, `FOR EACH c WHERE QUERY q:`). |
| A variable or parameter `AS HANDLE` (also `WIDGET-HANDLE`) | From the statements that store into it (below) |
| `recv:member` or `recv:member(...)` after a handle receiver | When the data type of the member is `HANDLE` or `WIDGET-HANDLE`: the type in `HANDLE_RESULTS` (`DEFAULT-BUFFER-HANDLE` and `GET-BUFFER-HANDLE` give a buffer, `BUFFER-FIELD` a buffer-field, `TABLE-HANDLE` a temp-table, ...), else a handle of unknown type. A member of another data type gives `null`; `COM-HANDLE` is a COM object, not an ABL handle. |
| A variable, parameter or property of a built-in class type (`AS Progress.Lang.AppError`, `AS AppError` under `USING Progress.Lang.*`, `AS Object` through the implicit `Progress.Lang` import), and the variable of a `CATCH` block (`CATCH e AS Progress.Lang.Error:`) | That class, instance members |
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
| `h = x:DEFAULT-BUFFER-HANDLE`, `h = x:GET-BUFFER-HANDLE(1)`, ... | The type in `HANDLE_RESULTS`, when the value ends after the member and its argument list |
| `h = THIS-PROCEDURE` and the other system handles | That system handle |
| `h = h2`, where `h2` is another handle variable | The type of `h2`, at most four variables deep |
| `h = ?`, `DELETE OBJECT h` | Nothing: the statement stores no object |
| Any other write (`OUTPUT h`, `h = f()`, a chain such as `h = BUFFER b:HANDLE:BUFFER-FIELD(1)`, a value that the table does not read) | Not known |

Every statement of the unit counts, before and after the cursor: the inference does not follow the control flow. When all statements that store an object store one type, the handle has that type. When they store two types, or one store is not known, or nothing stores into it (a parameter), the handle type is not known. An assignment is read in the expanded text, so a macro in it is read as the compiler reads it. A form types the value only when the value ends where the form ends: the value is read up to the end of the statement, `NO-ERROR` or the next pair of an `ASSIGN`, and a value of more than 24 tokens is not known. The sites of the base are indexed once for each request, and the type of a variable is kept for the request, so the cost does not grow with the copies.

## What a handle of unknown type lists

The union of the attributes and methods of every handle type, one item for each name, and `isIncomplete: true`. The list is longer than the limit of an answer (200), so it is cut after ranking: the items that match the word come first, and the client asks again at each key. The documentation of each item names the handle types that have it ("Applies to"). The intersection of all types is close to empty, so it would help nobody.

## Items

- **Attributes** are items of kind `Property`, with the name in the keyword case of the file (`keyword_case`). The detail is the data type; a read-only attribute has `, read-only` after it (`LOGICAL, read-only`). Read-only means that the `Access:` line of the page says only `Read-only`; an attribute that is read-only for some handle types only is not marked.
- **A read-only attribute is marked, not hidden.** The left side of an assignment is not hidden either: the person can read the attribute in the same statement (`x = SESSION:BATCH-MODE`), and the context finder does not know which side of `=` the receiver is on.
- **Methods** are items of kind `Method`. The detail is `METHOD <return type>`. The syntax block of the page is in the documentation.
- **Built-in class members** follow the rules of user-class members (`completion.md`, "Members"): one item for each name with the first overload in the detail and ` (+N overloads)`, the name as documented, `METHOD [STATIC] <return type> (INPUT <type>, ...)`. A static property of an enum is an `EnumMember`. The surface walks the parent class and the interfaces in the built-in table, nearest first; a class with no documented parent inherits `Progress.Lang.Object`, and an enum with none `Progress.Lang.Enum`. The detail of a method shows the types of its parameters with no mode, because the documentation gives none. A supertype that is not in the table (a .NET type) makes the list incomplete.
- **Documentation.** `completionItem/resolve` gives, for an attribute: the summary, the data type, the access, the handle types that have it and the link to the page; for a method: the syntax, the summary, the return type, the handle types and the link; for a built-in class member: each overload of the name in the class and the link to the class page. The item carries a key (`ItemData::Reference`, `attribute:<page>`, `method:<page>`, `member:<class>:<line>`), not a base, because the tables are static.

## Cost

The tables are `&'static` data. Nothing reads them on the lex, parse or analysis path: only a completion request after a colon reads them. The resolve pass records, for a declaration of a built-in class type, the class (`SymbolTable::builtin_type`); this is one map entry, made where the pass already looks the class up. The inference of a handle type indexes the navigation sites of the base once for each request, and reads the expanded tokens, which the base keeps (or makes once).

**Size.** The tables are data, and the data is documentation text. Measured on one machine, one build at a time, against the commit before the first change (`49604f7c`), with `cargo build --release -p oxabl --locked` and `cargo build --package oxabl_wasm --target wasm32-unknown-unknown --profile wasm` (the profile of `scripts/build-wasm.sh`, before `wasm-bindgen`):

| Artifact | Before | After | Change |
| --- | --- | --- | --- |
| `oxabl` release binary | 29,590,024 B | 31,328,376 B | +1.74 MB (+5.9%) |
| WASM, raw | 6,487,424 B | 7,647,754 B | +1.16 MB (+17.9%) |
| WASM, gzip -9 | 1,484,092 B | 1,660,663 B | +177 KB (+11.9%) |
| WASM, brotli -q 11 | 1,003,519 B | 1,134,842 B | +131 KB (+13.1%) |

The WASM payload that a browser downloads grows by about 13%. The compile time of `oxabl_semantic` and `oxabl_pipeline` does not grow (the tables are `&'static` literals). The size is a product decision; the data cannot be made smaller without leaving out documentation text (the summaries and the syntax of the handle pages, and the members of the built-in classes).

The tables are laid out to keep the part that is not text small. The members of all built-in types are one string (about 0.77 MB, one line for each member), and a type holds the byte range of its own lines, so the table has no pointer and no relocation for each of the 12,000 lines; this took 1.17 MB off the native binary that the first layout (one `&str` for each line, 32,496,784 B) gave. The URL of a page is built from its file name when the documentation is resolved, and is not stored for each of the 2,300 pages.

The generated Rust source is 0.45 MB for the handles (about 1,000 attribute and method pages) and 1.34 MB for the built-in classes (0.37 MB before the members).

## Out of scope, and the seams left

- **User classes that inherit a built-in class.** The members of `Progress.Lang.Object` and of a built-in parent are not in the surface of a user class yet: that needs the built-in table as a `ClassSource` (`completion.md`, "The class source"), so every user-class list stays incomplete.
- **Built-in class names in type positions** (`AS`, `NEW`, `INHERITS`, `IMPLEMENTS`, `CATCH ... AS`, `USING`) are in the list of `completion.md`, "Types": the table is the last list, after the lists of the include paths. The table has no `ABSTRACT` mark, so a `NEW` can offer an abstract built-in class.
- **Chains through a built-in class member** (`oErr:GetClass():`) give `null`.
- **Widgets of a frame** (`hFrame:FIRST-CHILD:`) are handles of unknown type: the docs give `HANDLE` for every widget link.
- **Browse columns.** The browse widget lists its attributes for the browse, its columns and its cells together.
