# Code completion after handles and built-in classes

After `receiver:`, code completion lists the members of the receiver. For a class of the workspace, `completion.md` ("Members") describes it. This document describes the other receivers: a system handle (`SESSION:`), a variable `AS HANDLE`, a static object (`BUFFER Customer:`), and a value or a type name of a documented built-in class (`Progress.Lang.AppError`).

## Data source and generated tables

The data comes from the ABL Reference of Progress, and oxabl_codegen compiles it into static tables. Nothing is written by hand, except three small tables: `HANDLE_RESULTS` and `STATIC_OBJECTS` (the typing tables named below) and `FULL_NAMES` (the system handles whose page names an abbreviation).

| Data | Resource (checked in) | Crawl | Generated table | Codegen target |
| --- | --- | --- | --- | --- |
| Handle types, attributes, methods | `resources/progress_handles.json` | `cargo run -p oxabl_codegen -- handles` | `crates/oxabl_pipeline/src/handle_table.rs` | `handle-table` |
| Built-in classes and their members | `resources/progress_builtin_classes.json` (the crawl) and `resources/progress_builtin_reflected.json` (the runtime) | `cargo run -p oxabl_codegen -- builtin-classes` | `crates/oxabl_semantic/src/builtin_catalog.bin` | `builtin-catalog-table` |

- **The crawl.** `handles` reads the list of handle pages from the checked-in `resources/abl_keyword_index.json` (the sections "Handle Reference" and "Widget Reference": 52 handle pages and 22 widget pages). It fetches each page from `docs-be.progress.com` (bundle `abl-reference`) and each attribute and method page that a handle page links. It is single-threaded, waits 80 ms after each request, keeps the pages in `$XDG_CACHE_HOME/oxabl/progress-docs/`, and stops after five failed requests in a row. The page cache is not committed. The resource records the bundle, the docs version (`zoomin:product`), the newest page date (`zoomin:lastMod`) and the day of the crawl, so a second crawl can be compared with the first.
- **What the crawl reads.** A handle page lists its members in the sections titled `Attributes` and `Methods`. A link is an attribute or a method by its text (`BATCH-MODE attribute`, `GET-MESSAGE( ) method (Handle)`), because some pages list an attribute under `Methods`. A page that says that the handle has "all the attributes of" another type (`THIS-PROCEDURE`, `ACTIVE-WINDOW`) gets `same_as`. A page that says that the attributes "depend on the type" of the object (`SELF`, `FOCUS`) gets `any_type`. An attribute page gives its summary (the first paragraph), `Data type:` and `Access:`. A method page gives its summary, `Return type:` and its first syntax block.
- **The tables.** `handle_table.rs` holds `HANDLE_TYPES` (sorted by name: `SESSION`, `BUFFER`, `BUFFER-FIELD`, `PRODATASET`, `BUTTON`, ...), `HANDLE_ATTRIBUTES` and `HANDLE_METHODS` (sorted by page key: two pages can share a name). Each handle type lists the keys of its members. `builtin_catalog.bin` is one blob of columns, read in place through `oxabl_semantic::builtin::Catalog` (`builtin-data-layout.md`). For each built-in type it holds the rows of its members (a method overload, a property, an event, a variable, an enum value) with their kind, access, `STATIC` flag, type and parameters, and the whole surface of the type with the overridden rows removed. A reader asks `surface(type)` for the members in name order, and the shared tails for the members of `Progress.Lang.Object` and the implicit methods of an enum. Completion keeps the id of the member row as the key of an item.
- **One crawl of the classes.** `builtin-classes --refresh` fetches every page of both bundles in one run, so the index never mixes two crawls. The index holds one record in `crawls` for each bundle: the docs version (`zoomin:product`), the newest page date (`zoomin:lastMod`) and `crawled_at`, the fetch time of the oldest page (with `--refresh`, the start of the crawl). A crawl that reads pages from the cache gives the time that the cache file was written. The join (`builtin-catalog-table`) refuses a crawl where a bundle of `bundle_ids` has no record with a docs version, a newest page date and a crawl time. The last crawl is from 2026-12-03: 1,253 types and 13,638 members. The API reference is version 12.8 (last modified 2026-08-18) and the ABL Reference is version 13.1 (last modified 2026-11-11).
- **The page of a type.** The blob holds no URL. A page is the name of the type, the marker of a generic type, one of five suffixes (`PageForm`) and `.html`, which `TypeView::write_page` writes. `class_page_url` of `oxabl_pipeline::navigate` adds the bundle (`abl-reference` for a type with a suffix, `openedge-abl-api-reference-128` for the others) and the docs host. The handle tables write their URL base from `ABL_REFERENCE_BUNDLE_ID` and `DOCS_HOST` of `progress_docs.rs`, and a codegen test fails when a header or a page URL keeps an old value.
- **Drift.** A test in oxabl_codegen compares each generated file with the generation from its resource, and the CI job `Grammar drift` generates the handle table and the catalog blob again and fails on a difference.
- **Data that the crawl of the class pages misses.** The page of `Progress.Lang.AppError` states its parent in a form that the class crawl does not read. The reflected catalog gives the parent of each type that loads, so no table of fixes is needed.
- **The name of a member.** A member page of the ABL Reference can open with an example or a syntax diagram, and then the signature that the crawl reads is text of that example (`file-name at line line-number` for `CallStack`). The crawl takes the name from the link on the class page (`CallStack property`) and keeps the signatures of the page only when they carry that name; a page of the API reference can write the type arguments of a return type in the anchor (`&ltFile> Files`), and the crawl moves them to the return type (`IList<File>`). The join drops a member name that is not an ABL identifier (a letter or `_`, then letters, digits, `_` and `-`), after it strips a `Type:` prefix (`EnumHelper:Add`), and lists it in `resources/progress_builtin_join.txt`. The text of a type that is no type name (`Enum type`, `The type of the data member`) is `?` in a documentation-only row, and the words `class`, `interface`, `enumeration` and `CLASS` that the pages add to a type are removed.
- **A page in two lists.** A few handle pages list one page under both `Attributes` and `Methods` (`BUFFER-VALUE`, `STRING-VALUE`). The crawl keeps it in one list: the page of an attribute has an `Access:` line and the page of a method has none. The generator refuses a handle type that lists a page twice, and a page that was not crawled. Each table is written in the order of the key that the lookups search.
- **The docs version.** The handle tables and the `Progress.*` classes come from the ABL Reference as it is today, the documentation of OpenEdge 13.1. The grammar follows the 12.8 compiler, so an attribute, a method or a member that is new in 13.x is listed (for example the annotation methods of `Progress.Lang.Class`). The `OpenEdge.*` and `Ccs.*` classes come from the 12.8 API reference. The join marks each member of 13.x that the 12.8 runtime does not have as a documentation-only row, and completion lists it with the note that it is from the documentation only (see "Items").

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
- **Built-in class members** follow the rules of user-class members (`completion.md`, "Members"): one item for each name with the first overload in the detail and ` (+N overloads)`, the name as the catalog spells it (the spelling of the runtime), `METHOD [STATIC] <return type> (<type>, ...)`. The types are ABL names, and an array type ends in `EXTENT`. A value of the class lists the instance members of its surface, and its type name the static members. A value of an enum, and an enum type name, list the members of `Progress.Lang.Enum` (and of `Progress.Lang.FlagsEnum` for a flags enum): the implicit methods `GetEnum`, `SetFlag`, `UnsetFlag` and `ToggleFlag` are static or instance as the catalog marks them. Every type, an interface too, reaches the members of `Progress.Lang.Object`. An enum value is an `EnumMember` with the enum as detail. The list is not complete (`isIncomplete`) when the catalog says that the type is not (`is_complete()`: the catalog does not hold every member that the type has at run time).
- **Access.** A `PROTECTED` member is listed only when the class of the file inherits, directly or through classes of the workspace, from the class that declares the member. The rule has no other form: a member of `Progress.Lang.Object` is public, and a type name lists the protected static members under the same rule. A private member is not in the catalog.
- **A documentation-only member.** A member that the documentation lists and the 12.8 runtime does not have (the annotation methods of `Progress.Lang.Class`) is listed. Its detail ends with `(documentation only)` and its documentation has the note "From the documentation only: oxabl has no runtime signature for it."
- **Documentation.** `completionItem/resolve` gives, for an attribute: the summary, the data type, the access, the handle types that have it and the link to the page; for a method: the syntax, the summary, the return type, the handle types and the link; for a built-in class member: the signature of each overload of the name in the class that declares it (`MemberView::write_signature`: the keyword, `PROTECTED` and `STATIC`, the modes and the names of the parameters as the runtime reports them) and the link to the class page. The item carries a key (`ItemData::Reference`, `attribute:<page>`, `method:<page>`, `member:<row>`, the index of the member row in the catalog), not a base, because the tables are static.

## Cost

The handle tables are `&'static` data, and the built-in classes are one blob that the binary reads in place (`Catalog::shipped()`). Nothing reads them on the lex, parse or analysis path of a file that names no built-in type: only a completion request after a colon reads them. The resolve pass records, for a declaration of a built-in class type, the `BuiltinTypeId` of the class (`SymbolTable::builtin_type`); this is one map entry, made where the pass already looks the class up. It asks the catalog for a name only when the first segment of the name is one of the three roots of the built-in types (`Progress`, `OpenEdge`, `Ccs`): a bare name, a name of the workspace (`app.Util`) and a name of a variable never read it. The inference of a handle type indexes the navigation sites of the base once for each request, and reads the expanded tokens with no parse (`Navigation::tokens`). A base that holds a parsed unit has them; any other base lexes the expanded text once, on the first request that needs them, and keeps the tokens in its `NavigationModel`, so no later request lexes it again.

**The first read of the catalog.** `Catalog::shipped()` runs the structure checks of the blob once for each process (`decode_trusted`: 7.8 K instructions; it was 62.6 K when it also checked the UTF-8 of the string pools, which took 56 K of it, and a string now gets that check when it is read as text), the first time that a file asks for a type with a built-in root. The content checks run in a test, not at run time (`builtin-data-layout.md`, "Validation"). A bench that runs a pass once under callgrind counts the first read, so the fixtures that name a built-in type are given with it and without it.

**Instructions of the resolve pass** (callgrind, one run of the pass, `docs/design/builtin-classes-steps.md`, "Cost"; the base is the commit before the readers moved):

| Fixture | Base | Catalog | Change |
| --- | --- | --- | --- |
| `tiny` | 115,326 | 114,984 | -0.30% |
| `medium` | 118,115 | 117,785 | -0.28% |
| `skipped` | 132,434 | 131,880 | -0.42% |
| `class_members` | 178,344 | 176,971 | -0.77% |
| `class_members_indexed` | 216,785 | 215,996 | -0.36% |
| `schema_heavy` | 165,845 | 165,481 | -0.22% |
| `builtin_classes`, first read included | 167,791 | 231,899 | +38.2% |
| `builtin_classes`, first read left out | 167,791 | 169,320 | +0.91% |
| `builtin_members`, first read included | 197,770 | 258,561 | +30.7% |
| `builtin_members`, first read left out | 197,770 | 195,982 | -0.90% |

The fixtures with no built-in type are a little faster: a bare name stopped at a binary search of the text table, and it now stops at the check of the first segment. `analyze_file` of the same fixtures changes by -0.16%, -0.15%, -0.19%, -0.30% and -0.24%. The first read is a cost of the process, not of a file: the plan budget of +10% and +20% for the two fixtures holds without it and is missed with it, because a pass that runs once under callgrind meets the whole cost of the first read. The instruction counts are equal on two runs.

**Size.** Measured on one machine, with `cargo build -p oxabl_wasm --target wasm32-unknown-unknown --release` (the build of the CI job `wasm`), against the commit before the readers moved to the catalog:

| Artifact | Before | After | Change | Design budget |
| --- | --- | --- | --- | --- |
| WASM, raw | 7,849,702 B | 7,530,013 B | -319,689 B | at least 300 KB less: met (also if a KB is 1,024 bytes) |
| WASM, gzip -9 | 2,007,923 B | 2,090,689 B | +82,766 B | at most 50 KB more: **missed** |

The blob is 543,388 B raw and 145,925 B gzip (the first blob was 693,652 B and 206,397 B, over the draft estimate of the design: 580 KB raw, 120 to 135 KB gzip). The gzip size of `oxabl_wasm` is still 20,611 B over its budget (`builtin-classes-steps.md`, "Cost"). `crates/oxabl_wasm/size-budget.txt` holds the raw size of the module and `size-budget-gzip.txt` its size with `gzip -9`, and the CI job `wasm` fails when either size is more than 1% over its number or more than 5% under it. The build time of `oxabl_semantic` (`cargo clean -p oxabl_semantic --release`, then `cargo build -p oxabl_semantic --release`, `CARGO_BUILD_JOBS=8`) is 4,471 ms and 4,409 ms before and 4,418 ms and 4,341 ms after: the 1.37 MB generated module and its 1,249 struct literals compile as fast as one `include_bytes!`.

The tables of the handles are laid out to keep the part that is not text small. The URL of a page is built from its file name when the documentation is resolved, and is not stored for each of the 2,300 pages. The earlier size measurement of the text table (`49604f7c`: WASM raw +1.16 MB, gzip +177 KB over the commit before the first change) is gone with the table.

## Out of scope, and the seams left

- **User classes that inherit a built-in class.** The members of `Progress.Lang.Object` and of a built-in parent are not in the surface of a user class yet: that needs the built-in table as a `ClassSource` (`completion.md`, "The class source"), so every user-class list stays incomplete.
- **Built-in class names in type positions** (`AS`, `NEW`, `INHERITS`, `IMPLEMENTS`, `CATCH ... AS`, `USING`) are in the list of `completion.md`, "Types": the table is the last list, after the lists of the include paths. The catalog marks a class that `NEW` cannot make (`can_new()`: not abstract and with a public constructor), and a `NEW` does not list it. The listing reads `is_final()` of the catalog for `INHERITS`.
- **Chains through a built-in class member** (`oErr:GetClass():`) give `null`.
- **Widgets of a frame** (`hFrame:FIRST-CHILD:`) are handles of unknown type: the docs give `HANDLE` for every widget link.
- **Browse columns.** The browse widget lists its attributes for the browse, its columns and its cells together.
