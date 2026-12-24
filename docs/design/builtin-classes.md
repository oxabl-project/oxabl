# Built-in classes

This document is the design of GitHub issue #154: oxabl knows the documented built-in classes of OpenEdge (`Progress.*`, `OpenEdge.*`, `Ccs.*`), gives a type to their members, and reports a call that no overload of a built-in method can take. The steps are in `docs/design/builtin-classes-steps.md`. The data under this design (the reflected catalog, the table and its reader) is in `docs/design/builtin-catalog.md`.

**Status.** Built. Steps 1 to 8, 11 and 12 of `builtin-classes-steps.md` are done: type symbols and the lattice, members on the resolve path, the pick with the modes of the catalog, one surface for every origin, `CL006` and `CL007`, hover, highlights and semantic tokens, signature help, go to super method, class sources from the installation and find references of built-in names. Step 13 (the performance pass) is done too, and not every budget is met: `builtin_members` (resolve and `analyze_file`), the gzip size of `oxabl_wasm`, `members_named`, `Catalog::decode` and, by a small margin, `class_members_indexed` are over their budgets, and the build time of `oxabl_semantic` is not established for the final state. The numbers are in the steps note, "Cost". The table and its readers are built (`builtin-catalog.md`, `builtin-data-layout.md`): the analysis, completion, `oxabl/docEntry`, the `USING` fix and the type hierarchy read the shipped catalog, and the old text table is gone. The sections below describe the design as it is built. A part that is not built says so.

This work extends the type layer of user classes (#437, `docs/design/class-members.md`). Read that document first: this document uses its terms (receiver, role, surface, candidate, complete surface, the pick) and changes only what it says about built-in classes.

## The rule that decides every case

**Fail closed.** A fact that oxabl does not know gives `Unknown`, never a guess. The catalog comes from the runtime, so it is exact for the types that load (`builtin-catalog.md`, "The rule"). It still has limits: a type that does not load has documentation-only rows, a generic type has no type arguments, and a .NET type is outside the table. The table marks each limit, and each rule below says what oxabl does then. The answer is always `Unknown`, or no finding.

Two kinds of facts have different risks:

- **A type.** oxabl gives a member a type only when the table gives the member. A wrong type can add a `LINT0004` finding to correct code. A type of a member that does not exist can not: correct code does not use that member.
- **An absence.** The new rules report a member that the table does not have, or a call that no overload takes. Such a finding is correct only when the table has *every* member of the class. So these rules judge only a class whose whole surface the table knows ("complete", below).

## What exists before this work

Before this work, `master` had:

- `resources/progress_builtin_classes.json` is the crawl of the Progress documentation. The join (`cargo run -p oxabl_codegen -- builtin-catalog-table`) reads it with the reflected catalog and writes the blob `crates/oxabl_semantic/src/builtin_catalog.bin`, which `oxabl_semantic::builtin::Catalog::shipped()` reads (`builtin-catalog.md`, "The join", and `builtin-data-layout.md`). This work replaced the old text table (`builtin_classes.rs`, `builtin_class(name)`, `BuiltinClass`) and its reader `builtin_members.rs`: every reader takes a `BuiltinTypeId` or a `TypeView` from the catalog.
- Before step 1, the resolve pass asked the catalog after the workspace index, for each candidate spelling of a type name (`search_in_imports`, `type_named`), and answered `TypeLookup::Builtin(BuiltinTypeId)`. A built-in name was therefore no `LINT0001` finding, on every client, with or without an index. The reference stayed `Unresolved { reason: External }`, and the type stayed `Unknown`. Step 1 changed this: see "A symbol for the type". `record_builtin_type` keeps a side map from a symbol to its `BuiltinTypeId` for completion and `oxabl/docEntry`.
- Completion after a built-in receiver (#684, `oxabl_pipeline::completion::handles`), completion of types (`completion::types`), `oxabl/docEntry` (#735), the `USING` fix and the type hierarchy (`oxabl_index::hierarchy::builtin_type`) read the catalog. They read the surface of a type (`surface()`) and the shared tails (`Progress.Lang.Object`, the implicit enum methods), the access of each row, `can_new()`, `is_final()`, `parent()` and `interfaces()`. The analysis does not read members yet: the resolve pass still gives a built-in member no type (steps 2 and 3).
- Signature help has two empty seams for built-in classes (`crates/oxabl_pipeline/src/navigate/signature.rs`), and the type hierarchy answers a built-in method by name only (`builtin_may_declare`).
- A user class that `INHERITS` a built-in class has an opaque surface: its methods are `Unknown`, its properties keep their types.
- The four methods of `Progress.Lang.Object` (`Clone`, `Equals`, `GetClass`, `ToString`) are `Unknown` on every class (`method_set_open`, a name rule).
- The bench fixture `builtin_classes` in `crates/oxabl_semantic/benches/semantic_bench.rs` measures this state. The fixture `builtin_members` (step 0) measures the members.

The first acceptance criterion of #154 (names) is met. The second (members, arity, types) and the third (no hot path cost) are the subject of this design.

## The data

The data comes from `builtin-catalog.md`. This design reads these facts from it:

- **The reader.** `oxabl_semantic::builtin::Catalog` is the one reader (`builtin-data-layout.md`, "The reader"). A member row has its kind, access, `STATIC`, `ABSTRACT`, `FINAL` and `OVERRIDE` flags, the type, and the parameters with their modes, extents and the flags `Append`, `Bind` and `ByReference`, as columns of integers. The resolve pass, the overload pick, `class_surface`, completion, hover, signature help and the type hierarchy all read it. No feature adds a second reader, and no `ClassSource` is made over the table: it would allocate a member list for nothing.
- **The type rows.** A type has its kind, `abstract`, `final`, `flags_enum`, `generic`, `reflected`, `can_new`, its parent and interfaces (as rows), its type parameter names and its documentation page.
- **The order.** The catalog stores the whole surface of each type, flattened and sorted by member name, so the candidates of one name are one range. `members_named(type, name)` is a binary search that allocates nothing and gives that range. `MemberView::params()` reads one parameter at a time.
- **The version.** The table is the catalog of OpenEdge 12.8 (`Catalog::version()`). There is no version filter and no `since` field: a member from a newer documentation page is a documentation-only row.
- **The compiler order for `Progress.*`.** The AVM implements the `Progress.*` classes, so reflection gives their members. The `OpenEdge.*` and `Ccs.*` classes are ABL classes in procedure libraries.

Reflection gives modes, access, extents and every overload, so this design has no "modes are not known" rule and no fail-closed rule for `EXTENT` or `MEMPTR`: the table says what each one is.

### Documentation-only rows

23 documented types load on no tried installation (OpenEdge 12.8.9 on Linux and the GUI for .NET client on Windows), and 23 documented members (19 annotation methods, one property and 3 members of two `Progress.Data` types) are newer than the runtime. The table keeps them as documentation-only rows (`MemberView::is_docs_only()`; the type is not `reflected`, or its level is not `complete`). They have no runtime signature. The rules:

| Consumer | Rule |
| --- | --- |
| Name resolution | The type and the member resolve. There is no `LINT0001`. |
| Typing | The symbol type is `Unknown`. |
| Overload pick | A documentation-only member is not a candidate. |
| Completeness | A level with such a row is not complete. |
| `CL006`, `CL007` | No finding at such a level. |

### Parameter facts

| Fact | Reader | Overload pick | `CL006` | Hover | Signature help |
| --- | --- | --- | --- | --- | --- |
| A `BUFFER` parameter has no mode (4 members on 12.8.9) | `mode` is `Input` and the type is `Shape(Buffer)`, as `master` does for a `BUFFER` parameter of a workspace method (`CallParamKind::Buffer`) | A `Maybe` fit | Never a `No` | `BUFFER name`, no mode word | The same text; the hint shows `BUFFER` |
| `Append`, `Bind`, `ByReference` | Flags of `BuiltinParam` | Ignored | Ignored | Written after the parameter: `APPEND`, `BIND`, `BY-REFERENCE` | The same |

### One catalog, and the project version

One table: OpenEdge 12.8, the version that was reflected. A project on an older OpenEdge can use a member that 12.8 has and its version does not have. oxabl then types a call that does not compile there, which adds no finding to correct code.

A project on a newer OpenEdge can use a member, or an overload, that a later version added, so the absence of one in the table proves nothing. When `[workspace.preprocessor].proversion` has a later major or minor version than `Catalog::version()` (`Catalog::is_behind`), `CL006` and `CL007` report nothing, and go to super method gives a gap where a complete built-in type declares no match. With no `proversion`, or with one that is not later, nothing changes. A workspace class that inherits a built-in class is not judged by `CL006` at any version; `CL007` judges it (`class-members.md`, "Unknown members"). With a table that is behind, it judges such a class only when its one built-in ancestor is `Progress.Lang.Object`. The other analyses read the table at every version: a member that it has stays valid. When the `OpenEdge.*` source on the PROPATH of the project is of another version, oxabl still reads the 12.8 table for it.

## Name resolution

The order of `resolve_type_name` does not change (`resolve.rs`, its doc comment): the scope tree, the name as written when it holds a dot, each explicit `USING`, each wildcard `USING`, the unnamed package, the implicit `USING Progress.Lang.*`. For each candidate spelling the workspace index is asked first, then the table.

What changes is what a built-in answer gives.

### A symbol for the type

A built-in type has one symbol that every file shares (`SymbolId::builtin`; `docs/design/builtin-data-layout.md`, "The resolve pass"): kind `Class` (an enum too) or `Interface`, `NodeId::DUMMY`, the folded name. A file makes nothing for it and records the types that it names (`ResolveWalker::builtin_type_symbol`). The memo is the `BuiltinRun` of the file (`crates/oxabl_semantic/src/builtin/run.rs`), one box that the pass makes at its first sure built-in answer and never for a file that names no built-in type. It holds the types, the member name ids of the program's name pool (`names`) and the built-in ancestors of the classes (`tails`). A test build counts each `BuiltinRun` it makes (`builtin.run`, `oxabl_common::test_tally`), and `check_builtin_counts.rs` fails when a file with no built-in type makes one.

A side map of `SymbolTable` gives the catalog id of a symbol: `builtin_type(sym)` for the symbol of a built-in type and for a declaration that names one (completion and `oxabl/docEntry` read it), and `builtin_class(sym)` for the symbol of the type only. `Symbol` does not grow. A type is written with its documented name in a message (`AblType`).

**Its supertypes get no symbol.** The class lattice climbs the rows of the catalog (`TypeView::is_subtype_of`, `parent()`, `interfaces()`), not symbols. A symbol for each level of each chain was the main cost of the first attempt. A generic type has no symbol.

The reference of a type name, a `NEW`, a `CAST` operand, a `USING` and a static receiver becomes `Resolved(<the built-in symbol>)`, and the declared type becomes `Class(<the built-in symbol>)`. This holds only when the answer is **sure** (next section). Else the reference stays `Unresolved { reason: External }` and the type stays `Unknown`, as today.

`LINT0001` does not change: a resolved name is no finding, and an `External` one is no finding either. The dependency records do not change: a built-in type is no dependency and no gap (`note_class_site` already returns for it).

A member access through a receiver of a built-in type is read from the catalog: `receiver_class` gives the symbol of the type like the symbol of any class, and `lookup_inherited` reads its members by name ("Members", below).

### A sure answer

`TypeLookup::Builtin` carries `Option<SymbolId>`: the symbol is there when the answer is sure. An answer is sure when no earlier candidate spelling could be a workspace class that oxabl did not look up:

- With an index that searches paths, every earlier candidate was looked up, and the answer is sure.
- With no index, or an index with no search path, a candidate that is not a table name was not looked up. If such a candidate comes before the built-in one, the answer is not sure.

Examples, with no index: `NEW Progress.Lang.AppError()` is sure (the first candidate is the qualified name). `USING Progress.Lang.*.` then `AppError` is sure. `USING acme.*.` and `USING Progress.Lang.*.` then `AppError` is not sure: `acme.AppError` can exist. `USING acme.AppError.` then `AppError` is not sure.

A bare name in a file whose imports oxabl did not read whole (`ImportContext::has_unseen_imports`) is not sure.

### A user class with the name of a built-in type

The compiler facts below were measured with OpenEdge 12.8.9 (`COMPILE`, the PROPATH is the probe folder). oxabl follows them.

| Case | Answer | Compiler fact |
| --- | --- | --- |
| A class of the analysed file named like a built-in type (`CLASS AppError`) | The local class | The scope tree is step 1, as today. |
| A workspace file with the qualified name of an `OpenEdge.*` or `Ccs.*` type (`OpenEdge/Core/String.cls`) | The workspace class, with its members | These types are ABL classes in procedure libraries on the PROPATH (`$DLC/src/OpenEdge.Core.pl`). The first PROPATH entry that has the class wins, and the workspace entries come first. |
| A workspace file with the qualified name of a `Progress.*` type (`Progress/Lang/AppError.cls`) | The built-in type, with its members. The workspace file is ignored. | `NEW Progress.Lang.AppError()` then `e:Foo()` (a method of the workspace file) fails with error 12927 in class `Progress.Lang.AppError`, and `e:AddMessage("x", 1)` compiles. |
| A bare name that a workspace class supplies through an earlier candidate (`USING acme.*.` and `acme/AppError.cls`) | The workspace class | The earlier candidate wins, as today. |
| A bare name that a class in the unnamed package supplies (`AppError.cls` at a path root), with no `USING` | The workspace class | The unnamed package comes before the implicit `USING Progress.Lang.*`: `e:Bar()` (a method of the workspace file) compiles and `e:AddMessage("x", 1)` fails with 12927 in class `AppError`. |
| The same bare name with an explicit `USING Progress.Lang.*.` | The built-in type | An explicit wildcard `USING` comes before the unnamed package: `e:Bar()` fails with 12927. |

So a `Progress.*` candidate is never asked of the workspace index: the search takes the built-in type at that candidate. An `OpenEdge.*` or `Ccs.*` candidate asks the index first. The resolve pass reads each candidate spelling of a type name through one function, `lookup_candidate` (step 1). A supertype name is read by one function, `lookup_supertype_with`, which gives `SupertypeLookup::Builtin` for a sure built-in type. The member walk of the resolve pass, `class_surface` and `inherited_records` all read it, so they agree.

## Members

### Levels

A surface is a list of levels, nearest first (`class-members.md`, "The surface of a class"). This work adds one kind of level:

| Level | Members come from | Supertypes come from |
| --- | --- | --- |
| A class of the analysed file | Its body scope | `symbols.supertypes` |
| A workspace class | `WorkspaceIndex::class_members` | `ClassDescriptor` |
| **A built-in type** | `Catalog::members_named` and the shared tails | The catalog row (`parent()`, `interfaces()`) |

The walk (`walk_member_surface`) does not go above a built-in supertype: it records the type as a tail of the class (`BuiltinRun::tails`, with `ResolveWalker::add_tail`) and stops. The lookup of a name (`probe_builtin`) reads each tail with `members_named`, once for each name, on the first lookup of that name, before the symbol of the member is minted. It needs no index and builds no map of the whole level. So the members of a built-in receiver, and the built-in levels of a user class, are found in a single-file run, in the WASM client and in the language server alike. A workspace level still needs the index: with no index, a user class with a workspace parent stays as today.

When the resolve pass mints the symbol of a candidate:

- the data type comes from the table type: a primitive, an array, a catalog type (`Class(<its built-in symbol>)`), else `Unknown`. `VOID` gives no type. An `EXTENT` return or property has an array type.
- `method_params` comes from the table parameters, with their modes and extents.
- `member_file` is not recorded. A side map records the row instead (`builtin_member(sym)`), for hover and signature help.

A class with no built-in ancestor other than `Progress.Lang.Object` does no other built-in work.

As built in step 2:

- The receiver symbol gives its `BuiltinTypeId` (`ResolveWalker::builtin_receiver`). The name id of a member name comes from `BuiltinRun::names`, one slot for each name of the program's pool, filled at the first lookup (`hash_member_name`; a test build counts each hash as `builtin.name-hash`). A file with no `BuiltinRun` hashes a name at each use that it looks up, and only a name that may be a row of `Progress.Lang.Object` (`may_be_object_member`, a test on the names of its six rows, with a unit test that compares it with the catalog).
- A candidate is added to the `inherited` entry of `(class, name)`, as a candidate of a workspace level is (`InheritedCandidate::Builtin`, a row id and the access flags; a workspace candidate is a row of its level, `InheritedCandidate::Workspace`, and the enum is three words). The rows of one built-in type for one name are one batch: its surface has hidden each row that another row of it overrides, so they are not compared with each other. A row is compared with the candidates of a nearer level (`Sameness`): the same parameter types hide it, other types keep it as an overload, and a pair that oxabl cannot compare (a bare class name of a workspace file against a type of the catalog) keeps both and opens the set (`InheritedMember::open`).
- A candidate is a row of the catalog, not a symbol. A member that a reference reaches from outside a built-in type (a receiver that is a class or an interface, `lookup_builtin_member`), or from the body of a class of the file whose one level is a built-in type, is shared by every file: its id is `SymbolId::builtin_member` (the type, the place of the name in its surface and the role), and its symbol, its rows and their static bits are in a static slot made at the first read for the process (`crates/oxabl_semantic/src/builtin/sets.rs`). The file makes no symbol and no set for it and keeps only the ids it named, for its built-in uses. An enum, and a class with more than one built-in level or a workspace level, go through the entry of the name: one anchor symbol, which stands for its first row, and a run of declarations (`Overload::Row`, a `RowRef` of six bytes) in one shared vector of the symbol table (`InheritedSets`). See `builtin-data-layout.md`, "The resolve pass". `SymbolTable::builtin_uses` and `Semantic::builtin_uses` give the types and the member rows that a file uses, sorted (find references of a built-in name reads them, step 12).
- A class of the file with a built-in parent finds its tails from its header when no index is attached (`local_builtin_tails` reads the resolved supertypes, through the classes of the file that it inherits). With an index, the walk records them (`queue_supertype`). A workspace `ENUM` gets the type `Progress.Lang.Enum` as a tail. `ClassDescriptor` does not say `FLAGS`, so a flags enum of the workspace has no `FlagsEnum` tail: `IsFlagSet` of a workspace flags enum does not resolve. A change of `ClassDescriptor` that carries the flag is not made.
- A type that is not `complete`, and a generic one, open the method set (`tails_open`, `method_set_open` for a built-in receiver) and, on an `INHERITS` chain, make the surface opaque, so a bare name that no level has stays softened for that class.
- The rows of a type that does not load (documentation only) have the type `Unknown`.

### `Progress.Lang.Object` on every surface

Every class and interface surface has the members of `Progress.Lang.Object`, once, after all other levels. It is a lookup by name when the nearer levels miss, not a level of every walk. A type whose surface has a member with the name of an `Object` member (a static `Equals(a, b)`, a `ToString(INPUT mode)`) would hide the `Object` member from that lookup, so the codegen puts the `Object` rows that no nearer row overrides in the surface of that type (`builtin-data-layout.md`, "Surfaces"). `oH:ToString()` on `OpenEdge.Core.IOModeHelper`, and the instance `GetClass()` on a `Progress.Lang.Class` value, stay candidates. A class that names it (`INHERITS Progress.Lang.Object`) gets it once. Its candidates take part in the pick like any other. An `OVERRIDE` of `ToString` in a nearer level has the same parameter list, so the walk keeps the nearer one, which has the same type.

The name rule in `method_set_open` (`clone`, `equals`, `getclass`, `tostring`) is gone. `obj:ToString()` is `CHARACTER` on every class with a complete surface, also when the class overrides it.

An interface reference gets these members too. This is a compiler fact (OpenEdge 12.8.9): with `INTERFACE IFoo` and `DEFINE VARIABLE i AS IFoo`, `i:ToString()`, `i:GetClass():TypeName` and `i:Equals(i)` compile.

### Enums

- A built-in enum gives each member as a static property of the type of the enum: `Progress.ApplicationServer.AdapterTypes:SOAP` has the type `Class(<AdapterTypes>)`. Reflection gives the members of the `OpenEdge.*` and `Ccs.*` enums too. A member name can hold a hyphen (`HashAlgorithmEnum:SHA-256`). Two names can have one value.
- An enum of a type that does not load has no member list: it is not complete. A member name through it resolves, with the type `Unknown`.
- The methods of an enum value come from its supertypes: `Progress.Lang.Enum` (`GetValue`, `CompareTo`, `ToString`, `Equals`) and `Progress.Lang.FlagsEnum` (`IsFlagSet`).
- A user `ENUM` gets the supertype `Progress.Lang.Enum`, and a `FLAGS` enum `Progress.Lang.FlagsEnum`. So `app.Shade:Dark:GetValue()` is `INT64`. This replaces the sentence of `class-members.md`, "Enums", that keeps it `Unknown`.

### Static members, access, constructors

The rules of `class-members.md` hold without a change:

- A `TypeName` receiver (`Progress.Lang.Class:GetClass(...)`, `OpenEdge.Core.String:IsQuoted(...)`) reaches the static members; an instance receiver the instance members. A set that mixes both for the role gives `Unknown` (`OpenEdge.Core.String` has an instance `Split()` and a static `Split(LONGCHAR)`: `oStr:Split(",")` is `Unknown`).
- Access is real. A `PROTECTED` built-in member is reached as `class-members.md` says for any member: inside a subclass, never through an instance from outside. A property with a private setter is not writable from outside (`BuiltinMember::setter()`).
- A constructor is a candidate of `NEW` only. Reflection gives no static constructor. `NEW` of a type with `can_new()` false (an abstract type, an interface, `Progress.Lang.Enum`) does not compile; the compiler reports it, and oxabl adds no second finding.

### Overloads

The pick of `class-members.md`, "How an argument fits a parameter", applies with no change. A built-in candidate has its modes, so it is a candidate like a workspace one: rules 3 and 4 choose among built-in candidates, and rule 5 gives the call a type when the candidates that are left agree on their return type. Built in step 3. Only a type that the catalog has whole has its method sets judged: the rows below use complete types.

One row of the fit table of `class-members.md` grows: two arrays never convert when their elements never convert (today a pair of arrays is always `Maybe`). So an array of `CHARACTER` never fits an array of a class. A fixed `EXTENT n` and an indeterminate `EXTENT` follow `class-members.md`. Examples:

| Call | Candidates | Type |
| --- | --- | --- |
| `oErr:GetMessage(1)` | `CHARACTER GetMessage(INTEGER)` | `CHARACTER` |
| `oJson:Write(lc, TRUE)` | 4 overloads with 2 parameters, all `LOGICAL` | `LOGICAL` |
| `oMap:Put(c1, c2)`, `oMap AS OpenEdge.Core.Collections.StringStringMap`, `c1` and `c2 AS CHARACTER` | `CHARACTER Put(CHARACTER, CHARACTER)`, `LONGCHAR Put(CHARACTER, LONGCHAR)`, and two overloads that take classes | `CHARACTER`: the exact fit wins (rule 3), and a class never takes a `CHARACTER` |
| `JsonSerializer:Serialize(oObj)`, `oObj AS Progress.Lang.Object` | `JsonObject Serialize(Object)`, `JsonArray Serialize(Object EXTENT)` | `Progress.Json.ObjectModel.JsonObject`: a class value never fits an array |
| `JsonSerializer:Serialize(cArr)`, `cArr AS CHARACTER EXTENT` | the same two | None: an array of `CHARACTER` never converts to a class or to an array of a class, so no candidate is left |

`OpenEdge.Core.String` is not complete in the shipped catalog, so a call on it is not typed (`oStr:CompareTo(oStr)` is `Unknown`). The rows of its overloads are in the table all the same.

An `OUTPUT` or `INPUT-OUTPUT` parameter takes a variable, so an argument that is a constant never fits it (a `No` for `CL006`). A built-in method or constructor that writes an argument back counts as a write, as a workspace one does (`class-members.md`, "What a call does to its arguments"). A generic class and a documentation-only row can leave the mode unsure.

### Completeness of a surface

`class-members.md`, "When a surface is not complete", gets these causes for a built-in level:

1. The table marks the type not complete: the type does not load (its rows are documentation-only), or it has a row that is not reflected. The method set of every name is open, as for a workspace level with `members_complete = false`.
2. A supertype is a .NET type or is not in the table: the surface is opaque, as for an unread workspace ancestor.
3. The level is generic: the method set is open, and the members that name a type parameter are `Unknown`.

A property that oxabl finds keeps its type on an incomplete surface, as for a workspace class.

A user class with a built-in ancestor is complete when its own levels are complete and the built-in ancestor is complete. So `CLASS app.OrderError INHERITS Progress.Lang.AppError` has a complete surface: its methods have their types.

## Assignability

`ClassLattice::reaches` climbs the built-in chain through the rows of the table. A user chain ends at a built-in symbol, which has no supertype symbols, and the climb asks the catalog from there (`TypeView::is_subtype_of`, a binary search of the ancestors). Three rules are new (step 1):

- **`Progress.Lang.Object` is the top.** Every class, interface and enum value widens to `Progress.Lang.Object`, whether its chain names it or not. Without this rule, `oObj = NEW app.Thing()` becomes a false finding the moment `Progress.Lang.Object` is a symbol.
- **A built-in chain that is not known** (a supertype outside the table) is an incomplete chain: `NotKnown`, which is assignable, as for a workspace class with an unresolved supertype. A type that does not load has its header from the documentation, which can name a .NET type that the table does not hold, so its chain is not known. A generic supertype is in the table, with its own supertypes, so it leaves the chain known. A header that names a built-in type that is not a sure answer is an incomplete chain too.
- **A built-in type never widens to a workspace type.** A built-in class cannot inherit a workspace class or implement a workspace interface. This holds already (`class-members.md`, "Assignability").

A generic target (`List<X>`) has the type `Unknown`, so no assignment to it is judged.

## Checks

### What oxabl reports after this work

1. **More `LINT0004` findings**, from the new types. Examples: `l = oErr:GetMessage(1).` (`CHARACTER` into `LOGICAL`), `i = NEW Progress.Lang.AppError().` (a class into `INTEGER`), `oSys = oOrderError.` (`app.ordererror` into `Progress.Lang.SysError`), the narrowing `c = oJson:GetLongchar("k").` (`LONGCHAR` into `CHARACTER`), and an `EXTENT` return into a scalar (`c = oJson:GetNames().`). The narrowing findings are the intent of the rule, as for workspace classes.
2. **Two new rules**, in the group `strict.calls`, in preview, so they are off unless a project turns the group on (as `CL001` to `CL005`: a rule stays in preview until its false-positive rate on a real corpus is measured):

| Code | Name | Reports |
| --- | --- | --- |
| `CL006` | `member-call-mismatch` | A call of a method, or a `NEW`, of a built-in class that no overload takes: no candidate has the number of arguments, or each candidate with that number has an argument whose type never converts to its parameter, or whose mode a constant cannot meet. |
| `CL007` | `unknown-member` | A member name that a built-in class, or a class of the workspace, does not have. |

Messages (the class is the documented name of the receiver's type):

- `CL006`, count: ``no overload of `Progress.Lang.AppError:GetMessage` takes 2 arguments``; for `NEW`: ``no constructor of `Progress.Lang.AppError` takes 3 arguments``. "1 argument" for one.
- `CL006`, types: ``no overload of `Progress.Lang.AppError:GetMessage` takes arguments of these types: `CHARACTER` ``, each argument type as `LINT0004` writes it, `?` for a type oxabl does not know, joined with `, `. The `NEW` form starts ``no constructor of `C` ``.
- `CL006`, mode: a constant at an `OUTPUT` or `INPUT-OUTPUT` position. The text names the member and the position.
- `CL007`: ``built-in type `Progress.Lang.AppError` has no member `GetMesage` ``, or ``class `app.Order` has no member `Totl` `` for a class of the workspace.

The span of `CL006` is the whole call or `NEW` expression. The span of `CL007` is the member name.

### When the new rules stay silent

A finding needs every one of these facts. One missing fact gives no finding:

- The receiver's type is a built-in type, and the answer that named it was sure. For `NEW`, the named class is a built-in class. `CL007` also judges a class of the workspace, by the rules of `class-members.md`, "Unknown members".
- The built-in type is complete (`TypeView::is_complete()`: every verdict of both rules reads it). For `CL006` on `NEW`, the table lists at least one constructor of the class, and `can_new()` is true (the compiler reports the other case).
- The receiver role reaches the name with no static mismatch on the anchor. A set with both static and instance candidates is judged by count over all candidates (the compiler takes no call whose count fits none of them).
- `CL007`: the name is in no namespace of the surface (method, property, event, enum member), with any role. A property used as a method is no `CL007`.
- The project's `proversion` is not later than the version of the table (see "One catalog, and the project version").
- No argument of the call is an include reference or a preprocessor reference that did not expand, and the call is not in an include analysed alone.
- `CL006` for types: every argument type that makes a `No` is known. `?`, a narrowing, a class pair at a position of unknown mode, a `TABLE`, `DATASET` or `BUFFER` argument and an `Unknown` type are `Maybe`, which never removes a candidate.
- No documentation-only row is at the level of the name.
- `SUPER(...)` and `THIS-OBJECT(...)` in a constructor are not judged.

`crates/oxabl_semantic/src/misfit.rs` gives the facts of both rules (`builtin_call_misfit` for `CL006`, `unknown_builtin_member` for `CL007`) from the resolved symbols and the same overload sets that the pick reads (`overload::candidates_of`, `reachable_overloads`). The rules only read these. `LINT0001` and its exhaustive match on `UnresolvedReason` do not change.

### Effects on existing rules and features

| Consumer | Effect | Guard against a false positive |
| --- | --- | --- |
| `LINT0004` | Judges built-in member types, `NEW` of a built-in class, built-in variables and parameters, and the built-in lattice. | A documentation-only row has the type `Unknown`; a generic or .NET type is `Unknown`; the lattice fails closed on a supertype outside the table; `Progress.Lang.Object` is the top. |
| `LINT0001` | A built-in type name resolves or stays `External`; a member through a receiver that is not found records `PresentButUnusable`. A class with a built-in ancestor no longer softens a bare name that no level has: access is known, so its built-in levels count as read. | The reason match is exhaustive; no reason is added. The absence of a member is judged only by `CL007`, which is opt-in. |
| `LINT0002`, `LINT0005`, `LINT0006` | An argument that a built-in method or constructor writes back is a write. | An unsure mode counts a read and a write (`class-members.md`, "What a call does to its arguments"). |
| `CL003` | Judges a `RUN` argument that is a built-in member, where a handle meets a type it has no conversion to. | Only primitive types, as today. |
| Hover, definition, highlights, references, semantic tokens | New answers for built-in names (next section). | A name with no resolution still has no answer. |
| Completion, `oxabl/docEntry` | Read the same reader as before; a user class that inherits a built-in class lists the built-in members through `class_surface` (step 4). | None needed. |
| `oxabl analyze` | The `types` section has built-in types; the dependency section does not change. | None needed. |

## Hover and go to definition

Built in step 6. A built-in type and its members have no source file of their own. With a class source from the installation (built in step 11, see "Class sources from the installation"), go to definition and the hover read it. Each request answers:

| Request | On a built-in type name | On a built-in member |
| --- | --- | --- |
| Hover | The header and a line with the kind, the version and a link (below) | Each overload, the declaring type, the version, the link (below) |
| Go to definition | No location. With a class source: the name of the type in its file | No location. With a class source: each declaration of the member in the file of its declaring type |
| Document link | None | None |
| Document highlight | Each use of the type in the document | Each use of the member in the document, `Read` (a property that is assigned: `Write`) |
| Find references | The uses in the workspace, from the id of the type (`references.md`, "Built-in names"); no declaration | The uses in the workspace, from the family of the row; no declaration |
| Semantic tokens | `class`, or `interface` | `method`, `property` or `event`; an enum member is `property` |

Hover of a type:

````text
```abl
CLASS Progress.Lang.AppError INHERITS Progress.Lang.ProError
```

Built-in class of OpenEdge 12.8. [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/Progress.Lang.AppError-class.html)
````

- The header is `CLASS`, `INTERFACE` or `ENUM`, the documented name with its generic parameters (`Progress.Collections.List<T>`), `INHERITS` and `IMPLEMENTS` as the table gives them, and `FINAL` and `ABSTRACT` when the table says so.
- The line says "Built-in class", "Built-in interface" or "Built-in enum".
- The link is the page of the type, in the documentation bundle of the type (`reference` for `Progress.*`, `api-reference` for the others; `class_page_url` of `oxabl_pipeline::navigate`, from `TypeView::write_page`).

Hover of a member:

````text
```abl
METHOD GetMessage(INPUT index AS INTEGER) AS CHARACTER
```

Declared in built-in class `Progress.Lang.ProError` (OpenEdge 12.8). [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/Progress.Lang.ProError-class.html)
````

- The code block is `MemberView::write_signature` (`oxabl_semantic::builtin`), the text that signature help shows too. A method is `METHOD [PROTECTED ][STATIC ]<Name>(<params>) AS <return>`. A property is `PROPERTY [PROTECTED ][STATIC ]<Name> AS <type>`, an event is `EVENT <Name>(<params>)`. The access word is written only when it is `PROTECTED`: a member of the catalog is `PUBLIC` or `PROTECTED`, and `PUBLIC` is the default. Each parameter is `<mode> <name> AS <type>` with `INPUT`, `OUTPUT` or `INPUT-OUTPUT`, then `APPEND`, `BIND` and `BY-REFERENCE` when it has them. A `BUFFER` parameter is `BUFFER <name>` with no mode word, and a table or dataset parameter is `<mode> TABLE <name>` (`TABLE-HANDLE`, `DATASET`, `DATASET-HANDLE` alike). `EXTENT` follows a type, with the count when it is fixed. The hover says nothing about the modes being unknown: the catalog has them.
- Each declaration of the call's overload set is a code block, nearest level first and in table order inside a level, joined by a blank line, at most 10; then the line `N more overloads.` The set is the one that the pick reads (the symbols that the resolve pass made from the surface of the receiver). A method that two levels list with the same parameters and modes (a class and the interface that it implements) is shown once, at the nearer level. The declarations of each declaring type form one group that ends with its own "Declared in" line. The other kinds of member have one declaration: the hover does not list the declarations that a farther level repeats.
- An enum member: the code block `<Enum>:<Member>`, then ``Member of built-in enum `<Enum>` (OpenEdge 12.8).`` and the link.
- The line after the code blocks is ``Declared in built-in class `<Type>` (OpenEdge 12.8).``, with `interface` or `enum` for a declaring type of that kind. `<Type>` is the type whose level declares the member (`Progress.Lang.ProError` for `GetMessage` through an `AppError`), not the receiver's type. The link is the page of that type, as `oxabl/docEntry` gives it. When the overloads were cut at 10, the line `N more overloads.` comes before it, as its own paragraph.
- A group with a documentation-only row (`MemberView::is_docs_only`) has the note "From the documentation only: oxabl has no runtime signature for it." before its "Declared in" line. Such a row shows `?` for a type that the documentation does not give. There is no version filter and no `since` column.
- No "Database effects" section: the effects of a built-in method are not known, and the hover does not claim that there are none.

The highlights of a built-in name mark the uses that read the same declaration: the identity of a type is its row in the catalog, and the identity of a member is its declaring type and its name (`Identity::BuiltinType` and `Identity::BuiltinMember` in `navigate.rs`). A use through a class and a use through an interface that both declare the name are two names. A built-in method has the semantic token `method`, and a static member has the modifier `static`.

## Signature help

Built in step 7 (#853). Signature help and the parameter-name hints read the row of each candidate (`builtin_member(sym)`), with modes known, for a built-in method (instance or static), for `NEW` (the constructors that are public) and for `SUPER(` in a class that inherits a built-in class. The label is `MemberView::write_signature`, the same text as the hover. A `BUFFER` parameter shows `BUFFER name` and no mode; the flags `APPEND`, `BIND` and `BY-REFERENCE` follow the parameter. A documentation-only row is shown with no parameter-name hint. A type that the catalog does not have whole shows its signatures and picks none. `docs/design/signature-help.md` has no seam for built-in classes any more.

## Go to super method

Built in step 8 (#826). `oxabl/superMethod` answers a built-in method that a workspace method overrides or implements. The match is by name and by the parameter list (types, modes, extents; names do not count), as ABL matches an override: `builtin_declares(type, method, params)` in `oxabl_index::hierarchy`. A name match with other parameters is no answer and no gap when the type is reflected. For a project on a newer OpenEdge than the table, a type with no match is a gap. The supertypes of a built-in interface are its `interfaces()`, each as `Inherits`.

A location needs a source file, and a built-in type has none. So the answer gets a list `builtins`: one entry for each built-in method, with the class, the kind, the member, the signature and the JSON of `oxabl/docEntry`. A request without `"builtins": true` gets the same facts as gap texts, so an old client shows a warning and never "this method does not override or implement another". The VS Code command opens the documentation view at the member when the answer has one built-in match and no location, and offers "Open documentation" when it also has locations. With a class source from the installation (next section), the match is a location, and it is no `builtins` entry.

## Class sources from the installation

Built in step 11 (#854). The `OpenEdge.*` and `Ccs.*` classes are ABL classes. Their source ships in procedure libraries under `$DLC/src`. oxabl reads plain `.cls` files only: a person extracts a library once with `prolib`, and `[workspace.sources].dlc` (or `OXABL_DLC_SOURCES`, which wins) names the folder that holds `<package path>.cls`. oxabl reads no `.pl` file (a `.pl` reader is a separate issue). The folder is the one that the `$DLC/` include entries already use: the includes of the installation are below `src` in it, and the class files start at its top.

| Library | `.cls` files | Packages |
| --- | --- | --- |
| `$DLC/src/OpenEdge.Core.pl` | 218 | `Ccs/Common`, `Ccs/ServiceManager`, `OpenEdge/Core`, `OpenEdge/Logging`, `OpenEdge/Security` (2) |
| `$DLC/src/OpenEdge.BusinessLogic.pl` | 46 | `Ccs/BusinessLogic`, `OpenEdge/BusinessLogic` |
| `$DLC/src/OpenEdge.ServerAdmin.pl` | 6 | `OpenEdge/ApplicationServer`, `OpenEdge/Rest`, `OpenEdge/Web` |
| `$DLC/src/netlib/OpenEdge.Net.pl` | 255 | `OpenEdge/Mobile`, `OpenEdge/Net`, `OpenEdge/Web` |

There is no source for `OpenEdge.Messaging`, `OpenEdge.BusinessRules`, `OpenEdge.ABLUnit`, `OpenEdge.DataAdmin` and every `Progress.*` type: these keep "no location". oxabl never asks for the file of a `Progress.*` type, even when the folder holds a file at that path. oxabl looks at the file before it reads it: a path on disk that is not a regular file (a pipe, a device, a folder), or a file of more than 4 MiB, gives no source and is never opened, so a pipe cannot block the request.

### How to fill the folder

Run the commands in a folder that is the `dlc` folder. `prolib` writes each member below the folder where you run it.

```sh
cd "$OXABL_DLC_SOURCES"
for library in \
    "$DLC/src/OpenEdge.Core.pl" \
    "$DLC/src/OpenEdge.BusinessLogic.pl" \
    "$DLC/src/OpenEdge.ServerAdmin.pl" \
    "$DLC/src/netlib/OpenEdge.Net.pl"; do
  prolib "$library" -extract '*.cls'
done
```

If your `prolib` does not take a wildcard, run `prolib <library> -list` and extract each member that the list shows with `prolib <library> -extract <member>`. Extract only the four libraries above: they are the ones that hold ABL source for these packages.

The members of `OpenEdge.BusinessLogic.pl` use `\` as the separator, for example `Ccs\BusinessLogic\IBusinessEntity.cls`. After the extract, a file name that holds `\` is a path: read each `\` as `/`, and move the file to that path. oxabl looks for `Ccs/BusinessLogic/IBusinessEntity.cls` only, so a file that keeps its `\` in the name is not found.

```sh
for name in *\\*.cls; do
  [ -e "$name" ] || continue
  path=$(printf '%s' "$name" | tr '\\' '/')
  mkdir -p "$(dirname "$path")"
  mv -- "$name" "$path"
done
```

Do not commit the extracted files to a repository: the source belongs to Progress. A project keeps the folder on the machine and names it with `OXABL_DLC_SOURCES`.

### What oxabl reads

For a type `OpenEdge.Core.String` oxabl reads one file, `<dlc>/OpenEdge/Core/String.cls`, and no other. It never lists or walks the folder. A file with no built-in type of the installation reads nothing from it: the read starts when a request asks about such a type, and each file is read once for each request. The file goes through the file system of the run, so an open buffer of the file shows its unsaved text. A name part that is not a plain name part (an empty part, `/`, `\`, `..`) has no path.

The file is the source of the type only when it declares the type: its first `CLASS`, `INTERFACE` or `ENUM` statement must carry the full name of the type, in any case. Any other file at that path is not a source, and the type has no location.

The members still come from the table. The file gives places and doc comments:

| Request | With a class source |
| --- | --- |
| Go to definition and peek of a type name | The name of the type in its header. Each use is a place that names the type: a type in a `DEFINE`, a `NEW`, a type before a static call, a `USING` |
| Go to definition and peek of a member | Each declaration of the name in the file, with the kind of the row: a method with two overloads in the file gives two places, because the file does not say which one the row is. A constructor needs only its kind. A member that the table has and the file does not show has no location |
| Hover of a member | The doc comment of each declaration of the name in the file of the declaring type, after the code blocks of that type and before its "Declared in" line, at most 10 comments of at most 40 lines. The hover of a type has no doc comment |
| Type hierarchy | The item of a built-in type with a source is placed at the name of the type in its file, with the detail `built-in type`. Its supertypes are still placed at the name that the code writes (the key of the item keeps it). A type with no source is placed as before |
| Go to super method | A match in a type with a source is a place in its file, and is no `builtins` entry. When the file shows more than one member of the name, each is a place and a gap says so; when the match rests on a parameter that oxabl cannot compare, a gap says that the member of the file may be an overload. A match with no file, or in a file that does not show the member, stays a `builtins` entry |

A workspace class of the same name wins, as it does for the types: the name then resolves to the class of the workspace and has no built-in place. A doc comment is the comment that stands directly above the declaration: one block comment, or a run of `//` lines, with annotation lines (`@name`) allowed between them and the declaration. A blank line, other code, or a comment that shares its line with other text means there is no doc comment. The marks, the lines of dashes and the common indent are removed. The Markdown characters of the text are escaped, and the lines keep their breaks.

The source is read-only for oxabl: it never writes the folder. Find references of a built-in name never reads these files, a built-in member has no reference lens, and rename refuses a built-in name.

## One surface for every origin

Code completion (#436), signature help (#438) and the type hierarchy (#440) need "the members of class X with their signatures" and "the supertypes of X", for user and built-in classes alike. `master` has this interface: `class_surface` over a `ClassSource` (`crates/oxabl_semantic/src/surface.rs`), which gives `SurfaceMember`s with a `MemberOrigin`. This work keeps it as the one API (step 4, built):

- `ClassSource` gets one method with a default, `searches_paths`: whether a miss of `class` is a fact. A built-in type is the answer for a supertype name only when every earlier candidate was looked up, as in the resolve pass. No `ClassSource` is made over the table, and there is no `Chained` source.
- The walk of `class_surface` reads a supertype name with `lookup_supertype_with`, the one function of the resolve pass, so the compiler order is the same. A built-in supertype ends the walk. After the user levels, the surface reads the flattened `Catalog::surface` of each built-in type that the walk reached, and then the shared tails (the implicit methods of an enum and of a flags enum, and `Progress.Lang.Object`), in place, with no list of members. A built-in receiver is `ClassRef::Builtin(BuiltinTypeId)`, and a member is a `SurfaceMember` with `MemberOrigin::Builtin(BuiltinMemberId)`, no `MemberSignature` and the count of its rows in `builtin_rows`.
- The surface reads the rows as the resolve pass reads them. The access rule is the one of the levels of the workspace. The first row of a name that the access rule reaches gives its kind, and a nearer declaration of another kind hides the name. A row of a built-in level with the parameter types of a nearer method of the workspace or of a nearer built-in level is the method that one overrides, and a pair that oxabl cannot compare leaves the surface incomplete. A tail gives only a name that no level gave. A value or a type name of a built-in class is read from outside: its `PUBLIC` members only, also in a subclass. The `PROTECTED` members of a built-in ancestor are reached through `THIS-OBJECT`, `SUPER` and the names of the body. A unit test (`surface_builtin_tests.rs`) compares, for every reflected class and each role (`Instance`, `TypeName`, `ThisObject`, `Super` and the type name of a parent in a subclass), the names `class_surface` gives with the names that the resolve pass finds. It leaves out the events: a value reference finds none.
- `ClassSurface::complete` is true for a user class whose built-in ancestors are complete (`TypeView::is_complete()`).
- Hover reads `MemberView::write_signature` and the page link of the declaring type (step 6). The documentation text of #473 is later work.

One limit of the resolve pass shows in the lists, and a fix of the pass is a fix of the surface too: the type name of a built-in parent in a subclass reaches no `PROTECTED` static member, as `class-members.md` gives it to a workspace parent. A built-in type with a static member of the name of a member of `Progress.Lang.Object` (`Progress.Lang.Class:GetClass`) lists the instance `GetClass()` too: its surface holds the row.

## Incremental analysis in the daemon

The table is static data. It is no salsa input and no query, and it never changes while the daemon runs. Nothing changes in `oxabl_daemon`: a user class that inherits a built-in class has the same `ClassDescriptor` facts as before.

## Cost

- **Lexer and parser:** no change. A class name is `Kind::Identifier` already.
- **Resolve, single file with no class:** no new work. The table is asked only after the scope tree misses a type name, as today. A file that names no built-in type makes no `BuiltinRun` (the test `check_builtin_counts.rs` counts it).
- **A built-in type used in a file:** one lookup in the hash table of the type names for each candidate spelling (memoized per run in `type_lookups`, as today; with no index the `BuiltinRun` keeps each spelling of a sure answer, so a name that the file writes twice is searched once) and one symbol for the type. No symbol for a supertype. With no index, a class-typed declaration also asks the catalog once (it asked nothing before), as a `NEW` does.
- **A member through a built-in receiver:** the name is hashed once for the file (`BuiltinRun::names`: one lookup in the hash table of the member names), then one binary search of the surface of the type (`members_named`, no allocation), then one symbol for each candidate, with its type, its parameters and its row, in shared vectors of the symbol table (`JsonObject:Add` has 17 candidates). A candidate costs about 340 instructions: its symbol and its run, the type of its return value and its parameters. The measured numbers and the budgets are in `builtin-classes-steps.md`, "Cost": `builtin_members` costs 60.3% more than master (resolve; 66.4% for `analyze_file`) and `builtin_classes` 5.5% less (budgets +20%: missed, and +10%: met), and both stay far below their twins. A candidate with no parameter list, read from its row when the pick needs it, was measured and dropped: the resolve pass costs less and `analyze_file` more, because the pick reads each candidate at each call ("Step 13, the second pass: the numbers").
- **`Progress.Lang.Object`:** a lookup on a miss, not a level of every walk.
- **A class with no built-in ancestor** skips the built-in work.
- **Static data:** the blob of the catalog (`builtin-data-layout.md`): 543,388 bytes raw and 145,925 bytes gzip. `oxabl_wasm` is 304,062 bytes smaller raw than master `0feab92b2` and 82,525 bytes larger gzip (budget +50,000: missed by 32,525; the `wasm` job guards both sizes). See `builtin-classes-steps.md`, "Cost".

The first attempt (#537) measured `class_members/resolve` +9% and `builtin_classes/resolve` ×2.1. This design removed most of that cost, because the first attempt made a symbol for every level of every chain and a map for every level. The budgets, the base numbers and the final state of each budget are in `builtin-classes-steps.md`, "Cost".

Benches (`AGENTS.md`, "Benchmarks"):

- The fixture `builtin_classes` gets more work (symbols, members). Its numbers go up; the steps note states them and why.
- The fixture `builtin_members` in `crates/oxabl_semantic/benches/semantic_bench.rs` is the input for every step: a program with `CATCH e AS Progress.Lang.Error`, `JsonObject` calls with overloads, a static call, an enum member, and a user class of the file that inherits `Progress.Lang.AppError`. No index.
- `tiny`, `medium`, `skipped`, `schema_heavy`, `class_members` and `class_members_indexed` must not change. Measure them on the base and on the branch with `valgrind --tool=callgrind` instruction counts, and state the numbers in the pull request.

## Out of scope, and the seams left

| Work | Issue | Seam |
| --- | --- | --- |
| .NET types (`System.*`, `Telerik.*`, `FROM ASSEMBLY`) | #465 | A .NET supertype or type is outside the table; the lookup gives `Unknown`, and a level with a .NET supertype is opaque. An assembly catalog is a further level source of the walk. |
| Generic types (`List<T>` with type arguments) | none | `Unknown` for a type parameter and a generic instance; the table keeps the type parameter names. |
| A catalog for each OpenEdge version | none | One table today, with documentation-only rows for the members that the documentation has and 12.8 lacks; a second table needs a rule that picks it from `proversion`. Today `proversion` only tells that the table is behind. |
| `CL006` for a workspace or local receiver | none | One condition in the rule (the receiver origin); needs a dogfood pass first. |
| One-line descriptions in the hover | #473 | The row has the page link. |
| A `.pl` reader for class sources | none | The source folder of "Class sources from the installation". |

## Open facts

None. The compiler facts that this design relies on (OpenEdge 12.8.9, `COMPILE`) are in "A user class with the name of a built-in type" and "`Progress.Lang.Object` on every surface".

## Tests

The black-box tests are split by feature and run through `oxabl check` and `oxabl lsp`: `builtin_types_cli.rs`, `builtin_members_cli.rs`, `builtin_calls_cli.rs`, `builtin_members_lsp.rs`, `builtin_navigation_lsp.rs`, `signature_help_builtin_lsp.rs`, `builtin_sources_lsp.rs` and `builtin_references_lsp.rs` (`crates/oxabl/tests/cli_tests/` and `lsp_tests/`), with the shared helpers in `crates/oxabl/tests/common/builtin_classes_ws.rs`. `check_builtin_counts.rs` runs `oxabl check` and counts the `BuiltinRun`s of a file. The resolve pass has its own unit tests in `crates/oxabl_semantic/src/resolve_builtin_tests.rs`. They cover every acceptance criterion of #154 and every fail-closed case in this document. The parity fixture table (`crates/oxabl_pipeline/src/fixtures.rs`) gets rows for built-in member types, so the CLI, the language server, the pipeline and the WASM client agree.
