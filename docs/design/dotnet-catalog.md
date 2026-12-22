# The catalog of .NET types

This document is the design of GitHub issue #465: the language features know the .NET classes that ABL code for the .NET GUI uses (`System.Windows.Forms.Form`, `System.Text.StringBuilder`, vendor controls), from a catalog that oxabl reads from the assemblies in safe Rust. No .NET runtime and no OpenEdge are needed.

## The rule that decides every case

**Fail closed.** With no catalog, no .NET name is judged. A fact that the catalog does not give is not a finding. A missing base type, a type that the catalog lacks and a catalog that cannot be read each remove findings and never add one.

## Parts

| Part | Where | Job |
| --- | --- | --- |
| Reader | `crates/oxabl_dotnet`: `pe.rs`, `metadata.rs`, `schema.rs`, `signature.rs`, `assembly.rs` | The PE32 and PE32+ container and the ECMA-335 metadata of one assembly, to its public types and public members. |
| `assemblies.xml` | `assemblies_xml.rs` | The references of an OpenEdge `assemblies.xml`. |
| Builder | `generate.rs` | `generate_catalog`: the assemblies of an `assemblies.xml`, or every `.dll` of some directories, to one catalog. |
| Catalog | `catalog.rs` | The sorted, versioned table and its lookups. |
| Configuration | `oxabl_workspace::DotnetConfig`, `[dotnet]` | Where the catalog file, the `assemblies.xml` and the assembly directories are. |
| Load | `oxabl_pipeline::PipelineConfig::dotnet` | One read for each configuration. |
| Resolve | `oxabl_semantic`: `TypeLookup::Dotnet`, `dotnet.rs` | .NET types and their members, and `SEM0004`. |
| Editor | `oxabl_pipeline`: `completion/types.rs`, `completion/handles.rs`, `navigate/hover.rs`, `dotnet.rs` | Completion of types and members, and hover. |
| Command | `crates/oxabl/src/dotnet_cmd.rs` | `oxabl dotnet-catalog`. |

## The reader

The reader takes a byte slice and gives a `Result`. It never panics: each read is checked, and a damaged file gives an error that names the damage (`MetadataError`).

- **PE.** The DOS header (`MZ`, `e_lfanew`), the PE signature, the COFF header, the optional header (PE32 `0x10b` and PE32+ `0x20b`), data directory 14 (the CLR header), the section headers, and the translation of an RVA to a file offset. A file with no CLR header is `NotManaged`.
- **Metadata.** The root (`BSJB`), the stream headers, the heaps, and the `#~` tables stream: the `Valid` mask, the row counts, and the width of each column. A string, blob or GUID index is two or four bytes by the heap-size flags. A simple index is two bytes when the table has fewer than 65536 rows. A coded index is two bytes when every table that it can name has fewer than `2^(16 - tag bits)` rows. The columns of the 45 known tables are one constant table (`schema.rs`), because a row has no length and the tables that follow depend on its width. A table the reader does not know is refused, because it cannot place the next one. The uncompressed `#-` stream is refused.
- **Limits.** Every count is bounded by a constant and by the bytes that exist. `MAX_TABLE_ROWS` (2^22) caps a row count. `lay_out` checks that every table fits in the stream before a cell is read, so a count that lies costs an error and no memory. The stream count, the section count, the version string, the name length, the signature depth (32) and the nesting depth of a type name (64) have limits too.
- **Types.** A type is public (`Public`, or `NestedPublic` in an exported type). A nested type is `Namespace.Outer+Inner`. The arity suffix is cut (``List`1`` is `List`), and the names of the generic parameters are in `type_params`. The kind is read from the flags and the base type: interface, enum (`System.Enum`), struct (`System.ValueType`) or class.
- **Interfaces that are not public.** A public class can implement an interface that only its own assembly, or an assembly it names as a friend, can see (`System.Windows.Forms.Control` implements many). Such a name would leave the hierarchy incomplete, so no member of a .NET control would ever be judged. The builder takes each one out of `implements` and puts the public interfaces that it inherits in its place. This treats it as complete: ABL cannot name the interface, so it cannot call a member through it, and a member that the class implements implicitly is a public member of the class itself. The reader records the interfaces that are not public of each assembly, and the builder removes them once every assembly is read, matching by assembly and by name with arity. An interface of an assembly that was not read stays in the list, and the hierarchy stays incomplete.
- **Members.** Public fields (the literal fields of an enum are `EnumValue`, and `value__` is left out), public methods, constructors (named with the name of the type), properties and events. A method that a property or an event owns through `MethodSemantics` is not a method. A static constructor is not a member. A property is read-only or write-only by the public accessors that it has. A property or an event with no public accessor is left out.
- **Signatures.** The ECMA-335 blobs give the types: `BOOLEAN` is `LOGICAL`, `I1` to `I4` is `INTEGER`, `U4`, `I8` and `U8` are `INT64`, `R4`, `R8` and `System.Decimal` are `DECIMAL`, `STRING` and `CHAR` are `CHARACTER`, `VOID` is `VOID`, an array is `<element> EXTENT`, a class is its qualified name, a generic instance is `Name<Arg, Arg>`, and `VAR` and `MVAR` are the names of the generic parameters. A `BYREF` parameter is `OUTPUT` with `[Out]` and `INPUT-OUTPUT` without it.
- **Bad parts.** A part of a good file that does not decode (a signature, a name outside its heap) drops that member or type. One bad row does not hide an assembly.

## The catalog

`DotnetCatalog` is `version: 1`, the assemblies and the types. A catalog file that an older oxabl wrote has the same version and is read as before: it still lists the interfaces that are not public, so `check` reports no unknown member on those classes until `oxabl dotnet-catalog` writes the file again. The types are sorted by a folded key: ASCII lower case, with `+` as `.`. A lookup is a binary search with no allocation. `Outer+Inner` and `Outer.Inner` are one name, and so are `Form` and `FORM`. A name with generic arguments (`List<T>`) or an arity suffix finds the type of that arity, and the nearest arity when there is none. A file that is not sorted is sorted when it is read.

Two types with the same folded name and arity are one. The assembly with the smaller name stays, so the catalog does not depend on the order of the directories. A catalog has at most `MAX_CATALOG_TYPES` types and `MAX_MEMBERS_PER_TYPE` members of a type.

`members_of_hierarchy` and `find_members` walk the type, its base class and its interfaces, breadth first, with a visited set, `MAX_HIERARCHY_DEPTH` (64) levels and `MAX_HIERARCHY_TYPES` types. The answer says whether the walk is `complete`: every base type and interface was in the catalog, and no limit was met. Only a complete walk may call a member absent.

## Resolution

`AnalysisContext::dotnet` holds the catalog. A client does not pass it to each call: `WorkspaceIndex::dotnet()` offers it, and `AnalysisContext::with_index` takes it from the index. `BatchIndex::with_dotnet` and the daemon's `SnapshotIndex` carry the catalog of the `PipelineConfig`, so the CLI, the language server and the completion base analyse with the same catalog.

`search_in_imports` asks the catalog after the workspace index and the built-in classes, so neither is hidden by a .NET type. The candidates are those of the `USING` statements, as for any class. An import `FROM ASSEMBLY` also asks the catalog. A hit is `TypeLookup::Dotnet(id)`. It is `External` to every rule: no dependency edge and no gap. It is recorded for three things:

- a declaration (`SymbolTable::dotnet_type`), for a variable, a parameter, a property or a routine return type;
- an expression (`SymbolTable::dotnet_expr`): a `NEW`, a type name used as a receiver (a static access), and a member or call whose result is a type of the catalog, so a chain is read one link at a time;
- a member (`SymbolTable::dotnet_member`): the first member of the name, for hover.

A member access on such a receiver is looked up in `dotnet::judge_member`. A name that is any member of the hierarchy, of any kind, is found. A name that no member has, in a `complete` hierarchy, is `SEM0004` (a warning, once for each node). It is not judged when the walk is not complete, for the four names that every ABL object has (`Clone`, `Equals`, `GetClass`, `ToString`), and after an event. A constructor is not a member. A static member through a value, and the reverse, are found and not reported, as for the classes of the workspace.

A name of a .NET class that is in no list is not `undefined-symbol` when it is in a shipped namespace (`Progress`, `OpenEdge`, `System`, `Microsoft`, `Infragistics`, `Telerik`), when a `USING ... FROM ASSEMBLY` supplies it, and when its namespace, or the wildcard that could supply it, is a namespace of the catalog. A class of any other namespace is judged as any class is. The catalog does not change what a class of the workspace means: the index answers first.

## Editor features

- **Types.** The catalog adds one list to the class listing of type completion, after the built-in classes. It is made once for each catalog (`DotnetTypes::class_listing`). A list of types is always incomplete.
- **Members.** After `var:` and after a type name, the members come from the hierarchy: an item for each name and kind, with its signature as the detail and `(+n overloads)`. A value reaches the instance members and a type name the static members. A chain follows `Hierarchy::result_type`. The list is incomplete when the walk is not complete.
- **Hover.** The signature of the member, with its overloads on the type that declares it, and the type and assembly that declare it; or the header of the type with its assembly.

## Out of scope

- Protected members, and so the members that a class which inherits a .NET class gets. The member checks of a class body are unchanged.
- The type of a .NET member in the type lattice (`LINT0004`, `CL003`): it stays `Unknown`.
- Overload resolution, and the arity or the argument types of a call.
- A project's own namespace that no catalog and no `FROM ASSEMBLY` names.
- Windows reference assembly lookup beyond the framework directories and the global assembly cache.

## Tests

- `crates/oxabl_dotnet/src/tests/`: the reader over assemblies that the builder (`synth.rs`) writes, in PE32 and PE32+ form and with wide heaps and wide coded indexes; every truncation and every single-byte damage of an assembly, and random damage with a generator that replays; the catalog; and the builder of catalogs. `tests/real_assembly.rs` reads the assemblies of a .NET installation when `OXABL_DOTNET_TEST_DIR` names them (every test is `#[ignore]` and fails without the variable).
- `crates/oxabl_semantic/tests/dotnet_catalog.rs`: resolution and `SEM0004`, and that no catalog judges nothing.
- `crates/oxabl_pipeline/tests/integration/dotnet_features.rs`: completion, hover and the findings of a lint run, with the catalog and without it.
- `crates/oxabl/tests/cli_tests/dotnet_catalog_cli.rs`: `oxabl dotnet-catalog` from synthetic `.dll` files and an `assemblies.xml`, and `oxabl check` with the catalog it wrote.
