# The built-in class catalog

The built-in classes (`Progress.*`, `OpenEdge.*`, `Ccs.*`) get their member signatures from the runtime, not from the documentation. An ABL program reflects each type on a licensed OpenEdge installation and writes its facts. A codegen step turns the facts into a committed catalog. A second codegen step, the join, reads the catalog and the documentation crawl, and compiles them into the table that the analysis reads. This note describes the three parts: the reflection, the catalog and the table. The join is in `builtin-data-layout.md`.

The plan is in #855. The issues are #850 (reflection and catalog), #851 (the comparison with the crawl, now the join), #852 (table) and item 2 of #688 (one full crawl). `builtin-classes.md` of #537 describes the features that read the table; this note replaces its sections "The data", "Quirks and errors", "Overrides" and "The data form".

## The rule

The runtime is the source of the type facts and the member signatures. The documentation is the source of the type list, the page links and, later, the hover text (#473). Nothing is guessed: a fact that no source gives is not in the catalog. The join decides each difference between the two sources by a rule of the code (reflection wins for every fact of a type that loads), and it refuses what no rule decides (`builtin-data-layout.md`, "The join").

## What reflection gives

Measured on OpenEdge 12.8.9 (Linux, batch client `_progres -b`) with a probe of `Progress.Lang.Class` and `Progress.Reflect.*`. The reflection of all 1,248 documented names takes about one second.

| Question | Answer |
| --- | --- |
| The classes that the AVM implements (`Progress.Lang.Object`, `AppError`, `Class`, `Error`, `Enum`) | Reflection gives their members, with modes, access and extents. `Progress.Lang.Object` has `GetClass`, `ToString`, `Equals`, `Clone`, `Next-Sibling` and `Prev-Sibling`. `Progress.Lang.Class` has 55 public method overloads and 3 properties. |
| Each type | Kind (`IsInterface`, `IsEnum`, `IsFlagsEnum`), `IsAbstract`, `IsFinal`, `IsGeneric`, `IsSerializable`, `HasStatics`, `IsInstantiable`, `SuperClass`, `GetInterfaces`. An interface has no `SuperClass`; `GetInterfaces` gives the interfaces that it extends. |
| Constructors | `GetConstructors` with `Public`, `Protected` and `Instance`. The `Static` flag is an error (18042): reflection gives no static constructor. |
| Methods, properties, events, variables | `GetMethods`, `GetProperties`, `GetEvents`, `GetVariables` with `Public`, `Protected`, `Instance`, `Static` and `DeclaredOnly`. Each member gives its access, `IsStatic`, `IsAbstract`, `IsFinal`, `IsOverride`, `DeclaringClass` and `OriginatingClass`. A property also gives `CanRead`, `CanWrite`, `GetterAccessMode` and `SetterAccessMode` (`OpenEdge.Core.Memptr:ExternalAllocation` has a public getter and a private setter). |
| Types and extents | `DataType` (a `Progress.Reflect.DataType` value), `DataTypeName` (the class name for `Object`) and `Extent`: `0` for a scalar, `n` for a fixed size, `?` for an indeterminate `EXTENT`. `MEMPTR` and the class `OpenEdge.Core.Memptr` are two different data types. |
| Parameters | `Mode` is a flags enum: `Input`, `Output`, `InputOutput`, `Append`, `Bind`, `ByReference`. A `BUFFER` parameter has no mode (an empty value). One parameter is `Input,Bind`. |
| Enums | `GetEnumNames` and `GetEnumValues` give the members and their values in one order. Two names can have one value (`Ccs.BusinessLogic.CommitScopeEnum`: `Row` and `Default` are 2). A name can hold a hyphen (`HashAlgorithmEnum:SHA-256`, `Flags:Package-Protected`). Reflection gives the members of the `OpenEdge.*` and `Ccs.*` enums, which the documentation does not list. |
| A generic type | The name with its parameters (`Progress.Collections.List<T>`) does not load (15214). The bare name (`Progress.Collections.List`) loads the definition: each type parameter reads as its constraint `Progress.Lang.Object`, and a member type that names a generic instance loses its arguments (`IIterator`). A closed name (`List<Progress.Lang.AppError>`) loads with the argument in every member type. Reflection does not check the constraint, and it does not give the parameter names (`T`, `K`, `V`). |
| Private and package members | With the `Private`, `Package-Private` and `Package-Protected` flags, reflection gives them too. The importer counts them and writes none (see "The filter"). |
| Spelling | A class name in a signature keeps the spelling of the source that declares the member (`Progress.Lang.error` in one signature). |
| `Progress.Lang.Enum`, `FlagsEnum`, `Class` | Not abstract and `IsInstantiable` is true, but they have no public constructor. `NEW` of such a type does not compile, so the table says that a type can be used with `NEW` when it is a class, is not abstract and has a public constructor. |

What reflection does not give: the names of the type parameters of a generic type (the documentation gives them), static constructors, a description, and any type that the runtime cannot load.

### The PROPATH

The default PROPATH of the batch client holds `$DLC/tty` and the `.apl` libraries of `OpenEdge.BusinessLogic`, `OpenEdge.Core`, `OpenEdge.ServerAdmin`, `ablunit`, `dataadmin` and others. It does not hold `$DLC/tty/netlib/OpenEdge.Net.pl`, `$DLC/tty/messaging/OpenEdge.Messaging.pl` or `$DLC/tty/rules/OpenEdge.BusinessRules.pl`, so `OpenEdge.Net.*`, `OpenEdge.Messaging.*` and `OpenEdge.BusinessRules.*` do not load.

The command sets the PROPATH to `$DLC/tty` and the `.pl` libraries of a fixed list (`LIBRARIES` in `crates/oxabl_codegen/src/builtin_reflect/libraries.rs`). On 12.8.9 the list has eight libraries: `OpenEdge.BusinessLogic`, `OpenEdge.Core`, `OpenEdge.ServerAdmin`, `ablunit`, `dataadmin`, `messaging/OpenEdge.Messaging`, `netlib/OpenEdge.Net` and `rules/OpenEdge.BusinessRules`. It uses the `.pl` libraries and not the `.apl` libraries, because `prolib -list` cannot open an `.apl` file (error 20747), and the two kinds of library hold the same classes. The command lists every `.pl` library under `$DLC/tty` with `prolib -list`. It fails, and names the library, when a library holds r-code of `OpenEdge/`, `Ccs/` or `Progress/` and is not in the list, when a library of the list is not in the installation or holds no such r-code, and when `prolib` cannot list a library (a library that is not known is not a library without class r-code). The runtime adds the ADE libraries and `$DLC` to the PROPATH by itself; the dump records the PROPATH that the runtime used.

### Types that do not load on 12.8.9 (Linux)

49 of the 1,253 documented types do not load. Each gives message 15287 ("Could not dynamically find class"), and no other message. The crawl of the documentation holds the 12.8 API reference and the 13.1 ABL reference, so a documented type can be newer than the runtime.

| Types | Count | Why |
| --- | --- | --- |
| `Progress.Data.*` | 14 | Types of the GUI for .NET client. `Progress.NetUI.Common.dll` and `Progress.NetUI.NetCore.dll` in `$DLC/bin` hold the names `Progress.Data`, `Progress.Util` and `BindingSource`, `EnumHelper` and `TypeHelper`. The Linux batch client does not load them. |
| `Progress.Windows.*` | 12 | The same client. `Progress.Windows.Form` is documented as a subclass of `System.Windows.Forms.Form`, a Windows .NET class. |
| `Progress.Util.*Helper` | 6 | The same client. For example `EnumHelper` documents static methods on `System.Enum`, a .NET type. |
| `OpenEdge.Security.*` (`PAMStatusEnum`, `Provider.*`, `STS.*`) | 12 | No library, loose r-code or archive of the installation holds them. A search of `$DLC` and the management directory for the name `PAMStatusEnum` finds nothing, and the same search finds a class that does load (`HashAlgorithmEnum`) in the libraries. The classes are not part of this installation. Where they come from is not known. |
| `Progress.Lang.Annotation`, `OpenEdge.Web.CatalogWebHandler`, `OpenEdge.Web.DataObject.Writer.IOpenAPIServiceWriter`, `OpenAPI31ServiceWriter`, `OpenAPI32ServiceWriter` | 5 | No library of the installation holds the r-code of the four `OpenEdge.Web` types, and the runtime does not have `Progress.Lang.Annotation`. They are probably new in 13.x: the crawl does not record the bundle of a type. |

No library of this installation can be added to the PROPATH to load more of them.

The GUI for .NET client of OpenEdge 12.8 on Windows (`prowin.exe -b`, the `.pl` libraries of `$DLC/gui`) loads 26 of them: the 14 of `Progress.Data.*`, the 6 of `Progress.Util.*Helper` and 6 of `Progress.Windows.*`. Its closure adds 3 types that no list holds (`Progress.Data.DataSource`, `Progress.Data.IDataSource`, `Progress.Windows.IFormCommon`). The catalog takes these 29 from it (see "Another installation"). 23 types still do not load there:

| Types | Count | Why |
| --- | --- | --- |
| `Progress.Windows.MDIChildRadForm`, `MDIChildRadRibbonForm`, `MDIChildShapedForm`, `OERadForm`, `OERadRibbonForm`, `OEShapedForm` | 6 | The documentation gives them a `Telerik.WinControls.UI` superclass, and the installation has no Telerik control assemblies. |
| `OpenEdge.Security.*` | 12 | The Windows installation does not load them either. |
| `Progress.Lang.Annotation` and the 4 `OpenEdge.Web` types | 5 | The same. |

The catalog writes each of the 23 with the message number and `"tried": ["windows-gui"]`. The table keeps their documented members as documentation-only rows (see "The table").

### The source of the `OpenEdge.*` and `Ccs.*` classes

For #854. The installation ships class source in procedure libraries under `$DLC/src`; the r-code is under `$DLC/tty`:

| Library | `.cls` files | Packages |
| --- | --- | --- |
| `$DLC/src/OpenEdge.Core.pl` | 218 | `Ccs/Common`, `Ccs/ServiceManager`, `OpenEdge/Core`, `OpenEdge/Logging`, `OpenEdge/Security` (2) |
| `$DLC/src/OpenEdge.BusinessLogic.pl` | 46 | `Ccs/BusinessLogic`, `OpenEdge/BusinessLogic` (the member names use `\` as separator) |
| `$DLC/src/OpenEdge.ServerAdmin.pl` | 6 | `OpenEdge/ApplicationServer`, `OpenEdge/Rest`, `OpenEdge/Web` (the r-code library has 25 units) |
| `$DLC/src/netlib/OpenEdge.Net.pl` | 255 | `OpenEdge/Mobile`, `OpenEdge/Net`, `OpenEdge/Web` |

No source: `OpenEdge.Messaging` (`$DLC/tty/messaging`, 67 units), `OpenEdge.BusinessRules` (`$DLC/tty/rules`, 6), `OpenEdge.ABLUnit` (`$DLC/tty/ablunit.pl`, 28), `OpenEdge.DataAdmin` (`$DLC/tty/dataadmin.pl`, 521), and the `Progress.*` classes, which the AVM implements.

## The reflection

`cargo run -p oxabl_codegen -- builtin-reflect [--dump FILE] [--dump-only] [--out FILE]` runs the program `crates/oxabl_codegen/resources/dump-builtin-classes.p` in the batch client, checks the dump, and imports it in the same process with the code of `builtin-catalog`. The program is embedded in the binary, as `oxabl_build` embeds its worker programs, so a run needs no copy of the repository. The command is Rust and not a shell script: helpers of the project are Rust (`docs/TIGER_STYLE.md`, "Dependencies and tools").

The command needs an installation with a licence that permits `_progres`. It runs the batch client in one of two ways:

- `DLC=/path/to/dlc` runs it on this machine. The work directory is under `OXABL_OPENEDGE_SCRATCH` or, when that is not set, under the temporary directory.
- Where OpenEdge runs in a container or on another host, the command takes the variables of the real-AVM suite instead of `DLC`: `OXABL_OPENEDGE_EXEC` (the prefix that runs a command there, as a JSON array; `{root}` stands for the directory that the command starts in), `OXABL_OPENEDGE_SCRATCH` (a directory there that exists) and `OXABL_OPENEDGE_DLC` (default `/psc/dlc`). The prefix wins when both ways are set. The command moves the program, the name list and the dump through the standard input and output of that prefix, so it needs no shared directory. It also enters the work directory itself, so a prefix with no `-w` is enough.

### Input

The qualified names of the documented types, from `resources/progress_builtin_classes.json`, one name for each line, with the generic parameters (`Progress.Collections.HashMap<K,V>`).

### The program

The program reads the list from the file in `OXABL_REFLECT_LIST`, writes the dump to the file in `OXABL_REFLECT_OUT`, and reads `$DLC/version` (the command sets `DLC`, `PROPATH` and the two variables). For each name, it reflects:

1. A plain name: the name.
2. A generic name with `n` parameters: the bare name, then two closed names. Run A puts `Progress.Lang.AppError`, `Progress.Lang.SysError`, `Progress.Lang.SoapFaultError` at parameters 1 to 3; run B puts `Progress.Json.ObjectModel.JsonObject`, `Progress.Json.ObjectModel.JsonArray`, `Progress.Lang.ParameterList`. More than three parameters is an error.
3. Then each class name that a reflected type names (parent, interface, member type, parameter type) and that is not on the list, once, so the catalog is closed. The names fold to lower case before the comparison, so `Progress.Lang.error` is not a new type. A generic type in the closure is an error, because its type parameters come from the list: the type must be added to the crawl. The closure adds 6 types on 12.8.9 (`Progress.Database.DBConfig`, `Progress.Database.Storage`, `Progress.Web.AbstractWebRouter` and three `OpenEdge.Messaging.Internal.I*Delegate`). The program stops with an error after 3,000 types.

It uses a named stream for its output, as `dump-metaschema.p` does, and `BLOCK-LEVEL ON ERROR UNDO, THROW`. A type that does not load with message 15287 gives a `NOTLOADED` line. Any other error stops the program: it prints the request number and the messages, removes the dump and writes no `END` line. `QUIT` has no exit code, so the exit status of the batch client says nothing. The command reads the dump with the reader of the import: a dump without an `END` line, or with a count that is not the number of `TYPE` lines, makes the command exit with 1, print the output of the batch client, and write no dump and no catalog. The batch client that exits with a status other than 0, and the program that writes no dump, fail the same way. The work directory is made by the command, holds only the program, the list and the dump, and the command removes each file by name and then the directory, also after a failure. A kill of the command by a signal leaves it. The program also stops when a field of a line would be empty or hold a TAB, a line end, `:` or `;` where the form does not allow it, and when a class is not the class that was asked for.

The program asks for every access at once (`Public`, `Protected`, `Private`, `Package-Private`, `Package-Protected`, `Instance`, `Static`, `DeclaredOnly`) and sorts the members by their access: `Public` and `Protected` give a member line, the others a `HIDDEN` line. A constructor has no static form. The name of a hidden constructor is the simple name of its type.

The command takes three options: `--dump FILE` keeps the dump in `FILE`, `--dump-only` stops after the dump, and `--out FILE` gives the path of the catalog to the import. A run on 12.8.9 takes about two seconds.

### The dump

The dump is text, one fact on each line, fields separated by a TAB. It is the contract between the program and the codegen, and it is not committed.

```text
OXABL-REFLECT	1
OPENEDGE	OpenEdge Release 12.8.9 as of Mon Aug 11 16:51:41 EDT 2025
PROVERSION	12.8
PROPATH	<the PROPATH>
REQUEST	<name as asked>	<form: plain | bare | closed-a | closed-b | closure>
NOTLOADED	<name>	<message number>
TYPE	<TypeName>	<class | interface | enum>	<flags: abstract,final,flagsenum,generic,serializable,statics,instantiable>	<SuperClass or ->
IMPLEMENTS	<name>
ENUM	<name>	<value>
CONSTRUCTOR	<access>	<params>
METHOD	<name>	<access>	<flags: static,abstract,final,override>	<type>	<params>
PROPERTY	<name>	<access>	<flags>	<type>	<getter access or ->	<setter access or ->
EVENT	<name>	<access>	<flags>	<params>
VARIABLE	<name>	<access>	<flags>	<type>
HIDDEN	<constructor | method | property | event | variable>	<name>	<access>
END	<number of TYPE lines>
```

A `<type>` is `<DataType>:<DataTypeName or ->:<Extent>` (`Character:-:0`, `Object:OpenEdge.Core.Memptr:0`, `Character:-:?`). `<params>` is a list of `<Mode>:<Name>:<type>` separated by `;`, and `-` for none. Access is the name of the `Progress.Reflect.AccessMode` value. The member lines follow their `TYPE` line until the next `REQUEST` or `END`.

The import reads these details. The program writes the same form, so that the import never guesses.

- **Lines.** A line ends with a line feed. The import also takes the CR LF that a client on Windows writes. There is no blank line. A field is never empty, except the mode of a `BUFFER` parameter. A list with no item is `-`. A field has no TAB.
- **Header.** `OXABL-REFLECT`, `OPENEDGE`, `PROVERSION` and `PROPATH` come before the first `REQUEST`, each one time. `OPENEDGE` is the first line of `$DLC/version`; the import takes the word after `Release `. The import does not use `PROPATH`.
- **Requests.** One `REQUEST` line starts a group. The group has one result: one `NOTLOADED` line, or one `TYPE` line with its member lines. A request for a plain name has the form `plain`, or `closure` for a name that a reflected type names and that the list does not hold. A generic type has three groups: the forms `bare`, `closed-a` and `closed-b`, in any order. The name of the `bare` group is the documented name with its parameters (`Progress.Collections.HashMap<K,V>`, 1 to 3 parameters), and the other two groups carry the same name. `TYPE` and `NOTLOADED` give the name without the parameters (`Progress.Collections.HashMap`), except the `TYPE` line of a closed run, which gives the closed name (`Progress.Collections.HashMap<Progress.Lang.AppError,Progress.Lang.SysError>`). A type that does not load has no member lines, and a generic type whose bare run does not load has `NOTLOADED` in its other groups too.
- **Type line.** The flags are a comma list of `abstract`, `final`, `flagsenum`, `generic`, `serializable`, `statics` and `instantiable`, or `-`. `flagsenum` is for an `enum` only. The catalog keeps `abstract`, `final`, `flagsenum` and `generic`; the other three are in the dump for a person who reads it. An `ENUM` line is for an `enum` type only.
- **Members.** A member flag list is a comma list of `static`, `abstract`, `final` and `override`, or `-`. A member line holds a `Public` or `Protected` member. A private or package member is a `HIDDEN` line (`<constructor | method | property | event | variable>`, a name and an access that is not `Public` or `Protected`). A constructor line has an access and its parameters only. A getter or setter access is the name of an access mode, or `-` for none (the property cannot be read or written). Reflection gives an event no `final` flag and a variable no flag but `static`, so the program never writes them. The import counts the `HIDDEN` lines and writes none of them.
- **Parameters.** The mode is the names of the `Progress.Reflect.ParameterMode` values that are set, separated by commas (`Input`, `Output`, `InputOutput`, and `Append`, `Bind`, `ByReference` with them: `Input,Bind`). One direction only. The mode is empty for a `BUFFER` parameter, and for no other.
- **Data types.** The `DataType` is the name of a `Progress.Reflect.DataType` value, in any case. The catalog writes it as an ABL word (`COMHandle` is `COM-HANDLE`, `DateTimeTZ` is `DATETIME-TZ`, `DataSetHandle` is `DATASET-HANDLE`, `AnyType` is `ANY`, `UnsignedInt64` is `UNSIGNED-INT64`, `Integer` is `INTEGER`). A data type that the import does not know is an error. `Object` has a class name, and no other data type has one. An extent is `0`, a positive number or `?`.
- **Class names.** A class name is a name with optional type arguments (`Progress.Collections.IIterator<Progress.Lang.AppError>`, nesting to depth 8, at most 8 arguments), and it has no space, `:`, `;` or `"`. A .NET type (see ".NET types") is written as the runtime gives it, and a generic one without its argument list. A .NET array (`X[]`) is written as `X` with the extent `?`.
- **End.** `END` gives the number of `TYPE` lines of the dump, with the closed runs. Nothing comes after it.

## The catalog

`cargo run -p oxabl_codegen -- builtin-catalog <dump> [--out <path>] [--crawl <path>] [--source <name>]` writes `resources/progress_builtin_reflected.json`. It needs no OpenEdge, so its tests run in CI with synthetic dumps and a synthetic crawl. `builtin-reflect` runs the same import on the dump that it makes, with the committed crawl.

### The filter

The repository ships only the documented surface of the built-in classes: the types and members that the public documentation lists, with the facts that reflection corrects (modes, extents, access, overloads). It never holds the name of a member that no documentation page lists, or of a member that is private or package at runtime. A cache that a user builds from their own installation can hold more, later. So the import runs a filter on each reflected type, and the committed file is already clean. The filter reads the crawl `resources/progress_builtin_classes.json`. The rules:

| Member | Outcome |
| --- | --- |
| A method, property, event or variable whose folded name is on the page of its type, or of a supertype (the parent chain and the interfaces, transitive, from the reflected `inherits` and `implements`) | Kept. Every reflected overload of that name is kept. |
| A constructor of a documented type | Kept, with every access that reflection gives (`public` or `protected`). |
| An enum value of a documented enum | Kept. |
| `GetEnum` of an enum, and `SetFlag`, `UnsetFlag` and `ToggleFlag` of a flags enum | Kept, whether a page lists them or not: the ABL Reference describes them for every enum. |
| Any other public or protected member | Dropped. |
| A private or package member (a `HIDDEN` line) | Dropped. |
| Any member of a type that no page documents (a type of the closure, or a type that the crawl does not list) | Dropped. |

A type is documented when the dump asked for it by its documented name and the crawl has a page for it. The page of a generic type lists its members under the name with parameters (`List<T>`); the filter matches the name without them, in any case. A name on a page that is not an ABL name, or that has a `Type:` prefix, is read as the table of `builtin-class-table` reads it. The maintainer confirmed the enum rules: the values of a documented enum are documented, and the four implicit methods are documented.

Each type gets a flag `complete`. It is true when the type, and every type its surface reaches (its supertypes, transitive), loads, is documented, has no .NET supertype and lost no public or protected member to the filter. A type that does not load is never complete. So an absence finding can never come from a member that oxabl does not ship: a reader treats a type that is not `complete` as open. The counts of the filter go to stdout and name no member: the members dropped (each one that no page lists, and the private and package members) and the types that are not complete. The names of the dropped members never reach a file.

Counts of the base on OpenEdge 12.8.9 (1,259 types in its dump: 1,210 load, 49 do not). The merged catalog has 1,262 types, of which 23 do not load and 215 are not `complete`:

| Fact | Count |
| --- | --- |
| Types that do not load: 32 of the GUI for .NET client (`Progress.Data.*`, `Progress.Windows.*`, `Progress.Util.*Helper`), 12 `OpenEdge.Security.*`, 5 that are probably new in 13.x | 49 |
| Public or protected members of a documented type that no page lists: 68 variables, 8 methods, 4 properties | 80 |
| Public or protected members of the 6 types that no page documents | 66 |
| Private and package members | 1,447 |
| Types that are not `complete`, of the 1,210 that load | 164 |
| Types that are not `complete`, with the 49 that do not load | 213 |

The flag of the filter is the first of two. The join sets `complete` of the blob with stricter rules (a supertype that is not complete, a documentation-only row, a generic ancestor): 249 types of the blob are not `complete` (`builtin-data-layout.md`, "The counts").

### Form

```json
{
  "format": 1,
  "openedge": "12.8.9",
  "proversion": "12.8",
  "types": [
    {"name": "OpenEdge.Core.Memptr", "kind": "class", "documented": true, "complete": true, "abstract": false, "final": false, "flags_enum": false, "inherits": "Progress.Lang.Object", "implements": ["Ccs.Common.Support.IMemptrHolder", "..."],
     "constructors": [
      {"access": "protected", "params": []},
      {"access": "public", "params": [{"mode": "input", "name": "pmValue", "type": "MEMPTR"}]}
     ],
     "methods": [
      {"name": "PutBytes", "access": "public", "static": false, "abstract": false, "final": false, "override": false, "returns": "VOID", "params": [{"mode": "input", "name": "pmData", "type": "MEMPTR"}]}
     ],
     "properties": [
      {"name": "Value", "access": "public", "static": false, "abstract": false, "final": true, "override": false, "type": "MEMPTR", "get": "public", "set": null}
     ],
     "events": [], "variables": [], "enum": []
    },
    {"name": "Progress.Windows.Form", "not_loaded": 15287, "complete": false}
  ]
}
```

- A type is an ABL type word in upper case (`CHARACTER`, `INT64`, `DATETIME-TZ`, `MEMPTR`, `HANDLE`, `COM-HANDLE`, `TABLE`, `TABLE-HANDLE`, `DATASET`, `DATASET-HANDLE`, `BUFFER`, `VOID`, `ANY` for `AnyType`), or a qualified class name. An array adds ` EXTENT` (indeterminate) or ` EXTENT <n>`. A data type that the codegen does not know is an error.
- A class name is written as the catalog type that it names spells it, so `Progress.Lang.error` becomes `Progress.Lang.Error`. This also holds for the name of a type argument and for `inherits` and `implements`. A class name that names no catalog type is an error, because the closure must hold it, unless it is a .NET type. A type that does not load is a catalog type.
- `kind` is `class`, `interface` or `enum`. `flags_enum` is true for a flags enum. `inherits` is the superclass, and `null` for `Progress.Lang.Object` and for an interface. `documented` is false for a type of the closure or a type that the crawl does not list. `complete` is the flag of "The filter".
- A generic type has `"type_params": ["K", "V"]`, from the documented name, and its `name` is the bare name. Its members come from the bare run. A position is type parameter `i` when run A gives the sentinel `A[i]` and run B gives `B[i]` there, also inside the arguments of a generic instance (`Progress.Collections.IIterator<T>`). The same rule applies to `inherits` and `implements`. A position where both runs give one name is a class, also when the name is a sentinel. A position where the two runs disagree in any other way is an error. A member of the bare run needs a member of the closed runs with the same name, access, flags, parameter names, modes, data types and extents, and the closed runs add no member. A member type of the bare run that names a generic type with no arguments gets them from the closed runs. A member of the bare run that is a type parameter reads as a class (`Progress.Lang.Object`); the import does not check it.
- A member of each list has the keys of the example. An event has the keys of a method without `returns`. A variable has the keys of a property without `get` and `set`. `get` and `set` are an access, or `null` for none.
- `mode` is `input`, `output`, `input-output` or `buffer` (no mode), and the flags `Append`, `Bind` and `ByReference` add the booleans `append`, `bind` and `by_reference`, written only when true.
- The catalog has no `hidden` list and no private or package member. A member that is in it is public or protected, and a page lists its name (or it is a constructor, an enum value or an implicit member of an enum).
- `not_loaded` keeps the message number only, not the text. The entry has the name, `not_loaded`, `complete` (always false) and, when another installation was tried too, `tried`.
- `sources`, after `proversion`, names each other installation with its `openedge` and `proversion`. A type that comes from one has `source` after its `name`. The key is not written when there is no other installation.

### Order and stability

The types are sorted by their name folded to ASCII lower case. In a type, each list is sorted: members by folded name, then by the text of the parameter types (joined with `;`), then by their JSON text; `implements` by folded name; `enum` keeps the order that `ENUM` lines give, which is the order of `GetEnumNames`. The writer puts one member on one line, so a change of one signature is a change of one line. The same dump gives the same bytes, and a dump with its lines in another order inside one type, or its groups in another order, gives the same bytes. Each object has its keys in one fixed order.

### Version

`openedge` is the release from `$DLC/version`, and `proversion` is `PROVERSION`. The table reads `proversion` as the catalog version (`12.8`). One catalog for each OpenEdge version is out of scope: the seam is the version field.

### Load failures

The codegen fails, and writes nothing, when the dump has no `OXABL-REFLECT 1` header or no `END` line, when the `END` count differs from the `TYPE` lines, when a line does not have the form above, when a type is reflected twice (two names that fold to one), when a generic type has no closed run A or no closed run B, when a closed run has a name that is not its sentinels, when the runs disagree at a position or do not have the members of the bare run, when a class name names no catalog type, or when the crawl cannot be read. The message names the line number of the dump (`line 12: ...`) and the command exits with code 1. An existing catalog stays as it was. The tests of the import run the binary on synthetic dumps and crawls (`crates/oxabl_codegen/tests/fixtures/reflect/`, and crawls that a test writes).

## .NET types

A type of the GUI for .NET client can inherit a .NET class (`Progress.Windows.Form` inherits `System.Windows.Forms.Form`) and name .NET types in its signatures. A name that starts with `System.` is a .NET type. The catalog holds no .NET type and no member of one. It keeps the name in `inherits`, `implements` and the signatures. A type with a .NET supertype is not `complete`, and neither is a type below it, so no check reports a member that the table does not have. Reflection also works on .NET types, so a later change can read them; nothing does that now.

## Another installation

One installation is the base of the catalog (12.8.9 on Linux). Another one adds only what the base does not load: the GUI for .NET client on Windows loads types that the Linux batch client does not. The other installation must have the `proversion` of the catalog. Its release can differ.

1. Run `dump-builtin-classes.p` there, with the names of the crawl in `OXABL_REFLECT_LIST` and the dump file in `OXABL_REFLECT_OUT`. For the GUI client this is `prowin.exe -b -p dump-builtin-classes.p`.
2. Run `cargo run -p oxabl_codegen -- builtin-catalog <dump> --source <name>`. The name is letters, digits and `-`.

| The catalog has | The dump of `<name>` | Outcome |
| --- | --- | --- |
| A type that loads, from the base or from another source | any | It stays as it is. |
| A type that does not load | loads it | The facts of the dump, with `"source": "<name>"`. |
| A type that does not load | does not load it | It stays, and `tried` gets `<name>`. |
| No entry | any | The entry of the dump. |
| A type of `<name>` itself | any | The new dump replaces it, so a second run of the same dump changes nothing. |

A later run of the base (`builtin-reflect`, or `builtin-catalog` with no `--source`) writes its own facts, keeps the types of the other sources that it does not load, and keeps `tried`. So neither run replaces the facts of the other.

## The opt-in test

`crates/oxabl_codegen/tests/reflect_openedge.rs` is part of the real-AVM suite (`docs/overview.md`, "Testing against a real AVM"). Its one test is `#[ignore]` and fails, never skips, when `OXABL_OPENEDGE_EXEC` (or `DLC`) or `OXABL_OPENEDGE_SCRATCH` is missing. It runs `builtin-reflect --out <file>` through the `oxabl-codegen` binary of the build (`CARGO_BIN_EXE_oxabl-codegen`) and compares the bytes of the result with the committed `resources/progress_builtin_reflected.json`. It fails on a difference, and prints the first 20 lines that differ. A new commit of the file is the output of the same command.

```bash
OXABL_OPENEDGE_EXEC='["docker","exec","-i","<container>"]' OXABL_OPENEDGE_SCRATCH=/tmp \
  cargo test -p oxabl_codegen --test reflect_openedge -- --ignored --nocapture
```

## The comparison with the crawl

The catalog holds no private or package member and no member that no page lists (see "The filter"), so a list of the differences of the two sources by kind cannot be computed from it. The join of the table step does the comparison. It applies one rule of the code for each case, writes the counts of each case in `resources/progress_builtin_join.txt`, and keeps no name that no page lists (`builtin-data-layout.md`, "The join"). The step needs no file of reasons that a person writes by hand.

## The version rule

The `Progress.*` pages of the ABL Reference are the current documentation (13.1 when crawled); the reflection runs on 12.8. There is no version filter and no `since` field. A documented member of a page that is newer than the runtime, and that 12.8 does not have, is a documentation-only row of the shipped table: completion and hover show it, and no check judges it. The rule of the join is in `builtin-data-layout.md`, "The join".

## The table

The join of this catalog and the crawl, the format of the table and its reader are in `docs/design/builtin-data-layout.md`. `cargo run -p oxabl_codegen -- builtin-catalog-table` writes `crates/oxabl_semantic/src/builtin_catalog.bin` and the report `resources/progress_builtin_join.txt`, and `Catalog::shipped()` reads the blob. The text-line table and its reader API, which this note described before, are replaced by that design.

## Tests

| Test | What fails it |
| --- | --- |
| `crates/oxabl_codegen/tests/builtin_catalog.rs` (synthetic dumps and crawls) | Sort or stability broken, a generic position read wrong, a class name not canonicalized, a load failure that writes a file, an enum alias lost. A filter rule removed: a member kept by the page of its type or of a supertype (with all its overloads), a constructor, an enum value or an implicit enum member, a member that no page lists, a type that no page documents, a `hidden` list or a private name in the file, a wrong `complete` flag on a type or on its subtype. |
| `crates/oxabl_codegen/tests/builtin_reflect.rs` (a fake `prolib` and batch client) | A library with class r-code that is not on the list, or a listed library that is absent or hollow, accepted; a library that `prolib` cannot list read as empty; a dump with no `END` line or a wrong count kept or imported; a batch client that fails or writes no dump accepted; the work directory left behind; `{root}` of the prefix not replaced; the client not run in the work directory. |
| `crates/oxabl_codegen/tests/builtin_catalog_facts.rs` (the committed catalog) | `ByteBucket:PutBytes` without four overloads; `ICharacterArrayHolder:Value` not `CHARACTER EXTENT`; `Memptr:Value` not `MEMPTR`; `JsonObject:GetNames` not `CHARACTER EXTENT`; `Progress.Lang.AppError` without its own members and constructors; `HashAlgorithmEnum` without `SHA-256 = 2`; the protected `HttpClient:RequestTraceStart` without its `input-output` parameter; a `hidden` key, a private member or a missing `complete` flag in any type; a type that does not load with `complete` true. |
| `crates/oxabl_codegen/tests/reflect_openedge.rs` (opt-in) | The runtime and the committed catalog differ. |
| `crates/oxabl_codegen/tests/builtin_join.rs`, `builtin_blob.rs`, `builtin_shipped.rs` | Each case of the join with a synthetic catalog and crawl, the writer and the reader of the blob, and the facts of the shipped blob (`builtin-data-layout.md`). |
| `crates/oxabl/tests/lsp_tests/completion_handles_lsp.rs` | A completion list that differs from the list that the text table gave, except for the items that each reason of the test explains; a protected member listed outside a subclass; a documentation-only row with no note. |
| Grammar drift | The table or the report differs from the generation. |
