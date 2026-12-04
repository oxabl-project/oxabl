# The built-in class table: data layout and reader

This note is the data-oriented design of the table that the built-in class features read (#852, #154). The format, the reader, the validation, the writer, the join and the shipped blob are built. The format, the reader and the validation are the module `oxabl_semantic::builtin`. The writer is `oxabl_codegen::builtin_blob`. The join is `oxabl_codegen::builtin_join`, which the command `builtin-catalog-table` runs. The shipped blob is `crates/oxabl_semantic/src/builtin_catalog.bin`, and `Catalog::shipped()` reads it. The old text-line table (`builtin_classes.rs`, `builtin_members.rs`) is still in the crate: no feature reads the blob yet.

Not built yet: every reader of the table that is not this module. The sections "How the analysis reads it" and "References" describe those later steps.

The data comes from the reflected catalog (`resources/progress_builtin_reflected.json`, `builtin-catalog.md`) and the documentation crawl (`resources/progress_builtin_classes.json`). The features that read the table are in `docs/design/builtin-classes.md`.

## The targets

1. A file that names no built-in class costs the same as on `master`: the same instructions (within the noise of a code change, 0.3%) and the same allocations.
2. A file that uses built-in classes costs the same as the same file with workspace classes of the same members, or less.
3. The table adds as little as possible to the binary, to `oxabl_wasm` and to the build time.
4. On a hot path, no code allocates, and no code hashes or compares a string when an integer id can do the work.
5. The binary carries the table as static data, and a cache file can hold the same bytes. A later feature can build a full catalog from the OpenEdge installation of the user and keep it in a cache, as the schema cache does (`crates/oxabl_schema/src/schema/codec.rs`). This note makes the format ready for that feature. It does not design the feature.

## The counts

Measured on the shipped blob, which is the join of the reflection of OpenEdge 12.8.9 (1,259 types in the file, 1,210 that load) and the crawl of the documentation (1,253 documented types). `resources/progress_builtin_join.txt` holds the counts of the join, and the blob gives the rest. The draft of this note counted on an earlier dump (1,204 types that load): the real catalog has more member rows, because every overload of a name and every protected member is in it.

| Fact | Count |
| --- | --- |
| Types: 1,204 documented and loaded, 49 documented and not loaded, 6 loaded and not documented | 1,259 |
| Types that are `complete` | 1,012 (247 are not) |
| Types that `can_new` | 727 |
| Member rows (methods, properties, events, variables, constructors, enum values, documentation-only rows) | 16,854 |
| of which constructors | 1,455 (1,441 reflected, 14 from a page) |
| of which enum values | 713 |
| of which documentation-only rows | 205 (185 of the types that do not load, 20 of the newer documentation) |
| of which implicit enum rows (shared) | 5 |
| Distinct member names, folded | 4,376 (59,173 bytes of text) |
| Slots of the name table | 8,192 (load 0.53; the bound is 0.55) |
| Parameters in all signatures | 14,183 |
| Distinct parameter lists | 2,677 that are not empty, with 4,927 parameters |
| Distinct strings of the string pool | 2,927 (64,368 bytes) |
| Distinct type references | 570 |
| Generic instances in a signature | 15 |
| Entries of the flattened surfaces (`Progress.Lang.Object` and the enum rows kept as shared tails) | 67,843 (mean 54, median 16 for each type, at most 603) |
| Supertypes of a type, transitive | 3,814 entries, mean 3.0, at most 11 |
| Fixed extents | 6 distinct references (largest `EXTENT 128`) |

## The join

The codegen step `builtin-catalog-table` (`crates/oxabl_codegen/src/builtin_join/`) reads `resources/progress_builtin_reflected.json` and the crawl `resources/progress_builtin_classes.json`, joins them into one model (`oxabl_codegen::builtin_blob::CatalogModel`), and writes the model as the blob with the writer of "The writer". It also writes the report `resources/progress_builtin_join.txt`. The rule is in the data, not in a list of names: each case below is one branch of the join and one test with a synthetic catalog and crawl (`crates/oxabl_codegen/tests/builtin_join.rs`). The counts are from the committed report.

**Reflection wins for every fact**: the signature, the modes, the extents, the access, the flags, the kind and the supertypes of a type that loads. The crawl gives the page and its form, the names of the type parameters, and the documentation-only rows. The join reads the reflected file strictly: an unknown key, another format, a type or a word that it does not know, or a release that is not of the version is an error and writes no file.

| Case | Outcome | Count |
| --- | --- | --- |
| A documented type that loads | A type row, `documented`, `reflected`, with its page and its reflected members. | 1,204 |
| A documented type that does not load | A type row, not `reflected`, not `complete`. Its members are documentation-only rows from the crawl. Its parent and interfaces come from the page, and only a name that is in the catalog and of the right kind is kept (a parent is a class, an interface of a type is an interface): a name that is not in the catalog (a .NET type) sets `external_supertype`. | 49 (185 rows; 19 names outside the catalog; 6 of the wrong kind) |
| A type that loads and no page documents | A type row, not `documented`, with no member, and not `complete`. `unwritten_members` is set. | 6 |
| A reflected member | Written, with its reflected signature. Every reflected overload of a name is written. The import already dropped each member that no page lists (see `builtin-catalog.md`, "The filter"). | 14,490 |
| A reflected constructor | Written, named with the simple name of its type. | 1,441 |
| A reflected enum value | Written with its number. | 713 |
| `GetEnum` of an enum, `SetFlag`, `UnsetFlag` and `ToggleFlag` of a flags enum | One shared set of implicit rows with the type `Self` (see "Surfaces"), on `Progress.Lang.Enum` and `Progress.Lang.FlagsEnum`. The join refuses a catalog where an enum has other rows than the shared set. The parameter name is not compared: two flags enums name it `flags` and the others `flag`. | 154 rows of enums, 5 shared, 2 names that differ |
| A documented type of documentation that is newer than the runtime, and a documented method, property or event with no member of that name on the type or a supertype | A documentation-only row, and the type is not `complete`. A page of the API reference (12.8, the version of the runtime) never gives such a row: a member that it lists and the runtime lacks is private or package at runtime, and the committed catalog does not hold the names of such members. A page of the ABL Reference (13.1) gives them. | 20 (19 annotation methods and one property of `Progress.Database.VSTTableId`) |
| A crawl member whose name is not an ABL name | Not written, and its name is listed in the report. | 1 |
| A getter or a setter that is private or package-private | The format holds public, protected or none, so it is none. A package-protected one is protected. | 516 and 8 |
| A generic instance inside the argument of another | The format holds no instance in an instance, so the inner one keeps its generic type and loses its arguments. | 4 |
| A page of a type | The form is none, `-class`, `-interface`, `-enumeration` or `-enumeration-class`; the join refuses a page of another name or suffix. The documented spelling of the type is the one the blob keeps. | 1,253 (1 spelling differs) |

`unwritten_members` has one source, the `complete` flag of the reflected file, which is false for a type when it or a supertype lost a member. The join sets `unwritten_members` for a type that no page documents, and for a documented type that is not `complete` while every direct supertype is. For a type that has an incomplete supertype it stays false: the blob shows `complete` false either way. 247 types are not `complete`.

The report lists the count of each case in the table above and of the cases that follow from it, then one sorted line for each documentation-only row (`docs-only <outcome> <type> <member>`), then one sorted line for each crawl name that is not an ABL name (`dropped-crawl-name <type> <list> "<text>"`, cut to 60 characters). A member that the import did not write appears nowhere in it: the repository never holds the name of a member that no documentation page lists, or of a member that is private or package at runtime. `Grammar drift` writes the blob and the report again and fails on a difference. So a new crawl or a new reflection shows its effect on the shipped surface in the diff of the pull request. There is no reasons file: no entry is written by hand.

There is no `proversion` filter and no `since` field. A member that is new after 12.8 is a documentation-only row: completion and hover show it, and no check reads it.

## One blob

The table is one byte string, `crates/oxabl_semantic/src/builtin_catalog.bin`, which the codegen writes (`cargo run -p oxabl_codegen -- builtin-catalog-table`). The crate includes it with `include_bytes!`. A cache file holds the same bytes. One reader reads both.

### Why a blob

| Form | Raw bytes | gzip -9 | Compile time of the module | Instructions for one lookup of a name on a type | Load from a file |
| --- | --- | --- | --- | --- | --- |
| `master`: text lines of the crawl, and 1,249 struct literals | 774 KB of lines, 215 KB of strings, about 160 KB of rows | 76 KB + 20 KB, and the rows | 0.24 s (O0), 0.34 s (O3) | Not measured: `builtin_surface` parses every line of every level | No codec |
| Text lines with row references (the plan of `builtin-catalog.md`) | 1.39 MB | 121 KB | about the same as `master` | 3,053 (binary search by byte, then the parse of the lines of the name) | A full parse of 16,878 lines to validate: estimated 25 to 50 M |
| Static rows of structs with `&'static str` and slices (#537) | 515 KB (prototype) | `oxabl_wasm` +142 KB | 2.47 s (O0), 2.55 s (O3) for the 13,682 rows; #537 measured +3 s for `oxabl_semantic` | A walk of the levels | Needs a second form for a file |
| Columns as Rust integer array literals | about 580 KB | about 120 KB | 0.18 s | 110 | Needs a second form for a file |
| One blob of columns, `include_bytes!` (the draft estimate) | about 580 KB | about 120 to 135 KB | 0.03 s | 110 | The same bytes; validation 0.9 M for the 222 KB of the surface and name columns (measured), about 2 M for the whole blob (estimated) |
| **One blob of columns, `include_bytes!` (the shipped blob, measured)** | **693,652 bytes** | **206,397 bytes** | not measured again | see "Cost" | The same bytes; see "Cost" |

The compile times are `rustc --crate-type=lib` of a file that holds only the table, on a machine with a load of 6, the best of two runs. The instruction counts are callgrind counts of a probe over the real columns (see "Cost").

The draft estimated the blob at about 580 KB raw and 120 to 135 KB gzip, from a dump with 13,682 member rows and 47,325 surface entries. The shipped blob is 693,652 bytes raw and 206,397 bytes gzip (`gzip -9`), because the real catalog has 16,854 member rows and 67,843 surface entries: the gzip size is about 70 KB over the top of the estimate. The blob is still smaller than the table of `master` raw (about 0.69 MB against about 1.15 MB), and it is the only form that a cache file can hold with no second reader. Its gzip size is about 110 KB more than the 96 KB of the lines of `master`, because it holds about twice the facts (modes, access, constructors, enum values, every overload) and flattened surfaces. The table of `master` also needs its rows, which the 96 KB does not count.

### Bytes and ids

- All integers are little-endian. A column is a run of fixed-size records. A reader takes a column as `&[[u8; 2]]` or `&[[u8; 4]]` (`<[u8]>::as_chunks`) and reads with `u16::from_le_bytes`. There is no `unsafe` and no alignment rule.
- The ids of the API are `u32` newtypes with a niche (`NonZeroU32`, id + 1), so an `Option` of an id is 4 bytes: `BuiltinTypeId`, `BuiltinMemberId`, `BuiltinNameId`, `BuiltinTypeRef`, `BuiltinGenericId` and `StrRef`. In the blob, a column stores an id as `u16`, and `0xFFFF` is "none".
- The blob is static data that the reader reads in place in memory, and each count is known when the codegen writes the blob and does not grow at run time. So each column has the smallest width that holds its bound, and the writer and the reader check the bound (`docs/TIGER_STYLE.md`, "Integers"). The writer refuses a catalog with more than 65,534 rows of a kind (`WriteError::TooMany`), and the reader refuses a blob that has one. The surface columns are the exception: their starts are `u32`, and the bound is 2^22 entries. The reader also refuses a blob over 64 MiB.
- Types are sorted by the folded qualified name. Member names are sorted by their folded text, so a list sorted by `BuiltinNameId` is in alphabetical order. A folded text is the text with each ASCII letter in lower case; the order is the order of its bytes.

| Bound | Value | Where |
| --- | --- | --- |
| Rows of one kind (types, member rows, strings, member names, type references, parameter lists and rows, generic instances and arguments, entries of the interface, type parameter, ancestor and subtype lists, enum values) | 65,534 | `MAX_COUNT` |
| Entries of all surfaces | 4,194,304 | `MAX_SURFACE_ENTRIES` |
| Constructors of one type | 255 | `MAX_CONSTRUCTORS` (`TYPE_CTOR_COUNT` is a `u8`) |
| Type parameters of one type, and the index of a type parameter | 255 | `MAX_TYPE_PARAMS` |
| Fixed extent | 1 to 255 | `MAX_EXTENT` |
| Ancestors, and interfaces, of one type | 64 | `MAX_ANCESTORS` |
| Parent chain of a type | 32 | `MAX_PARENT_CHAIN` |
| Load of the hash table of the member names | 55 percent of its slots | `MAX_LOAD_PERCENT` |

All of them are in `oxabl_semantic::builtin::format`, which the reader, the validation and the writer share.

### Header

| Offset | Field |
| --- | --- |
| 0 | `b"OXBICAT\0"` |
| 8 | format version, `u32` (1). Any change of the layout raises it. |
| 12 | catalog version: major `u16`, minor `u16` (12, 8) |
| 16 | source, `u32`: 0 for the shipped table, 1 for a table made from an installation |
| 20 | name hash, `u32`: 1 for FNV-1a over the ASCII-folded bytes |
| 24 | column count `n`, `u32` (37) |
| 28 | `n` entries of column id, offset and length in bytes (`u32` each) |

The offset counts from the first byte of the blob. The columns follow the table, each padded to a multiple of 4 bytes. A reader knows each column id. It refuses an unknown id, a missing id (the count must be 37, so a missing id leaves another one twice or unknown), an id twice, an offset that is not a multiple of 4 or that lies in the header, a column that overlaps another or leaves the blob, a length that is not a multiple of the width, and a length that is not the count of its kind times the width of its record. A column of length 0 overlaps nothing.

### Types

One record for each type, as columns (`n_types`). A start column (`..._START`) has `n_types + 1` entries and gives the first row of a type in the column that it points into.

| Column | Width | Holds |
| --- | --- | --- |
| `TYPE_NAME` | `u16` | the string id of the qualified name, as documented |
| `TYPE_FLAGS` | `u16` | bits 0 and 1 the kind (class 0, interface 1, enum 2), 2 `abstract`, 3 `final`, 4 `flags_enum`, 5 `generic`, 6 `documented`, 7 `reflected`, 8 `can_new`, 9 `complete`, 10 to 12 the page form (0 to 4); bits 13 to 15 are zero |
| `TYPE_PARENT` | `u16` | the parent type, or none (`Progress.Lang.Object`, an interface) |
| `TYPE_IFACE_START`, `IFACE` | `u16`, `u16` | the interfaces it implements or extends |
| `TYPE_MEMBER_START` | `u16` | its own member rows (CSR into the member columns) |
| `TYPE_CTOR_COUNT` | `u8` | the first rows of its range are its constructors |
| `TYPE_ENUM_START`, `ENUM_VALUE` | `u16`, `i64` | its enum values: the rows after its constructors, and their numbers |
| `TYPE_SURFACE_START` | `u32` | its flattened surface (CSR into the surface columns) |
| `TYPE_TPARAM_START`, `TPARAM` | `u16`, `u16` | the names of its type parameters (`K`, `V`), from the documentation |
| `TYPE_ANCESTOR_START`, `ANCESTOR` | `u16`, `u16` | every supertype, transitive, sorted by id, the type itself not counted (about 5,300 entries) |
| `TYPE_SUBTYPE_START`, `SUBTYPE` | `u16`, `u16` | the direct subtypes, sorted by id, for the type hierarchy |

The page of the documentation is not a string: it is the qualified name, the generic marker (`lt`, the names of the type parameters and `gt`: `ltTgt`, `ltKVgt`), a suffix and `.html`. The crawl has five suffixes: none, `-class`, `-interface`, `-enumeration` and `-enumeration-class` (one page of the ABL Reference, `Progress.Data.DataType`). The page form (3 bits) holds the suffix. The pages of the API reference have no suffix and the pages of the ABL Reference have one, so `TypeView::in_abl_reference` reads it from the form, and the blob has no bundle bit. The join fails on a page that has none of these forms, and the reader refuses a form above 4. `TypeView::write_page` writes the page name.

`generic` is set when the type has type parameters. `can_new` is set for a class that is not abstract and has a public constructor (a documentation-only constructor counts). `complete` is true when the type is reflected, its surface has no documentation-only row, no type of its closure (the type and its supertypes) lost a member that the join did not write or has a supertype outside the table, and no supertype is generic. The writer computes `can_new` and `complete` once for each type, so a reader never walks for them. The join states the two facts that the writer cannot see: `TypeModel::unwritten_members` and `TypeModel::external_supertype`.

### Members

One record for each member row, 10 bytes, in the member columns:

| Column | Width | Holds |
| --- | --- | --- |
| `MEMBER_NAME` | `u16` | the name id |
| `MEMBER_OWNER` | `u16` | the declaring type (hover shows "Declared in") |
| `MEMBER_FLAGS` | `u16` | bits 0 to 2 the kind (constructor, method, property, event, variable, enum value), 3 protected, 4 `static`, 5 `abstract`, 6 `final`, 7 `override`, 8 documentation-only, 9 implicit, 10 and 11 the getter access, 12 and 13 the setter access (0 none, 1 public, 2 protected); bits 14 and 15 are zero |
| `MEMBER_TYPE` | `u16` | the type reference of the return, property or variable; `Void` for a constructor or an event |
| `MEMBER_PARAMS` | `u16` | the parameter list id |

The rows of a type are its constructors, then its enum values, then its other members, then its implicit members (the rows of a shared tail, see "Surfaces"). Each part is sorted by name id, and a tie keeps the order of the model. A getter or a setter is only on a property, and an implicit row is a method.

### Parameters and type references

| Column | Width | Holds |
| --- | --- | --- |
| `PARAM_LIST_START` | `u16` | CSR into the parameter columns: 2,677 distinct lists that are not empty share 4,927 rows (14,183 parameters before the sharing). The writer stores a list once. |
| `PARAM_NAME` | `u16` | the string id of the name |
| `PARAM_TYPE` | `u16` | the type reference |
| `PARAM_MODE` | `u8` | bits 0 and 1 the direction (input 0, output 1, input-output 2, none 3 for `BUFFER`), 2 `append`, 3 `bind`, 4 `by_reference` |
| `TYPE_REF` | `u32` | the 570 distinct type references |
| `GENERIC_START`, `GENERIC_BASE`, `GENERIC_ARG` | `u16` | the 15 generic instances: a base type and its argument references |

A type reference is a `u32`: bits 0 to 3 the kind (`Void`, `Primitive`, `Class`, `TypeParam`, `GenericInstance`, `External`, `Shape`, `Any`, `Self`, `Unknown`), bits 4 and 5 the extent (scalar, indeterminate, fixed), bits 6 to 13 a fixed extent (1 to 255; the writer refuses a larger one), bits 14 to 29 the payload (the primitive, the type id, the parameter index, the instance id, the string id, the shape). Bits 30 and 31 are zero. Only a primitive, a class, a type parameter, a generic instance and an external type have an extent. An argument of a generic instance is not an instance, so the reader walks no cycle. A `BUFFER` parameter has the direction none and the type `Shape(Buffer)`, and no other parameter has the direction none. `pack_ref` and `unpack_ref` in `format.rs` are the one definition of the bits.

### Names

| Column | Width | Holds |
| --- | --- | --- |
| `MNAME_START`, `MNAME_POOL` | `u32`, bytes | the 4,376 member names, as the documentation spells them (the first row in the order of the types and of the rows spells a name that two rows spell in different cases), sorted by folded text |
| `MNAME_HASH` | `u16` | an open-addressing table with linear probing: a power of two of slots with at most 55 percent of them used (`MAX_LOAD_PERCENT`; 8,192 slots for 4,376 names, a load of 0.53). The writer takes the smallest such power of two, at least 8 (`slots_for`), and the reader refuses a table over the bound; 0 is free, else the name id + 1. The hash is FNV-1a over the ASCII-folded bytes. |
| `STR_START`, `STR_POOL` | `u32`, bytes | the other strings: type names, parameter names, type parameter names, external types |

A name of the source reaches a member name id with one hash and one or two probes, once for each name of a file (see "The resolve pass").

### Surfaces

The supertype chains of the built-in types never change, so the codegen stores the whole surface of each type:

| Column | Width | Holds |
| --- | --- | --- |
| `SURFACE_NAME` | `u16` | the name id of each entry |
| `SURFACE_MEMBER` | `u16` | the member row of each entry |

The surface of a type holds its own members (no constructor) and every member of its class chain and its interfaces, nearest first. The distance of a supertype is its number of steps from the type, a step being the parent or an interface. A member hides a member with the same name, the same kind, and the same parameter types and directions (an override) that is at a greater distance. Two members at the same distance hide nothing. The entries are sorted by name id, then by distance, then by the order in which the writer meets the types (the parent before the interfaces, the types of a distance in the order of their discovery), then by the order of the rows. So the candidates of one name are one contiguous range: the reader returns it with no merge and no allocation. Protected members stay in the surface; a reader filters them by role from `MEMBER_FLAGS`.

An interface adds nothing to the surface of a class on 12.8.9 (the class declares the members it implements; measured: 0 names). The writer still takes the interfaces, so the rule holds for another catalog.

The surface of a type does not hold the members of `Progress.Lang.Object` (6 rows) and the implicit enum rows. They are shared tails, three ranges of member rows in the `TAILS` column (a start and an end for each, `u16`):

- **`Progress.Lang.Object`** is the last level of every class, interface and enum. Its 6 rows in every surface would cost 6,800 entries (27 KB). The model names the type (`CatalogModel::object_tail`): its own members that are not constructors, enum values or implicit rows are the tail, and no surface holds a row that this type owns (its own surface is empty). A reader looks the tail up after a miss: one binary search over 6 entries.
- **The implicit enum rows** (`GetEnum` twice; `SetFlag`, `UnsetFlag`, `ToggleFlag` for a flags enum) have the return type `Self`, the type of the receiver. A user `ENUM` gets them too, so `app.Shade:GetEnum("Dark")` has a type. The model names the type that owns the rows of an enum and the type that owns the rows of a flags enum (`enum_tail`, `flags_enum_tail`). A surface never holds an implicit row. A reader looks them up after a miss on an enum.

The two-column surface costs 47,325 × 4 bytes = 189 KB raw (gzip: 15.6 KB for the names, 30.4 KB for the members). A surface of one column (members only, the name read through `MEMBER_NAME`) costs 95 KB and 154 instructions for each lookup in place of 110. No flattening (a walk of the own rows of each level, which are sorted by name already) costs no column and 467 instructions for each lookup, plus a merge of the overloads of the levels. The table ships the two-column surface.

## The reader

The module `oxabl_semantic::builtin` holds the format (`format`: the column ids, the widths, the bit fields and the bounds), the reader (`Catalog`) and the validation: the binary reads the blob, so they ship. Every feature reads through `Catalog`; no feature reads the bytes. The files: `format.rs`, `ids.rs` and `kinds.rs` (the ids and the small enums), `view.rs` (`Catalog`, `TypeView`, `MemberView`, `MemberRange`), `text.rs` (`write_signature`), `hash.rs` (the name hash and the order of folded names) and `validate/`.

```rust
pub struct Catalog<'a> { /* the column slices, the counts and the two string pools */ }

impl<'a> Catalog<'a> {
    /// Every check of "Validation". `None` for anything else. No allocation.
    pub fn decode(bytes: &'a [u8]) -> Option<Catalog<'a>>;
    pub fn version(&self) -> (u16, u16);
    pub fn source(&self) -> BlobSource;
    pub fn type_count(&self) -> u32; pub fn member_count(&self) -> u32; pub fn name_count(&self) -> u32;
    pub fn types(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId>;
    pub fn members(&self) -> impl ExactSizeIterator<Item = BuiltinMemberId>;
    /// `prefix` then `name`, in any case, generic arguments ignored, with no joined string.
    pub fn type_named(&self, prefix: &str, name: &str) -> Option<BuiltinTypeId>;
    pub fn ty(&self, id: BuiltinTypeId) -> TypeView<'_>;
    pub fn member(&self, id: BuiltinMemberId) -> MemberView<'_>;
    /// The name id of a member name, in any case. One hash, no allocation.
    pub fn member_name(&self, text: &str) -> Option<BuiltinNameId>;
    pub fn name_text(&self, id: BuiltinNameId) -> &str;
    /// The candidates of `name` on `ty`, nearest first. No tail.
    pub fn members_named(&self, ty: BuiltinTypeId, name: BuiltinNameId) -> MemberRange<'_>;
    pub fn tail_named(&self, tail: Tail, name: BuiltinNameId) -> MemberRange<'_>; // Object, Enum, FlagsEnum
    pub fn surface(&self, ty: BuiltinTypeId) -> MemberRange<'_>;                    // in name order
    pub fn constructors(&self, ty: BuiltinTypeId) -> MemberRange<'_>;
    pub fn type_ref(&self, id: BuiltinTypeRef) -> BuiltinType;
    pub fn generic_base(&self, id: BuiltinGenericId) -> BuiltinTypeId;
    pub fn generic_args(&self, id: BuiltinGenericId) -> impl ExactSizeIterator<Item = BuiltinType>;
    pub fn str(&self, id: StrRef) -> &str;
}

/// A `Copy` range of surface entries or member rows; `into_iter` gives the member ids.
pub struct MemberRange<'c> { /* entries, start, end */ }

impl TypeView<'_> {
    pub fn name(&self) -> &str;
    pub fn kind(&self) -> ClassKind;
    pub fn is_abstract(&self) -> bool; pub fn is_final(&self) -> bool; pub fn is_flags_enum(&self) -> bool;
    pub fn is_generic(&self) -> bool; pub fn is_documented(&self) -> bool; pub fn is_reflected(&self) -> bool;
    pub fn can_new(&self) -> bool;   // a class, not abstract, with a public constructor
    pub fn is_complete(&self) -> bool;
    pub fn parent(&self) -> Option<BuiltinTypeId>;
    pub fn interfaces(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId>;
    pub fn subtypes(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId>;
    pub fn ancestors(&self) -> impl ExactSizeIterator<Item = BuiltinTypeId>;
    pub fn is_subtype_of(&self, other: BuiltinTypeId) -> bool;   // the type itself, or a binary search of ANCESTOR
    pub fn type_params(&self) -> impl ExactSizeIterator<Item = &str>;
    pub fn own_members(&self) -> MemberRange<'_>;                 // constructors, enum values, others, implicit
    pub fn enum_values(&self) -> impl ExactSizeIterator<Item = (BuiltinMemberId, i64)>;
    pub fn page_form(&self) -> PageForm; pub fn in_abl_reference(&self) -> bool;
    pub fn write_page(&self, out: &mut String);
}

impl MemberView<'_> {
    pub fn name(&self) -> &str; pub fn name_id(&self) -> BuiltinNameId;
    pub fn owner(&self) -> BuiltinTypeId;
    pub fn kind(&self) -> BuiltinMemberKind;   // Constructor, Method, Property, Event, Variable, EnumValue
    pub fn access(&self) -> AccessModifier;     // Public or Protected
    pub fn is_static(&self) -> bool; pub fn is_abstract(&self) -> bool;
    pub fn is_final(&self) -> bool; pub fn is_override(&self) -> bool;
    pub fn is_docs_only(&self) -> bool; pub fn is_implicit(&self) -> bool;
    pub fn ty(&self) -> BuiltinType;
    pub fn params(&self) -> impl ExactSizeIterator<Item = BuiltinParam>;
    pub fn getter(&self) -> Option<AccessModifier>;
    pub fn setter(&self) -> Option<AccessModifier>;
    /// The ABL text of the signature, for hover and signature help.
    pub fn write_signature(&self, out: &mut String);
}

pub enum BuiltinType {
    Void, Primitive(PrimitiveTy, Extent), Class(BuiltinTypeId, Extent),
    GenericInstance(BuiltinGenericId, Extent), TypeParam(u8, Extent), External(StrRef, Extent),
    Shape(BuiltinShape), Any, SelfType, Unknown,
}
pub enum Extent { Scalar, Fixed(u8), Indeterminate }
pub struct BuiltinParam { pub mode: ParamMode, pub append: bool, pub bind: bool, pub by_reference: bool, pub name: StrRef, pub ty: BuiltinType }
```

`ParamMode` stays `Input`, `Output` or `InputOutput`; a `BUFFER` parameter reads `Input` with `Shape(Buffer)`, as a workspace method does (`crates/oxabl_semantic/src/signature.rs:574-594`). The signature text is `CONSTRUCTOR Name(INPUT x AS TYPE, ...)`, `METHOD [PROTECTED ][STATIC ]Name(INPUT x AS TYPE, ...) AS TYPE`, `PROPERTY ...Name AS TYPE`, `VARIABLE ...`, `EVENT ...` and `ENUM-VALUE Name`; a parameter that is not a value reads `BUFFER b` or `INPUT TABLE t`, with `APPEND`, `BIND` or `BY-REFERENCE` after it; an extent reads `EXTENT` or `EXTENT 3`. Only `write_signature` and `write_page` write text, into a buffer of the caller; no other call allocates, and `decode` allocates nothing. A read of an id from another catalog panics: every read is bounds-checked, and every walk has a bound.

`Catalog::shipped()` keeps the view of `builtin_catalog.bin` in a `OnceLock`: the first call decodes the bytes with every check, and later calls read the same value. A `const` check is not possible, because `decode` is not a `const` function. A build with bytes that do not decode stops at the first call, and the unit test `the_shipped_catalog_is_valid` decodes the same bytes, so CI cannot pass such a build. `shipped_bytes()` gives the bytes for the tests and the benches.

### Validation

`Catalog::decode` reads an untrusted blob, as the schema codec does. It never panics and gives `None` when any check fails. The tests (`crates/oxabl_codegen/tests/builtin_blob/decode.rs`) have a case for each check: a written blob is damaged in one place and the reader must refuse it.

- the header checks above, and `source` and `name hash` that it knows; a blob over 64 MiB;
- each count is within its bound;
- each CSR start column starts at 0, never falls and ends at the count of its target;
- each id is below its count, or is `0xFFFF` where the column allows none (the parent of a type);
- each string pool is UTF-8, and each start is on a character boundary;
- the member names are sorted by folded text with no two equal, the hash table has a power of two of slots with a load within the bound, and it finds each name before a free slot, has no name twice and no slot past the names;
- the types are sorted by folded name with no two equal;
- each type reference has a known kind, a payload in range for the kind, zero high bits, and a fixed extent only with the fixed kind of extent, and no extent on a kind that has none; an argument of a generic instance is not an instance; a generic instance has a generic base and an argument;
- each parameter has no unused bit, and the direction none only for a `Shape(Buffer)`;
- each type has known flags (no unused bit, a known kind, a known page form, `flags_enum` only on an enum, `generic` exactly when it has type parameters, `complete` only with `reflected` and no generic ancestor, `can_new` as the rule says);
- each parent chain ends within 32 steps (no cycle), an interface has no parent, the direct supertypes are distinct, each `ANCESTOR` and `IFACE` list has at most 64 entries; each `ANCESTOR` list is sorted, holds the parent and the interfaces, holds not the type, holds no type twice and is closed (a search of a list is linear, so a list out of order fails the check of its order); each type is in the `SUBTYPE` list of each of its direct supertypes, and there is no other entry;
- the rows of each type are laid out as above: the owner of each row is the type, the first rows are constructors and the next rows are enum values (as many as `TYPE_ENUM_START` says, and the two counts are within the rows of the type), no other row is an enum value, a row that is not implicit comes before the implicit rows, and the constructors, the enum values and the other members are each sorted by name id (the implicit rows are sorted by the check of the tails);
- each row has no unused flag bit, a getter or a setter only on a property (and not the value 3), an implicit row only as a method, and the type `Void` for a constructor and an event;
- each surface is sorted by name id, the name of each entry is the name of its member row, and an entry is not a constructor or an implicit row;
- each tail is a range of rows, sorted by name id, and the rows of the enum tails are implicit and the rows of the object tail are not.

Each check has a test that damages a blob in one way only, so that no other check refuses it, and a run that breaks each guard of the reader and the writer, one at a time, finds the test that fails (110 guards, all caught). A guard that a sibling check implies in every case is not in the code.

Measured: 0.9 M instructions for the checks of the surface and member-name columns (222 KB) in the probe. The whole shipped blob costs 10.14 M instructions (about 0.5 ms) in the real code, once for each load of a file.

**The shipped blob is not checked at run time.** The checks come in two sets. `Catalog::decode_trusted` runs the structure checks only: the header, the position, size and overlap of the columns, the counts, the lengths and the UTF-8 of the two string pools. `Catalog::decode` runs those and then the content passes (the bullets above from "each count is within its bound" on that read the content of a column). `Catalog::shipped()` calls `decode_trusted`: it costs about 62 K instructions, 56 K of them the UTF-8 check of the pools, once for each process. The test `the_shipped_catalog_is_valid` runs `decode` on the same bytes, so a committed blob that fails a content check cannot pass CI, and `the_load_of_the_shipped_catalog_runs_no_content_pass` fails when the load runs a content pass again. A reader of bytes that skipped the content passes can panic on an index (the code has no `unsafe`, so it never reads outside the blob); use `decode_trusted` only for bytes that a test decoded in full. A cache file of an installation (the later feature) is untrusted and uses `decode`.

## The writer

`oxabl_codegen::builtin_blob::write(&CatalogModel)` turns an in-memory model into the bytes. The crate has a `lib.rs` so that its tests, and later the codegen step, reach the writer. A later cache feature that writes a blob at run time moves the writer into a crate that ships.

The model (`model.rs`) holds what the join knows, by name: for each type its name, kind, flags, page form, parent, interfaces, type parameters, the two facts `unwritten_members` and `external_supertype`, and its own member rows in catalog order; for each member its name, kind, access, flags, type reference, parameters, accessors and enum value. A type reference names a class by its qualified name. The model has three optional names for the shared tails (`object_tail`, `enum_tail`, `flags_enum_tail`). The writer computes the rest: the ids, the sorted order, the pools, the flattened surfaces, the transitive supertypes, the subtypes, `can_new`, `complete` and the hash table.

The steps (`builtin_blob/`): `index.rs` sorts the types and the names, `intern.rs` makes the pools of strings, type references, parameter lists and generic instances in the order of first use, `rows.rs` lays out the member rows, `graph.rs` closes the supertypes, `surface.rs` flattens the surfaces, and `emit.rs` checks the bounds and writes the columns and the header.

- **The same model gives the same bytes**, whatever the order of its types. The types are visited in the order of their folded names and the rows in the order of the columns.
- **The writer refuses** a model that the format cannot hold, with an error that names it: more rows of a kind than the bound (`WriteError::TooMany`), a fixed extent of 0 or over 255 (`ExtentOutOfRange`), a name that is not a type of the model (`UnknownType`), two types with the same folded name (`DuplicateType`), and for `Invalid` a cycle of supertypes, a chain of parents over 32, a supertype twice, an enum value with no number, a number on another row, a constructor or an event with a type, a member that is not public or protected, and a generic instance in the argument of a generic instance.
- **Test-only limits.** The bounds per type (`MAX_ANCESTORS`, `MAX_TYPE_PARAMS`) are fixed by the format. `write_with` and `write_unchecked` take other values (`Limits`, hidden from the documentation), so that a test makes a blob over a bound of the reader and sees that the reader refuses it. No other code calls them.
- **The postcondition.** Before it returns, the writer decodes its own bytes. A blob that does not decode is `WriteError::SelfCheck`, a defect of the writer. So a blob that the writer returns is a blob that the reader accepts.

The tests of `crates/oxabl_codegen/tests/builtin_blob.rs` write a synthetic catalog (an interface, a generic class, an enum, a flags enum, a protected member, a `BUFFER` parameter, an `Input,Bind` parameter, a fixed extent, a documentation-only row) and read it back through `Catalog::decode`: every stored fact survives, `members_named` equals a linear scan of the model (also on a seeded model of 1,000 types), no read allocates (a counting allocator), a blob with one byte changed never panics the reader, and the writer refuses each case above.

## How the analysis reads it

### The resolve pass

A file that names no built-in type does no built-in work: the pass makes no state, reads no column and allocates nothing.

At the first built-in answer of a file, the pass makes one boxed state, outside `ResolveWalker`'s pinned size (`crates/oxabl_semantic/src/resolve.rs:2119`):

```rust
struct BuiltinRun {
    /// `NameId::index()` of the program's name pool -> member name id, or unset, or absent.
    names: Vec<u16>,
    /// One symbol for each built-in type the file uses (no symbol for a supertype).
    types: FxHashMap<BuiltinTypeId, SymbolId>,
    /// The sure type of each spelling of a type name that the file wrote.
    spellings: FxHashMap<Box<str>, SymbolId>,
    /// The nearest built-in ancestors of each class of the file that has one.
    tails: FxHashMap<SymbolId, Tails>,
    /// The built-in class symbol of the last member lookup, with its type.
    last_receiver: Cell<Option<(SymbolId, BuiltinTypeId)>>,
}
```

The member rows are not in `BuiltinRun`. A member of a built-in type has one symbol for each candidate (the pick, hover and signature help read the candidates as symbols), and the symbol table keeps the rows of those symbols in a few shared vectors (`InheritedSets`, `crates/oxabl_semantic/src/symbol.rs`): a run of consecutive symbols stands for a range of the `rows` vector, a method has its parameter list in the `params` vector (`spans` gives its place), and an overload set is a range of the `ids` vector, found by its anchor. A symbol has no entry in a hash table for its row, its list or its overload link. `SymbolTable::builtin_member`, `method_params` and `method_overloads` read the vectors with a binary search over the runs, and the types and the sorted rows of the vectors are the built-in uses of the file, which find references reads (see "References").

- **A type name.** `search_in_imports` (`resolve.rs:2539`) asks `type_named` for each candidate spelling, after the index, as today. The answer is memoized for each spelling in `type_lookups`, as today. A sure answer mints one symbol for the type, once for each file (`types`).
- **A member name on a built-in receiver.** The receiver's symbol gives its `BuiltinTypeId` (`SymbolTable`'s side map, which holds the `BuiltinTypeId` of a type symbol in place of `&'static BuiltinClass`). The name id comes from `names[name.index()]`; the first time, `member_name` hashes the text once. `members_named` gives the candidates; on a miss, the enum tail and then the `Object` tail. The role and `STATIC` filter the candidates; the pick of `class-members.md` takes them. A receiver that is a class or an interface is read by name alone (`lookup_builtin_member`): the candidates are minted at once, and the entry of the name in `CrossFileState::inherited` keeps its first symbol, so a name that the file uses again is one hash lookup. An enum, and a class of the file with a built-in ancestor, go through the entry of the name and its batch of candidates.
- **A class of the file, or a workspace class, with a built-in ancestor.** The walk of its user levels does not change (`walk_member_surface`, `resolve.rs:7724`). When a supertype name is a built-in type, the walk records it in `tails` and does not go above it: the flattened surface holds the rest. A class of the file with a built-in parent needs no index: the tail comes from its header, so a single-file run (WASM) finds the members. A lookup that the user levels miss reads the tails, nearest first. A user method hides a built-in candidate with the same parameter types (the comparison is of the resolved parameter types of the user method with the type references of the built-in row; a reference that cannot be compared counts as different, and the method set is then open).
- **A class with no built-in ancestor** gets no tail. A name that its levels miss reads only the `Object` tail (6 entries) in place of the name rule of `method_set_open` for `Clone`, `Equals`, `GetClass` and `ToString`.
- **Types.** A type reference becomes a `ResolvedType`: a primitive with its extent, a catalog type (its symbol, minted on first use), `Unknown` for a type parameter, a generic instance, an external type and a documentation-only row.
- **The lattice.** `ClassLattice::reaches` climbs a user chain to its tail, then asks `is_subtype_of` (a binary search of `ANCESTOR`). Every class widens to `Progress.Lang.Object`. No supertype gets a symbol.

### What each feature reads

| Feature | Reads |
| --- | --- |
| The overload pick, `CL006` | `members_named` (one range), `params()`, `is_docs_only()` |
| `CL007`, `LINT0001` | `is_complete()` of the receiver's type: a type that is not complete gives no absence finding |
| Completion of members | `surface()` (already in name order) and the tails, filtered by role and `STATIC`; an item keeps its `BuiltinMemberId` as its key, and its documentation is `write_signature` of that row (no `position` scan, `crates/oxabl_pipeline/src/completion/handles.rs:817`) |
| Completion of types, `NEW` | `types()`, `can_new()` |
| Hover, signature help | `write_signature`, `owner()`, `write_page` |
| Type hierarchy, go to super method | `parent()`, `interfaces()`, `subtypes()`; `members_named` and the parameter types for `builtin_declares` |
| `oxabl/docEntry`, the `USING` fix | `type_named`, `name()`, `write_page`, `types()` |
| Find references | the ids (next section) |

### References

A built-in type or member is a referent with the id of its row. For a member, the referent is its family: the rows of the same name and kind whose declaring type is a supertype or a subtype of the declaring type of the row, so a call through an interface, a subclass or a variable of a supertype is one use. In one unit, a use is a reference site whose symbol has an id of the family in the side map. Over the workspace, the resolve pass of each file gives the sorted list of its built-in uses (the keys of `types` and `members`); the workspace pass keeps the list with the other parts of the file (`docs/design/workspace-pass.md`). The first search for a built-in referent after a pass sorts the pairs (id, file) of the pass into one array; a search reads the files of its id. No file inside the sources of the OpenEdge installation is searched. A built-in referent has no declaration in the workspace, so `includeDeclaration` adds nothing, and rename refuses it.

## Cost

Callgrind counts of a probe in Rust (`-C opt-level=3`) over the real columns, for 2,000 (type, name) pairs drawn with a fixed seed from the surfaces:

| Operation | Instructions for each call |
| --- | --- |
| `members_named`, two-column flat surface | 110 |
| `members_named`, one-column flat surface (name read through the member row) | 154 |
| A walk of the class chain, binary search of the own rows of each level, overload merge | 467 |
| The text lines of `builtin-catalog.md`: binary search by byte, then the parse of the lines of the name | 3,053 |
| A member name to its id, hash (a bytewise loop; FNV-1a over few bytes costs less) | 266 |
| A member name to its id, binary search of the sorted names | 1,124 |
| Validation of 222 KB of columns | 902,958 for the blob |

The sketch of the resolve pass for one member reference on a built-in receiver, after the first: about 5 to read the name id, 110 for the range, about 10 for each candidate, about 30 for the symbol memo: about 200 instructions, plus the pick. The first reference of a name adds one hash (about 100); the first reference of a member adds one symbol (about 200). The same reference on a workspace class costs one hash of `(SymbolId, OxablAtom)` (`CrossFileState::inherited`, `resolve.rs:2023`), after a walk of the class that inserts every member of every level once (about 100 instructions for each member; `JsonObject` has 17 overloads of `Add` alone).

Allocations: none for a file with no built-in answer. For a file with one: the box of `BuiltinRun`, the `names` vector, and the two maps as they grow (about 4 to 8 allocations for each file). None for each lookup.

Size: the budget of the maintainer for the blob is 650 KB. The shipped blob is 693,652 bytes raw and 206,397 bytes gzip (`gzip -9`), so it is 43,652 bytes over the budget. The draft estimated 120 to 135 KB gzip. The cause is the real catalog, which has 16,854 member rows and 67,843 surface entries where the draft counted 13,682 and 47,325. The two-column surfaces take 271 KB and the 10-byte member rows 169 KB. The size test (`the_shipped_catalog_is_valid`) holds the current ceiling, 700,000 bytes: the measured size, rounded up to the next 10 KB. The ceiling is not the budget. The pre-release performance pass (task B21) must bring the blob to 650 KB. The main lever is one-column surfaces (the member id only, no name column): about 135 KB less, and about 44 more instructions for each `members_named` call (154 instead of 110, see the table above).

The budget, the benches and the guards are in `docs/design/builtin-classes-steps.md`, "Cost". Before the release, a pass of performance work runs over the whole feature, and only then does a number that misses the budget stay.

## Out of scope

- A table from the installation of the user (the cache feature): the `source` field and `Catalog::decode` are its seam.
- Generic types with arguments: a type parameter and a generic instance read `Unknown`; the table keeps the parameter names and the instances.
- .NET types: outside the table, as before.
- A table for each OpenEdge version: the catalog version field is the seam.
