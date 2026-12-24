# The built-in class table: data layout and reader

This note is the data-oriented design of the table that the built-in class features read (#852, #154). The format, the reader, the validation, the writer, the join and the shipped blob are built. The format, the reader and the validation are the module `oxabl_semantic::builtin`. The writer is `oxabl_codegen::builtin_blob`. The join is `oxabl_codegen::builtin_join`, which the command `builtin-catalog-table` runs. The shipped blob is `crates/oxabl_semantic/src/builtin_catalog.bin`, and `Catalog::shipped()` reads it. The format has one-column surfaces, planes of bytes for some columns, no column of type names, and buckets in place of the hash table of the member names. The sections below describe the format as it is now.

Every reader of the table is built too (the resolve pass, the overload pick, `class_surface`, completion, hover, signature help, the type hierarchy, `CL006` and `CL007`, find references). The section "How the analysis reads it" describes how they read it, and "Cost" the numbers of the final state.

The data comes from the reflected catalog (`resources/progress_builtin_reflected.json`, `builtin-catalog.md`) and the documentation crawl (`resources/progress_builtin_classes.json`). The features that read the table are in `docs/design/builtin-classes.md`.

## The targets

1. A file that names no built-in class costs the same as on `master`: the same instructions (within the noise of a code change, 0.3%) and the same allocations.
2. A file that uses built-in classes costs the same as the same file with workspace classes of the same members, or less.
3. The table adds as little as possible to the binary, to `oxabl_wasm` and to the build time.
4. On a hot path, no code allocates, and no code compares a string when an integer id can do the work.
5. The binary carries the table as static data, and a cache file can hold the same bytes. A later feature can build a full catalog from the OpenEdge installation of the user and keep it in a cache, as the schema cache does (`crates/oxabl_schema/src/schema/codec.rs`). This note makes the format ready for that feature. It does not design the feature.

## The counts

Measured on the shipped blob, which is the join of the reflection of OpenEdge 12.8.9 and of the types that only the GUI for .NET client loads (1,262 types in the file, 1,239 that load) and the crawl of the documentation (1,253 documented types). `resources/progress_builtin_join.txt` holds the counts of the join, and the blob gives the rest. The draft of this note counted on an earlier dump (1,204 types that load): the real catalog has more member rows, because every overload of a name and every protected member is in it.

| Fact | Count |
| --- | --- |
| Types: 1,230 documented and loaded, 23 documented and not loaded, 9 loaded and not documented | 1,262 |
| Types that are `complete` | 1,013 (249 are not) |
| Types that `can_new` | 738 |
| Member rows (methods, properties, events, variables, constructors, enum values, documentation-only rows) | 16,920 |
| of which constructors | 1,481 (1,470 reflected, 11 from a page) |
| of which enum values | 730 |
| of which documentation-only rows | 127 (104 of the types that do not load, 23 of the newer documentation) |
| of which implicit enum rows (shared) | 5 |
| Distinct member names, folded | 4,390 (59,345 bytes of text) |
| Buckets of the name table | 841, with 842 start entries (the longest bucket has 430 names) |
| Parameters in all signatures | 14,306 |
| Distinct parameter lists | 2,719 that are not empty, with 5,047 parameters |
| Strings of the string pool: the 1,262 type names first, then the other strings | 2,971 (64,848 bytes) |
| Distinct type references | 596 |
| Generic instances in a signature | 15 |
| Entries of the flattened surfaces (`Progress.Lang.Object` and the enum rows kept as shared tails) | 67,893 (mean 54, median 16 for each type, at most 603) |
| Supertypes of a type, transitive | 3,818 entries, mean 3.0, at most 11 |
| Fixed extents | 6 distinct references (largest `EXTENT 128`) |

## The join

The codegen step `builtin-catalog-table` (`crates/oxabl_codegen/src/builtin_join/`) reads `resources/progress_builtin_reflected.json` and the crawl `resources/progress_builtin_classes.json`, joins them into one model (`oxabl_codegen::builtin_blob::CatalogModel`), and writes the model as the blob with the writer of "The writer". It also writes the report `resources/progress_builtin_join.txt`. The rule is in the data, not in a list of names: each case below is one branch of the join and one test with a synthetic catalog and crawl (`crates/oxabl_codegen/tests/builtin_join.rs`). The counts are from the committed report.

**Reflection wins for every fact**: the signature, the modes, the extents, the access, the flags, the kind and the supertypes of a type that loads. The crawl gives the page and its form, the names of the type parameters, and the documentation-only rows. The join reads the reflected file strictly: an unknown key, another format, a type or a word that it does not know, a source that the file does not declare, or a release that is not of the version is an error and writes no file. A .NET type (a name that starts with `System.`) is the exception: a signature keeps its name, and as a supertype it sets `external_supertype`. The data types that the ABL has only for .NET signatures (`DOUBLE`, `FLOAT`, `UNSIGNED-INT` and the others) are written the same way, as names outside the table.

| Case | Outcome | Count |
| --- | --- | --- |
| A documented type that loads | A type row, `documented`, `reflected`, with its page and its reflected members. | 1,230 |
| A documented type that does not load | A type row, not `reflected`, not `complete`. Its members are documentation-only rows from the crawl. Its parent and interfaces come from the page, and only a name that is in the catalog and of the right kind is kept (a parent is a class, an interface of a type is an interface): a name that is not in the catalog (a .NET type) sets `external_supertype`. | 23 (104 rows; 6 names outside the catalog; 6 of the wrong kind) |
| A type that loads and no page documents | A type row, not `documented`, with no member, and not `complete`. `unwritten_members` is set. | 9 |
| A reflected type with a .NET supertype | The .NET type is not a parent or an interface of the row, and `external_supertype` is set, so the type and the types below it are not `complete`. A .NET enum needs no implicit enum row. | see the next row |
| A type from another installation (`source`) | As any reflected type. | 29 |
| A reflected member | Written, with its reflected signature. Every reflected overload of a name is written. The import already dropped each member that no page lists (see `builtin-catalog.md`, "The filter"). | 14,588 |
| A reflected constructor | Written, named with the simple name of its type. | 1,470 |
| A reflected enum value | Written with its number. | 730 |
| `GetEnum` of an enum, `SetFlag`, `UnsetFlag` and `ToggleFlag` of a flags enum | One shared set of implicit rows with the type `Self` (see "Surfaces"), on `Progress.Lang.Enum` and `Progress.Lang.FlagsEnum`. The join refuses a catalog where an enum has other rows than the shared set. The parameter name is not compared: two flags enums name it `flags` and the others `flag`. | 154 rows of enums, 5 shared, 2 names that differ |
| A documented type of documentation that is newer than the runtime, and a documented method, property or event with no member of that name on the type or a supertype | A documentation-only row, and the type is not `complete`. A page of the API reference (12.8, the version of the runtime) never gives such a row: a member that it lists and the runtime lacks is private or package at runtime, and the committed catalog does not hold the names of such members. A page of the ABL Reference (13.1) gives them. | 23 (19 annotation methods, one property of `Progress.Database.VSTTableId`, and 3 members of two `Progress.Data` types that the GUI client does not declare) |
| A crawl member whose name is not an ABL name | Not written, and its name is listed in the report. | 0 |
| A getter or a setter that is private or package-private | The format holds public, protected or none, so it is none. A package-protected one is protected. | 516 and 8 |
| A generic instance inside the argument of another | The format holds no instance in an instance, so the inner one keeps its generic type and loses its arguments. | 4 |
| A page of a type | The form is none, `-class`, `-interface`, `-enumeration` or `-enumeration-class`; the join refuses a page of another name or suffix. The documented spelling of the type is the one the blob keeps. | 1,253 (1 spelling differs) |

`unwritten_members` has one source, the `complete` flag of the reflected file, which is false for a type when it or a supertype lost a member. The join sets `unwritten_members` for a type that no page documents, and for a documented type that is not `complete` while every direct supertype is. For a type that has an incomplete supertype it stays false: the blob shows `complete` false either way. 249 types are not `complete`.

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
| The first blob of columns (two-column surfaces, hash table of names) | 693,652 bytes | 206,397 bytes | not measured again | 164 (the bench harness) | The same bytes; 10.1 M |
| **One blob of columns, `include_bytes!` (the shipped blob, measured)** | **543,388 bytes** | **145,925 bytes** | not measured again | see "Cost" | The same bytes; see "Cost" |

The compile times are `rustc --crate-type=lib` of a file that holds only the table, on a machine with a load of 6, the best of two runs. The instruction counts are callgrind counts of a probe over the real columns (see "Cost").

The draft estimated the blob at about 580 KB raw and 120 to 135 KB gzip, from a dump with 13,682 member rows and 47,325 surface entries. The real catalog has 16,920 member rows and 67,893 surface entries, and the first blob was 693,652 bytes raw and 206,397 bytes gzip (`gzip -9`). The final format has 540,732 bytes raw and 148,869 bytes gzip (see "Size"). It is smaller than the table of `master` raw (about 0.54 MB against about 1.15 MB), and it is the only form that a cache file can hold with no second reader. Its gzip size is about 53 KB more than the 96 KB of the lines of `master`, because it holds about twice the facts (modes, access, constructors, enum values, every overload) and flattened surfaces. The table of `master` also needs its rows, which the 96 KB does not count.

### Bytes and ids

- All integers are little-endian. A column is a run of fixed-size records. A reader takes a column as `&[[u8; 2]]` or `&[[u8; 4]]` (`<[u8]>::as_chunks`) and reads with `u16::from_le_bytes`. There is no `unsafe` and no alignment rule.
- **Planar columns.** Seven columns store each byte of their entries as a plane: the low bytes of every entry, then the high bytes (`Column::is_planar`: the member of each surface entry, the starts of the member rows, of the ancestors and of the parameter lists of the types, the subtype list, and the two `u32` starts of the pools of text, `MNAME_START` and `STR_START`, whose two high planes are almost all one byte). Byte `k` of entry `i` of a column of `n` entries is at `k * n + i`. The ids of these columns are small and rise, so the high bytes run together and compress to little. The blob is compressed in the `oxabl_wasm` module, and the planes make it about 25 KB smaller there (the member of the surface entries alone: 48.8 KB gzip as entries, 29.3 KB as planes). A read costs one load more for each byte. Only columns that no lookup reads many times in a row are planar. The shipped catalog decodes the two starts of the pools of text once for the process as `u16` (`Lookup`, 15 KB: each pool is under 64 KB), so a read of a text there is one test of the bound and two loads; a catalog that `decode` made, or a pool over 64 KB, reads the planes (four loads for each start) and allocates nothing.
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
| Bytes of a member name | 64 | `MAX_NAME_BYTES` |
| Bytes of a qualified type name | 128 | `MAX_TYPE_NAME_BYTES` |
| Buckets of the name index | 841 | `NAME_BUCKETS` |

All of them are in `oxabl_semantic::builtin::format`, which the reader, the validation and the writer share.

### Header

| Offset | Field |
| --- | --- |
| 0 | `b"OXBICAT\0"` |
| 8 | format version, `u32` (1). A change of the layout of a blob that was shipped raises it. The format changed before the first blob was shipped, so the version stays 1. |
| 12 | catalog version: major `u16`, minor `u16` (12, 8) |
| 16 | source, `u32`: 0 for the shipped table, 1 for a table made from an installation |
| 20 | name index, `u32`: 2 for the buckets of the member names by their first two bytes (`NAME_INDEX_BUCKETS`). The value 1 was a hash table of the names and is refused. |
| 24 | column count `n`, `u32` (35) |
| 28 | `n` entries of column id, offset and length in bytes (`u32` each) |

The offset counts from the first byte of the blob. The columns follow the table, each padded to a multiple of 4 bytes. A reader knows each column id. It refuses an unknown id, a missing id (the count must be 35, so a missing id leaves another one twice or unknown), an id twice, an offset that is not a multiple of 4 or that lies in the header, a column that overlaps another or leaves the blob, a length that is not a multiple of the width, and a length that is not the count of its kind times the width of its record. A column of length 0 overlaps nothing.

### Types

One record for each type, as columns (`n_types`). A start column (`..._START`) has `n_types + 1` entries and gives the first row of a type in the column that it points into. The qualified name of a type, as documented, is the string with the id of the type: the first `n_types` strings of the pool are the names of the types, in the order of the types, so no column holds them. A blob with fewer strings than types is refused with the structure checks.

| Column | Width | Holds |
| --- | --- | --- |
| `TYPE_FLAGS` | `u16` | bits 0 and 1 the kind (class 0, interface 1, enum 2), 2 `abstract`, 3 `final`, 4 `flags_enum`, 5 `generic`, 6 `documented`, 7 `reflected`, 8 `can_new`, 9 `complete`, 10 to 12 the page form (0 to 4), 13 a direct supertype outside the table; bits 14 and 15 are zero |
| `TYPE_PARENT` | `u16` | the parent type, or none (`Progress.Lang.Object`, an interface) |
| `TYPE_IFACE_START`, `IFACE` | `u16`, `u16` | the interfaces it implements or extends |
| `TYPE_MEMBER_START` | `u16` (planar) | its own member rows (CSR into the member columns) |
| `TYPE_CTOR_COUNT` | `u8` | the first rows of its range are its constructors |
| `TYPE_ENUM_START`, `ENUM_VALUE` | `u16`, `i64` | its enum values: the rows after its constructors, and their numbers |
| `TYPE_SURFACE_START` | `u32` | its flattened surface (CSR into the surface columns) |
| `TYPE_TPARAM_START`, `TPARAM` | `u16`, `u16` | the names of its type parameters (`K`, `V`), from the documentation |
| `TYPE_ANCESTOR_START`, `ANCESTOR` | `u16` (planar), `u16` | every supertype, transitive, sorted by id, the type itself not counted (about 5,300 entries) |
| `TYPE_SUBTYPE_START`, `SUBTYPE` | `u16`, `u16` (planar) | the direct subtypes, sorted by id, for the type hierarchy |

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
| `PARAM_LIST_START` | `u16` (planar) | CSR into the parameter columns: 2,719 distinct lists that are not empty share 5,047 rows (14,306 parameters before the sharing). The writer stores a list once. |
| `PARAM_NAME` | `u16` | the string id of the name |
| `PARAM_TYPE` | `u16` | the type reference |
| `PARAM_MODE` | `u8` | bits 0 and 1 the direction (input 0, output 1, input-output 2, none 3 for `BUFFER`), 2 `append`, 3 `bind`, 4 `by_reference` |
| `TYPE_REF` | `u32` | the 596 distinct type references |
| `GENERIC_START`, `GENERIC_BASE`, `GENERIC_ARG` | `u16` | the 15 generic instances: a base type and its argument references |

A type reference is a `u32`: bits 0 to 3 the kind (`Void`, `Primitive`, `Class`, `TypeParam`, `GenericInstance`, `External`, `Shape`, `Any`, `Self`, `Unknown`), bits 4 and 5 the extent (scalar, indeterminate, fixed), bits 6 to 13 a fixed extent (1 to 255; the writer refuses a larger one), bits 14 to 29 the payload (the primitive, the type id, the parameter index, the instance id, the string id, the shape). Bits 30 and 31 are zero. Only a primitive, a class, a type parameter, a generic instance and an external type have an extent. An argument of a generic instance is not an instance, so the reader walks no cycle. A `BUFFER` parameter has the direction none and the type `Shape(Buffer)`, and no other parameter has the direction none. `pack_ref` and `unpack_ref` in `format.rs` are the one definition of the bits.

### Names

| Column | Width | Holds |
| --- | --- | --- |
| `MNAME_START`, `MNAME_POOL` | `u32` (planar), bytes | the 4,390 member names, as the documentation spells them (the first row in the order of the types and of the rows spells a name that two rows spell in different cases), sorted by folded text |
| `MNAME_BUCKET` | `u16` | 842 start entries: the member names that start with two letters of the same classes are a run of the sorted names, and a bucket is two entries of this column. The class of a byte, folded, is one of 29, in the order of the bytes: no byte, a byte below `a`, each of the 26 letters, a byte above `z` (`name_bucket`). The bucket of a name is the class of its first byte times 29 plus the class of its second. The names are sorted by their folded text, so the buckets are in order, and the writer writes the first name of each (the last entry is the count of names). 184 buckets have a name; the longest has 430 (`Get...`). |
| `STR_START`, `STR_POOL` | `u32` (planar), bytes | the strings: the names of the types (the first strings, one for each type), the names of the parameters, the names of the type parameters and the external types |

A name of the source reaches a member name id once for each name of a file (see "The resolve pass"), and a type name reaches a type id once for each spelling. The shipped catalog answers both with a hash table that its first call (`Catalog::shipped`) makes, once for the process (`builtin/lookup.rs`): the table of the 1,259 type names has 4,096 slots (8 KB) and the table of the 4,390 member names 8,192 (16 KB: three slots for each two names, so a third of the slots at least stay empty; a lookup is about one for each name of a file, and the smaller table costs no measured instruction). A slot holds the id plus one, or 0. The hash reads the key eight bytes at a time with bit 5 of each byte set, so a text hashes alike in any case, and a lookup compares the text of about one name, a word at a time, with the bytes of a word folded only when the two words differ. The blob holds no table, because a table of hashes does not compress (the hash table of the first format was 9.9 KB of gzip), and `decode` allocates nothing. A catalog that `decode` made (a cache file, a test) has no table: it finds a member name with the bucket of its first two bytes and a binary search of the bucket, and a type with a binary search of the sorted names. The key is at most 64 bytes for a member name and 128 for a type name; the writer and the validation refuse a longer name. A unit test compares the two lookups for every name of the shipped catalog, in three cases and with near misses.

### Surfaces

The supertype chains of the built-in types never change, so the codegen stores the whole surface of each type. An entry is a member row only: the name of an entry is the name of its row (`MEMBER_NAME`), so a lookup reads one more column for each step of its search, and the blob has no column of names for the entries.

| Column | Width | Holds |
| --- | --- | --- |
| `SURFACE_MEMBER` | `u16` (planar) | the member row of each entry |

The surface of a type holds its own members (no constructor) and every member of its class chain and its interfaces, nearest first. The distance of a supertype is its number of steps from the type, a step being the parent or an interface. A member hides a member with the same name, the same kind, and the same parameter types and directions (an override) that is at a greater distance. Two members at the same distance hide nothing. The entries are sorted by the name id of their row, then by distance, then by the order in which the writer meets the types (the parent before the interfaces, the types of a distance in the order of their discovery), then by the order of the rows. So the candidates of one name are one contiguous range: the reader returns it with no merge and no allocation. Protected members stay in the surface; a reader filters them by role from `MEMBER_FLAGS`.

An interface adds nothing to the surface of a class on 12.8.9 (the class declares the members it implements; measured: 0 names). The writer still takes the interfaces, so the rule holds for another catalog.

The surface of a type does not hold the members of `Progress.Lang.Object` (6 rows) and the implicit enum rows. They are shared tails, three ranges of member rows in the `TAILS` column (a start and an end for each, `u16`):

- **`Progress.Lang.Object`** is the last level of every class, interface and enum. Its 6 rows in every surface would cost 6,800 entries (27 KB). The model names the type (`CatalogModel::object_tail`): its own members that are not constructors, enum values or implicit rows are the tail. A reader looks the tail up after a miss: one binary search over 6 entries. A surface holds a row of the tail only when the surface has a row of the same name from a nearer level. A reader never reads the tail for such a name, so a member such as a static `Equals(a, b)` or a `ToString(INPUT mode)` would hide the instance `Equals(Object)` and `ToString()`, and the call `ToString()` would have no candidate. The writer therefore appends, after the last level, each row of the tail whose name the surface holds and that no nearer row overrides (the same name, kind, parameter types and directions). In the shipped catalog this adds 7 entries (67,843 to 67,850, 12 bytes of the blob) to the surfaces of the types that have such a name. The other surfaces stay as they were, and the surface of the object is empty.
- **The implicit enum rows** (`GetEnum` twice; `SetFlag`, `UnsetFlag`, `ToggleFlag` for a flags enum) have the return type `Self`, the type of the receiver. A user `ENUM` gets them too, so `app.Shade:GetEnum("Dark")` has a type. The model names the type that owns the rows of an enum and the type that owns the rows of a flags enum (`enum_tail`, `flags_enum_tail`). A surface never holds an implicit row. A reader looks them up after a miss on an enum.

The first blob had two columns for each surface: 67,843 entries × 4 bytes = 271 KB raw (gzip: 19.3 KB for the names, 48.8 KB for the members), and a lookup cost 164 instructions in the bench harness. The table now ships one column as planes: 135.7 KB raw, 29.3 KB gzip, and a lookup costs 219 instructions (the name of each probed entry is read through its row, and each read of an entry is two loads). The same column as entries in place of planes costs 166 instructions and 48.8 KB gzip. No flattening (a walk of the own rows of each level, which are sorted by name already) costs no column and 467 instructions for each lookup in the probe of the design, plus a merge of the overloads of the levels: it would take 29 KB more gzip out of the blob, and it is the lever that alone would meet the gzip budget of `oxabl_wasm`. It is not taken: the budget stays missed (see "Size").

## The reader

The module `oxabl_semantic::builtin` holds the format (`format`: the column ids, the widths, the bit fields and the bounds), the reader (`Catalog`) and the validation: the binary reads the blob, so they ship. Every feature reads through `Catalog`; no feature reads the bytes. The files: `format.rs`, `ids.rs` and `kinds.rs` (the ids and the small enums), `view.rs` (`Catalog`, `TypeView`, `MemberView`, `MemberRange`), `text.rs` (`write_signature`), `names.rs` (the order of the folded names and the name buckets), `run.rs` (`BuiltinRun`, the state of one resolve pass), `shipped.rs` (the bytes of the shipped blob) and `validate/`.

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
    /// The row at `index`, the inverse of `BuiltinMemberId::index`: no walk. `None` past the last row.
    pub fn member_at(&self, index: u32) -> Option<BuiltinMemberId>;
    /// The name id of a member name, in any case. The bucket of its first two bytes, no allocation.
    pub fn member_name(&self, text: &str) -> Option<BuiltinNameId>;
    pub fn name_text(&self, id: BuiltinNameId) -> &str;
    /// The candidates of `name` on `ty`, nearest first. No tail.
    pub fn members_named(&self, ty: BuiltinTypeId, name: BuiltinNameId) -> MemberRange<'_>;
    pub fn tail_named(&self, tail: Tail, name: BuiltinNameId) -> MemberRange<'_>; // Object, Enum, FlagsEnum
    pub fn tail(&self, tail: Tail) -> MemberRange<'_>;                              // every row of a tail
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

`ParamMode` stays `Input`, `Output` or `InputOutput`; a `BUFFER` parameter reads `Input` with `Shape(Buffer)`, as a workspace method does (`crates/oxabl_semantic/src/signature.rs`). The signature text is `CONSTRUCTOR Name(INPUT x AS TYPE, ...)`, `METHOD [PROTECTED ][STATIC ]Name(INPUT x AS TYPE, ...) AS TYPE`, `PROPERTY ...Name AS TYPE`, `VARIABLE ...`, `EVENT ...` and `ENUM-VALUE Name`; a parameter that is not a value reads `BUFFER b` or `INPUT TABLE t`, with `APPEND`, `BIND` or `BY-REFERENCE` after it; an extent reads `EXTENT` or `EXTENT 3`. Only `write_signature` and `write_page` write text, into a buffer of the caller; no other call allocates, and `decode` allocates nothing. A read of an id from another catalog panics: every read is bounds-checked, and every walk has a bound.

`Catalog::shipped()` keeps the view of `builtin_catalog.bin` in a `OnceLock`: the first call decodes the bytes with the structure checks ("Validation"), and later calls read the same value. A `const` check is not possible, because `decode` is not a `const` function. A build with bytes that do not decode stops at the first call, and the unit test `the_shipped_catalog_is_valid` decodes the same bytes, so CI cannot pass such a build. `shipped_bytes()` gives the bytes for the tests and the benches.

### Validation

`Catalog::decode` reads an untrusted blob, as the schema codec does. It never panics and gives `None` when any check fails. The tests (`crates/oxabl_codegen/tests/builtin_blob/decode.rs`) have a case for each check: a written blob is damaged in one place and the reader must refuse it.

- the header checks above, and `source` and `name index` that it knows (a blob with the old name hash id is refused); a blob over 64 MiB; a blob with fewer strings than types;
- each count is within its bound;
- each CSR start column starts at 0, never falls and ends at the count of its target;
- each id is below its count, or is `0xFFFF` where the column allows none (the parent of a type);
- each string pool is UTF-8, and each start is on a character boundary (the pools are bytes in the reader: `decode` checks each pool whole, and a string is checked again when it is read as text, so the load of the shipped catalog reads no pool);
- the member names are sorted by folded text with no two equal, none has more than 64 bytes, and each is in the bucket of its first two bytes (the bucket column is a start column: it starts at 0, never falls and ends at the count of names);
- the types are sorted by folded name with no two equal, and none has more than 128 bytes;
- each type reference has a known kind, a payload in range for the kind, zero high bits, and a fixed extent only with the fixed kind of extent, and no extent on a kind that has none; an argument of a generic instance is not an instance; a generic instance has a generic base and an argument;
- each parameter has no unused bit, and the direction none only for a `Shape(Buffer)`;
- each type has known flags (no unused bit, a known kind, a known page form, `flags_enum` only on an enum, `generic` exactly when it has type parameters, `complete` only with `reflected` and no generic ancestor, `can_new` as the rule says);
- each parent chain ends within 32 steps (no cycle), an interface has no parent, the direct supertypes are distinct, each `ANCESTOR` and `IFACE` list has at most 64 entries; each `ANCESTOR` list is sorted, holds the parent and the interfaces, holds not the type, holds no type twice and is closed (a search of a list is linear, so a list out of order fails the check of its order); each type is in the `SUBTYPE` list of each of its direct supertypes, and there is no other entry;
- the rows of each type are laid out as above: the owner of each row is the type, the first rows are constructors and the next rows are enum values (as many as `TYPE_ENUM_START` says, and the two counts are within the rows of the type), no other row is an enum value, a row that is not implicit comes before the implicit rows, and the constructors, the enum values and the other members are each sorted by name id (the implicit rows are sorted by the check of the tails);
- each row has no unused flag bit, a getter or a setter only on a property (and not the value 3), an implicit row only as a method, and the type `Void` for a constructor and an event;
- each surface is sorted by the name id of its member rows, and an entry is not a constructor or an implicit row;
- each tail is a range of rows, sorted by name id, and the rows of the enum tails are implicit and the rows of the object tail are not.

Each check has a test that damages a blob in one way only, so that no other check refuses it, and a run that breaks each guard of the reader and the writer, one at a time, finds the test that fails (110 guards, all caught; the guards of the later format were broken one at a time too, and a test went red for each: the name buckets, the old name hash id, the strings and the types, the length of a type name and of a member name). A guard that a sibling check implies in every case is not in the code.

Measured: the whole shipped blob costs 8.75 M instructions in the bench harness (9.90 M for the first format), once for each full decode: a test, or a cache file of an installation. The step budget of 3 M is not met: the cost is the loop of each check over its column, 3.7 M for the checks of single columns, 3.4 M for the rows and 1.4 M for the types.

**The shipped blob is not checked at run time.** The checks come in two sets. `Catalog::decode_trusted` runs the structure checks only: the header, the position, size and overlap of the columns, the counts and the lengths. It reads no pool and no column. `Catalog::decode` runs those and then the content passes (the bullets above from "each count is within its bound" on that read the content of a column, and the UTF-8 of each pool). `Catalog::shipped()` calls `decode_trusted`: it costs about 7.8 K instructions, once for each process (62.8 K when it also checked the UTF-8 of the two pools, which took 56 K of it). The test `the_shipped_catalog_is_valid` runs `decode` on the same bytes, so a committed blob that fails a content check cannot pass CI, and `the_load_of_the_shipped_catalog_runs_no_content_pass` fails when the load runs a content pass again. A reader of bytes that skipped the content passes can panic on an index (the code has no `unsafe`, so it never reads outside the blob), and a string that is not UTF-8 reads as the empty text; use `decode_trusted` only for bytes that a test decoded in full. A cache file of an installation (the later feature) is untrusted and uses `decode`.

## The writer

`oxabl_codegen::builtin_blob::write(&CatalogModel)` turns an in-memory model into the bytes. The crate has a `lib.rs` so that its tests, and later the codegen step, reach the writer. A later cache feature that writes a blob at run time moves the writer into a crate that ships.

The model (`model.rs`) holds what the join knows, by name: for each type its name, kind, flags, page form, parent, interfaces, type parameters, the two facts `unwritten_members` and `external_supertype`, and its own member rows in catalog order; for each member its name, kind, access, flags, type reference, parameters, accessors and enum value. A type reference names a class by its qualified name. The model has three optional names for the shared tails (`object_tail`, `enum_tail`, `flags_enum_tail`). The writer computes the rest: the ids, the sorted order, the pools, the flattened surfaces, the transitive supertypes, the subtypes, `can_new`, `complete` and the name buckets.

The steps (`builtin_blob/`): `index.rs` sorts the types and the names, `intern.rs` makes the pools of strings (the names of the types first), type references, parameter lists and generic instances in the order of first use, `rows.rs` lays out the member rows, `graph.rs` closes the supertypes, `surface.rs` flattens the surfaces, and `emit.rs` checks the bounds, writes the columns (as planes for a planar column) and the header.

- **The same model gives the same bytes**, whatever the order of its types. The types are visited in the order of their folded names and the rows in the order of the columns.
- **The writer refuses** a model that the format cannot hold, with an error that names it: more rows of a kind than the bound (`WriteError::TooMany`), a fixed extent of 0 or over 255 (`ExtentOutOfRange`), a name that is not a type of the model (`UnknownType`), two types with the same folded name (`DuplicateType`), and for `Invalid` a cycle of supertypes, a chain of parents over 32, a supertype twice, an enum value with no number, a number on another row, a constructor or an event with a type, a member that is not public or protected, a generic instance in the argument of a generic instance, a type name over 128 bytes and a member name over 64 bytes.
- **Test-only limits.** The bounds per type and per name (`MAX_ANCESTORS`, `MAX_TYPE_PARAMS`, `MAX_TYPE_NAME_BYTES`, `MAX_NAME_BYTES`) are fixed by the format. `write_with` and `write_unchecked` take other values (`Limits`, hidden from the documentation), so that a test makes a blob over a bound of the reader and sees that the reader refuses it. No other code calls them.
- **The postcondition.** Before it returns, the writer decodes its own bytes. A blob that does not decode is `WriteError::SelfCheck`, a defect of the writer. So a blob that the writer returns is a blob that the reader accepts.

The tests of `crates/oxabl_codegen/tests/builtin_blob.rs` write a synthetic catalog (an interface, a generic class, an enum, a flags enum, a protected member, a `BUFFER` parameter, an `Input,Bind` parameter, a fixed extent, a documentation-only row) and read it back through `Catalog::decode`: every stored fact survives, `members_named` equals a linear scan of the model (also on a seeded model of 1,000 types), no read allocates (a counting allocator), a blob with one byte changed never panics the reader, and the writer refuses each case above.

## How the analysis reads it

### The resolve pass

A file that names no built-in type does no built-in work: the pass makes no state, reads no column and allocates nothing.

At the first built-in answer of a file, the pass makes one boxed state, outside the pinned size of `ResolveWalker` (`crates/oxabl_semantic/src/resolve.rs`):

```rust
struct BuiltinRun {
    /// `NameId::index()` of the program's name pool -> member name id, or unset, or absent.
    names: Vec<u16>,
    /// The sure type of each spelling of a type name that the file wrote.
    spellings: FxHashMap<Box<str>, SymbolId>,
    /// The nearest built-in ancestors of each class of the file that has one.
    tails: FxHashMap<SymbolId, Tails>,
    /// The built-in class symbol of the last member lookup, with its type.
    last_receiver: Cell<Option<(SymbolId, BuiltinTypeId)>>,
    /// The anchor and the namespace of each member that a receiver read by name gave.
    members: FxHashMap<(SymbolId, BuiltinNameId), (SymbolId, NamespaceId)>,
}
```

**A built-in type has one symbol for every file.** Its id is a fixed base plus the index of the type (`SymbolId::builtin`, `SymbolId::as_builtin`), above every id of an arena, and the symbol itself is in a static slot for each type of the shipped catalog, made at its first read for the process (`SymbolTable::get`). The number of slots comes from the length of the column of type flags, read from the blob at compile time. So a file makes no symbol, no atom and no map entry for a built-in type, the readers after the pass (`CL006`, signature help, the pick) turn a type into its symbol and back with no lookup, and a supertype costs nothing either. A file records the built-in types that it names (`SymbolTable::record_builtin_type_use`), which are the types of its built-in uses. Such a symbol keeps no count: the resolve pass counts the reads and writes of the symbols of the arena only. The member rows are not in `BuiltinRun`. **A candidate is a row, not a symbol.** A member of a built-in type has one symbol, the anchor, which stands for its first row; the other rows of the name have no symbol. The symbol table keeps the declarations of every inherited overload set in one shared vector (`InheritedSets`, `crates/oxabl_semantic/src/symbol.rs`), each an `Overload`: `Symbol(SymbolId)` for a declaration of the workspace or of the file, or `Row(RowRef)` for a row of the catalog. A `RowRef` is six bytes: the row, the place and the length of its parameter list, and the bits that the pick and the static rule read (documentation-only, static, protected, method), so the pick reads no column of the row itself. A set is a run of the vector, found by its anchor with a binary search of the sorted records; the inherited declarations of a local method are a second list of records of the same vector. One view, `SymbolTable::overloads`, gives every reader the declarations of a set and the class whose member the set is (the type of a row that returns the type of its receiver). A reader turns a row into a type or a parameter list when it needs one (`SymbolTable::row_type`, `row_params`, `overload_type`, `overload_params`, `crates/oxabl_semantic/src/row_types.rs`). A class type that a row names is the symbol of its type, so a reader after the pass makes nothing. `SymbolTable::builtin_member` gives the row of an anchor, and the rows of the sets and the types that the file names are the built-in uses of the file, which find references reads (see "References").

- **A type name.** `search_in_imports` reads the candidate spellings of the name (`ImportContext::spellings`): each is a prefix and a name (`Spelling`), with no string and no atom made. It asks the scope tree with the text joined on the stack, and `type_named` with the two parts as they are; only a question to the index makes the atoms of an `IndexName`. The answer is memoized for each spelling in `type_lookups`, keyed by the text of the spelling: the first 8 spellings of a file and their text are kept in one block that the memo makes at its first answer, and later ones in a map, so a lookup makes no atom of a qualified name. A sure answer is the symbol of the type (`SymbolId::builtin`), with no atom and nothing made.
- **A member name on a built-in receiver.** The receiver's symbol gives its `BuiltinTypeId` (`SymbolId::as_builtin`, no lookup). The name id comes from `names[name.index()]`; the first time, `member_name` looks the text up once (the hash table of the member names). `members_named` gives the candidates; on a miss, the enum tail and then the `Object` tail. The role and `STATIC` filter the candidates; the pick of `class-members.md` takes them. A built-in receiver (a class, an interface or an enum) is read by name alone (`lookup_builtin_member`), and **a member that a reference reaches from outside a built-in type is shared by every file** (`crates/oxabl_semantic/src/builtin/sets.rs`): it is named by an id that the catalog gives, `SymbolId::builtin_member` (a range below the ids of the built-in types: the type in 12 bits and the place of the name in 16 bits). The places of a type are its surface, then, for an enum, the implicit rows of an enum and of a flags enum, then the members of `Progress.Lang.Object`: the place of a name is its first entry in the first part that has a row of it, the order in which a reference reads them. The name id of each place is kept in one contiguous list for each type, made with its slots, so the place is a binary search of `u16` ids with no read of the catalog. The two enum tails share no name (a unit test of `sets.rs` fails when they do), so a set holds the rows of one part. Its facts are in a static slot for each type and place, made at its first read for the process and read with no lock after it, as the symbols of the types are: the symbol (the type, the flags, the kind and the namespace of the first row the role reaches, the atom of the name), the rows of the set, their static bits, the namespaces of the rows that the access hides, and whether a row names a class type. The resolve pass mints no anchor, opens no set and keeps no memo for such a member: it finds the place, reads the slot and notes the id in the file (`SymbolTable::note_builtin_member`, a sorted list that the built-in uses of the file read). `SymbolTable::get`, `overloads`, `builtin_member` and `overload_set_data_type` answer the id from the slot; the symbol keeps no count and no fact of a file, as the symbol of a type. A class of the file whose surface past its body is one built-in level that is no enum (`single_plain_tail`) reads the same sets from the body of a subclass (the role bit of the id: its `PROTECTED` members are reached); the receiver of such a set is the type, which is the same answer, because a row of a type that is no enum never returns the type of its receiver. `resolve_member_reference` asks it before the general lookup, so a member that the type has needs no atom of its name; a miss goes the general way, which records the name. A class of the file with more than one built-in level, or with an enum level, goes through the entry of the name and its batch of candidates.
- **A class of the file, or a workspace class, with a built-in ancestor.** The walk of its user levels does not change (`walk_member_surface`). When a supertype name is a built-in type, the walk records it in `tails` and does not go above it: the flattened surface holds the rest. A class of the file with a built-in parent needs no index: the tail comes from its header, so a single-file run (WASM) finds the members. A lookup that the user levels miss reads the tails, nearest first. A class of the file whose surface past its own body is one built-in level that is not an enum (no level of the workspace answered, and one tail) is read as a built-in receiver is, by ids, with its `PROTECTED` members (`lookup_rows_of`, `single_plain_tail`): two levels may hide each other's rows, and an enum has more tails, so those go through the entry of the name. A user method hides a built-in candidate with the same parameter types (the comparison is of the resolved parameter types of the user method with the type references of the built-in row; a reference that cannot be compared counts as different, and the method set is then open).
- **A class with no built-in ancestor** gets no tail. A name that its levels miss reads only the `Object` tail (6 entries) in place of the name rule of `method_set_open` for `Clone`, `Equals`, `GetClass` and `ToString`.
- **Types.** A type reference becomes a `ResolvedType`: a primitive with its extent, a catalog type (its symbol, `SymbolId::builtin`), `Unknown` for a type parameter, a generic instance, an external type and a documentation-only row.
- **The lattice.** `ClassLattice::reaches` climbs a user chain to its tail, then asks `is_subtype_of` (a binary search of `ANCESTOR`). Every class widens to `Progress.Lang.Object`. No supertype gets a symbol.

### What each feature reads

| Feature | Reads |
| --- | --- |
| The overload pick, `CL006` | `members_named` (one range), `params()`, `is_docs_only()` |
| `CL007`, `LINT0001` | `is_complete()` of the receiver's type: a type that is not complete gives no absence finding |
| Completion of members | `surface()` (already in name order) and the tails, filtered by role and `STATIC`; an item keeps its `BuiltinMemberId` as its key, and its documentation is `write_signature` of that row (no `position` scan: `Catalog::member_at`, `crates/oxabl_pipeline/src/completion/handles.rs`) |
| Completion of types, `NEW` | `types()`, `can_new()` |
| Hover, signature help | `write_signature`, `owner()`, `write_page` |
| Type hierarchy, go to super method | `parent()`, `interfaces()`, `subtypes()`; `members_named` and the parameter types for `builtin_declares` |
| `oxabl/docEntry`, the `USING` fix | `type_named`, `name()`, `write_page`, `types()` |
| Find references | the ids (next section) |

### References

A built-in type or member is a referent with the id of its row. For a member, the referent is its family: the rows of the same name and kind whose declaring type is a supertype or a subtype of the declaring type of the row, so a call through an interface, a subclass or a variable of a supertype is one use. In one unit, a use is a reference site whose symbol has an id of the family in the side map. The family reads the declaring type, its ancestors and a walk of its direct subtypes, not every type of the catalog (a unit test compares the types with the scan of every type). Over the workspace, the symbol table of each file gives the sorted list of its built-in uses (the built-in types that the file names, and the rows of the overload sets), made at the first call of `SymbolTable::builtin_uses` so that a run that does not ask (`oxabl check`) does not make it; the workspace pass keeps the list with the other parts of the file (`docs/design/workspace-pass.md`). The first search for a built-in referent after a pass sorts the pairs (id, file) of the pass into one array; a search reads the files of its id. No file inside the sources of the OpenEdge installation is searched. A built-in referent has no declaration in the workspace, so `includeDeclaration` adds nothing, and rename refuses it.

## Cost

Callgrind counts of a probe in Rust (`-C opt-level=3`) over the real columns, for 2,000 (type, name) pairs drawn with a fixed seed from the surfaces. This is the probe of the design, which chose the format:

| Operation | Instructions for each call |
| --- | --- |
| `members_named`, two-column flat surface | 110 |
| `members_named`, one-column flat surface (name read through the member row) | 154 |
| A walk of the class chain, binary search of the own rows of each level, overload merge | 467 |
| The text lines of `builtin-catalog.md`: binary search by byte, then the parse of the lines of the name | 3,053 |
| A member name to its id, hash (a bytewise loop; FNV-1a over few bytes costs less) | 266 |
| A member name to its id, binary search of the sorted names | 1,124 |
| Validation of 222 KB of columns | 902,958 for the blob |

Step 13 measured the code of the reader itself, with the pairs of `builtin_catalog_bench` (the same seed, 2,000 calls, callgrind over a function that makes the calls; the harness adds about 10 instructions to each call). The counts are for the whole call:

| Operation | First format | Final format | Budget of the steps note |
| --- | --- | --- | --- |
| `members_named` (for each call) | 164 | 219 | 150 (missed before and after) |
| `type_named` (for each call) | 6,846 | 1,279 | the text table's `builtin_class` (3,053) |
| `type_named("OpenEdge.Core", "Assert")` | 5,096 | 1,292 | |
| `member_name` (for each call) | 390 | 525 | none |
| The first read of `Catalog::shipped()`, once | 62,771 | 7,801 | none |
| `Catalog::decode`, every check | 9,897,799 | 8,754,027 | 3,000,000 (missed before and after) |

`members_named` costs 55 instructions more for each call: the surface column is stored as planes (two loads for each probe) and the name of a probed entry is read through its row. The same lookup with the column as entries costs 166. The planes take 19.5 KB of gzip out of the blob (see "Size"). The resolve pass reads `members_named` once for each member reference of a file, and the passes of the table below are faster in spite of it. `member_name` costs 135 more for each call: a binary search of a bucket of about 6 names where the hash table read one slot. It runs once for each distinct member name of a file. The hash table was 16 KB of slots that gzip cannot shrink (9.9 KB gzip). `type_named` is a binary search that starts each comparison after the bytes that the nearest names share with the key (the names share `OpenEdge.Core.` and the like), folds a byte with one table load, and reads the name as bytes.

The second performance pass measured the same reads with `semantic-probe --catalog <read>` (2,000 calls on the pairs of the bench, one warm-up outside the measured function; the harness adds about 12 instructions to each call):

| Operation | Final format | After the second pass |
| --- | --- | --- |
| `members_named` (for each call) | 219 | 221 |
| `type_named` (for each call) | 1,279 | 349 |
| `member_name` (for each call) | 526 | 158 |
| The type of a member row (`MemberView::ty`) | 100 | 41 |
| Each parameter of a member row (`MemberView::params`) | 288 | 165 |
| The first call of `Catalog::shipped()`, once | 7,801 | about 680,000 |

`type_named` and `member_name` read the hash tables of the shipped catalog (see "Names"): the key is hashed eight bytes at a time and one name is compared. A type reference of the shipped catalog is read from a table of the 596 references decoded once (4.5 KB), so the read of a type is one load. Every column that a read uses is a typed slice of the catalog, and a planar column its two planes, so a read does not look up the column or test its layout. The first call of `Catalog::shipped()` makes the three tables and decodes the starts of the pools of text (most of it is the hash of the 4,390 member names), once for the process, so no read allocates after it: 629 K instructions and 43 KB (8 KB and 16 KB of slots, 4.5 KB of type references, 15 KB of starts). `members_named` did not move: its cost is the binary search of the surface of the type, which is planar (see "Surfaces").

The gate of the steps note, the warm probe `semantic-probe` (the pass only, one warm-up pass first), on the branch after the resolve work of step 13, with the first format and with the final format (instructions of `resolve_pass`; the allocations and their bytes did not move in any fixture):

| Fixture | First format | Final format |
| --- | --- | --- |
| `tiny` | 3,970 | 3,970 |
| `medium` | 9,555 | 9,555 |
| `skipped` | 23,378 | 23,397 (+0.08%) |
| `class_members` | 70,744 | 70,713 |
| `class_members_indexed` | 108,659 | 108,752 (+0.09%) |
| `schema_heavy` | 57,353 | 57,324 |
| `builtin_classes` | 72,819 | 55,840 (-23.3%) |
| `builtin_members` | 159,400 | 148,941 (-6.6%) |

The twins read the catalog to make their index, and cost 4 to 6% more (`builtin_classes_twin` 665,614 to 702,736, `builtin_members_twin` 936,892 to 977,319): they stay far over the fixtures that they twin.

The resolve pass for one member reference on a built-in receiver, after the first reference of the name, reads the name id (about 5 instructions), the range of candidates (`members_named`, 219), and mints each candidate that it has not minted. The first reference of a name adds one `member_name` (525; 158 after the second pass). A candidate costs about 470 instructions when it is minted (measured with the warm probe after the resolve work of step 13): the symbol and its run in the shared vectors of the symbol table 140, the type of its return value 130 (`Catalog::type_ref` and the symbol of a class type) and its parameters 200 (`Catalog::param` and the type of each; `type_ref` is 93 instructions for each call and `param` 68, measured with the first format). A name with its candidates costs about 2,200 instructions in `builtin_members` (`lookup_inherited`: 53,000 for 24 lookups and 66 candidates). The first lookup of a type spelling adds one `type_named` (1,279; 349 after the second pass). After the second pass a candidate costs about 340 instructions: the decode of its types is cheaper, and the symbol, its row and its parameter list are what is left (`builtin-classes-steps.md`, "Step 13, the second pass: the numbers", says why the list stays). The same reference on a workspace class costs one hash of `(SymbolId, OxablAtom)` (`CrossFileState::inherited`), after a walk of the class that inserts every member of every level once (about 100 instructions for each member; `JsonObject` has 17 overloads of `Add` alone). The remaining cost over a workspace class is the decode of the types of the candidates, not the symbols: `builtin-classes-steps.md`, "Step 13, the resolve pass: the numbers".

The fourth performance pass (shared symbols of the built-in types, the rows of a name pushed straight into their set, the atom of the anchor from a static slot, the static bits kept with the memo, the short way of the pick when every row returns one type), warm probe, instructions, before and after: `builtin_members` /resolve 98,184 to 82,840 (master: 83,426), /analyze_file 144,693 to 119,994 (master: 110,047); `builtin_members_indexed` /resolve 110,043 to 94,829 (master: 95,708), /analyze_file 156,726 to 131,882 (master: 122,331); `builtin_classes` /resolve 37,438 to 32,340 (master: 53,671). Every other fixture moves by less than 1.1%, down. What is left over master in `/analyze_file` is the type of the calls of built-in methods, which master does not give: about 500 instructions for a call of a set of one row, and 1,650 for a call of `JsonObject:Add` (4,750 before the short way).

The fifth performance pass (the symbols of the system handles shared by every file, the check pass's short way for a sure set of rows, room for the scopes and the set records up front, the atom of an inherited name only where an entry needs it, the spellings of type names in one text, the first 16 members of built-in receivers in a scanned list, the starts of the pools of text as planes, and the set type of a reference asked only for an anchor), warm probe, instructions, before and after: `builtin_members` /resolve 82,840 to 77,938 (master: 83,436), /analyze_file 119,994 to 109,567 (master: 110,073); `builtin_members_indexed` /resolve 94,829 to 91,067, /analyze_file 131,882 to 122,409 (master: 122,357); `builtin_classes` /resolve 32,340 to 30,495; `tiny` /analyze_file 9,743 to 7,472; `class_members` /analyze_file 132,959 to 126,134. The blob is 144,544 bytes gzip with the planar starts (149,756 before, the same raw size), and `oxabl_wasm` 2,113,324 bytes gzip (2,113,533 before). The first call of `Catalog::shipped()` decodes the planar starts (29 KB) with its tables: 734 K instructions (656 K before). The sixth pass decodes the starts as `u16` (15 KB) and gives the table of the member names three slots for each two names (16 KB in place of 32 KB): 629 K instructions and 43 KB of heap (734 K and 74 KB before; 656 K and 45 KB at the start of the fifth pass).

The sixth performance pass (the starts of the pools of text decoded as `u16`, the class name of a class-typed declaration borrowed from the program in place of an `IndexName`, the memo of the type lookups keyed by text, a dotted type name in one allocation, and the last answer of the unread supertypes of a class of the file kept), warm probe, instructions, before and after: `builtin_members` /resolve 77,934 to 74,454 (master: 83,426), /analyze_file 109,563 to 105,848 (master: 110,047; without glibc 101,352 to 98,893, master 99,584); `builtin_members_indexed` /analyze_file 122,411 to 116,558 (master: 122,331; without glibc 113,191 to 108,519, master 111,252); `builtin_classes` /resolve 30,495 to 28,408; `class_members_indexed` /resolve 98,744 to 94,935. The built-in work of `builtin_members` /resolve (the calls into the built-in functions) is 24,370 instructions (24,185 before): the pass took general work out, not built-in work. `oxabl_wasm` is 2,114,895 bytes gzip (2,113,598 before): the two maps keyed by text add about 5 KB of code.


The seventh performance pass (option E: the members of a workspace class read in place from the flat surface that the index keeps, `ClassMembers`; a workspace candidate as a row of its level; the walked surfaces in a sorted list), warm probe, instructions, with the same bench stubs on both sides (the stubs now keep their answers, as an index does): `class_members_indexed` /resolve 77,166 to 72,916 (-5.5%; master with the same stubs: 89,534), /analyze_file 97,433 to 93,638; `builtin_members_twin` /resolve 375,681 to 261,559 (-30%), `builtin_classes_twin` /resolve 184,873 to 92,613 (-50%); every other fixture within 0.15% without glibc. The built-in path of a member name did not change.
Allocations: none for a file with no built-in answer. For a file with one: the box of `BuiltinRun`, the `names` vector, the list of the types that the file names (room for 8 types at the first), and the maps of `BuiltinRun` as they grow (about 4 to 8 allocations for each file). None for each lookup. The process makes the two hash tables of the names and the table of the decoded type references once, at the first call of `Catalog::shipped`.

Size: the budget of the maintainer for the blob is 650 KB. The first blob was 693,652 bytes raw and 206,397 bytes gzip (`gzip -9`): 43,652 bytes over the budget. The draft estimated 120 to 135 KB gzip. The cause is the real catalog, which has 16,854 member rows and 67,843 surface entries where the draft counted 13,682 and 47,325. The final format has 540,720 bytes raw (109,280 bytes under the budget) and 148,828 bytes gzip; the fix of the `Object` rows (see "Surfaces") added 12 bytes raw and 41 bytes gzip, 540,732 and 148,869. In bytes (before, after): one column in place of two for the surfaces (-135,686 raw, -19.3 KB gzip); the surface column and four more as planes of bytes (-0 raw, about -25 KB gzip); no column of type names (-2,518 raw, -2 KB gzip); the buckets in place of the hash table of the member names (-14,700 raw, -9.4 KB gzip). The size test (`the_shipped_catalog_is_valid`) holds a ceiling of 550,000 bytes: the measured size, rounded up to the next 10 KB. The budget of 650 KB is a constant next to it, and the ceiling must stay under it.

`oxabl_wasm` (`cargo build -p oxabl_wasm --target wasm32-unknown-unknown --release`, bytes of the module and of `gzip -9` of it): the module before the catalog was 7,849,702 bytes and 2,007,923 bytes gzip. Before the format work of step 13 it was 7,666,865 and 2,128,092. The format work alone brings it to 7,513,370 and 2,070,385, and it is 7,524,066 and 2,075,197 with the code of the resolve work (which adds 10,696 bytes and 4,812 bytes gzip): 325,636 bytes under the module before the catalog (the budget is at least 300,000: met) and 67,274 bytes gzip over it (the budget is at most 50,000: missed by 17,274). The blob adds 151 KB to the gzip size of the module (the module with its bytes cut out is 1,926 KB gzip), so it may add about 134 KB for the budget to be met: 17 KB less than it does. The module grew by 30 KB gzip between the measure of the reader step (2,098,121 bytes) and the start of the format work (2,128,092 bytes), by the code of steps 3 to 12. The levers that are left, with what they cost: the surface as the walk of the levels (no column, 29 KB gzip, 467 instructions for each `members_named` call); the starts of the strings and of the member names as lengths in bytes with a base for each 16 (about 4.5 KB gzip, about 25 instructions more for each string read); the subtype list computed from the parents and the interfaces (3 KB gzip, a scan of the types for each `subtypes()`); the start column of the parameter lists replaced by a mark on the last parameter of each list (2 KB gzip).

After the merge of master (the catalog of .NET types and the Windows work), and with the fix of the `Object` rows, the module is 7,605,936 bytes and 2,096,685 bytes gzip, against 7,916,897 and 2,026,074 for the module of master: 310,961 bytes under (met) and 70,611 bytes gzip over (the budget of 50,000 is missed by 20,611). The CI job `wasm` checks both sizes, each in a band of 1% over and 5% under a number that the pull request writes (`crates/oxabl_wasm/size-budget.txt` and `size-budget-gzip.txt`), so the missed budget cannot grow with no change of the number.

The numbers in those two files were taken at the merge with master `0feab92b2`, whose own module is 8,901,065 bytes and 2,288,088 bytes gzip (mostly the `.df` language, write and rename features). The merged module is 8,597,003 bytes raw, 304,062 bytes under master (the budget is at least 300,000: met), and 2,370,613 bytes gzip, 82,525 bytes over master (the budget is at most 50,000: missed by 32,525).

The budget, the benches and the guards are in `docs/design/builtin-classes-steps.md`, "Cost".

## Out of scope

- A table from the installation of the user (the cache feature): the `source` field and `Catalog::decode` are its seam.
- Generic types with arguments: a type parameter and a generic instance read `Unknown`; the table keeps the parameter names and the instances.
- .NET types: outside the table, as before.
- A table for each OpenEdge version: the catalog version field is the seam.
