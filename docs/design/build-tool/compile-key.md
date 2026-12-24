---
title: "oxabl build: the compile key specification"
status: proposed
date: 2026-11-02
---

# The compile key specification

Part of [the oxabl build PRD](../build-tool.md).

A compile key is 32 bytes. It names one compile: one unit, with everything the AVM can read
or use when it compiles that unit. Two implementations that follow this document must
produce the same key for the same inputs. The [worked example](#worked-example) gives
exact values to check against.

## Properties

1. **Complete.** A change to any input that can change the r-code, the XREF, the debug
   list or the listing changes the key. Where oxabl cannot prove that an input is
   complete, the unit gets no key ([the fail-closed rule](#the-fail-closed-rule)).
2. **Portable.** The key does not contain the workspace root, the host, the user, the
   time, the branch or the output directory. Two checkouts of one commit at different
   paths on different machines get the same keys.
3. **Canonical.** Every input has one encoding. Field boundaries are explicit.
4. **Conservative first.** A dependency counts by its full bytes, and a database counts by
   its full schema image. One exception: a class that a unit only uses counts by its
   signature, where that is [proven](#the-class-entry).

A key maps to *any valid output* of its inputs. r-code is not byte-deterministic: two
compiles of one source differ in a header timestamp and other fields. So a cache never
checks an entry by compiling again. The first accepted write wins, and trust in an entry
comes from who wrote it (the oxabl-cache design), not from a comparison.

## Hash function

- **Content hash** of a file: `BLAKE3(bytes)`, the standard unkeyed BLAKE3 hash of the raw
  file bytes, 32 bytes. No decoding, no line-ending change, no BOM removal: the compiler
  reads bytes. `b3sum` gives the same value.

  Exception: a file under `$DLC` is hashed **by the worker**, from the copy that the AVM
  compiles with, as `SHA-256(bytes)` (the worker computes SHA-256 natively). In a closure
  entry its algorithm is `sha256`; for every other file it is `blake3`. One worker hashes
  each `$DLC/...` closure file once per build, in the DLC hash phase between the closure
  step and the key step (`HASH`,
  [worker-protocol.md](worker-protocol.md#hashing-worker-side-files)). Oxabl also hashes the
  host mirror's copy with SHA-256; when the two differ, every unit with that file in its
  closure is unkeyable (K6, `dlc-mirror-mismatch: <path>`), because the analysis read
  other bytes than the compiler will. So a patch to an include inside the OpenEdge
  installation changes the key even when the first line of `$DLC/version` does not change.
- **Derived hashes** use BLAKE3 in derive-key mode (`blake3::Hasher::new_derive_key`) with
  a context string. The context string gives domain separation and carries the spec
  version:

| Value | Context string |
| --- | --- |
| Compile key | `oxabl 2026-12 compile key v3` |
| Environment identity (the key holds it) | `oxabl 2026-12 compile environment v3` |
| Record identity of an environment (no key holds it) | `oxabl 2026-12 compile environment v2` |
| Schema identity | `oxabl 2026-11 schema image v3` |
| Digest of the stored names of a schema (no key holds it) | `oxabl 2026-12 schema names v1` |
| Class signature | `oxabl 2026-12 class signature v1` |

A change to this specification that changes any encoded byte uses new context strings.
Old and new keys can then never be equal.

Rejected: SHA-256 (about 5 times slower than BLAKE3 on one core, and BLAKE3 also runs on
many cores); a plain hash with a prefix (derive-key mode gives the same separation by
construction).

## Encoding

All material is a byte string built from these primitives:

| Primitive | Bytes |
| --- | --- |
| `u64(x)` | 8 bytes, little-endian. |
| `bytes(b)` | `u64(length of b)` then `b`. |
| `str(s)` | `bytes(UTF-8 of s)`. No Unicode normalisation. A string that is not valid UTF-8 cannot be encoded; see K5. |
| `hash(h)` | The 32 raw bytes, with no length prefix. |
| `list(f, xs)` | `u64(number of xs)`, then `f(x)` for each `x` in the order the rule gives. |
| `section(name)` | `str(name)`. Each section of material starts with its name. |

Every variable-length field has a length prefix, and every list has a count, so no two
different inputs encode to the same bytes.

## Canonical paths

A canonical path is a UTF-8 string with `/` as the separator, no `.` or `..` component, no
empty component, no leading `./` and no trailing `/`. Case is the case on disk.

- A file or directory under the workspace root: its path relative to the root. The root
  itself is `.`.
- A file or directory under the host DLC source directory (`[workspace.sources].dlc`): `$DLC/`
  followed by its path relative to that directory. `$DLC` alone is the directory itself.
- The output directory, as a PROPATH entry only: `$OUT`. With `[build].rcode =
  "beside-source"` there is no `$OUT`.
- A procedure library outside the root and outside `$DLC`, named in `[build.libraries]`, as a
  PROPATH entry only: `$LIB:<name>`.

Any other path (another absolute directory, a path through a symbolic link that leaves the
root) has no canonical form. Oxabl resolves symbolic links lexically: a path is canonical
when its lexical form is under the root, and the file it names is read through the link.

## The unit PROPATH and the compile name

The **unit PROPATH** is the search path that the worker sets before it compiles the unit,
as a list of canonical paths, in order:

1. `$OUT`, unless `[build].rcode` is `beside-source`.
2. Each `[workspace.sources].root_relative_include_paths` entry, joined to the unit's
   **base directory** and made canonical (`.` with a procedure in `src/ar` gives `src/ar`).
   The base directory of a procedure (`.p`, `.w`, ...) is its own directory. The base
   directory of a class unit is its **package root**: its directory minus one component for
   each package segment of the class name it declares (`a/pkg/Foo.cls`, declaring
   `pkg.Foo`, has the package root `a`). A class unit whose directory does not end with its
   package path is skipped with `package-mismatch: <declared name>`, because the compiler
   would reject it.
3. Each `[workspace.sources].include_paths` entry, made canonical. An entry that is not
   under the root, not under `$DLC` and not a `$LIB:` name is a configuration error for
   `oxabl build` (exit code 2), because it has no portable form.
4. The **DLC default entries**: each entry of the worker's own startup PROPATH (reported in
   the handshake) that is under the worker's `$DLC`, in its order, as `$DLC/...`. These are
   the libraries of the installation (`OpenEdge.Core.pl`, `netlib/OpenEdge.Net.pl`, ...),
   which the AVM would search if oxabl did not set PROPATH. Startup entries outside `$DLC`
   are dropped, with one warning per build that names them.

Duplicates after the first are removed.

Each entry is a directory or a procedure library. In the key, an entry carries a **digest**:

- `dir` for a directory under the root or under `$DLC`. Its source files enter the key
  through the closure, file by file. A `$LIB:` entry that the worker reports as a directory
  (a folder of r-code) has no digest that covers its bytes: every unit with it on its
  PROPATH is unkeyable (K6, `unhashable-library: $LIB:<name>`).
- `sha256:<64 lower-case hex>` for a library (a `.pl` file, or any entry that the worker
  reports as a file): the SHA-256 of the library's bytes, which the worker computes and
  reports ([worker-protocol.md](worker-protocol.md#hashing-worker-side-files)). A library
  holds r-code that the compiler can read, so its bytes are an input. SHA-256 is used
  because ABL computes it natively (`MESSAGE-DIGEST`); BLAKE3 stays the hash for every file
  oxabl reads itself.
- `absent` for an entry that the worker reports as missing. An entry that the worker cannot
  hash makes the environment unknown for the units that use it (K6).

The **compile name** is the unit path relative to the first entry other than `$OUT` that
holds it. For a class unit it must be the package path with the extension (`pkg/Foo.cls`): the
first entry that holds the class unit must be its package root, or an `include_paths`
entry that is the same directory. Otherwise the unit is skipped with
`package-root-not-on-propath: <package root>` (for example, a class `a/pkg/Foo.cls` with no
`.` in `root_relative_include_paths` and no `a` in `include_paths`). A unit that no entry
holds is skipped (`not-on-propath`).

A unit whose compile name resolves, on the unit PROPATH, to a different file first is
skipped (`shadowed-by`).

The **output name** names the unit's output files: its r-code is `$OUT/<output stem>.r`,
and its XREF, debug list and listing are `<output name>.<extension>` in their directories.
It is the compile name, except for a procedure (not a class unit) that a
`root_relative_include_paths` entry holds: then it is the unit path, so the r-code sits
beside where the source is, as a compile with `SAVE` and no `INTO` puts it. Procedures of
one name in different directories (`ar/post.p`, `gl/post.p`, each compiled as
`post.p` from its own directory) so keep their own outputs. A class unit keeps its package
path, because the compiler finds class r-code in `$OUT` by class name. The worker still
compiles and stages by compile name; only the place of the outputs, and their paths in a
cache entry, follow the output name.

With `[build].rcode = "beside-source"` the output name of every unit is its unit path, and
its r-code is `<unit path stem>.r` beside its source. A class unit's r-code is then
`<package root>/<pkg>/<Name>.r`, where the compiler finds it by class name. Its XREF, debug
list and listing are `<unit path>.<extension>` in their directories, so two class units of
one name in two package roots keep their own files. A unit outside the root is skipped
(`outside-root`): oxabl writes no r-code outside the root.

Two units whose r-code would land on one path collide: `x.p` and `x.w` in one directory, or
`x.p` and `x.cls`. The output stems are compared ignoring ASCII case, because r-code is
often deployed to case-insensitive systems. In each colliding group, the unit with the
smallest unit path (by bytes) compiles, and every other unit is skipped with
`output-collision: <path of the unit that compiles>`. So two keys never install over one
final path. With the r-code beside the source, only units of one directory can collide. A
file that the walk reaches through two spellings (a linked directory) is one unit, so two
units never name one real file.

### A class that `[build].entry_classes` lists

A class whose `CLASS` statement names no package has its own directory as its package root.
When the first entry that holds it is another directory (`src/api/Handler.cls` with
`include_paths = ["src"]`), the compiler refuses its relative name `api/Handler.cls`
(error 12629), and the build skips the unit (`package-root-not-on-propath: src/api`). Such
classes are real: a web handler that an application server loads by its configuration, and
that no code names. The person lists them as **entry classes**:

```toml
[build]
entry_classes = ["web/OrderHandler.cls", "web/auth/LoginHandler.cls"]
```

**Only an entry class compiles this way.** An unlisted class is skipped exactly as it is without the list: the
same placement, the same reason, no PROPATH id of its own, no change to any key. The list is
the person's word that no code names the entry class.

Why a list and not a proof from the analyses: the analyses cannot see a file that oxabl cannot
read (encrypted source). A proof would have to treat such a file as one that could name the
class whenever a PROPATH could resolve its name, so on a workspace with encrypted source it
would compile no class at all. The list removes that case and every other special case of the
proof. The checks that can show the word to be wrong stay (below).

An entry class compiles by its **file name**, with its **own directory** as the first
workspace entry of its PROPATH (`compile_mode: "own-directory"`):

- The compile name is `Handler.cls`. The unit PROPATH is the usual one with the unit's own
  directory moved to the first place after `$OUT` (the first place with the r-code beside
  the source). No absolute path reaches the worker, so the r-code does not depend on where
  the root is.
- The output name is the unit path, as for a root-relative procedure: the r-code is
  `<output>/src/api/Handler.r`, or `src/api/Handler.r` beside the source. XREF, debug list
  and listing follow the output name. Two classes of one name in two directories keep their
  own files. The class is not in the `$OUT` binding table of the other units
  ([Class r-code](#class-r-code)): its r-code is not the class that its path names.
- The key's unit section is named `unit-own-directory`, because the key does not hold the
  output name and the same compile name and PROPATH give other outputs in the other mode.
  The list itself is not in the key. The keys of all other units stay as they were.

**An entry is exact.** It is a path of a `.cls` file relative to the root, written with `/`.
There is no glob, no `.` or `..` part, no absolute path and no `\`. A bad entry is a usage
error (exit 2) that names the entry and the reason, in a plan with no `--probe`, in a plan
with `--probe` and in a build, before any compile:

| Entry | Message after the start ``[build].entry_classes: `<entry>` `` |
| --- | --- |
| a path that is not plain (absolute, `..`, `.`, an empty part, `\`, `$`, a drive) | ``must be a path below the workspace root, relative and written with `/` `` or ``must be the exact path of the file below the workspace root, with no `.`, `..` or empty part`` |
| a glob | `must be a path and not a glob; list each class by its path` |
| not a `.cls` path | ``is not a class file: the path must end in `.cls` `` |
| the same path twice | `is listed twice` |
| a unit path in another letter case | ``is no unit of the build: the unit is `<path>`; write the path in the letter case on disk`` |
| no such file | `is no unit of the build: there is no such file below the workspace root` |
| excluded | `is excluded by [build].exclude or [workspace.sources].exclude, so it is no unit of the build` |
| a file outside `[workspace.sources].directories` | `is no unit of the build: it is not below a directory of [workspace.sources].directories` |
| the name is computed or conditional (an include or a preprocessor branch gives it) | `writes a CLASS name that is computed or conditional (...), so its compile name is not known` |
| the unit compiles by its path already | `compiles by its path below a PROPATH entry, so it needs no entry; remove it from the list` |
| the unit is skipped for another reason (`package-mismatch`, ...) | ``is skipped with `<reason>`, which an entry cannot change`` |
| the r-code path of the class is that of another unit (`api/Handler.p` with the r-code beside the source, or a unit of that output name), ignoring case | `has the r-code path of <unit>, and only one of the two could keep its r-code; change the path of one of them, or remove the entry` |
| the name has a package | `writes CLASS <name>, which has a package; add its package root to the PROPATH so that its path gives its name` |
| the name is not the file name (exact case) | `writes CLASS <name>, which is not its file name <stem>; the compiler finds the class by its file name` |

**What the word can contradict** is checked where the analyses exist: with `--probe` and in a
build. A plan with no `--probe` does not look at references, and shows a entry class as
compiling from its own directory, because the build compiles it that way or stops with an
error. The names of a entry class are the bare class name and each name that a workspace
entry of a PROPATH of the build gives to its path (`src.api.Handler` for the entry `.`,
`api.Handler` for the entry `src`), the own directories of the other entry classes
included. It is a usage error (exit 2, the message names the entry and the file) when:

- an analysis has a class edge of any compile-time kind, a conditional one included, whose
  target is the class: ``[build].entry_classes: `src/api/Handler.cls` is referenced by
  src/x.p as handler, so a compile could bind it by that name; remove the reference or remove
  the entry``. The analysis of the class itself does not count;
- an analysis has an unresolved class name that equals one of the names, ignoring case: ``...
  is the class that the unresolved name handler in src/y.p gives, so a compile could bind it
  by that name; remove the reference or remove the entry``. A sibling class that writes the
  bare name has none of its own directory searched by the analysis, so its `Handler` is such a
  name;
- in output mode, another unit's output stem is the bare name, so `$OUT/<name>.r` would be
  bound by a reference to the class's own name: ``... has the name of $OUT/Handler.r, which the
  compile of lib/Handler.cls writes and a compile of the class would bind in its place; change
  the path of lib/Handler.cls, or remove the entry``.

When several files contradict one entry, the message names the smallest path. The checks are
errors and not skips on purpose: a skip would remove the r-code of the class (a build with the
r-code beside the source clears the r-code beside a skipped class), and the person who listed
the class wants it compiled or an answer. A build that stops here compiles nothing and leaves
the output as it was.

The dropped checks: a file that oxabl cannot read does not block a entry class, whether its
analysis is degraded or it is encrypted. The person's word covers what oxabl cannot see.
Dynamic references (`DYNAMIC-NEW`, `Progress.Lang.Class:GetClass`) do not contradict an entry
either: the compiler opens no file for them, as for the target of a `RUN`.

**What the class reads is what its own PROPATH finds.** The analysis searched its names from
the package root joined to the root-relative entries and did not search the directory itself,
so with the own directory first a name can find another file. For the class and each class
source of its closure that its compile reads from source, each include and class name is
resolved on the class's own PROPATH. A name that finds another file first, finds class
r-code, finds nothing or cannot be searched gives the class no key (K10,
`class-propath: <name> in <file> finds <file>, analysed <file>`). The class still compiles. A
class that `$OUT` binds is judged by the class that compiles there. This protects the key and
is not a check of the word, so it stays a reason and not an error.

**The cost follows the list.** An empty list returns at the first line and allocates nothing.
A list pays for one pass over the class edges and the unresolved class names of the analyses
(a table keyed by unit id and one table of case-folded names), and for the check of what each
entry class reads, which walks only its own closure. The extra PROPATH ids belong to one
directory each, and they are not counted by K9: the checks across PROPATH ids read only the
ids that units share (`Layout::shared`), so the keys and the `class_resolution` of every other
unit are what they were. The reason is cost. K9 resolves each class name of each unit that
reaches a class under every PROPATH id, so a PROPATH id more than the units share costs every
unit. On a copy of a large real-world codebase kept outside the repository, with more than
one shared PROPATH id a warm `oxabl build --plan --probe` took about three times as long as
with one, and most of that time was in that resolution.

**Measured on a real AVM** (OpenEdge 12.8.9; `an_entry_class_compiles_from_its_own_directory_and_the_runtime_loads_its_rcode`
in `crates/oxabl/tests/build_openedge/runtime.rs`): the relative name `api/Handler.cls` of such
a class is error 12629; the listed class compiles, with its r-code in output mode and beside
the source; the runtime loads that r-code by the class name with the directory of the r-code
on its PROPATH; two classes of one name in two directories each get their own r-code. A
`USING api.Handler.` that no statement uses does not make the compiler open the class (a
`FileID` log of one compile), so the checks need not see it.

**Not measured:** the r-code of the same compile in two roots is equivalent; which error a
reference `NEW api.Handler()` gives while `api/Handler.r` is on the PROPATH; whether another
class's `$OUT/Handler.r` before the own directory is read (the shadow check is kept either
way).

The worker compiles `COMPILE VALUE(<compile name>)` with the unit PROPATH as worker-side
paths (`$OUT` is the worker-side output directory, a root-relative entry is relative to the
worker's working directory, which is the worker root). Every entry the worker sees is
relative or under the DLC, so the paths that the r-code embeds are relative, and the
r-code does not depend on where the root is. The OpenEdge suite proves this
(`portable_rcode`, [testing.md](testing.md#opt-in-openedge-suite)). If that test fails,
the spec moves to `v2` and adds the worker root to the key.

## The closure

The closure is the set of files whose bytes the compile of a unit can read.

Let `E(n)` be the stored edges of an analysed node `n` ([store.md](store.md#blob-encoding)).
The **compile-time kinds** are: direct include, transitive include, class, conditional
include (resolved) and conditional class (resolved).

`closure(U)` is the smallest set `S` of canonical paths such that, for each analysed node
`n` in `{U}` and in `S`, every edge of `E(n)` whose kind is a compile-time kind has its
target in `S`. `U` itself is never in `S`.

- Include files are not analysed alone. The analysis of the unit (or of the class) that
  includes them reports their own includes and the classes they name as edges of that
  unit, so they are in `S` through the unit.
- Each class source in `S` is analysed as a node, so its includes, its super class, its
  interfaces and the classes it names are in `S`.
- Conditional includes and classes (a name in an `&IF` branch that oxabl did not take) are
  in `S` when they resolve. Oxabl's `&IF` evaluation can differ from the AVM's; this keeps
  the key a superset of what any branch reads. Such a branch is read as text, so `x:member`
  there may name a class `x` or a variable `x`. The compiler takes a variable that is
  defined before the use (measured, `a_variable_hides_a_class_of_the_same_name`), so `x` is
  no class name when the main block of the unit defines a variable or parameter `x` earlier
  in the same file and include, or in an include or at a place of the root file that comes
  earlier.

  A conditional include whose name does not resolve is an unresolved include (K2) only
  when its branch is a guess. A conditional include whose name is computed (K4) is always
  an unresolved include, whatever the decision: the file that the compiler reads is never in
  `S`, so a change of it would not change the key.

  A branch is *decided for the key* when each condition around it, through the include
  sites, has all of these facts. The condition has no gap (no `PREPROC010`), reads only
  names with a known value, and the build stated the environment names it reads: the
  analysis of a build counts `opsys`, `window-system`, `batch-mode` and
  `process-architecture` as stated where a key keeps its default, because a worker that
  reports other values stops the build before any key. It does not read `FILE-NAME`,
  `LINE-NUMBER` or `SEQUENCE`, not even through a define or an include argument that
  holds one: the analysis reads the host path where the compiler reads the compile name,
  and the compiler counts `{&SEQUENCE}` also in a condition that it does not evaluate. It
  compares no text that is not ASCII, and has no `~` escape or control character in a
  compared text, and no ordering of text with a trailing blank. Text that is not ASCII
  folds by the collation of the session, and the AVM ignores trailing blanks in an equality
  (the evaluator does the same) but not by one rule in an ordering. These facts are gaps of
  the evaluator, so the editor's `decided` has them too. It also orders no two strings: no
  `<`, `>`, `<=`, `>=` (or `LT`, `GT`, `LE`, `GE`) between strings, and no `MAXIMUM` or
  `MINIMUM` of strings, because the AVM orders text by the collation of the session, which
  the evaluator does not read (it orders by ASCII, ignoring case). The evaluator keeps that
  answer for the editor, so the editor's `decided` does not have this fact. An equality,
  `BEGINS`, `MATCHES` and an ordering of numbers are not orderings of text. The facts about
  `FILE-NAME`, `LINE-NUMBER` and `SEQUENCE` are for the key only. When every condition around a
  conditional include with a plain name that does not resolve is decided for the key, the
  compile in the same environment does not take the branch and never opens the file, so
  the missing file is no unknown input. In any other branch it is.
- Not in `S`: `RUN` targets, shared producers and schema tables. The compiler does not open
  a `RUN` target or a shared producer. Schema enters the key through the environment.

The closure is computed iteratively with a visited set over the in-memory graph, so cycles
end.

The closure assumes that the compile resolves each class name to the file, and each
include inside a class to the file, that the analysis resolved. Two rules make the
analysis search what the compile searches:

- **The analysis search base.** The analysis resolves the `root_relative_include_paths`
  of a file against its base directory, as the unit PROPATH does: the directory of a
  procedure, and the package root of a class (see
  [The unit PROPATH](#the-unit-propath-and-the-compile-name)). Oxabl reads the package
  from the `CLASS`, `INTERFACE` or `ENUM` statement of the class's own text. A class whose
  name is not written out, or whose directory does not end with its package path, is
  analysed from its own directory. The includes that a class reaches, also through
  another include, are searched with the class's search paths. The CLI, the language
  server and the daemon use the same rule, so their diagnostics agree with the compile.
- **K10.** A class source that does not compile as a unit on the unit's own PROPATH id (a
  class that is not a unit, or a class unit that is skipped or has another PROPATH id) is
  compiled in memory under the PROPATH of the unit that uses it. Its analysis searched from
  its own package root. With `root_relative_include_paths` non-empty, oxabl searches each
  include and class name of such a class again on the user's unit PROPATH (`hit(P, name)`
  of [Uniform resolution](#uniform-resolution)), with any
  number of PROPATH ids. When the first file found is not the file the analysis resolved,
  the user is unkeyable (`class-propath: <name> in <class> finds <file>, analysed <file>`;
  `finds nothing` when no entry holds the name). This is the U3 check alone.

With one PROPATH id, every unit, and every class compiled in memory for it, then searches
the entries that the analysis searched. With more than one PROPATH id a class can resolve
to different files for different units, and the `$OUT` tree has one `.r` per class name,
which the compiler prefers to a source on a later entry. So with more than one PROPATH id
oxabl checks each class name with an emulation of the compiler's search
([K9](#per-unit-propath-classes)). Class r-code that oxabl does not hash takes the key away
with any number of PROPATH ids ([K11](#class-r-code)), and one narrow conflict remains to
check ([K8](#class-conflicts)).

The remaining gap: oxabl analyses a class that is not a unit once, from its own package
root. K9 and K10 make a user unkeyable when its own PROPATH reads another file, but oxabl
does not analyse such a class once per PROPATH id, so the user has no key instead of a key
over the files its compile reads.

### Per-unit PROPATH classes

A **PROPATH id** is one distinct unit PROPATH (the list of entries with their digests). The
build has more than one PROPATH id when `root_relative_include_paths` is non-empty and gives
units in different directories different PROPATHs. Oxabl counts the PROPATH ids over the
**whole graph** (every unit, whatever the rebuild set). The own-directory PROPATH of a class
with no package ([A class that `[build].entry_classes` lists](#a-class-that-buildentry_classes-lists))
is no PROPATH id here: no other unit uses it, so no name can resolve differently for a unit
because of it.

With more than one PROPATH id, a unit that is a class unit or whose closure reaches a class
source is keyed when every named edge it reaches is **uniform**
([Uniform resolution](#uniform-resolution)). Otherwise it is unkeyable under K9, with one
reason for each edge that is not uniform:
`per-unit-propath-classes: <name> (<files>)` for a class, and
`per-unit-propath-classes: {<include>} in <class> (<files>)` for an include, where `files`
are the analysed file and every other file that the name can resolve to. Such a unit still
compiles locally, as the AVM resolves it, and is never fetched from or written to a cache.
The build prints one warning that counts these units and names the first edges. Units that
reach no class keep their keys as before, because includes resolve per unit and the closure
follows each unit's own PROPATH.

#### Class units and the order of the compiles

The compiler binds a class from the first PROPATH entry that holds its r-code or its source
([Measured](#follow-up-classes-under-per-unit-propaths)). `$OUT` is the first entry of every
unit PROPATH, and holds the r-code of every class unit that compiles in this build:

- **Order.** A user has a compile-time edge to each class it names, so the scheduler puts
  the class unit in an earlier job, and the user's job starts only after it finished
  ([build-tool.md](../build-tool.md)). A fetched class unit is installed before its users
  start, as a compile is. So when a user compiles, `$OUT` holds the r-code of this build.
- **A class unit that fails** loses its old r-code, so its users bind what their PROPATH
  finds after `$OUT`, which the key need not hold. Such a user is **tainted**: the build
  records it without a key (note `a unit it reads failed in this build`), so the next plan
  compiles it again, and it is never written to a cache.
- **A class unit that is skipped** (an output collision, a package mismatch) writes no
  r-code: for its users it is a class that is not a unit, bound by the search.
- **A cycle.** Units in one compile-time cycle compile in one job, so they cannot read each
  other's r-code of this build first. The compiler has no rule of its own for a cycle
  (measured): it binds the first r-code it finds for the other class, also stray r-code
  beside the source, or the r-code that the last build left in `$OUT`, and the r-code it
  makes depends on the bytes of the r-code it bound. So a job of more than one unit
  compiles in **passes** ([Passes over a cycle](#passes-over-a-cycle)), and its last pass
  reads only this build's r-code of the cycle from `$OUT`. Members of a cycle are then
  class units read from `$OUT` like any other.
- **A class edge that the analysis misses** leaves the user unordered against the class, so
  it can bind the `$OUT` r-code of an earlier build. This is the closure assumption that
  every key makes, with one PROPATH id too: the key cannot hold a class that the closure
  lacks. Known losses of the analysis are K1 (`degraded`), K2 and K4.

The users of a class unit read it from its r-code alone. Measured: the compiler does not
open `pkg/Foo.cls` or its includes, even when a later entry holds another include of the
same name. So for such a user only the file of the class matters, not its includes: the
class unit's own compile resolved them on its own PROPATH, and its own key holds them. A
user inherits what makes that compile read other files than the analysis: the edges that
are not uniform for the class unit (K9, K11), and its K10 reasons.

#### Passes over a cycle

Measured on OpenEdge 12.8.9 (`a_cycle_binds_the_first_rcode_it_finds_for_the_other_class`,
`a_second_pass_after_a_propath_reset_binds_only_this_builds_rcode` and
`build_cycle_with_stray_rcode_gives_clean_rcode` in
`crates/oxabl/tests/build_openedge/class_binding.rs`):

- A cycle member `A` that binds r-code of `B` made from another source (stray r-code beside
  `B.cls`, or last build's `$OUT/pkg/B.r`) gives an `A.r` that differs from a clean compile,
  also when that `B` is compatible (one more method). When the other `B` lacks a member that
  `A` calls, the compile fails (12927). With no r-code first, the compile reads `B.cls`.
- A compile that binds the r-code of the pass before gives clean r-code, whatever that pass
  bound: the r-code a compile makes depends on the interface of the classes it binds, and
  the interface of `B.r` comes from `B.cls`.
- A session keeps a class bound to its file while the PROPATH stays the same and the file
  does not change: stray r-code bound once stays bound, also after `MULTI-COMPILE` is turned
  off and on. Setting PROPATH to `""` and back makes the next compile bind again.

So a job of more than one unit compiles in passes, all on one worker:

1. **Pass 1** compiles every unit and installs the outputs, but reports nothing.
2. Before each later pass, and after the last one, the worker gets a **rebind**: a
   `COMPILE` request with no unit on an empty PROPATH id. The next request sets the unit
   PROPATH again, so the session binds every class again.
3. When every unit compiled in pass 1, **pass 2** is the last pass. Otherwise pass 2 too
   reports nothing, and **pass 3** is the last pass.
4. The results of the last pass count. It is **settled** when every unit compiled in the
   pass before: then every unit read this build's r-code of the others. A last pass that is
   not settled records its units without a key (note
   `a class of its cycle did not compile in the pass before, so it may have read r-code of
   another build`), so the next build compiles them again, and writes nothing to a cache.

A worker lost in a pass that reports nothing puts the whole job back. One lost in a last
pass that is not settled puts back the units it did not finish, still without a key.

The cost is one more compile of each unit of a cycle, and a third one when pass 1 fails.

#### Uniform resolution

`oxabl build --plan --probe --json` reports, with more than one PROPATH id, for each unit
that is a class or reaches one, whether its named edges are uniform (`class_resolution`).

A **named edge** is a name as written (a class name, or an include name), the file that
writes it, and the file `T` the analysis resolved it to. The named edges of a unit are:

- every class edge of the unit and of each class source in its closure;
- every include edge of the unit when it is a class unit, on its own PROPATH;
- every include edge of each class in its closure whose source its compile reads (a class
  that is not a class unit compiling into `$OUT` before it), at any depth;
- for each class unit it reads from `$OUT`: the named edges of that class unit, that is,
  what that compile read.

The include edges of a procedure's own include tree stay per unit, as before.

`hit(P, name)` is what PROPATH id `P` finds after `$OUT`: for an include, the first entry
that holds the name as written; for a class, the first entry that holds `<pkg>/<Name>.r` or
`<pkg>/<Name>.cls`, the r-code first in an entry, with the package path spelled as in `T`.
A match is exact in case, as on Linux: a file that matches only when case is ignored is not
found. A `$LIB:` entry before the hit counts as another file, because oxabl cannot list a
library. A DLC default entry is not searched for workspace names.

For a **class edge**: when a class unit of this build has the r-code stem of the name, the
user binds it from `$OUT`. The edge is uniform when that class unit is `T` (else `U1`).
Otherwise the edge is uniform when:

- **rcode.** `hit` on the unit's own PROPATH is not r-code (else K11, see
  [Class r-code](#class-r-code));
- **U3.** `hit` on the unit's own PROPATH is `T`;
- **U1.** for every PROPATH id `P` of the build, `hit(P, name)` is `T` or nothing.

For an **include edge** of a class whose source the compile reads: U3, and U1 over every
PROPATH id. For the include edges of a class unit on its own PROPATH: U3 alone.

A name that oxabl cannot turn into a path (an include name the analysis did not record, or
a class file whose path does not end with the class name) is not uniform (`name`). Oxabl
reads the class name in the case of `T`, because the analysis keeps class names in lower
case.

U1 counts every PROPATH id, not only those of the units that reach the class, because a
class that is not a unit is compiled in memory in whichever session reaches it. A session
binds a class again after a change of PROPATH (measured), so this is cautious, not needed.

Uniformity is computed at each plan from the working tree, with one memo of the directory
listings, and is never stored. A new file that shadows a name (`b/pkg/Foo.cls`) makes the
edge not uniform at the next plan: the users lose their key, compile, and fetch nothing.

#### The key under several PROPATH ids

The key material does not change. It is sound for a uniform unit for these reasons:

- The closure holds `T` and, for a class whose source the compile reads, the class's own
  closure, by path and content. Uniformity says that the compile binds exactly these files.
- For a class unit read from `$OUT`, the r-code there is the output of the class unit's own
  compile. Its inputs are the class source and its closure, which the user's closure holds
  (the closure is transitive), the environment, the options and the worker program, which
  are the same for both, and the class unit's PROPATH. The PROPATH ids of one build differ
  only in their root-relative entries, which are workspace directories (digest `dir`), whose
  files enter the key through the closure. The class unit's own reasons that would make its
  compile read other files are inherited (above).
- The user's own PROPATH section, with its digests, is in the key, so two units of one
  content and different PROPATHs do not share a key unless they compile the same.
- Two machines that both have a key proved uniformity on their own tree, so they agree on
  every binding.

A unit lives at one path and so has one PROPATH id; a class unit is compiled once under its
own id. No cache entry was shared between ids before, and none is lost.

### Class r-code

Measured on OpenEdge 12.8.9 ([Measured](#follow-up-classes-under-per-unit-propaths)): the
compiler binds a class from the first PROPATH entry that holds `<pkg>/<Name>.r` or
`<pkg>/<Name>.cls`, exact in case. In that entry the r-code wins, whatever the dates of the
files. `$OUT` is the first entry, and the build compiles each class unit into it before the
units that use it (classes before their users).

So a class that is not a class unit of this build (a class outside
`[workspace.sources].directories`, or a class unit that is skipped) is bound from its first
hit on the user's PROPATH. When that hit is r-code (a `.r` that an older compile with `SAVE`
left beside the source, or a `.r` in an earlier entry), the compile reads bytes that the key
does not hold, and an edit of that `.r` would not change the key. The unit is unkeyable
under K11 (`class-rcode: <file>`), also with one PROPATH id. The build prints one warning
that counts these units and names the first r-code files. R-code beside a class unit does
no harm: the users bind the class unit's r-code in `$OUT`.

A unit keyed by its [observed closure](#the-observed-closure) may use any listed class, so a
listed class that is not a class unit of this build gives the class part the reason
`observed-class: <class>: class-rcode: <file>` when r-code comes before it on the PROPATH
under any name its path can have (`Foo`, `pkg.Foo`, ...): the class part does not know its
package.

R-code in a `$LIB:` library is covered: the library's digest is in the key (K3 accepts a
library class only through a hashed library). A `$LIB:` entry before the class source
counts as another file only for the uniform resolution (U1).

#### Class r-code beside the source

With `[build].rcode = "beside-source"` there is no `$OUT`, and the r-code of a unit of the
build is at its path with `.r`. The search treats that path as a fact of the plan, not of
the disk, so a key does not change when the first build writes the file:

- the r-code beside a class unit that compiles is that class unit (its `.cls`), present or
  not: the build deletes it before anything compiles and compiles the class before its
  users. The users then pass U3 and U1 on that hit, as for any class source;
- the r-code beside a procedure that compiles is r-code, present or not. A class name that
  it shadows is K11;
- the r-code beside a skipped unit is absent: the build deletes it. A unit skipped by an
  `output-collision` has the r-code of the unit that compiles;
- any other `.r` is read from the disk, as above (K11).

### Class conflicts

With one PROPATH id, a class name resolves to one file, with one exception: a class name that
K3 accepted as external (unresolved, but supplied by a hashed library) can also be the name
of a workspace class: a class unit, or the target of a class edge, that the analysis of
this unit did not reach (for example through a spelling that differs in case with
`case_insensitive_lookup = false`). The compiler can then read that class's `.r` from `$OUT`
in place of the library class that the key covers.

This needs a file system with case-sensitive names. On a file system that ignores case (Windows, and macOS by default), the lookup finds the workspace class, so K3 accepts nothing and there is no class conflict: the unit is keyed with the class.

So, over the **whole graph**, a name that K3 accepted is **in conflict** when any class unit
or class edge target has the same name (ignoring ASCII case, as the AVM does). Every unit
whose closure holds such an accepted name is unkeyable under K8 (`class-conflict: <name>`).
The build prints one warning per name, for example:

```text
warning: class Acme.Util.X is accepted as external ($LIB:acme) but src/Acme/Util/X.cls
         also has that name; 3 units that use it are compiled without a key
```

The build does not stop; these units compile as the AVM resolves them and are never cached.

### Follow-up: classes under per-unit PROPATHs

Six blockers stood between K9 as one switch for the build and keys for units that use
classes under per-unit PROPATHs. Their state now:

1. **The shared `$OUT` tree.** Closed for uniform names. The compiler prefers `$OUT` r-code
   to any later entry (measured), so oxabl does not need a per-unit view of `$OUT`: a user
   whose analysis found another file than the class unit in `$OUT` fails U1 and has no key.
   Still real for names that are not uniform: such a user binds the other class and can fail
   locally (error 12927 in `per_unit_propath_class_binding`), or silently bind it.
2. **Sessions.** Closed. A session binds a class again after a change of PROPATH (measured,
   `session_binds_a_class_again_after_a_propath_change`), and for a uniform name every
   session binds one file. No session rule is needed.
3. **External names.** Closed: K8 is computed over the whole graph by name, whatever the
   number of PROPATH ids.
4. **Class units.** Closed. Users read a class unit from its r-code in `$OUT` alone
   (measured), so its includes need agree only for its own compile, which the analysis
   searches from the same package root.
5. **Classes that are not units.** Closed for uniform names: when every name inside the
   class resolves to one file under every PROPATH id, the in-memory compile reads the same
   files whichever user compiles it. Still open: keying a user of a class that is not a
   unit whose names resolve differently per PROPATH id, which needs its edges per id.
6. **V3 coverage of classes.** Open, and the same with one PROPATH id: the `XREF-XML` names
   no class file ([cache.md](cache.md#what-v3-covers)), so the closure is the only guard.
   The guard is now an emulation of the measured search. The `FileID` log names class reads
   for the first compile that binds each class in a fresh session (measured), a possible V3
   source.

Also open: a local "up to date" stamp for units that stay unkeyable under K9, so that a
no-change build compiles none of them either.

**Measured** (OpenEdge 12.8.9; tests in `crates/oxabl/tests/build_openedge/class_binding.rs`,
listed in [testing.md](testing.md)). Each test uses two versions of a class that differ in
one member, so the compile of a user shows which version it bound.

- The compiler takes the first PROPATH entry that holds `pkg/Foo.r` or `pkg/Foo.cls`. In that
  entry, r-code wins over the source, whichever file is newer.
- So `$OUT` r-code of a class wins over any later entry, in a fresh session, with
  `MULTI-COMPILE` on and off. A user of a member that only a later source has fails with
  error 12927.
- Stray r-code beside a class source is bound when no earlier entry holds the class. This
  holds when the class is not a unit (its r-code is never in `$OUT`), and when `$OUT` has no
  r-code of it yet. It is harmless when the class is a unit that the build compiles into
  `$OUT` before the user, because `$OUT` comes first (`oxabl build` test pair).
- An entry that holds only a stale `.r` beats a later entry with the source. An entry with
  only the source beats a later entry with a stale `.r`.
- On Linux the match is exact in case, for source and for r-code (error 5638).
- A user, and a class that inherits it, read a class that has r-code in `$OUT` from that
  r-code alone: `pkg/Foo.cls` and its includes are not opened, even when a later entry holds
  a different `x.i`. Include uniformity matters for a class only when the compiler reads its
  source.
- The `FileID` log of `LOG-MANAGER` names every file a compile opens, with the unit,
  definitions-only includes, class sources and their includes, and class r-code. A class that
  an earlier compile of the same session bound is not named again, so the log is a full read
  set only for the first compile that binds each class in a fresh session. For 300 compiles
  of a small unit the log added about 10% (106 ms to 117 ms).

### Measured: runtime and r-code beside the source

Facts for a design that writes r-code beside the source; no rule above changes. OpenEdge
12.8.9, tests in `crates/oxabl/tests/build_openedge/runtime.rs`, listed in
[testing.md](testing.md). The runtime PROPATH of each run comes from the environment.

- **The runtime search.** `RUN x.p` takes the first PROPATH entry that holds `x.r` or `x.p`,
  and in that entry the r-code, whatever the dates of the files. This is the rule of the
  compiler for a class. A class gets the r-code in its entry too, also when it is made at
  run time (`DYNAMIC-NEW`).
- **Names.** `RUN x`, `RUN x.r`, `RUN x.p` and `-p x.p` search the PROPATH. The full path of
  a source (`RUN VALUE("<dir>/x.p")`, `-p <dir>/x.p`) runs `<dir>/x.r` when it exists, also
  when an earlier entry holds another `x.r`. So r-code in a separate directory serves a
  program that starts by name, and only r-code beside the source serves a program that
  starts by the path of its source. A runtime that searches only the source entries never
  runs r-code in a separate directory: after an edit and a build it runs the r-code that an
  older compile left beside the source.
- **`COMPILE ... SAVE` writes a new file on Unix, and into the old file on Windows.** On
  Unix, `SAVE` and `SAVE INTO` over an existing `.r` give a new inode, and a hard link to the
  old file keeps the old bytes. On Windows (OpenEdge 12.8, NTFS) the file keeps its file id,
  and a hard link to it gets the new bytes. So there a project's own `COMPILE ... SAVE` over
  r-code that the local cache holds by a hard link changes the cache entry too. The verified
  read of the cache finds bytes that the hash of the entry does not give, moves the entry to
  the quarantine and reports a miss ([cache.md](cache.md), "A hard-linked file shares its
  inode"; the test `a_project_compile_over_cached_rcode_never_gives_a_wrong_hit`).
- **Procedure r-code is no compile input.** The compile of `u.p` by name opens `u.r` when
  the PROPATH search finds it first (the `FileID` log), and does not open the `.r` of a `RUN`
  target. The r-code is equivalent to a compile without those files under the r-code
  oracle, also when `u.r` holds random bytes or r-code of another version.
- **Classes in place.** With the source entries alone on the compile PROPATH (no `$OUT`), a
  class unit compiled `SAVE INTO` its package root puts its r-code beside the source, and its
  users in that directory and in another source directory bind that file. Stale r-code at
  that path is bound until the class compiles over it; then the users bind the new r-code.
- **A cycle in place.** Two passes in fresh sessions over `pkg.A` <-> `pkg.B` with stale but
  compatible r-code beside both give r-code equivalent to a clean build's. Stale r-code that
  lacks a member the other class calls makes every compile of both passes fail (12927), and
  a failed compile writes no r-code, so the stale files stay.

## The observed closure

Some units have no key only because oxabl cannot read their closure from their source: a
construct that the analysis does not model, or an include name that it cannot compute. The
analysis of such a unit is degraded (K1), or finds include names that do not resolve (K2) or
that it cannot compute (K4). The compiler reads these files without a problem, and its
the cross-reference names the includes it read. Such a unit gets a key from its **observed closure**:
the files that the compiler read at the last successful compile of the unit, and every class
source that the compile could read.

**Encrypted source never qualifies.** The compiler gives no `INCLUDE` reference for an
include made inside `XCODE`-encrypted source (measured on OpenEdge 12.8: an encrypted program
read six files through its own includes, and every `INCLUDE` reference of its `XREF-XML` came
from an unencrypted include). A definitions-only include made there leaves no trace at all,
so the observed closure of such a unit can miss a file it read. A unit whose source, or any
file of whose closure, looks encrypted gets no observed closure: the compile records none
(the note says the file looks encrypted). A file looks encrypted when its first 512 bytes hold
a control byte other than tab, line feed, carriage return and form feed: encrypted files start
with one (measured: `0x11` and `0x13`), and plain source has none there. A file that cannot be
read counts as encrypted. Such a unit has another kind of key: [the PROPATH tree](#encrypted-source-the-propath-tree).

### Which units qualify

A unit qualifies when each reason that it has no key is one of these, found in the
analysis of the unit itself (not of a class source in its closure):

- K1 `degraded: <unit>: <reason>`;
- K2 `unresolved-include: <name> in <unit>`;
- K4 `computed-name: <name> in <unit>` for an include.

Any other reason keeps the unit unkeyable: K3, K4 for a class name or a class statement,
and K5 to K11. A class unit never qualifies: its closure is an input of each user of the
class, so it must come from the analysis. A unit whose include the compiler cannot find
either fails to compile, so it records no observed closure.

### Classes: the class part

The `XREF-XML` cannot tell which classes a compile used. It names no class file
([cache.md](cache.md#what-v3-covers)). A class that is used only as a type gives no reference
at all. Measured on OpenEdge 12.8, these compile clean and give no class reference:
`DEFINE VARIABLE o AS pkg.Leaf` (only `STRING "o"`), `USING pkg.*.` with
`DEFINE VARIABLE o AS Leaf`, `TYPE-OF(x, pkg.Leaf)`, `DEFINE INPUT PARAMETER ip AS
pkg.Leaf`, `FUNCTION f RETURNS pkg.Leaf` (only `FUNCTION f`), and a variable of an
interface type. Only some uses give a reference: `NEW`, `INVOKE`, `CAST` and `ACCESS`. So no
list of reference types can show that a compile used no class.

So an observed closure holds every class that the compile could read. That is the **class
part** of the unit PROPATH:

- the **listing**: every class source (`.cls`) below the workspace entries of the unit
  PROPATH (the entries under the root), and every class unit of the workspace, whose r-code
  is in `$OUT`. The listing is in the stored closure, so a class that is added or removed
  changes the observed closure;
- for each listed class, the class itself and its closure as the analysis found it
  ([The closure](#the-closure)): its includes and the classes it reads. The bytes of a class do
  not cover an include that the class reads.

Each listed class must pass the rules of the key as if it were the unit (K1 to K6 and K8,
with the unit PROPATH), and must not hold a name that K8 finds in conflict. With
`root_relative_include_paths` non-empty, a listed class that is not a class unit compiling
into `$OUT` must also pass K10: the unit PROPATH resolves each of its names to the file the
analysis did. Such a class must not have r-code before it on the unit PROPATH (K11,
[Class r-code](#class-r-code)). A listed class unit that compiles needs neither: the unit
compiles after every class unit and reads it from `$OUT`. K7 does not
apply: a class unit that is skipped (for example `package-root-not-on-propath`, a class with
no package in a directory that is not on the PROPATH) does not take the key away. It stays
in the listing, with its bytes and its closure. This is sound: no successful compile can use
it as a class. By the name it declares, the PROPATH holds no such source, and `$OUT` holds no
r-code of it, because it never compiles and the build removes outputs that no unit owns. By
its path name, the compiler finds the source, sees another name and fails (error 12629), and
a failed compile records nothing. Any other read of the file is covered by its bytes in the
key. An entry class that compiles from its own directory
([A class that `[build].entry_classes` lists](#a-class-that-buildentry_classes-lists))
is the same case: its r-code is not under `$OUT` by the name it declares (it is under its
path), and the list says that no other compile names it (the checks of that section stop a
build when an analysis shows one that does). Otherwise no unit on that
PROPATH gets a key from an observed closure: `observed-class: <class>: <reason>`. A listed
class that oxabl did not analyse (a `.cls` outside `[workspace.sources].directories` that no
analysis reaches, or one that `[build].exclude` matches) gives
`observed-class-unanalysed: <class>`, and a directory that cannot be listed gives
`observed-classes-unlisted: <why>`.

The listing leaves out each class source that `[workspace.sources].exclude` matches. That
list says that a file is no source of the workspace (a code-generator template, for example),
so no compile of a unit can read it. `[build].exclude` says less: a file is no unit, and a
compile may still read it. The build does not trust the exclude list alone:

- an observed closure must name only the unit, its includes and listed classes ([What a
  compile records](#what-a-compile-records), step 2), so a compile that reads an excluded class
  records nothing and the unit has no key;
- the tree of a unit that reaches encrypted source holds the bytes of an excluded class and
  of its r-code, as of every file below the root
  ([Encrypted source](#encrypted-source-the-propath-tree)), so a change of the class changes
  the key;
- the V3 check stops a cache write when the compiler opens a file that is in no tree and in
  no closure, such as an excluded class under a declared key, or a file outside the root that
  an excluded class includes.

Classes under `$DLC` entries and in `$LIB:` libraries are not listed. They have the trust
that a parsed closure gives them, and no more: the digests of the PROPATH entries, the
`$DLC` version in the environment, and `[build.external_packages]`.

### What a compile records

After a successful compile of a unit that qualifies, the build reads the unit's
cross-reference: the private text `XREF`, or the `xref` output the user asked for, in either
format. The build records nothing,
and the unit keeps no key, when one of these steps fails:

1. **Each include, resolved on the host.** Each `INCLUDE` reference gives an include name.
   OpenEdge writes the text of the include, with its arguments, and sometimes in quotes
   (`gl/global-input.i &PASS`, `"se/decrypt.i  &company = v-company"`). The name is the
   first word, without the quotes. The build resolves the name on the unit PROPATH on the
   host, as the compiler does: the first entry that holds the file. `$OUT` is the r-code
   directory, and a `$LIB:` entry is passed over, because the key holds its bytes. The file
   goes into the closure, and each path searched before it goes into the **absent set**.
   A name that resolves to nothing, that leaves its entry, or that is absolute with no
   canonical form, records nothing. This step covers an include that holds only
   preprocessor definitions, which has no `Source` element.
2. **The compiler agrees.** Each `Source` element must map to a canonical path, as V3 maps
   it. It must be the unit, a file that step 1 found, or a listed class. R-code in `$OUT`
   and a member of a library pass, as in V3. With the r-code beside the source no r-code
   passes. Otherwise the host and the compiler resolve differently.

The store keeps the closure, the absent set and the listing of the class part, as the plan
found it ([store.md](store.md#columns)). The refresh tracks their files as it tracks the
files that an analysis read.

### The observed-closure key

At the next plan, a unit that qualifies and has a stored observed closure gets a key: the
material of [the key](#the-key), with the observed files and the class part as the closure,
each file by content (a `$DLC/...` file by the worker's SHA-256, as in a parsed closure). The
section is named `observed-closure` in place of `closure`, so an observed-closure key never
equals a key from the parsed closure. The absent set and the listing are not in the
material: they are checked. The unit has no key when:

- a file of the closure is absent now (`observed-missing: <path>`), cannot be read, or is a
  `$DLC/...` file whose worker copy differs from the host mirror
  (`observed-unreadable: <path>`);
- a path of the absent set holds something now (`observed-shadowed: <path>`): an include can
  resolve to it first;
- the unit or a file of the closure looks encrypted (`observed-encrypted: <path>`; the unit then
  takes [the tree key](#encrypted-source-the-propath-tree) before this check runs);
- the listing now differs from the stored one (`observed-classes-changed: +<class>` or
  `-<class>`);
- the class part has a reason (see above).

These reasons follow the other reasons of the unit. The unit compiles, and the compile
records a new observed closure.

**Why this is sound.** A compile is a function of the unit, the files it reads and the
environment. The compiler decides which file to read next only from the bytes it read
already, from the PROPATH and from the environment, and the key holds all of them. When the
unit, each include it read and each class it could read are the same, and no new file can
shadow an include, it reads the same files again and makes equivalent r-code. ccache's
manifest mode uses the same argument.

### Order of the compiles

The compile of a unit that qualifies can read class r-code from `$OUT`, which is first on
its PROPATH. So it starts only after every class unit of the rebuild set has finished in this
build. Otherwise it could read the `.r` of the last build and be cached under a key that
holds the new class source. The scheduler adds an edge from each such unit to each class unit
of the pass. When the edges close a cycle, the units are in one job, and in a job the units
that qualify compile last.

### The key after the compile

So that the next build compiles nothing, the build also keys the unit right after a compile
that recorded a new observed closure, from the bytes on disk. It does so only when each
file is the one the compiler read: the refresh of this build hashed the same bytes before
the compile, or the file did not change (its `ctime` and `mtime`) since two seconds before
the build started. Each path of the absent set must still be absent, the classes listed
again after the compile must be the ones the plan listed, and a `$DLC/...` file gives no key
here. Otherwise the result has no key: the next plan keys the unit from the stored closure,
and the unit compiles once more under that key.

### Verification and the cache

When a unit compiles under an observed-closure key, the build reads its cross-reference again.

- **The same closure** (the same files, absent set and listing): the key stands. V1, V2 and
  V3 apply as for any keyed unit, with the observed files and the class part as the closure,
  and the outputs are written to the local and the remote cache.
- **Another closure**: the key does not describe this compile. The build stores the new
  closure, writes nothing to a cache, and records the key made after the compile, or none.

A compile with no key before it is never written to a cache.

### Limits

- A machine with no store (a fresh CI runner) has no observed closure, so it compiles such a
  unit once. The remote cache serves such a unit only under a key that a machine with a store
  wrote.
- Any change to any workspace class on the PROPATH, or to what it reads, compiles such a
  unit again, and one workspace class without a key leaves such units without a key.
- The rules trust the compiler's cross-reference to give an `INCLUDE` reference for each
  include made in unencrypted source, the definitions-only ones too. The opt-in OpenEdge
  tests `xref_xml_observed_closure` and `xref_text_observed_closure`
  ([testing.md](testing.md#tests)) pin it.

## Encrypted source: the PROPATH tree

A unit whose source looks encrypted, or whose closure reaches a file that does (an include, or
a class that includes one), reads includes that nothing reports: oxabl does not see them, and
the compiler's cross-reference does not list them. So the key of such a unit holds **every file
that an include name can reach**, and a change of any of them compiles the unit again. A class
unit never takes this key: it keeps its other reasons and compiles at each build.

The key is the material of [the key](#the-key) with the section `propath-tree` in place of
`closure`:

```text
section("propath-tree")  list(entry, closure files sorted by path bytes)     as for `closure`
                         list(tree, the root, then each $DLC directory of the PROPATH in search order)
                         tree = str(entry) u64(number of files) hash(digest)
digest = derive_key("oxabl 2026-11 propath tree v1",
                    u64(n) || for each file sorted by path bytes: str(path) hash(hash of the bytes))
```

The plan keeps one digest for each tree, not a hash for each file, so it cannot name the file of a tree that changed: when no file of the closure changed, the reason of the unit is `key-changed` (a file below the root or a `$DLC` directory changed).

The closure files are the files that oxabl read for the unit (the unit's analysis, its
includes, the classes it names), as for a parsed closure. There are two kinds of tree.

**The root.** One tree holds each regular file below the **workspace root**, at any depth and
with any name, because an include name can have any extension. It is not limited to the
PROPATH entries: the compiler joins an entry and an include name, so `{../shared/x.i}` under
the entry `src` opens `<root>/shared/x.i`, and no scan of the entry sees that file. The hash of a
file is its BLAKE3. The tree holds the paths, so a new file, a removed file and a renamed file
change it. It never holds:

- r-code that the build writes: the r-code of each unit when `[build].rcode` is `beside-source`,
  every path of the `<state>/installed` manifest, the output directories, and the temporary
  files of an install. R-code that the build does not write is in the tree: a compile binds the
  r-code of a class that has no source on the PROPATH (vendor r-code), and no analysis sees the
  class name inside encrypted source, so a change of that `.r` file must change the key;
- the `.gitignore` that the build writes, `.git`, `.hg`, `.svn` and `.oxabl` directories,
  and the state, store and output directories of the build;
- a link to nothing. A link to a file counts by the bytes of its target.

**A `$DLC` directory.** An installation puts directories under `$DLC` on the PROPATH of the
worker (`$DLC/tty`, `$DLC/src`, `$DLC`, `$DLC/bin`), and the compile PROPATH keeps them. The
workers hash them, in the [DLC hash phase](worker-protocol.md#hashing-worker-side-files): one
tree for each `$DLC` directory entry of the PROPATH, over every regular file below it (any
extension, with its path below `$DLC`), as the worker sees the files. A worker lists the
directory with `HASHTREE`, and the workers hash with SHA-256 the files that the cache file
does not know. The worker's `FULL-PATHNAME` does not resolve a symbolic link, so a link back to a
directory above (`a/loop -> ..`) has a new path name at each level and the worker cannot see that
it read the directory before. The walk is bounded instead: a directory more than 32 levels below
the entry fails the listing (`$DLC/tty has a directory more than 32 levels down (a link loop?)`),
and so does a count of directories and files over the file limit. Either way the units that use
the directory get no key (K12). The cache file is one for each installation, not for each workspace:
`<user cache directory>/oxabl/dlc/dlc-<hash>.bin` (`OXABL_DLC_CACHE_DIR` names another
directory). In a mode other than `developer` (`ci`, `read-only`), and in a test build with no
`OXABL_DLC_CACHE_DIR`, the file is in the state directory instead, as the hashes of the root are,
so a CI job that keeps its state directory keeps the hashes; a job that does not keep it can set
`OXABL_DLC_CACHE_DIR` to a directory that its cache restores, or it reads the whole installation at
each plan and build. Its header holds the real path of `$DLC` (the worker's `FILE-INFO:FULL-PATHNAME`
of `$DLC`, which resolves a link: two installations behind one `/usr/dlc` have two files) and the
version (the first line of `$DLC/version`), and a file of another installation, or a damaged one (it has a checksum and bounds on
every length), gives an empty cache and never another key. It keeps the SHA-256 of each file with
its size and modification time (local time less the offset of today, see below), and a file that was changed 2 s or more before the listing
keeps its hash, so a build with no change lists the directory and reads no file. A plan that
lists some `$DLC` directories replaces only the rows of those directories. The first build on an
installation reads every file once, and a real installation holds many (the `$DLC` entry itself
holds the installation); every workspace after it, and every new state directory, reuses the
rows. A listing is not free: the worker runs it in ABL, one `FILE-INFO` for each entry, at each
plan and build that has a tree key, even when no byte is read. The OpenEdge test
`an_encrypted_program_is_compiled_again_when_its_include_changes` prints the time of a plan with
no encrypted unit, of the first and of the second plan with the tree, and of a build with
nothing to do.
`.pl` and `.apl` entries stay hashed as files. A change of any file under such a directory changes
the key. The rows are keyed by size and by the modification time in whole seconds; the file
system gives no better in ABL, and the time is the local time of the file less the offset that
the session has today. It is not UTC: `FILE-MOD-TIME` is local time with the daylight-saving state
of the file's own date, and ABL gives no offset for a past date. So when the offset of the session
changes (a daylight-saving change, or a new time zone), each row misses and the worker's files are
read again once; the key stays correct. Two instants that a change of daylight saving time repeats
have one value (a same-size rewrite of an installed file in that hour passes as the old file; no
build writes there). V1 does not check
these trees again: the installation does not change while a build runs. A file that the worker
cannot read, or that changes while it is hashed, gives no key for the units that use that
directory, with the reason (`<path>: the worker cannot read it`), and so does a name that the
code page of the worker cannot give or a directory that cannot be listed.

**What `$DLC` and `$DLC/bin` on the PROPATH cost.** On OpenEdge 12.8.9 the compile PROPATH of a
worker holds the output directory, the workspace entries, `$DLC/tty` with its `.apl` and `.pl`
libraries, `$DLC/src`, `$DLC` and `$DLC/bin`. The tree of a unit then holds the whole
installation: the licence file, the `properties` files, logs and anything else that is written
at run time. So a tree key depends on the machine. Two machines never share it, so a remote
cache does not serve an encrypted unit (a local cache does). A file that a server of the
installation writes (a log, a property file) compiles every encrypted unit again at each build,
and one that changes while the build hashes it gives no key (`it changed while the build hashed
it`). The result is correct and the cache is little help. To get stable keys, declare what each
encrypted file reads ([declared reads](#declared-reads)): a declared key holds no `$DLC` file, or
start the worker with a PROPATH that has no `$DLC` and `$DLC/bin` entry.

The key also holds what a parsed closure's key holds: the PROPATH with its digests, the
environment (schema included), the compile options and the worker program, and the **class part**
of the PROPATH as for an observed closure: every class source below the entries and every class
unit, each judged by the rules of the key, except the sources that `[workspace.sources].exclude`
matches (their bytes stay in the tree). A class that only has an include oxabl cannot read,
or an unresolved include that stays below the root (what encrypted source causes), does not take
the key away: the tree holds its bytes and every file it could include. An unresolved include
by an absolute name, a name with `..` or a name that starts at `$` or `~` does, because the
file may be outside the root. Any other reason of a listed class does. An encrypted unit
compiles after every class unit of the build, as a unit with an observed closure does.

The root tree comes from a scan of its own, not from the store: the store tracks only the files
that an analysis read, and a row for every file of the root would grow it and mix with the
graph. `<state>/tree-hashes.bin` keeps the BLAKE3 of each file with its `stat`. A
file whose `stat` is the same, and was last changed 2 s or more before the hash was taken, keeps
its hash, so a no-change build reads no byte of a file and only `stat`s it. The file is a cache:
a damaged or missing one gives a new scan and never another key. It is read as untrusted input
(a checksum, bounds on every length).

A tree that holds the whole root has a cost. Any file below the root that is not skipped
compiles every encrypted unit again when it changes, and two machines whose roots differ by an
untracked file get different keys, so a remote cache does not serve them. For a root with much
noise, or for a unit that should not depend on its neighbours, declare what the encrypted file
reads ([declared reads](#declared-reads)).

**Fail closed.** The unit has no key, compiles at each build, and the plan says why, when:

| Rule | Condition | Reason text |
| --- | --- | --- |
| K12 | A PROPATH entry is an absolute path, or a directory outside `$DLC` and the root that the build does not hash. | `encrypted-propath: <why>`, `outside-workspace: <entry>` |
| K12 | A directory of the tree cannot be listed, a file cannot be read, a file name is not UTF-8, or the root or one `$DLC` directory holds more than 1,000,000 files. | `encrypted-propath: <why>` |
| K12 | A worker cannot list a `$DLC` directory (also a file name it cannot give), cannot read a file of it, or a file of it changes while the build hashes it. | `encrypted-propath: <why>` |
| K12 | A PROPATH entry is inside a directory that the walk skips (`.git`, `.hg`, `.svn`, `.oxabl`, or a state, store or output directory of the build), so the tree would not see its files. | `encrypted-propath: <entry> is inside <directory>, which the key does not read` |
| K12 | A PROPATH entry is a library directory with no digest. | `unhashable-library: $LIB:<name>` (K6) |
| K12 | A class that the compile could read has a reason that the tree does not cover. | `observed-class: <class>: <reason>` |

A relative PROPATH entry has no working directory to depend on: the build sets the PROPATH of
each worker, every entry is made from the root or from `$DLC`, and an `include_paths` entry that is
neither is a usage error. The startup PROPATH of a worker is not on the compile PROPATH, apart
from the directories under `$DLC` above (the build warns about the startup entries outside
`$DLC` that it leaves out). The working directory of a worker is the workspace root, and on
OpenEdge 12.8.9 it is **not** a read path: an include that only the working directory holds is
not found, and the compile fails with error 293. So no key needs to cover it. The opt-in
OpenEdge test `an_include_that_only_the_worker_directory_holds_is_in_the_key` asserts the
failed compile and its error number; it goes red on a compiler that finds the file.

**What this cannot see.** A file that no walk of the root and no `$DLC` directory reaches: an
include given by an absolute path outside the root, a name with `..` that climbs out of the
root, and a link that leaves the root. The key does not change when such a file does. The plan
cannot say so for a unit, because oxabl cannot read the encrypted text. The way to key such a
unit is to declare what it reads, below. Do this for every encrypted unit that includes a file
outside the root.

**Why this is sound.** A compile is a function of the unit, the files it opens and the
environment. An include name that the compiler searches opens a file below a PROPATH entry or
a path that the name gives. The tree holds every file below the root and below each `$DLC`
directory of the PROPATH; a library is in the key by its digest; so a name that resolves through
the PROPATH, also through `..` inside the root, reads a file that the key holds, and a name that
resolves to nothing fails the compile, which no cache stores. The V1 check scans the root tree
again after the compile, reading the bytes of every file the first time (the hashes of the cache
file are not trusted for it), and a file that was added, removed or changed while the unit
compiled stops the cache write. The V3 check accepts a file that the compiler opened only
when it is in a tree or in the closure.

### Declared reads

`[build].encrypted_reads` names, for an encrypted file, the files that it reads:

```toml
[build.encrypted_reads]
"src/pay/pay.p" = ["src/inc/rates.i", "src/inc/common.i"]
"src/ar/vendor.p" = []
```

The key is the key of a unit with the section `declared-reads`: the closure files, then the
declared files, each by path and BLAKE3, and no tree. A change to an undeclared file does
not compile the unit; a change to a declared one does. An empty list says that the file reads
nothing. A unit that reaches several encrypted files takes this key only when **every** one of
them is declared, with the union of the lists; otherwise it takes the tree. A declared file that
is itself encrypted needs a declaration of its own, down the chain (the key holds the union),
for it reads files that only its own list names; one that has none gives the tree.

The list names the files that the encrypted file reads, not the files below them. A declared
file that is not encrypted reads more files through its own `{name}` references, and oxabl reads
those: the key holds the include closure of each declared file, found on the unit PROPATH. An
encrypted file in that closure needs a declaration of its own, as a declared one does. The key
takes the tree when oxabl cannot say what a declared file reads: a reference with arguments
(`{x.i &A=1}`, `{1}`), a preprocessor name (`{&name}`, `&GLOBAL-DEFINE`, `DEFINED(`), a name that
is computed, a name that leaves the root, an include that no workspace directory of the PROPATH
holds (it may be under `$DLC`), or a `$DLC` or library entry before the directory that holds it.

The key also holds the class part of the PROPATH, as the tree does: a list cannot name the
classes that encrypted source binds, and each class source below the entries is in the key
(except those that `[workspace.sources].exclude` matches: the V3 check stops a cache write when
a compile reads one), and
so is each `.r` file below the workspace directories of the PROPATH that the build does not
write (r-code with no source). An entry inside a skipped directory gives no key, as for the tree.

A set under a declared key stays in the local cache. It is never given to a remote cache and
never fetched from one ([cache.md](cache.md)): the key leaves every undeclared file out, so a
wrong or out-of-date list, or an uncommitted edit of an undeclared file, on one machine would
put r-code in the cache that another machine takes as its own.

This trusts the configuration: oxabl cannot check what an encrypted file reads, and a wrong list
gives stale r-code. So it is never the default and an overlay cannot set it. The V3 check
stops a cache write when the compiler opens a file that is neither declared nor in the closure
of the unit (it names the file). The paths are root-relative, written with `/`, and below the
root. A declared file that is missing or cannot be read gives no key
(`encrypted-reads: <path> cannot be read: <why>`). The plan shows `"closure": "declared-reads"`
for these units and `"propath-tree"` for the others.

## Environment identity

The environment identity is a hash of what the AVM session brings to the compile. It comes
from the worker's handshake ([worker-protocol.md](worker-protocol.md#handshake)), at
each build. It never comes from configuration alone.

Material, in this order:

```text
section("openedge")    str(dlc_version) str(proversion)
section("platform")    str(opsys) str(window_system) str(batch_mode) str(process_architecture) str(binary_format)
section("session")     str(cpinternal) str(cpstream) str(cpcoll) str(cpcase)
                       str(date_format) str(year_offset)
                       str(numeric_decimal_point) str(numeric_separator)
section("parameters")  list(param, parameters)        param = str(name) str(value)
section("databases")   list(database, databases)      database = str(logical_name) str(dbtype)
                                                                 list(str, aliases)
```

The key holds no schema identity here: each key has [the schema section](#the-schema-section) of its unit. The **record identity** has the same sections with `hash(schema_identity)` after the aliases of each database. It names the stored environment record, `--plan` prints it as `environment.identity`, and so a change of the schema still gives a new record that the planner can compare field by field.

| Field | Source in the worker | Canonical form |
| --- | --- | --- |
| `dlc_version` | The first line of `$DLC/version` | Trailing white space removed. |
| `proversion` | `PROVERSION` | As reported. |
| `opsys`, `window_system` | `OPSYS`, `SESSION:WINDOW-SYSTEM` | As reported. |
| `batch_mode` | `SESSION:BATCH-MODE` | `yes` or `no`. |
| `process_architecture` | `PROCESS-ARCHITECTURE` | Decimal. |
| `binary_format` | The header of `$DLC/bin/_progres` | `elf64-x86-64` or empty. |
| `cpinternal` ... `cpcase` | `SESSION:CPINTERNAL`, `CPSTREAM`, `CPCOLL`, `CPCASE` | As reported. |
| `date_format`, `year_offset` | `SESSION:DATE-FORMAT`, `SESSION:YEAR-OFFSET` | As reported; offset in decimal. |
| `numeric_decimal_point`, `numeric_separator` | `SESSION:NUMERIC-DECIMAL-POINT`, `SESSION:NUMERIC-SEPARATOR` | As reported. |
| `parameters` | `SESSION:STARTUP-PARAMETERS` | See [Startup parameters](#startup-parameters). |
| `databases` | `NUM-DBS`, `LDBNAME(i)`, `DBTYPE(i)`, `NUM-ALIASES`, `ALIAS(j)` | In connection order. Logical names and aliases in ASCII lower case. Aliases of the database sorted by bytes. |
| `schema_identity` | The schema image of the database | See [Schema identity](#schema-identity). |

### The startup program

With `[build.workers].startup` set, the identity has one more section, `startup`, which holds
the configured path and the SHA-256 of the bytes the worker ran (the worker hashes the bytes
it read and runs a private copy of them, so the digest names what ran). The section exists only for such a project, so no other
identity moves. The plan then folds the files that the program includes into the identity: it
finds the program in the refreshed graph and takes its closure, each file by its BLAKE3 hash
and the program itself too (`crates/oxabl_build/src/key/startup.rs`). The identity of the key
is `derive(environment identity, startup reads)`, and the record identity folds the same reads. So a change of the program, of an include
of it, of its path or of the aliases it makes changes the key of every unit. The aliases that
the program makes are in the `databases` section as for an alias of the `.pf`; they are read
after the program ran. The stored environment record lists `startup: <path>` and one
`startup reads: <file>` for each file.

The environment is unknown (K6, with the reason `startup-untracked: <path>`,
`unreadable-startup-read: <file>` or `startup-changed: <path>`) when the program is not a
source file below the root that the refresh tracks (a `.r` file is the exception: it includes
nothing; a program that the worker finds only on its PROPATH is untracked), when a file it
includes cannot be read, when the analysis of the program holds a `RUN` of a program file or is
not complete (the program that it runs is not in the key, and its `.r` may run), or when the
SHA-256 of the file on the host is not the digest the worker reported (the file changed after
the worker read it). No unit gets a key then. The worker runs the program on the PROPATH that
the plan resolves its includes with, so the includes that the plan hashes are the includes that
the program reads; an include that resolves in the OpenEdge installation is not hashed.

### Startup parameters

The worker reports `SESSION:STARTUP-PARAMETERS`, a comma-separated list. The AVM expands
each `.pf` file into it: `-pf /work/build.pf,-inp 77777,-tok 4321,(end .pf),-Mm 8192` for a
`.pf` that holds `-inp` and `-tok` (measured on OpenEdge 12.8). Oxabl parses it:

1. Split on `,`.
2. Remove each item that is exactly `(end .pf)`, and each item whose name is `-pf`. The
   parameters that a `.pf` held stay, so a parameter has one canonical form whether it came
   from a `.pf` or from the command line.
3. An item that does not start with `-` continues the value of the item before it (the comma
   is kept). This handles a value that holds a comma.
4. Split each item at the first space into a name and a value. An item with no space has
   the value `""`.
5. Remove every parameter whose name is in the drop list.
6. **File values.** For each remaining value that is not `""`, oxabl asks the worker to hash
   the path that the value names (relative to the worker root when relative). When the
   worker reports a file, the value becomes `sha256:<hex>` of its bytes, so
   `-compileroptionsfile`, `-ininame` and any other file-valued parameter count by content,
   not by path. When it reports a directory (`-assemblies`), the environment is unknown for
   every unit (K6, `unhashable-parameter: -assemblies`). When nothing exists at the path, the
   value stays as written. This rule needs no list of file-valued parameters, so a parameter
   that oxabl does not know is still keyed by content.
7. For a name that occurs more than once, keep the last one (the AVM uses the last one).
8. Sort by name, by bytes. Names and values keep their case.

The **drop list** holds only parameters that name a connection, a file of this process, a
log or a secret, and `-trig`:

```text
-p -param -pf -b -q -T -trig -db -ld -H -S -N -U -P -1 -ct -dt
-clientlog -logginglevel -logentrytypes -logthreshold -numlogfiles
-basekey -keyvalue
```

`-trig` names the directory of the schema trigger procedures, which only a running program
reads. Measured on OpenEdge 12.8.9 (`the_trigger_directory_changes_no_rcode_and_no_key`):
a unit that creates and deletes rows of a table with triggers, and a trigger procedure,
give equivalent r-code with the trigger directory, with a directory of broken triggers and
with no `-trig`. Kept, it would make every unit unkeyable, because its value is a
directory.

Every other parameter stays, with its value. Some of them do not change r-code (`-mmax`,
`-s`, `-inp`). Keeping them costs cache misses when two machines start the AVM differently.
It never gives a wrong hit. A parameter moves to the drop list only with an OpenEdge-suite
test that shows it does not change the r-code.

Dropped parameters are never stored, printed or sent. `-U`, `-P` and `-keyvalue` can hold
secrets.

### Schema identity

The worker builds a **schema image** of each connected database and hashes it on the worker
side ([worker-protocol.md](worker-protocol.md#schema-image)). The image is a list of
**entries**:

| Entry kind | Name | Records in the entry, in this order |
| --- | --- | --- |
| `db` | `""` | the one `_Db` record of the database |
| `system` | `""` | one `system-table` record for each table that is not a user table (`_File._Tbl-Type <> "T"`: virtual system tables, the metaschema, the SQL catalog), by `_File-Name`, then `_Owner` |
| `table` | the table name | the `_File` record of the table; its `_Field` records by field name; its `_Index` records by index name, each followed by its `_Index-Field` records by `_Index-Seq`; its `_File-Trig` records by `_Event`; its `_Field-Trig` records by `_Field-Recid`, then `_Event` |
| `sequence` | the sequence name | the `_Sequence` record |

There is one `db` entry, one `system` entry, one `table` entry per user table
(`_File._Tbl-Type = "T"`), and one `sequence` entry per sequence.

**System tables.** R-code records the name and CRC of every table it reads, a virtual system
table or a metaschema table too (`RCODE-INFO:TABLE-CRC-LIST`). Their definitions differ
between databases: on OpenEdge 12.8.9, a database created new has 56 virtual system tables
and `_Connect` with CRC 28084, while databases that an older release created have 55 and
CRC 29759, and a unit that reads `_Connect` compiles to r-code with the CRC of the database
it compiled against. An edit of a metaschema table (`_User`) changes its CRC,
and r-code of the old CRC then fails with error 1896. So the `system` entry holds, for each
of these tables, a `system-table` record with two fields after the type: the table name and
`_crc=<_CRC>` (`_crc=?` for the SQL catalog tables, which have no CRC). Two databases with
the same user tables but other system tables have two identities.

**Canonical entry text.** Each record is one line: its fields, each percent-encoded as in
the protocol framing ([worker-protocol.md](worker-protocol.md#framing)), joined by `TAB`,
ended by `LF`. The fields of a record are:

1. the record type (`db`, `system-table`, `table`, `field`, `index`, `index-field`,
   `table-trigger`, `field-trigger`, `sequence`);
2. its name fields: none for `db`; the table name and `_crc=<_CRC>` for `system-table`
   (it has no other fields); the table name for `table`; table and field for
   `field`; table and index for `index`; table, index, `_Index-Seq` and field name for
   `index-field`; table and event for `table-trigger`; table, field and event for
   `field-trigger`; the name for `sequence`;
3. one `name=value` pair for each field of the metaschema buffer, in buffer order
   (`BUFFER-FIELD(i)` for `i` from 1 to `NUM-FIELDS`), with the field name in ASCII lower
   case, except the excluded fields below. Each pair is one field of the line, encoded as
   a whole.

A value is `STRING(value)`; `HEX-ENCODE(value)` for a `RAW` field; `?` for the unknown value
**of every data type** (character, integer, date, logical and the others). An array field
is **one** pair `name[]=v1%00v2%00...`: each element is percent-encoded and the elements are
joined with `%00`, which cannot occur inside an encoded value. A `RECID` or `ROWID` field is
written as the row it points at: `table/<table>`, `field/<table>/<field>`,
`index/<table>/<index>` or `db` (for example `_prime-index=index/customer/custnum`). A
pointer to a row that is not in the image keeps its raw value; that is sound, because a
different value can only cause a miss.

**Excluded fields:**

- fields of data type `BLOB` or `CLOB`;
- `_last-change`, `_last-modified` and `_mod-sequence`: time stamps and counters that
  differ between two databases loaded from one `.df` (measured on OpenEdge 12.8);
- `_ianum` and every field with `area` in its name (storage areas).

The canonical text is ASCII, because the encoding replaces every other byte, so its bytes do
not depend on the worker's code page. The worker hashes it with
`MESSAGE-DIGEST("SHA-256", ...)` over a `LONGCHAR` and reports, per entry, the kind, the
name, the number of records and the lower-case hex SHA-256.

**Identity.** Oxabl encodes each entry and sorts the encoded entries by bytes:

```text
encode(entry)   = str(kind) str(name) u64(records) str(sha256 hex)
schema_identity = derive_key("oxabl 2026-11 schema image v3",
                             u64(number of entries) || encoded entries in sorted order)
```

The identity does not depend on the order in which entries arrive, nor on how the imaging is
split between workers ([worker-protocol.md](worker-protocol.md#schema-image)).

Version 3 of the context string added the `system` entry. It changed every schema identity,
and so every compile key, once: no key made before it is reused.

The image covers the CRC of each table and also what the CRC does not cover and the
compiler puts into r-code: labels, formats, initial values, validation expressions, help,
view-as phrases and compile-time security (`_Can-*`). The OpenEdge suite proves on scratch
databases that two databases loaded from one `.df` give one identity, and that each of these
`.df` edits changes it: field label, field format, add index, change primary index,
validation expression and message, field help, add field, add table, add sequence, drop
index, drop field.

**A build images a database unless the raw digest shows that its records did not change**
since the image that the last build stored ([The raw digest](#the-raw-digest)). The
fingerprint is never trusted to skip imaging; see [Database fingerprints](#database-fingerprints).
`oxabl build --probe` always images.

Rejected: the table CRCs alone (they do not cover labels, formats and validation); the
`.df` files of `[workspace.schema]` (they can differ from the database that the AVM
compiles against, and nothing would tell); sending every record to oxabl and hashing there
(version 1 of this spec: 6.6 million lines and 296 MB for one real database, 10 minutes per
probe, against about 50 s with hashing on the worker, and 6 s with the work split across 8
workers).

### Database fingerprints

The worker also reports a **fingerprint** per database: `_Db._Db-guid` and
`_DbStatus._DbStatus-CacheStamp` (`?` when unavailable). It is part of the environment
agreement: every worker must report the same fingerprints, which catches two workers that
reach different databases. It is **never** used to skip imaging, because it does not see
every change that changes r-code. Measured on scratch databases, one `.df` edit per probe
(OpenEdge 12.8.9; reproduced by `schema_edit_table` in the slice 10 suite). The stamp does
**not** move for a primary-index change, an added sequence or a dropped field, all of which
change r-code:

| Edit | Schema identity changed | Cache stamp changed |
| --- | --- | --- |
| field label | yes | yes |
| field format | yes | yes |
| add index | yes | yes |
| change primary index | yes | **no** |
| validation expression and message | yes | yes |
| field help | yes | yes |
| add field | yes | yes |
| add table | yes | yes |
| add sequence | yes | **no** |
| drop index | yes | yes |
| drop field | yes | **no** |

The stamp also has one-second resolution, and the GUID stayed the same for databases
created from one empty database, so neither identifies a database or its schema. Measured
on more edits, the stamp missed 37 of 94 dictionary edits, an SQL `ALTER SEQUENCE` and
`proutil convchar`. The change test that skips imaging is the raw digest.

### The raw digest

The **raw digest** of a database is a hash of every record of the eight metaschema tables
that the image reads (`_File`, `_Field`, `_Index`, `_Index-Field`, `_File-Trig`,
`_Field-Trig`, `_Sequence`, `_Db`), all rows and not only the user tables, as the database
stores them. The worker reads each record with `RAW-TRANSFER` into a `RAW` field and hashes
it with SHA-256 ([worker-protocol.md](worker-protocol.md#raw-digest)). The image is a
function of these records, so equal records give an equal image: an equal raw digest proves
that the stored image still holds. No edit table must stay complete, no stamp and no clock
take part, and the test covers SQL DDL, `proutil`, a restore and a copy the same way.

**What is hashed.** For each record, in this order: the table kind (1 byte, 1 to 8 as in
the list above), the record id (8 bytes), the length of the record (4 bytes) and the record
bytes, big-endian. The worker puts these into a 1 MB buffer; the SHA-256 of a full buffer
starts the next one. The lengths are `LENGTH(x, "RAW")`: `LENGTH(x)` counts characters in a
`-cpinternal UTF-8` session, which cuts records and makes the digest depend on the code page.

**The trigger tables.** On OpenEdge 12.8.9, a `-RO` session that does a `RAW-TRANSFER` from a `_File-Trig` or `_Field-Trig` record ends with `Read only databases cannot be modified. (1500)`, so the worker was lost in every pass over a schema with a trigger. The other six tables have no such limit. For the two trigger tables the worker copies each record into a temp-table with `BUFFER-COPY` and transfers that record. It does so on every connection, so a `-RO` and a writable connection give one digest.

**Pieces.** The rows of `_File`, `_Sequence` and `_Db` are the piece `head`. The other rows
go into 16 pieces by the record id of the `_File` row (for `_Index-Field`, the `_Index` row)
they belong to; the bounds are record ids of `_File` rows, so a piece does not depend on
the number of workers. A row that names no record is in piece 0. Oxabl checks that it has
`head` and all 16 pieces once, that `head` comes from share 0, that the bounds join with
open ends, and that every worker saw the same number of `_File` rows and the same physical
name. The digest is the SHA-256 of the 17 piece digests, `head` first. At most 8 workers
make one pass; more give nothing (measured).

**What is stored.** After it images a database, the build makes a second raw pass. When the
two passes agree, it keeps the image in `<state>/schema-images.json` with the raw digest and
this binding: the logical name, the physical name, `_Db._Db-guid`, the hash of the worker
program, the context string of the schema identity, the form of the digest (piece count and
framing version) and the first line of `$DLC/version`. A stored image whose binding differs
in any field is void. A change between the two passes stores nothing, so the next build
images again. The file holds the entries of each image, and oxabl hashes them again on load:
an entry that does not give the stored identity voids the image. It also holds the [names](worker-protocol.md#schema-image) of each table with their digest, which the identity does not hold: names that do not give the stored digest void the image too.

**At the start.** A raw pass over every database. A database whose digest and binding equal
the stored ones takes the stored image and identity. Every other database is imaged: no
stored image, another digest or binding, a missing or extra piece, bounds that do not join,
a worker error or a lost worker. An error is never "unchanged". A worker that fails the pass
is out of step; oxabl starts another in its place.

**In V2.** When every database has a stored digest, each schema check of the build is a raw
pass, not an imaging ([cache.md](cache.md#verification)). A changed digest means a changed
schema: the held sets and every later set of the build are not written, as for a changed
identity. The build does not image again; the next build does, because its raw pass differs.

**The digest is never a key.** It holds record ids, so it names "this database since the
last imaging", not a schema. A dump and load into a new database gives another digest (and
another identity).

**Measured on OpenEdge 12.8.9** (5 databases, 59,947 metaschema rows, client-server,
`-cpinternal UTF-8`): no edit of 367 on scratch databases changed the identity and left the
digest equal. The edits were every `.df` edit of the dictionary, a direct ABL assignment to
every field of the 8 tables, `proutil` (`idxactivate`, `idxbuild`, `convchar`, `updatevst`),
`dbtool` and SQL DDL. Some edits change the digest and not the identity (`proutil updatevst`,
SQL `PRO_CASE_SENSITIVE`, some `_Db` fields); each costs one imaging. A worker that stays
connected sees the committed changes of other sessions at once. One pass took 152 ms with
8 workers and 372 ms with 1, against 3.6 s for the imaging.

## Compile options

`[build.compile]` lowers to exactly these pairs, all present, sorted by name:

| Name | Value |
| --- | --- |
| `attr-space` | `true` or `false` |
| `generate-md5` | `true` or `false` |
| `languages` | The configured languages joined with `:`, in configured order; `""` when none. |
| `min-size` | `true` or `false` |
| `options` | The `OPTIONS` entries in ASCII lower case, sorted, without duplicates, joined with `,`; `""` when none. |
| `stream-io` | `true` or `false` |
| `v6frame` | `true` or `false` |

Material: `list(pair, pairs)` with `pair = str(name) str(value)`.

## Outputs

The requested output kinds, sorted by bytes. `rcode` is always present. The others are
`debug-list`, `listing`, and one of `xref` or `xref-xml`.

The private text `XREF` that verification uses ([cache.md](cache.md#verification)) is not a
requested output and is not in the key. The OpenEdge suite proves that XREF does not change
the r-code (`xref_does_not_change_rcode`). If that test fails, verification compiles into
a separate private compile instead.

## Worker program

The worker program has five parts ([worker-protocol.md](worker-protocol.md#five-parts)). Only
the **compile part** decides how a unit compiles, so the worker section is
`hash(BLAKE3(bytes of the compile part))`. A change to the compile part changes every key.
A change to the driver part (the protocol, the schema image, the messages), to the view part
(the compile of a view, which is never cached), to the startup part (it only runs the
project's startup program, which the environment identity holds) or to the schema part (it
dumps and loads `.df` files and runs in no compile) changes none.

**The digest changed once.** Up to release 5.3.2 the section held the BLAKE3 hash of the whole worker program, and the split of the program kept that value for the unchanged compile text, so no key moved. The load of the built-in generic types ([R-code that depends on earlier compiles](#r-code-that-depends-on-earlier-compiles)) is the first change of the compile part since. The alias for the old digest is gone, the section holds the digest of the compile part, and every key moves once.

**The guards.** The golden digest of the compile part and the lint of the driver part (`crates/oxabl_build/tests/worker_program.rs`) are described in [worker-protocol.md](worker-protocol.md#five-parts). The golden vectors (`crates/oxabl/tests/build_tests/build_key_vectors.rs`) hold the digest of the compile part as a literal, so a worker program that moves a key fails them.

The stored schema images stay bound to the hash of the whole program, because the driver part
makes them: a new driver images the schema once again, and no unit rebuilds for it.

## The class entry

A closure entry of a class source holds the algorithm `signature` and, as its hash, `derive_key("oxabl 2026-12 class signature v1", signature)` of its [signature](#the-signature-extractor) when all of these hold. Otherwise it holds `blake3` and the bytes, as every other file does.

- `[build].class_key` is `signature`, the default.
- The environment is [proven](#a-proven-environment).
- The file is not the unit. A unit is never in its own closure.
- Each edge of the unit and of its closure that reaches the file is a class edge. A `.cls` that a file includes is text.
- The class has a signature.
- The closure comes from the analysis. An [observed closure](#the-observed-closure), a PROPATH tree and declared reads hold the bytes of each file.

Include files hold their bytes, also the include files of a class. The order of the compiles does not change: a user compiles after its classes.

An edit of a method body, of a comment or of the layout of a class then compiles the class and none of its users. An edit of a declaration, also a private one, compiles the users too. `--plan --probe --all` says `same class signature: <class>` for a user that stays unchanged although its class changed (`same_signature` in the JSON).

A body edit can make the class fail to compile. The build fails and the users do not compile again, although a clean build can report errors for them too. The r-code of a user stays the one of each version of the class with that signature, so it holds again when the class compiles.

[Verification V1](#verification-and-the-cache) compares the bytes of the files a worker read, also of a class that the key holds by its signature.

### A proven environment

A key holds a signature only where the [mutation campaign](#the-mutation-campaign) showed that it is enough. Everywhere else it holds the bytes, and `--plan` says so (`class_key_reason` in the JSON). `--print-config` lists the proven environments as `class_key.proven_environments`.

| `PROVERSION` | `OPSYS` | `binary_format` | Proven |
| --- | --- | --- | --- |
| 12.8 and 12.8.x | `UNIX` | `elf64-x86-64` | OpenEdge 12.8.9 on Linux x86-64 |

To add a row, run the campaign on that environment with 1,000 edits that keep the signature (`OXABL_SIGNATURE_EDITS=1000`). With no counterexample, add the row here and to `PROVEN` in `crates/oxabl_build/src/key/class_key.rs`.

`[build].class_key = "source"` holds the bytes everywhere.

## The key

```text
material =
    section("unit")         str(unit_path) str(compile_name) hash(content(unit))
                            (section("unit-own-directory") for a
                             [an entry class compiled from its own directory](#a-class-that-buildentry_classes-lists))
    section("closure")      list(entry, closure sorted by path bytes)
                            entry = str(path) str(algorithm) hash(content(path))
                            (str("signature") and the digest of the signature for
                             [a class that the unit only uses](#the-class-entry))
                            (section("observed-closure") for the observed closure,
                             section("propath-tree") and section("declared-reads") for
                             [encrypted source](#encrypted-source-the-propath-tree))
    section("propath")      list(propath_entry, unit PROPATH in search order)
                            propath_entry = str(entry) str(digest)
    section("environment")  hash(environment_identity)
    section("options")      list(pair, compile options)
    section("outputs")      list(str, output kinds)
                            (section("schema") or section("schema-whole"):
                             [the schema section](#the-schema-section))
    section("worker")       hash(content(compile part of the worker program))

compile_key = derive_key("oxabl 2026-12 compile key v3", material)
```

`unit_path` and each closure path are canonical paths. The unit path is in the key, because
the r-code names its source. For a unit keyed by [the observed closure](#the-observed-closure),
the closure is the observed one and the section is named `observed-closure`. The three kinds
of section never give equal keys. The unit section has two names for the same reason: an entry class
that compiles from its own directory has the same compile name and PROPATH as a class that
compiles by its path, but it has another output name, which the key does not hold.

### What the key leaves out, and why

| Left out | Why |
| --- | --- |
| The workspace root and the worker root | Workers compile with relative paths; `portable_rcode` proves the r-code does not depend on them. |
| The output directory location | Only the token `$OUT` is in the PROPATH. |
| The host, the user, the time | Not compile inputs. |
| The oxabl version | It changes keys only through the worker program, the spec version and the closure it finds. |
| File stats | Content decides. |
| `[workspace.sources].encoding` | The AVM decodes source with `-cpstream`, which the environment holds. |
| Branch and commit | Content addressing shares entries between branches. |

### Component digests

`results.components` keeps, for the planner's reasons only, the BLAKE3 hash of the encoded
bytes of each section above (eight hashes, in section order). For the environment section it
keeps the record identity, which also keys the `environments` table of the store, so
the planner can name the fields that changed. Component digests are not part of the key
specification.

## The fail-closed rule

A unit is **unkeyable** when any of these is true. An unkeyable unit has no key. It is never
fetched from a cache and never written to a cache. It compiles on every build, and the plan
gives each reason. The one exception is a unit that has no key only because oxabl cannot
read its closure: [the observed closure](#the-observed-closure) can key it, and
[the PROPATH tree](#encrypted-source-the-propath-tree) keys a unit that reaches encrypted
source.

| Rule | Condition | Reason text |
| --- | --- | --- |
| K1 | The unit, or a class source in its closure, has a degraded edge set. For `unmodelled-statement`, the reason also lists the `file:line:column` of each place the analysis could not attribute, at most eight, sorted by file, line and column. | `degraded: <path>: <reason>` (`degraded: <path>: unmodelled-statement (<file>:<line>:<column>, ...)`) |
| K2 | The unit, or a class source in its closure, has an unresolved include (any kind, any reason), except a conditional include with a plain name in a branch that is decided for the key ([The closure](#the-closure)). | `unresolved-include: <name> in <path>` |
| K3 | ... has an unresolved class, unless its reason is *absent from workspace* or *external*, its name starts with a prefix of `[build.external_packages]` (compared ignoring ASCII case), and one of the library entries listed for that prefix is on the unit PROPATH (so the library's bytes are in the key). | `unresolved-class: <name> in <path>` |
| K4 | ... has a reference with a computed name in an include or class position (`{{&x}.i}`, a conditional include with `{&...}` in its name, also in a branch that is decided). A class unit whose `CLASS` name is not written out is also K4 (`computed-name: class statement in <path>`, `conditional-name: class statement in <path>`), unless exactly one directory can be its package root, and, with `root_relative_include_paths` non-empty, that directory is the unit's own directory (the analysis searches from there). | `computed-name: <name> in <path>` |
| K5 | A file in the closure, or the unit, is absent, cannot be read, or has no canonical path. | `outside-workspace: <path>`, `unreadable: <path>` |
| K6 | The environment was not established in this build (no probe, a failed probe, or a schema imaging failure for any database), or the startup program is not a source file below the root, runs a program file, or changed after the worker read it, or a file it includes cannot be read ([The startup program](#the-startup-program)). | `environment-unknown`, `startup-untracked: <path>`, `startup-changed: <path>`, `unreadable-startup-read: <path>` |
| K7 | The unit is skipped (`not-on-propath`, `shadowed-by`, `output-collision`, `package-mismatch`, `package-root-not-on-propath`). A class that `[build].entry_classes` lists is not skipped for `package-root-not-on-propath`: it compiles from its own directory. | the skip reason |
| K8 | The unit's closure holds a class name that K3 accepted as external, and a class unit or class edge target in the whole graph has that name ([Class conflicts](#class-conflicts)). | `class-conflict: <name>` |
| K9 | The build has more than one shared PROPATH id, the unit is a class unit or its closure reaches a class source, and a named edge it reaches is not uniform ([Per-unit PROPATH classes](#per-unit-propath-classes)). | `per-unit-propath-classes: <name> (<files>)`, `per-unit-propath-classes: {<include>} in <class> (<files>)` |
| K10 | `root_relative_include_paths` is non-empty, and the unit's closure holds a class source that does not compile as a unit on the unit's PROPATH id, with an include or class name that the unit PROPATH resolves to another file than the analysis did ([The closure](#the-closure)). Also, for a class that compiles from its own directory, with or without `root_relative_include_paths`: the class itself and each class source of its closure that its compile reads from source ([A class that `[build].entry_classes` lists](#a-class-that-buildentry_classes-lists)). | `class-propath: <name> in <class> finds <file>, analysed <file>` |
| K11 | The unit's compile binds class r-code that oxabl does not hash: a class in its closure that is not a class unit compiling into `$OUT` in this build, and whose first PROPATH hit (the first entry that holds `<pkg>/<Name>.r` or `<pkg>/<Name>.cls`, exact in case, the r-code first) on the unit's PROPATH is r-code ([Class r-code](#class-r-code)). With any number of PROPATH ids. | `class-rcode: <file>` |

**A name a superclass declares is not a class.** A class that `INHERITS` a workspace
class reads the data members of that class as names in its own scope: variables, buffers,
temp-tables, datasets, data-sources and events, as well as methods and properties. This
holds through any depth of `INHERITS`. `PROTECTED` and `PUBLIC` members are inherited. A
`PRIVATE` member is not, and a data member written without an access modifier is `PRIVATE`.
So `req_:ToString()`, with `req_` a `PROTECTED` variable of the superclass, is no class
reference and gives no K3 reason. A name that no class in the chain declares, and that is
not a class either, keeps its K3 reason. A superclass that oxabl cannot read keeps its own
K3 reason, so the unit has no key.

**An inherited buffer reads its table.** A buffer that a workspace superclass declares `FOR`
a database table reads that table in the subclass. A field of the buffer resolves against
the schema, and the subclass has a schema-table dependency edge on the table. A temp-table
of the same name in the chain hides the schema table, also a `PRIVATE` one, as it does in
the superclass. The key needs no table of its own: [the schema section](#the-schema-section)
reads the sources of the superclass, or its signature, with the unit.

The effects analysis follows the same rule. `FIND`, `CREATE`, `FOR EACH` and the other
record statements of a subclass name the inherited buffer or temp-table, so their database
effects belong to its table ([B9](../strict-analysis-open-questions.md)). A member that the
subclass cannot reach gives no table: the effect is Unknown. So does every table name in a
class whose chain has a superclass that oxabl cannot read: that class may define a temp-table
of the name. A buffer is bound in the class that declares it: a temp-table of a class below
that class does not hide the table.

**An include is judged in its includer's context.** K1 to K4 read the analyses of the
unit and of the class sources in its closure only. A closure file reached only through
include edges contributes nothing of its own standalone analysis, even when it is also a
unit (a `.v` file is a root and is often included): a `.v` that degrades on its own because
it uses `{&table}` does not make its includer unkeyable, because the includer's analysis
expands it with the includer's definitions, and anything degraded there is a K1 of the
includer. K5 and K6 still check every closure file. A file that is both an include target and
a class source is always judged by its own analysis too (fail-closed).

**A class name that is not written out.** The compiler checks the `CLASS` name against
the compile name (the name given to `COMPILE`, without its extension, `/` as `.`) and
refuses a unit with error 12629 otherwise. This holds when the name is `{&n}`, is set in
an `&IF`, or comes from an include. Oxabl chooses the compile name, so for such a unit it
derives the class name from it. A unit whose real name differs fails to compile, and a
failed unit is never cached: the derivation cannot give a wrong cache hit. The package
root is the one directory that is the unit's directory or an ancestor of it and is on the
unit PROPATH built for it. With two or more such directories (`root_relative_include_paths`,
or two `include_paths` entries that hold the file), or when a name part has a `.`, no one
name is known and K4 stays. The derived name also serves the class-conflict check (K8).

`[build.external_packages]` maps a class name prefix to the library entries that supply
it. The default maps `OpenEdge.` and `Progress.` to `$DLC`, which means any `.pl` library
under `$DLC` on the unit PROPATH whose digest is `sha256:`; a `dir` entry such as `$DLC/tty`
does not count. A prefix is accepted only through an entry with a `sha256:` digest, so the
library's bytes are in the key. A prefix whose libraries are not on the unit PROPATH, or
have no `sha256:` digest, leaves the unit unkeyable: no prefix is trusted by name alone. A workspace that ships its own classes under such a prefix has them as files,
and then they are edges, not unresolved names.

Two more rules govern cache **writes** only. They do not remove the key:

- **Taint.** A unit whose closure holds a unit that failed in this build is not written to a
  cache, and is recorded locally without a key, so the next build compiles it again. A failed
  class unit leaves no r-code in `$OUT`, so its users bound what their PROPATH found after
  it ([Class units and the order of the compiles](#class-units-and-the-order-of-the-compiles)).
- **Verification.** A unit is written to a cache only after it passes verification
  ([cache.md](cache.md#verification)).

A degraded unit compiling on every build is a cost the plan shows. The fix is in the
workspace configuration (include paths, the DLC sources, the preprocessor values) or in
oxabl's analysis. A degraded unit is never made incremental by a guess.

## Worked example

These inputs are illustrative. They are not real OpenEdge output.

Schema image of database `ledger`, four entries. Entry texts (`\t` is `TAB`, `\n` is `LF`):

```text
db         ""          1 record    db\t_db-coll-name=ICU-UCA\t_db-type=PROGRESS\t_db-xl-name=UTF-8\n
system     ""          1 record    system-table\t_Connect\t_crc=28084\n
table      customer    5 records   table\tcustomer\t_can-read=*\t_crc=12345\t_dump-name=customer\t_prime-index=index/customer/custnum\n
                                   field\tcustomer\tcustnum\t_data-type=integer\t_decimals=?\t_format=>>>>9\t_label=Cust Num\t_view-as=?\n
                                   field\tcustomer\tname\t_data-type=character\t_decimals=?\t_format=x(30)\t_label=Name\t_view-as=?\n
                                   index\tcustomer\tcustnum\t_active=yes\t_unique=yes\n
                                   index-field\tcustomer\tcustnum\t1\tcustnum\t_ascending=yes\n
sequence   next-cust   1 record    sequence\tnext-cust\t_cycle-ok=no\t_seq-incr=1\t_seq-init=1\n
```

| Entry | SHA-256 of the entry text |
| --- | --- |
| `db` | `481e13c6d939c677a3c1490550c757a7c14e2f239df9870a19d3ac2251ff3678` |
| `system` | `a476ad6419566e97a5b710f1f2e90d5ac5a866210007f9c16b83949584b3915d` |
| `table customer` | `38c22afa820d544f4ffa4550cf322aee17d2e7a7539f96bf253d494f20216aaa` |
| `sequence next-cust` | `563c917df85ba47de60ec29c499935236d5d2cc3e440c4fc9f6e348357302295` |

Environment:

```text
openedge     "OpenEdge Release 12.8.9", "12.8"
platform     "UNIX", "TTY", "yes", "64", "elf64-x86-64"
session      "UTF-8", "UTF-8", "ICU-UCA", "BASIC", "mdy", "1950", ".", ","
parameters   [("-cpinternal","UTF-8"), ("-cpstream","UTF-8"), ("-d","mdy"), ("-inp","32000")]
databases    [("ledger", "PROGRESS", ["dictdb"])]
```

Unit `src/ar/post.p`, compile name `ar/post.p`, bytes
`{inc/ledger.i}\n{adecomm/x.i}\nMESSAGE "post".\n`.

Closure, sorted by path bytes:

| Path | Algorithm | Bytes | Hash |
| --- | --- | --- | --- |
| `$DLC/src/adecomm/x.i` | `sha256` (worker) | `DEFINE VARIABLE y AS CHARACTER NO-UNDO.\n` | `63789d696f620f34d75a81ee06dbac5cc9f6be2bccee4052f067e021ffa1acdd` |
| `src/inc/ledger.i` | `blake3` | `DEFINE VARIABLE x AS INTEGER NO-UNDO.\n` | `0b547367c7b6f2702a1cedf8d6e7a6c4a646ba1e89229a91052712e69427b058` |

Unit PROPATH: `$OUT` (`dir`), `src` (`dir`), `$DLC/src` (`dir`),
`$DLC/tty/netlib/OpenEdge.Net.pl` (`sha256:` of the bytes `library bytes`, which is
`8c45ce4e5a5cb0c03670ca09e153a24b1c7b7f94141c4da68f31ce8e91bc1bf8`). Default compile
options. Outputs: `rcode`. Worker program bytes: `/* oxabl worker */\n`. The workspace has no
`.df` file, so the key holds the whole schema:

```text
section("schema-whole")  [("ledger", <schema identity>)]
```

| Value | Hex |
| --- | --- |
| schema identity | `2bfdee56efffdb1bf4d2a592a2e875372e1c2f2373993480cc16030af2c0d05c` |
| environment identity (in the key) | `7f5b8fcfbcb107761d33d0d6111a0934984915528a920070e4dc63287cde79d1` |
| record identity (`--plan`) | `2cbe941d1d6f3ec05f1d1a4e712d7b3b09af39935df59e08f0827118e7c9b383` |
| content of the unit | `46fc37de67aabc0750c364e9958c080394046a163ac10ffa9f2f482e811d3b9a` |
| content of the worker program | `c90f59b20862aa76cdd3a16915d2662583c01e49f381d7db0810e5d9bc397fb8` |
| key material length | 891 bytes |
| compile key | `641a29bd180324e45e8a44b83407677d97ab16670dfaba8bcd2655196d6afadb` |

Slice 5 adds `crates/oxabl_build/tests/key_vectors.json` with this example and one vector
per rule of the encoding (an empty closure, two databases, a parameter that appears twice,
a value with a comma, a class held by its signature). The test drives `oxabl build --plan --json` with the fake AVM and
compares every key.

## R-code that depends on earlier compiles

One source can give two different r-code files. Which one depends on the built-in generic types that the compiler process already holds. The worker loads these types before its first compile, so that a unit has one form, except in [one case](#what-is-left-of-two-forms). Measured on OpenEdge 12.8.9, Linux x86-64.

**The bytes.** The action code segment has a table of the types that the unit refers to: 40 bytes for each type (the offset of its name in the text segment, 32 bytes, 4 bytes of flags). A unit that names `Progress.Collections.IList<Progress.Lang.Object>` and is compiled by a process that has not met it also lists the super-interfaces `ICollection<Progress.Lang.Object>` and `IIterable<Progress.Lang.Object>`, with their generic definitions. A later compile of the same process does not list them. `List<Progress.Lang.Object>` and `IMap<Progress.Lang.Object, Progress.Lang.Object>` (with `KeyValuePair`) do the same. What follows from the table differs too: the names in the text segment, the type index that the e-code and the debug segment hold where it moves, the sizes and offsets in the header, the segment table and the initial value segment, and the 32-byte signature of the file in that segment.

**When.** A process has met a type when anything it compiled used it: the unit itself, an include, a class, also a compile that failed. Another instance of the same generic type counts: after a unit with `IList<Progress.Json.ObjectModel.JsonObject>`, a unit with `IList<Progress.Lang.Object>` has the short form. A process that met some of the types gives a form between the two, as after a unit with `IIterable<Progress.Lang.Object>`. A program that uses a class with a property of such a type, and does not use the property, does not load the type. A unit that names only `IIterable<Progress.Lang.Object>`, only `IList<Progress.Json.ObjectModel.JsonObject>`, only built-in types that are not generic or only the classes of a workspace had one form.

**What a program sees.** `RCODE-INFO:SIGNATURE-VALUE` and the size of the file differ. `CRC-VALUE` is equal. `MD5-VALUE` is `?` for every r-code of OpenEdge 12, and `GENERATE-MD5` changes nothing. No difference showed in behaviour: output, the reflection of the types, `TYPE-OF`, `CAST`, an error text, the line in a call stack, `DYNAMIC-NEW`, `DYNAMIC-INVOKE` and a `RUN` with a parameter of a super-interface. This includes the shorter r-code in a new session that never loaded the types, both forms in one session in either order, and a program of one form with a class of the other. A class gives a dependent the same r-code from either form.

So a key stays correct: the two forms of an entry behave the same. What differs is the signature and the size of a file, which a tool that compares deployed r-code reports as a change.

**The load.** `loadGenericTypes` of the compile part gives four names to `Progress.Lang.Class:GetClass`, once in each worker process, before the worker reads its first request and so before the startup program and the first compile. Together they take about a millisecond. All are in `Progress.Collections`, and each type argument is `Progress.Lang.Object`:

| Load | Without it, these differ between the first and a later compile |
| --- | --- |
| `IList<...>` | `List` |
| `ISet<...>` | `SortedSet`, `KeySet` |
| `IMap<..., ...>` | `HashMap`, `IMap` |
| `IIterator<KeyValuePair<..., ...>>` | `HashMapIterator`, `KeySetIterator`, `ListIterator`, `SortedSetIterator` |

OpenEdge 12.8.9 has these generic types: `HashMap`, `HashMapIterator`, `ICollection`, `IComparable`, `IComparer`, `IEqualityComparer`, `IIterable`, `IIterator`, `IList`, `IMap`, `ISet`, `KeySet`, `KeySetIterator`, `KeyValuePair`, `List`, `ListIterator`, `SortedSet` and `SortedSetIterator`. It has no `LinkedList`, `HashSet`, `IOrderedMap` or `IListIterator`. With the four loads, a unit for each type, units that create and iterate the collections, and classes that declare, implement or return them were equal in both compile orders, except for the case below. The opt-in real-AVM test `a_unit_has_one_form_of_rcode_whatever_its_process_compiled_before` fails when any one of the four loads is missing.

A name that the OpenEdge does not have raises an error that `NO-ERROR` catches. The next statement clears `ERROR-STATUS`, and nothing is printed; measured on 12.8.9 with names that it does not have. An OpenEdge without generic types (11.7, 12.2) is expected to do the same, but no such version was run.

### What is left of two forms

One case still has two forms. A unit that names `HashMapIterator<pkg.Item, pkg.Item>`, with a class of the workspace as the type argument, is 363 bytes shorter after a unit of the same process that creates a `HashMap<pkg.Item, pkg.Item>` and iterates it. The loads cannot cover a type over a class of the workspace. No compile of the unit alone gives the shorter form. The shorter r-code differs by the names that it leaves out (`IIterator<KeyValuePair<pkg.Item,pkg.Item>>`, `KeyValuePair<pkg.Item,pkg.Item>` and their definitions), so the sample check calls a unit not comparable, and compiles it again, when the kept r-code and a compile name other types of `Progress.Collections`.

The oracle does not treat two forms as equal. The type index is inside e-code, whose format is not known, so a rule that accepts it could hide a real change. The [sample check](#verification) still compiles both the first and a later form, because a newer OpenEdge can have a generic type that the four loads do not bring.

## Bytes that no compile writes

A `RUN` statement holds the name that it runs in a record of the e-code segment: the size of the record (2 bytes), 16 (4 bytes), zero (4 bytes), the length of the name (2 bytes), a tag (`04 01`), the size of the slot above 8 (4 bytes) and the slot. The slot is the name, a zero byte and padding up to a multiple of 8. The compiler does not write the padding, so it keeps what the memory of the compiler process held. Measured on OpenEdge 12.8.9 on Linux x86-64:

- Each form of `RUN` makes the record: an external procedure, an internal one, `IN` a handle and `PERSISTENT`. A function call and `DYNAMIC-FUNCTION` make none.
- The padding often holds a part of a memory address. In a small unit that runs an internal procedure with a 12-character name, only its top byte is not zero. Over 300 compiles, each in a new process, it was `0x55` in 194 and `0x56` in 106. A second unit gave 195 and 105.
- The padding also holds text and numbers of what the process compiled before. In 1,963 units of a large real-world codebase kept outside the repository, compiled 40 to a process in a shuffled order, 3 to 6 units had padding that no compile in a new process gave. The second compile of the unit in one process gave the bytes of the batched compile in each of these cases.
- The padding of 1,263 of these units differed between 6 compiles in new processes. The address slots of the oracle covered each such byte, because a tail like `55 00 00` with the bytes before it reads as an address. In 19 of the units only the top byte of an address varied.

So the [sample check](#verification) could report a false `error[class-signature-mismatch]`: a baseline whose compiles all gave one top byte shows no slot, and a kept r-code with the other byte is different. The check compiles a unit 2 times, then up to 8 times more in each of its two forms, so for the unit that runs one internal procedure the error needed a kept `0x56` and 18 new processes with `0x55`. The second form does not help there: in each of 300 processes it gave the padding of the first. With `0x55` in 65% to 69% of the compiles, this is about 1 in 2,500 to 1 in 7,000 samplings of such a unit.

The r-code oracle now ignores the padding. It does so only where each number of the record agrees: the size of the record and the size above 8 both follow from the length of the name, the two constants hold, and the first zero byte of the slot is at that length. Every other byte, also a `0x55` at another place, is compared. `build_tests/build_rcode_oracle.rs` tests each of these conditions on synthetic bytes, and `build_openedge/rcode_oracle.rs` compiles a unit with a `RUN` in 16 processes on a real AVM.

## Signature-aware keys

The downstream tool keys a class's dependents on the class **signature** (its name,
inheritance, and visible members), so a method body edit rebuilds only that class. Oxabl
does the same ([The class entry](#the-class-entry)). The key changed only with this proof:

1. **A signature extractor** that keeps everything the compiler reads from a class when it
   compiles a user of it: the header, `USING`, every non-private member and its full
   declaration, temp-table and dataset definitions of any access, members from includes,
   preprocessor text, and any text the parser could not structure. It errs towards keeping
   text ([The signature extractor](#the-signature-extractor)).
2. **An r-code equivalence oracle.** A normaliser that removes the known non-deterministic
   fields from r-code, proven on the corpus: compiling one source twice gives equal
   normalised r-code for every unit. It exists (`docs/overview.md`, "Testing against a real
   AVM"): the compile time, the memory addresses that a compiler process writes and [the
   padding behind a name](#bytes-that-no-compile-writes) are the only bytes that
   vary between processes that compile the same units in the
   same order ([R-code that depends on earlier
   compiles](#r-code-that-depends-on-earlier-compiles)), measured on OpenEdge 12.8.9 on Linux x86-64.
3. **A mutation campaign.** For a sample of at least 1,000 class edits that leave the
   signature unchanged (body, comment and white space edits), recompile every dependent
   with a real AVM and show equal normalised r-code. Zero counterexamples. It exists
   ([The mutation campaign](#the-mutation-campaign)).
4. **Order still holds.** Dependents compile against the class's new r-code, so the
   scheduler order does not change.

### The signature extractor

`oxabl_build::signature::signature` reads one expanded and parsed class, interface or enum (`oxabl_pipeline::ExpandedUnit`, expanded with `PreprocessMode::TrackBranches`) and gives its signature as text, or the reason it has none. The refresh stores its digest for each class source, and the compile key holds that digest. It is in `oxabl_build` because only the compile key reads it, and `oxabl_index` is below the pipeline and part of the WASM bundle.

**What the signature holds.** The tokens of the expanded text in order, with one space where the source does not write two tokens together. It leaves out only comments, the amount of white space and the statements of each method, constructor, destructor, `GET` and `SET` body. The header, the `END` and the accessor with its access mode stay.

Every declaration stays, also a private one, and every text the extractor does not know. An edit of a private member therefore rebuilds the users of the class. An interface and an enum keep their whole text.

A first version left out private members. A mutation campaign and probes on 12.8.9 showed that each kind can change the r-code of a dependent:

- A `PRIVATE STATIC` method that overloads a public method of a superclass changes the r-code of a caller. A private overload can also stop a subclass of the class from compiling (`Could not locate element`, 12927). One class does not show what its superclasses declare.
- A private static variable or property changes the r-code of a subclass, and the first static member of a class also changes the r-code of its callers.
- A subclass that has data members of its own holds the number of the data members of its superclasses, private ones included. One added or removed private variable changes one byte of it.

**No signature.** The class is then keyed by its full bytes.

| Reason | Condition |
| --- | --- |
| `LostText` | An include did not expand or a part of it was not read, or the preprocessor dropped text or has a diagnostic. |
| `Conditional` | The class or an include of it has an `&IF`. The preprocessor of oxabl can choose another branch than the AVM. |
| `Substitution` | A `{&name}` or an include argument writes text that the signature keeps, or writes no text outside a body. |
| `NotText` | A control byte or a character that did not decode. |
| `Unparsed` | A parse error, an unclosed block or a skipped statement in the main block. |
| `NotAClass` | The text is not one class, interface or enum. |
| `Body` | The parser may have read past the `END` of a body: the body holds `METHOD`, `CONSTRUCTOR`, `DESTRUCTOR`, an access mode, `STATIC`, `ABSTRACT`, `OVERRIDE`, or a definition of a property or an event; or `END` with `METHOD`, `CONSTRUCTOR`, `DESTRUCTOR`, `GET`, `SET` or a period does not follow it. |

**A member word that is a name.** `ttRow.method` and `obj:private` do not take the signature away. On OpenEdge 12.8.9 a period or a colon with no white space behind it ends no statement and no block header (`MESSAGE 1.MESSAGE 2.`, `DO:MESSAGE 1.` and `END METHOD.METHOD` do not compile), so such a word declares nothing. The guard accepts it only when a name, a `)` or a `]` stands directly before the period or the colon. A name here is not `END`, `GET`, `SET` or a member word. Every other member word in a body stays in doubt, also one that a space separates from its `.` or `:`.

### The mutation campaign

`crates/oxabl/tests/build_openedge/signature_campaign.rs` (opt-in) edits one class of the corpus `crates/oxabl/tests/fixtures/signature`, compiles every unit and compares the r-code of the other units with the oracle. An edit that keeps the signature must leave each of them equal and able to compile. One edit in five changes a declaration; its signature must differ.

One AVM process compiles the corpus, and the r-code of a unit can [depend on what that process compiled before it](#r-code-that-depends-on-earlier-compiles): a generic type that an unrelated class declares is enough. The campaign therefore compiles a unit that differs again, alone, and counts it only when it still differs. A test of a key must do the same, or compile each dependent in a new process.

Result on OpenEdge 12.8.9, Linux x86-64, seed 1:

- 1,001 edits keep the signature and compile: no counterexample. 4 units differed from the compile history alone.
- 257 edits change the signature, and another unit saw 121 of them: a declaration changed (46 of 66), a visible member added (56 of 56), a private method added (9 of 46), a private member removed (4 of 18), a private variable or property added (6 of 28). No unit saw a changed type, a `VAR` statement or a new order of private members (43 edits), which is not a proof that none can.

Seeds 2 and 3, 500 edits that keep the signature each: no counterexample.

The corpus later got `pkg/Words.cls`, whose bodies use member words as names behind a `.` or a `:` ([the body guard](#when-there-is-no-signature)). Seeds 1 and 2 on this corpus, 500 edits that keep the signature each: no counterexample.

The corpus is synthetic: interfaces, enums, three levels of inheritance, properties, overloads, events, static members, temp-tables, datasets, a generic type, member words as names and an include file. ABL 12.8.9 has no class constant and no parameter default value. The result says nothing about another OpenEdge version, Windows, .NET types or a change of the database schema.

### Builds compared with clean builds

`crates/oxabl/tests/build_openedge/signature_build.rs` (opt-in) runs `oxabl build` over a chain of classes, with one worker and `[build.verify].sample = 1.0`, and compares each r-code file with the one of a clean build. One test edits a method body at the foot of the chain. The other makes a series of random edits, some that keep a signature, some that change or remove it and some that do not compile, and builds after each: `OXABL_SIGNATURE_BUILD_EDITS` (default 100), `OXABL_SIGNATURE_BUILD_EVERY` (default 10, the edits between two comparisons) and `OXABL_SIGNATURE_SEED` (default 1).

On OpenEdge 12.8.9, Linux x86-64, seeds 1 and 2 with 100 edits each and a comparison after every fifth: 560 r-code files compared, no difference. The sample check compared all 586 units that a signature kept: none differed.

### Measured: what a class signature saves

One application of a large real-world codebase kept outside the repository: 2,329 units, of them 493 classes.

- 485 classes have a signature. Of the 8 without one, 5 have conditional code, 2 do not parse and 1 had a body that the body guard refused for the word `METHOD` as the name of a field. The guard now accepts such a name; this measurement was not run again.
- One body edit in each of the 20 classes with the most users (a class with no method body is passed over): 2,121 units compiled and 2,679 kept by a signature (56%). 14 of the 20 classes kept units. The other 6 have no signature, and two of them are among the four with the most users.
- The signatures take under 1% of the CPU time of a refresh that reads every file.


## A schema key per unit

A key holds only the part of the schema that its unit can read, where that is proven. So a change of another table compiles nothing of the unit. [The schema section](#the-schema-section) says where the key holds the whole schema.

### The schema that a unit uses

`oxabl_build::schema_use::schema_use` reads the sources of a unit, as they are on disk or as [a class signature](#classes-that-the-key-holds-by-their-signature), and the names of each connected database. It gives the tables and sequences that the files can name, or the reason the unit needs the whole schema. It reads words and not what oxabl resolved (`oxabl_effects`, `oxabl_semantic`), so a construct that oxabl does not understand cannot hide a table.

The answer has two steps. `file_words` reads one file with no schema, so a store can keep the result. `SchemaNames::unit_use` joins the files of one unit, after each file was resolved against the names once. `schema_use` does both.

A word is a run of ASCII letters, digits and `- _ # $ % &`, from its first letter, without case. Every word of every file counts: code, strings, both branches of an `&IF`, include arguments and each [comment](#comments) that a compile may read. The rules are what OpenEdge 12.8.9 showed:

- A word names the table of that name, else the only table that it abbreviates.
- A word names or abbreviates fields. When the fields are of one table, the unit uses that table. An exact field name does not win: `LIKE zone` is ambiguous (72) when another table has `zonea`.
- A word that matches more than one table is **ambiguous**. The unit keeps the word and none of the tables: a unit that reads one of them names it too. A schema change can leave one match.
- A sequence is named by its whole name only.
- Each database resolves each word on its own, and a qualifier never narrows the answer: `dba.customer.name` uses the `customer` of every database that has one, because `dba` can be an alias.
- A used table adds the words of its validation expressions and view-as phrases, and so their tables. The compiler puts them into r-code: a table validation for a `DELETE`, a field validation for an `UPDATE`.
- The words are also read as the compiler reads [digraphs and escapes](#digraphs-and-escapes).
- A part of a name that touches a reference adds every table and sequence whose name [holds it](#names-that-the-preprocessor-joins).

| Whole schema | Condition |
| --- | --- |
| `NotText` | A control byte: encrypted or UTF-16 text. |
| `JoinedName` | [Two references touch, an escape stands between a name and a reference, or a value can end in an escape](#names-that-the-preprocessor-joins). |
| `NotAscii` | A schema name is not ASCII, so the code page decides what matches it. |
| `Expression` | An expression of the schema holds a reference, `{` or `;(`. |
| `Escape` | An octal escape gives a byte of a name, a brace, `~`, `\` or `;`, or one or two octal digits stand before `{`. |
| `BuiltIn` | A reference to `{0}` or to a name that the compiler defines, as `{&OPSYS}`: its value is in no file. |

A key that uses the answer must also hold the `db` and `system` entries of the schema image (r-code holds the CRC of a metaschema table that the unit reads) and the ambiguous words. It must hold the whole identity for a unit whose closure is not complete or that is degraded.

#### Classes that the key holds by their signature

A method body of a class names tables that a user of the class does not read. So `schema_use::sources` gives, for one unit, the files whose text counts and the classes whose [signature](#the-signature-extractor) counts in place of their files.

It takes the list of the classes that the compile key of the unit holds by their signature ([The class entry](#the-class-entry)), the same list and no other rule. Such a class gives its signature text. The signature is expanded text, so the walk goes from the class only to the classes that it reaches: its include files give no words unless the unit reaches them another way. Every other file gives its whole text, also a class that the key holds by its bytes, and each of its includes. With `[build].class_key = "source"`, or in an environment that is not proven, the list is empty.

A schema change can stop a method body from compiling while the signature of the class stays. The class is a unit too and reads its own text, so it compiles again and the build fails. The users of the class do not compile again, as after a body edit with the same effect.

#### Names that the preprocessor joins

`FOR EACH ware{&x}` can name `warehouse`, and no file holds that name. The word that the preprocessor makes holds each literal part of it, and the name that the word is, or abbreviates, holds the word. So for a part that touches a `{` or a `}`, the unit uses every table whose name or a field name holds the part, and every sequence whose name holds it. The answer keeps the parts (`SchemaUse::parts`): a new or renamed name that holds one changes the answer. A part of one letter brings many tables.

No part bounds the name in these cases, and the unit needs the whole schema:

- Two references touch (`{&a}{&b}`).
- A `~` or a `\` stands between a part and a reference, also with a line break. The escape can take a letter of the part, or join it to the value. A line break with no escape joins nothing: CR, LF and CRLF.

**Follow-up, not done: a `~` between a part and a reference.** It could count the part like any other part, not as the whole schema. Measured on a large real-world codebase kept outside the repository, it would take the units that need the whole schema for this reason from 686 of 2,329 to 4, and the median change of one table would keep 60% of the units instead of 53%. One source of the case is `{&x}~` at the end of a line in an include. It needs compiler probes of what an escape before and after a reference does to the word, and a new run of [the schema campaign](#the-schema-campaign) with those cases.

A value can also end in an escape, which then changes what follows its reference: with `car~~` as the value of `t`, `{&t}` and then `rier` on the next line give `carrier`. It ends there only when white space, a quote, `{`, `}`, `/` or the end of the file follows the escape: `car~~x` and `car~~.` go on. The places are two escapes in a row, a `~` before an empty line or at the end of a file, and one or two octal digits after a `~`. When a file of the closure has a reference, the name right before such a place is a part too, so `car` brings `carrier`. A comment between the name and the escape does not count: `car/* c */~~` is the same value. The unit needs the whole schema when:

- a reference stands before the escape (`{&a}~~`), or a comment end with no start;
- a part starts with an octal digit: with `~~` alone as a value, `{&t}143arrier` is `carrier`.

#### Comments

`schema_use` reads one file at a time, so it cannot know the state of the compiler at a `/*` or a `//`: an earlier reference can open a string or a comment there. A comment is left out of the words only when the file shows that no compile reads its text. All of these hold:

- The `/*` or `//` follows the start of the file, white space, `(`, `)`, `[`, `]`, `,`, `=`, `<`, `>`, a quote or a comment that was left out. `/` can be a part of a name, so `ab/*` opens nothing.
- No `{` reference can be open. In the arguments of a reference a comment marker is argument text.
- The comment holds no quote, `{`, `~`, `\`, `;(`, `;?` or `;*`. Each can end a string around the comment or move the end of the comment.
- A `/* */` comment: its line has no reference, `//`, escaped `/` or escaped digit before it. The compiler can be in a `//` comment there, which ends before this comment does.
- A `//` comment: it holds no `/*` and no `*/`.
- The comment is not on the line of a `&SCOPED-DEFINE` or `&GLOBAL-DEFINE`, also after a comment joins the next line to it. The value keeps a `//` comment, and an include argument can pass it on as code.
- At the start of a file: it is a `/* */` comment with no `//` and no directive in it. An include directly after a name makes its first `/*` a part of that name. The compile then stops at the `*/`, unless something takes the `*/`.
- The comment has an end.

So the rule leaves out much less than a lexer does: a comment with an apostrophe stays.

What OpenEdge 12.8.9 showed, Linux x86-64:

- `/* */` comments nest. A nested `/*` counts after any character. Quotes and `//` mean nothing inside.
- `/*` and `//` open nothing directly after a letter, a digit, `.`, `:`, `+`, `-`, `*`, `^`, `;`, `|`, a byte order mark or a form feed.
- An escape can make a marker (`~057*` opens a comment), break one (`/~*` opens nothing) and end a comment (`*~/`).
- `;(`, `;)` and `;?` are `{`, `}` and `~`. `;*` takes the `*`, so `;*/` ends no comment.
- A `}` in the arguments of a reference closes it, also inside a quoted argument or a comment.
- A comment or a string that an include opens goes on in the including file. A `//` comment at the end of an include does not.
- A `//` comment ends at a CR or an LF, and not at a form feed.
- `ab{x.i}`, where `x.i` starts with a comment, reads the name `ab/*` or `ab//`.
- `&SCOPED-DEFINE c a // b` gives `c` the value `a // b`.

Not covered: a directive whose name a reference gives (`{&def} name // text`), another OpenEdge version, Windows and a double-byte code page.

#### Digraphs and escapes

A file can spell a name or a reference with bytes that are not the name. What OpenEdge 12.8.9 showed, Linux x86-64, outside a string and for `~` and `\`:

- `;(`, `;)` and `;?` are `{`, `}` and `~`. So `;(&a;)rier` is a reference before `rier`.
- Three octal digits are one byte: `~143arrier` is `carrier` and `~173&a~175` is `{&a}`. `~0143` is not: the escape takes three digits.
- `~t`, `~n`, `~r`, and `~` before a blank, a tab or a CR, are white space: `PUT~tcarrier`. So are they after `\`.
- A `~` before a line break vanishes with it, also the `~` of a value: with `t` = `car~`, `{&t}` and then `rier` on the next line give `carrier`. A line break with no `~` joins nothing.
- A `~` before every other letter gives the letter, so `c~arrier` is `carrier`.

`schema_use` reads the words of each file as it is, with `{`, `}` and `~` for the digraphs, without the escapes, and with a space for `~t`, `~n` and `~r`. An octal escape that can give a part of a name makes the whole schema needed. It is not read.

Not covered: another OpenEdge version, Windows, a double-byte code page.

### The schema campaign

`crates/oxabl/tests/build_openedge_scratch/schema_campaign.rs` (opt-in) loads an edit of one to three `.df` directives into a copy of a scratch database, compiles every unit and compares the r-code with the oracle. The part of a unit is the dump of each table and sequence that `schema_use` gives, with the ambiguous words. A unit whose part did not change must give equal r-code. A unit that needs the whole schema has the whole dump as its part.

A class that a key would hold by its signature gives its signature text, as [`sources`](#classes-that-the-key-holds-by-their-signature) lists. When an edit stops the body of such a class from compiling, a user that keeps its part is compiled against the signature text of the class, and must give its r-code.

R-code holds the time stamp (`_File._Last-change`) of each table it reads. The schema identity leaves it out, and r-code runs against a database that was loaded later from the same `.df`, so the campaign blanks those bytes before it compares.

`OXABL_SCHEMA_EDITS` is the number of edits that must load and change the schema (default 100), `OXABL_SCHEMA_SEED` chooses them (1) and `OXABL_SCHEMA_SLOTS` is the number of compiler sessions (2).

The corpus is synthetic. One part has one database (10 tables, 58 units): full and abbreviated names, `LIKE`, buffers, queries, classes of three levels, includes, preprocessor values and arguments, names that the preprocessor joins, digraphs, escapes, and table and field names in comments and strings. The other has two databases with tables of one name and an alias (13 units). The edits add, drop and rename tables, fields, indexes and sequences and change formats, texts, orders, validations, triggers and view-as phrases.

Result on OpenEdge 12.8.9, Linux x86-64:

| Seed | Databases | Edits | Unit answers with the same part | Counterexamples | Unit answers with another part | Of those, another r-code or compile |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | 1 | 1,001 | 28,701 | 0 | 29,357 | 5,406 |
| 2 | 1 | 1,001 | 28,902 | 0 | 29,156 | 5,366 |
| 3 | 1 | 1,001 | 28,461 | 0 | 29,597 | 5,607 |
| 1 | 2 | 1,000 | 6,488 | 0 | 6,512 | 1,526 |
| 2 | 2 | 1,001 | 6,412 | 0 | 6,601 | 1,482 |
| 3 | 2 | 1,001 | 6,464 | 0 | 6,549 | 1,488 |

The campaign was run with one rule of `schema_use` taken out at a time. 26 of 28 such changes give counterexamples. Two give none, and each only makes the part larger:

- The words of the expressions of a table that an expression brought. No probe shows that the compiler compiles such an expression into the unit.
- The whole schema for an escape between a part and a reference. The readings without the escapes give the same part in each case of the corpus.

The same kind of edits ran over units of a large real-world codebase kept outside the repository, with its schema, on the same OpenEdge. Only units with a part of the schema count. A unit that the edit left different was compiled again alone before it counted.

| Seed | Units | Edits | Unit answers with the same part | Counterexamples |
| --- | --- | --- | --- | --- |
| 1 | 300 | 101 | 10,406 | 0 |
| 2 | 300 | 101 | 10,386 | 0 |
| 3 | 300 | 101 | 11,033 | 0 |

In 163 of these answers one byte differed that the compiler leaves to chance, in [the padding behind a name](#bytes-that-no-compile-writes). Three baseline compiles can all give the same value of it, so such a difference counted as noise only when 10 more compiles against the unchanged schema gave the byte of the edit. The runs were made before the oracle ignored that padding. A control run that left the table definitions out of the part gave counterexamples. No unit needed the signature text of a class whose body stopped compiling, so only the synthetic corpus shows that case. The harness of these runs is not in the repository.

The result says nothing about another OpenEdge version, Windows, a double-byte code page, SQL DDL or `proutil`. It has no file of the reasons `NotText`, `NotAscii` and `Expression`. Its comment rows do not show each condition of [the comment rule](#comments), which its unit tests and a compiler fuzz of single programs cover.

### Schema and source edits compared with clean builds

`crates/oxabl/tests/build_openedge/schema/series.rs` (opt-in) runs `oxabl build` over 15 synthetic units and one scratch database, with one worker, no cache and `[build.verify].sample = 1.0`. Each edit changes the schema with a delta `.df`, or changes a source line; an edit after which the build fails is taken back. After every tenth edit each r-code file is compared with a clean build. It needs `OXABL_OPENEDGE_COMMAND` and the other variables of `build_openedge.rs`, and the scratch commands of `schema/mod.rs`: `OXABL_SCHEMA_BUILD_EDITS` (default 100), `OXABL_SCHEMA_BUILD_EVERY` (default 10) and `OXABL_SCHEMA_SEED` (default 1).

On OpenEdge 12.8.9, Linux x86-64:

| Seed | Schema edits | Source edits | Unit results kept after a schema edit that builds | R-code files compared | Differences |
| --- | --- | --- | --- | --- | --- |
| 1 | 45 | 55 | 405 of 540 | 150 | 0 |
| 2 | 49 | 51 | 486 of 615 | 150 | 0 |
| 3 | 52 | 48 | 504 of 630 | 150 | 0 |

The sample check compared 2,093 kept units and reported none. With the table hashes left out of the key, the sample check gives `error[schema-key-mismatch]`; with the sample check off as well, the comparison with a clean build fails at its first checkpoint.

## Design: the compile key v3

The key has two parts that narrow what compiles again: [the class entry](#the-class-entry) by signature, and the schema section of each unit. Each holds only where it is proven.

A key of one context version is never a key of another, so no cache entry is shared across a change and a cache needs no new layout: old entries age out. A wrong-key bug is retired the same way, by a new context string. The first build after the update to `v3` compiles each program once.

### The schema section

```text
section("schema")        list(database, in the order of the logical names)
                         database = str(logical_name) str(hash of the db entry) str(hash of the system entry)
                                    list(table, sorted)    str(name) str(hash of the entry)
                                    list(sequence, sorted) str(name) str(hash of the entry)
                                    list(word, sorted)     str(namespace) str(word)   # ambiguous
                         list(part, sorted)  str(part)   # a name part that touches a reference
section("schema-whole")  list(database, in the order of the logical names)
                         database = str(logical_name) hash(schema_identity)
```

The names are in ASCII lower case, the entry hashes are those of the [schema image](#schema-identity) in hex, and `namespace` is `table` or `field`. A unit with no database has `schema` with no database. A unit has `schema-whole`, and not `schema`, when any of these holds:

- `[build].schema_key = "whole"`.
- The environment is not a proven one: OpenEdge 12.8.9 on Linux x86-64, each database PROGRESS, `-cpinternal` and `-cpstream` one of UTF-8, ISO8859-1, ISO8859-15, 1252 and IBM850. `--print-config` lists the releases as `schema_key.proven_environments`.
- The `.df` files of `[workspace.schema]` do not describe each connected database, or one did not load whole (any schema diagnostic but the duplicates of a merge).
- The worker gave no names for a database, or a name of the schema is not ASCII.
- [`schema_use`](#the-schema-that-a-unit-uses) gives a reason, or a file of the unit has no words to read.
- The closure of the unit is observed, or is keyed by the PROPATH tree or by declared reads: a file that no list names can hold a table name.
- The unit uses a class of an external package: the source that names its tables is not read.

With `schema_key = "unit"`, `--plan --probe` says why when no unit of the build can have a part (`schema_key_reason` in the JSON).

A table that a unit does not use can then change, appear or go with no compile of the unit. A new table or field that makes a word of the unit resolve, or makes it ambiguous, changes the section.

For each table, the worker reports the field names and the texts of the validation expressions and view-as phrases, and it reports the names of the sequences. `schema-images.json` keeps them with the image. The compile part of the worker program does not change.

The record identity of the [environment](#environment-identity) still holds the schema identity. So the plan names a changed schema (`environment-changed`, `schema: <database>`) only for the units whose part changed; a unit that another field of the environment compiles does not name the schema.

### The store

`analyses` holds, for a class source, the signature digest or the reason for none, from an expansion that tracks its branches ([store.md](store.md)), and what `schema_use` reads of the signature text. `file_words` holds the same of every file: the words, the runs that touch a preprocessor reference, and whether the file has no readable text or two references that touch. The check that a run is a part of a schema name is in the plan, which has the names. `results.components` holds the digest of the schema section.

### Verification

V1 does not change: it compares the bytes of every closure file, also of a class that the key holds by its signature, with the bytes that the refresh read.

Implemented for the class signature and for the [schema key per unit](#a-schema-key-per-unit). A unit that stays unchanged although something behind its key changed is a candidate of the sample check (`Plan.kept`). A class of its closure changed and its signature did not (`same_signature` in the plan), or the schema changed and the part that the key holds did not (`same_schema_part`). The second case is a unit whose stored environment record, which holds the whole schema, is another one while its key is the same. `[build.verify].sample` (default `0.02`) is the part of the candidates that a build compiles, rounded up to whole units, so one body edit of a class with 5 users costs one unit. The units that a signature keeps and the units that only a schema key keeps are sampled apart, each with that rate, so a schema change of many units does not leave a class change without a check. The build id picks the units, so builds over time pick every candidate. `0` turns the check off. A `ci` build may raise the sample and may not lower it (exit code 2).

The check runs after the compiles of the build:

1. A candidate whose closure holds a class that failed is left out: a compile would bind it. A later build checks it.
2. Each sampled unit is compiled twice, in two AVM processes (with one worker, a new process for the second), into the stage. Nothing is installed.
3. The two compiles and the installed r-code go to the r-code oracle (`oxabl_build::verify::oracle`, which the tests of the real AVM use too). R-code holds the time stamp of each table it reads, which a schema that was loaded again changes and no key holds. The worker reports the stamps of each database (`STAMPS`), and each place where the first compile holds one is blanked in all three files.
4. A unit that is not equal is compiled again, each time in a new process, because r-code can depend on what its process compiled before. These cold compiles are the baseline, from 2 and up to 8 of them: two compiles do not always show that an address of the compiler varies.
5. A unit that the cold compiles leave different is compiled in up to 8 more new processes, each twice; the second compile counts (the warm form). The first compile in a process that meets a built-in generic type writes entries that a later one does not. The worker loads the types of OpenEdge 12.8.9 first ([R-code that depends on earlier compiles](#r-code-that-depends-on-earlier-compiles)); the warm form covers a type that the loads do not bring. A unit that equals a warm compile is equal. A unit that equals neither form, and whose two forms differ from each other, is not comparable: a process that met some of its types can give r-code between the two. So is a unit whose kept r-code names other types of `Progress.Collections` than its compiles do ([one case](#what-is-left-of-two-forms)). A unit with one form that stays different is different.

The result for each sampled unit is one of three.

- **Equal.** The unit stays as it is.
- **Different** (a unit that does not compile is different too). The signature or the schema part missed something, so no candidate can be trusted: the build removes the r-code of every candidate, compiles each, installs the new r-code and prints `error[class-signature-mismatch]` with the unit, the classes and a request to report it. For a unit that a schema change kept it prints `error[schema-key-mismatch]` with the unit and names `[build].schema_key = "whole"`. No set of these units reaches a cache, and none is taken from one. A `ci` build then exits 1; another build exits as its compiles say. The check ends at the first difference.
- **Not comparable** (the compiles differ outside the parts that always differ, the r-code has another format, a worker was lost, or step 5). The unit compiles, and the report says so (`warning: <unit>: the sample check cannot compare its r-code`). It is no pass and no failure.

A build that is cancelled, or ends before the check, does not record the candidates as current, so the next build has them as candidates again. A build that ends records them: the generation of each result, and for a unit that a schema change kept also the digests of its key, which name the new environment record. The report has one line (`sample check: 1 of 3 kept units compared, none differs`) and `sample` in the JSON (`candidates`, `compared`, `different`, `not_comparable`). `different` holds `path`, `classes`, `schema` and `why`.

The check does not remove an entry that an earlier build stored in a cache under the key of a unit that differs. It also does not sample a unit that a cache supplies: the [cache checks](cache.md#verification) judge those.

### What no proof covers

The [campaign](#the-schema-campaign) passed on the synthetic corpus and on units of a real application, on OpenEdge 12.8.9 for Linux x86-64. No proof covers another OpenEdge version, Windows, a double-byte code page, SQL DDL or `proutil`; outside the proven environments the key holds the whole schema. `[build].schema_key = "whole"` holds it everywhere.
