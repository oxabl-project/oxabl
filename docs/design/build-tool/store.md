---
title: "oxabl build: the graph store and the incremental refresh"
status: proposed
date: 2026-11-02
---

# The graph store and the incremental refresh

Part of [the oxabl build PRD](../build-tool.md).

## Where the state lives

| Path | Contents |
| --- | --- |
| `<state>/state.db` (and `-wal`, `-shm`) | The SQLite store. |
| `<state>/build.lock` | The workspace lock. |
| `<state>/stage/<build-id>/` | Compile and fetch stages of one build. |
| `<state>/worker/<program-hash>/oxabl_worker.p` | The worker program (header, compile part and driver part), written once per hash of the whole program. |
| `<state>/logs/<build-id>/` | The log of the build (`build.log`) and the worker logs (`worker-<n>.log`, only for a worker that printed something outside the protocol) of the last five builds. |
| `<state>/logs/latest.log` | A copy of the `build.log` of the last build. |

`<state>` is `[build].state`, default `.oxabl/build`. It must be under the workspace root,
because the workers read the program and write the stage through the root. The store file
alone can move to another local directory with `[build].store`, for a root on a network
filesystem.

## Format and engine

**SQLite through `rusqlite` with the `bundled` feature.** One file, transactions, snapshot
reads in WAL mode, and decades of crash testing.

Rejected:

- **redb or another embedded key-value store.** Crash-safe too, but it gives no snapshot
  reader across processes, and the reverse queries would need hand-built indexes.
- **bincode or JSON files with temp-and-rename.** A full rewrite on every change, and a
  rename gives no consistency between two files.

### Connection settings

Each connection sets, in this order: `busy_timeout = 5000`, `journal_mode = WAL`,
`synchronous = NORMAL`, `foreign_keys = ON`. The file carries `application_id =
0x4F58424C` (`OXBL`) and `user_version = STORE_FORMAT`.

### Versioning

`STORE_FORMAT` is one integer in `store/ddl.rs`. Any change to the DDL, a blob encoding or
the meaning of a column increments it. There are no migrations. Format 2 adds the
`observed` table: a store of format 1 is replaced by step 3 below. Format 3 adds the
include name as written to the include edges: a store of format 2 is replaced the same
way, and the next refresh analyses every file again. Format 4 adds `ctime_ns` and
`observed_ns` to the `outputs` table, for the check of intact outputs. The manifest of the
r-code beside the sources (`<state>/installed`) is not in the store, so a new store does
not lose it ([build-tool.md](../build-tool.md#r-code-beside-the-source)). Format 5 adds the
`unmodelled` blob to `analyses`, which holds the `file:line:column` of each unmodelled
statement a degraded reason names. Format 6 adds `ino_high` to `files`, `listings` and
`outputs`, and to the `binary_hash` row: the high half of the 128-bit file id of NTFS and
ReFS. `ino` holds the low half (on Unix, the inode, and `ino_high` is 0), `dev` the volume
serial number. A file id that differs in either half is another file. Format 7 adds the
`messages` blob to `results`: the compiler messages of the compile that made the outputs, so
that a build shows the warnings of an up-to-date unit. A store of format 6 is replaced, and
its units compile again or come from a cache, which keeps the messages with the outputs
([cache.md](cache.md#messages)). Format 8 adds `tokens` to `files`: the
[token hash](#token-hashes) of the text of the file. A store of format 7 is replaced. Format 9
adds `signature` to `analyses`: of a class source, the digest of its
[class signature](compile-key.md#the-signature-extractor) or the code of why it has none, and
NULL for every other file. A store of format 8 is replaced. Format 10 adds the
`file_words` table and `signature_words` to `analyses`: what a file, or the signature of a
class, shows about schema names ([compile-key.md](compile-key.md#the-schema-section)). A store
of format 9 is replaced, so the first build after the update compiles each program once, or
takes it from a cache. An older oxabl replaces a store of format 10 the same way. (The tree
hash cache has its own version, `OXTREE02`.)

oxabl 10.0.0 added `ino_high` and kept format 5. It read a store of oxabl 9.0.0 as its own
and stopped with `no such column: ino_high`. Format 6 makes such a store a store of
another format, which step 3 below replaces. A migration was not chosen: the layout of the
`binary_hash` row changed too, and a replace costs one refresh and the compiles that the
local cache does not serve.

`crates/oxabl_build/tests/store_format.rs` keeps a row for each format: the fingerprint of
its tables and indexes, and of each stored encoding and code (the blobs of `analyses` and
`observed`, the `binary_hash` row, the edge, observation, reason, status and origin codes).
It fails when the current fingerprint is not the row of `STORE_FORMAT`, and it prints the
row to add. A row never changes. `tests/fixtures/store/format-5.sql` holds the tables of
format 5, and `crates/oxabl/tests/build_tests/build_store.rs` builds a store of oxabl
9.0.0 from it and runs `oxabl build` and `oxabl build --plan` on it.

On open:

1. The file does not exist: create it with the current DDL.
2. `application_id` is not `OXBL` and the file is not empty: stop with exit code 3. Oxabl
   never deletes a file it did not create.
3. `user_version` is not `STORE_FORMAT`, higher or lower: delete `state.db`, `-wal` and
   `-shm`, and create a new store. The next refresh analyses all files again. Outputs on
   disk have no records, so units compile again, unless the local cache has their keys.
   A plan that cannot take the workspace lock opens the store only to read it: it uses no
   store of another format, and plans as with no store.

A new store loses no correctness. It only costs time, and the local cache removes most of
that cost, because compile keys do not depend on the store format.

### Crash detection

`meta.clean` is `0` while a process has the store open for writing, and `1` after a clean
close. When the writer opens a store with `clean = 0`, it runs `PRAGMA quick_check`. When
the check fails, or when SQLite reports `SQLITE_CORRUPT` or `SQLITE_NOTADB` on open, oxabl
renames the three files to `state.db.corrupt-<unix-seconds>` (it keeps only the newest
such set) and creates a new store. It prints one warning line.

### Network filesystems

On Linux, oxabl checks the filesystem of the store directory with `statfs`. NFS, SMB, CIFS
and FUSE stop the open with exit code 3 and the message `the build store needs a local
filesystem (WAL); set [build].store to a local directory`. WAL needs shared memory that
these filesystems do not give.

## Schema

```sql
CREATE TABLE meta (
    key   TEXT PRIMARY KEY,
    value BLOB NOT NULL
) WITHOUT ROWID;

CREATE TABLE paths (
    id   INTEGER PRIMARY KEY,
    path TEXT NOT NULL UNIQUE
);

CREATE TABLE files (
    path_id     INTEGER PRIMARY KEY REFERENCES paths(id),
    present     INTEGER NOT NULL,
    size        INTEGER,
    mtime_ns    INTEGER,
    ctime_ns    INTEGER,
    ino         INTEGER,
    ino_high    INTEGER NOT NULL DEFAULT 0,
    dev         INTEGER,
    hash        BLOB,
    tokens      BLOB,
    observed_ns INTEGER NOT NULL,
    changed_gen INTEGER NOT NULL,
    tracked_by  INTEGER NOT NULL
);

CREATE TABLE listings (
    path_id     INTEGER PRIMARY KEY REFERENCES paths(id),
    mtime_ns    INTEGER NOT NULL,
    ctime_ns    INTEGER NOT NULL,
    ino         INTEGER NOT NULL,
    ino_high    INTEGER NOT NULL DEFAULT 0,
    observed_ns INTEGER NOT NULL,
    digest      BLOB NOT NULL,
    changed_gen INTEGER NOT NULL
);

CREATE TABLE analyses (
    path_id      INTEGER PRIMARY KEY REFERENCES paths(id),
    analysed_gen INTEGER NOT NULL,
    content_hash BLOB NOT NULL,
    completeness BLOB NOT NULL,
    unmodelled   BLOB NOT NULL,
    edges        BLOB NOT NULL,
    unresolved   BLOB NOT NULL,
    observations BLOB NOT NULL,
    signature    BLOB,
    signature_words BLOB
);

CREATE TABLE file_words (
    hash  BLOB PRIMARY KEY,
    words BLOB NOT NULL
);

CREATE TABLE results (
    unit_id      INTEGER PRIMARY KEY REFERENCES paths(id),
    status       INTEGER NOT NULL,
    key          BLOB,
    components   BLOB NOT NULL,
    compiled_gen INTEGER NOT NULL,
    origin       INTEGER NOT NULL,
    duration_ms  INTEGER NOT NULL,
    finished_at  INTEGER NOT NULL,
    note         TEXT,
    messages     BLOB NOT NULL
);

CREATE TABLE outputs (
    unit_id  INTEGER NOT NULL REFERENCES paths(id),
    path     TEXT NOT NULL,
    size     INTEGER NOT NULL,
    mtime_ns INTEGER NOT NULL,
    ctime_ns INTEGER NOT NULL,
    ino      INTEGER NOT NULL,
    ino_high INTEGER NOT NULL DEFAULT 0,
    hash     BLOB NOT NULL,
    observed_ns INTEGER NOT NULL,
    PRIMARY KEY (unit_id, path)
) WITHOUT ROWID;

CREATE UNIQUE INDEX outputs_by_path ON outputs(path);

CREATE TABLE observed (
    unit_id INTEGER PRIMARY KEY REFERENCES paths(id),
    closure BLOB NOT NULL
);

CREATE TABLE environments (
    identity   BLOB PRIMARY KEY,
    record     TEXT NOT NULL,
    first_seen INTEGER NOT NULL
) WITHOUT ROWID;
```

### Columns

- `paths.path` is a canonical path ([compile-key.md](compile-key.md#canonical-paths)):
  root-relative, or `$DLC/` plus a path under the host DLC source directory. Ids are never
  reused in one store. A path that leaves the graph keeps its id until the store is
  rebuilt. Only the writer mints ids. A reader that meets a path with no id uses a
  temporary id in memory, so there is no race between two processes that mint ids.
- `files.present`: `0` absent, `1` regular file. `hash` is the BLAKE3 hash of the raw
  bytes, `NULL` when absent. `observed_ns` is the wall clock when oxabl took the stat.
  `tracked_by` is a bit set: `1` a unit found by the walk, `2` a file an analysis read,
  `4` a path an analysis found absent, `8` a file or an absent path of an observed closure.
  `tokens` is the [token hash](#token-hashes) of the text, `NULL` when the file is absent
  or its text has none.
- `listings` holds the directories that a case-insensitive lookup listed. `digest` is the
  BLAKE3 hash of the sorted entry names, each followed by a NUL byte. Names that a build
  writes are left out: names that end in `.r` (ASCII case ignored) and the temporary names
  of an install (`*.oxabl-tmp-*`). The analysis never resolves a name to either, and r-code
  that a build writes beside the sources must not start an analysis.
- `analyses` holds one row per analysed node: every unit and every class source that a
  unit reaches. Include files are not analysed alone; the unit that includes them reports
  their edges. `signature_words` holds the words of the signature text of a class that has
  one (see [Blob encoding](#blob-encoding)).
- `file_words` holds, for each content that a tracked file has, what its text shows about
  schema names. `hash` is that of `files.hash`, and the words come from the bytes that were
  hashed, so they cannot be those of another content. The refresh adds the words of a content
  that the table does not hold, and deletes them with the last file of that content. A new
  analysis identity empties the table. It is a rowid table: a row is about 1.5 KB, and a
  `WITHOUT ROWID` table puts most of such a row in an overflow page of its own (half more
  space on a large workspace, and three times the insert time).
- `results.status`: `1` success, `2` failed. `key` is `NULL` for an unkeyable unit.
  `components` holds the component digests of the key
  ([compile-key.md](compile-key.md#component-digests)), which the planner compares to name a
  reason. A build that keeps a unit after a schema change writes the new digests. `origin`: `1` compiled, `2` local cache, `3` remote cache. `note` holds the
  file that check V3 found outside the closure, for the `unverified` reason. `messages`
  holds the compiler messages of the compile that made the outputs (for a fetched unit,
  those of its cache set), at most 500 (see [Blob encoding](#blob-encoding)). The report
  and the events of a build give them for an up-to-date unit.
- `observed` holds the [observed closure](compile-key.md#the-observed-closure) of each unit
  that has one: the files its last observed compile read, the paths that must stay
  absent and the class sources the compile could read, as canonical paths (see [Blob encoding](#blob-encoding)). A row goes when its unit
  leaves the working tree, when its result goes, when a compile of the unit gives no
  observed closure, and when the unit compiles with a key from its own source.
- `environments` holds each environment record that a result refers to, as canonical JSON
  without dropped parameters. The planner compares two records field by field to name an
  `environment-changed` reason. Rows that no result refers to are deleted at commit.
- `outputs` holds each output file of a result: its root-relative final path, its stat
  and the BLAKE3 hash of its bytes, with the time the hash was taken (`observed_ns`). The
  planner trusts an output when `size`, `mtime_ns`, `ctime_ns`, `ino` and `ino_high` are equal
  and the row was not racy (taken two seconds or more after the last change); else it hashes the
  file, and equal bytes record the new stat. The planner skips colliding units before any compile
  (`output-collision`, [compile-key.md](compile-key.md#the-unit-propath-and-the-compile-name)),
  so two units never reach one output. `outputs_by_path` is the guard behind that rule: an
  insert that breaks it is a bug, and the build stops with exit code 3 and names both units.

### Meta keys

| Key | Value |
| --- | --- |
| `clean` | `0` or `1` |
| `generation` | The current generation, a decimal integer. |
| `analysis_identity` | 32 bytes, see [Analysis identity](#analysis-identity). |
| `binary_hash` | The hash of the executable that last wrote the store, with its stat: seven little-endian 8-byte fields (`size`, `mtime_ns`, `ctime_ns`, `ino`, `ino_high`, `dev`, `observed_ns`), the 32-byte hash, then the path in UTF-8. |
| `environment` | The canonical environment record of the last probe (JSON, no secrets). |
| `environment_identity` | 32 bytes. |
| `environment_at` | RFC 3339 time of the last probe. |

### Blob encoding

The blobs in `analyses` use one small encoding, in `store/blob.rs`. It is not a general
format.

- A blob starts with one byte, the blob version (`1`). The messages blob has a version byte of its own (`MESSAGES_VERSION`), because the cache files it under a set key that names this encoding.
- `varint` is unsigned LEB128.
- `edges` and `observations`: `varint count`, then the entries sorted by `(kind,
  path_id)`. Each entry is `u8 kind` and `varint delta`, where `delta` is the path id minus
  the previous path id of the same kind (the first of each kind is the id itself). A class
  edge (kinds `3` and `7`) also carries `varint length` and the UTF-8 class name that
  reached the target, because the class-conflict rule compares names
  ([compile-key.md](compile-key.md#class-conflicts)). An include edge (kinds `1`, `2` and
  `6`) carries the include name as written in the same way, or length `0` when the
  analysis does not know it, because the planner compares how each PROPATH id resolves it
  ([compile-key.md](compile-key.md#uniform-resolution)).
  Named edges sort by `(kind, path_id, name)`, so one target reached by two names gives
  two entries with delta `0`.
- `unresolved`: `varint count`, then each entry as `u8 kind`, `u8 reason`, `varint length`
  and the UTF-8 name, sorted by `(kind, name)`.
- `completeness`: `varint count`, then one `u8` per degraded reason, sorted. Count 0 means
  complete.
- `unmodelled`: `varint count`, then each entry as `varint length` and the UTF-8 canonical
  path, `varint line` and `varint column`, sorted by `(path, line, column)`. These are the
  places of the unmodelled statements that made `completeness` hold the `unmodelled-statement`
  reason. The count is 0 for every other analysis.

Edge kinds: `1` direct include, `2` transitive include, `3` class, `4` program, `5` shared
producer, `6` conditional include (resolved), `7` conditional class (resolved), `8`
conditional program (resolved). Schema-table edges are not stored; the key covers each
database as a whole.

Observation kinds: `1` read, `2` absent, `3` listed.

- `observed.closure`: `varint count`, then each entry as `u8 kind` (`1` a file of the
  closure, `2` an absent path, `3` a listed class source), `varint length` and the UTF-8
  canonical path, sorted by `(kind, path)`. Paths, not path ids: a build records the closure, and only a refresh mints
  path ids.

- `file_words.words` and `analyses.signature_words`: `u8 code`. `0`: the words, the runs that
  touch a preprocessor reference, `u8` set when a value can end in an escape and then the
  names before such a place and `u8` set when one of them is a reference, then `u8` set when
  the text has a reference. Each list is `varint count` and its texts, sorted. Another code is
  why the text has no words to read: `1` not text, `2` a joined name, `3` not ASCII, `4` an
  expression, `5` an escape, `6` a built-in name.

- `results.messages`: `varint count`, then each message as six texts in the order of the
  compiler: type, number, file, row, column and text, each `varint length` and UTF-8, as
  the worker reported them. A unit with more than 500 messages keeps the first 499 and one
  warning of oxabl with number `0` that counts the others. A cache set holds its messages
  in the same encoding ([cache.md](cache.md#messages)), so a change of it needs a new
  `STORE_FORMAT` and a new set key.

Unresolved kinds are the edge kinds. Reasons: `1` absent from workspace, `2` present but
unusable, `3` unknowable, `4` external, `5` computed name.

One blob per row instead of one row per edge: a unit has hundreds of edges and
observations. Rows would be about 10 million for a large tree, and a change would rewrite
indexed rows. The downstream tool needed digest triggers to make that fast. A blob is
written once per analysed file, and the full set loads in milliseconds. The reverse index
is built in memory after load (`graph/reverse.rs`).

## Generations

`meta.generation` counts refreshes that changed something. Each refresh that writes uses
`G = generation + 1` and stores it at the end.

- `files.changed_gen` and `listings.changed_gen` are the generation in which the content,
  the presence or the listing last changed.
- `analyses.analysed_gen` is the generation in which the node was last analysed.
- `results.compiled_gen` is the generation of the snapshot that the result's key was
  computed from.

So "what changed since this unit last compiled" is the set of closure files with
`changed_gen > compiled_gen`. The planner names them in `dependency-changed` with no
closure history in the store.

## Refresh

The refresh brings the store up to date with the working tree. It reads every file at most
once. It analyses a node only when an input of that analysis changed.

### Analysis identity

The analysis identity is BLAKE3 in derive-key mode with the context
`oxabl 2026-11 analysis identity v1`, over the canonical encoding
([compile-key.md](compile-key.md#encoding)) of:

1. the `oxabl_build` crate version (`CARGO_PKG_VERSION`), because any oxabl release can
   change what the analysis finds;
2. the BLAKE3 hash of the running executable (see below), because two builds of one version
   can analyse differently: every build between two releases has the version of the last
   release;
3. `[workspace.sources]`: `directories`, `include_paths`, `root_relative_include_paths`,
   `run_extensions`, `case_insensitive_lookup`, `encoding`, `fallback_encoding`,
   `root_extensions`, `exclude`, and `[build].exclude`, each in its canonical form;
4. `[workspace.preprocessor]`: every field, in declaration order;
5. the content hash of each `[workspace.schema]` file, in order.

The executable is the one that runs the refresh, so a caller other than the `oxabl` binary
(the language server, the daemon) uses its own executable. On Linux oxabl opens
`/proc/self/exe`, which names the running file even when its path was replaced; elsewhere it
opens `std::env::current_exe()`. A build that is the same file shares a store with itself:
a release build and a debug build of one commit do not, because their bytes differ.

The hash is cached in `meta.binary_hash` with the stat of the executable. The hash is reused
when `size`, `mtime_ns`, `ctime_ns`, `ino`, `ino_high` and `dev` are equal and the stored stat
was not racy (the rule in [Steps](#steps), step 4). Otherwise oxabl reads the executable and hashes it
again, so a plan with no change does one `open` and `fstat` for this input. A refresh stores
the row again only when it hashed the executable again; that never moves the generation.

If oxabl cannot open, stat or read the executable, the identity takes a random value that no
stored identity equals. Every node is analysed again and the version alone is never trusted.

When the stored identity differs, the refresh deletes every `analyses` row and analyses all
nodes. It keeps `paths`, `files`, `listings`, `results` and `outputs`. Keys that come out
equal keep their results, so a new oxabl release that finds the same edges compiles
nothing.

### Steps

1. **Load.** Read `paths`, `files`, `listings` and `analyses` in one read transaction.
2. **Walk.** Walk `[workspace.sources].directories` with the shared walk primitive and
   `root_extensions`, minus `[workspace.sources].exclude` and `[build].exclude`. Each
   file found is a unit.
3. **Stat.** Stat every unit and every tracked path, in parallel with scoped threads. The
   files and absent paths of each stored observed closure are tracked paths too. For a
   present file, the stored hash is reused when `size`, `mtime_ns`, `ctime_ns`, `ino`, `ino_high`
   and `dev` are equal to the stored values **and** the stored stat is not racy. Otherwise oxabl
   reads and hashes the file. A different hash, or a change of presence, sets `changed_gen =
   G`.
4. **Racy rule.** A stat is racy when `observed_ns - mtime_ns < 2 s`. A file written in the
   same clock tick as the stat can change again without a new mtime. A racy entry is
   always hashed again at the next refresh. Directories follow the same rule.
5. **Listings.** Stat each listed directory. When `mtime_ns`, `ctime_ns`, `ino` and `ino_high` are equal
   and not racy, the listing is current. Otherwise list it again, and when the digest
   differs set `changed_gen = G`.
6. **Stale nodes.** A node needs analysis when it is new, when its `content_hash` differs
   from its file hash, or when an observation of it names a path or a listing that changed
   in this refresh. A path that is now absent and was read counts as changed. A file whose
   bytes changed and whose [token hash](#token-hashes) did not counts as changed only for a
   node whose analysis the cutoff rules do not keep.
7. **Analyse.** Analyse the stale nodes through one `SharedRun` on scoped threads with
   `edges_of_observed` (slice 1). The run reads files through a **snapshot file system**:
   for a file hashed in step 3 it serves exactly the bytes it hashed. A file that the run
   reads for the first time is read, hashed and added to the snapshot then. So the content
   hashes and the analysis agree, even when a file changes during the refresh.
8. **Close the graph.** Each class target of a new edge that is a source file and has no
   analysis is analysed too (repeat step 7 for those). Each new read or absent observation
   adds a `files` row from the snapshot.
9. **Settle.** When the snapshot read in step 7 finds that a file changed after step 3
   (its hash differs from the stored hash with an equal stat), mark it changed and go back
   to step 6. After three rounds, stop with exit code 3: `the workspace kept changing
   during the refresh`.
10. **Drop.** A node that is no longer a unit and that no edge reaches loses its `analyses`
    row. A unit that is gone loses its `observed` row. A `files` row whose `tracked_by` is
    now `0` is deleted.
11. **Commit.** Write all changes and `generation = G` in one `IMMEDIATE` transaction. When
    nothing changed, write nothing.

### Token hashes

A file that the refresh hashes also gets a token hash (`oxabl_pipeline::tokens`, which the
daemon's workspace pass also uses): BLAKE3, keyed with a key derived from the [analysis
identity](#analysis-identity), over the tokens of the decoded text. When the content hash of a file changes and its token hash does not, an
analysis that read the file is kept (step 6): an edit of a comment or of white space in an
include analyses none of its includers. The file still gets its new content hash and
`changed_gen`, so every compile key that holds it changes and its units compile again.

The hash covers:

- the kind and the bytes of each token, comments left out;
- between two tokens, the number of line ends and whether the gap is empty; a gap that
  holds a `~` or `\` line continuation is hashed whole. After the last token only whether
  the gap is empty counts: its line ends move no token, so a comment line added at the end
  of an include keeps the hash;
- every byte of a directive line (from an `&` word to the first line end that no `~`
  continues, or to the end of a define), because the preprocessor keeps the white space and
  the comments of a define value as text;
- whether the text holds a byte that did not decode or a `DEL`, also in a comment: a
  [class signature](compile-key.md#the-signature-extractor) refuses such a text, so an edit
  that adds or removes the first one analyses the class again.

A comment is left out only when no reader of the text sees it: a `/*` or `//` comment with
no `&` and no `{`, outside a directive line, and a `//` comment with no `/*` or `*/` in it.
Any other comment is hashed as a token.

A file has no token hash, and each edit of it analyses again what read it, when its text:

- holds `LINE-NUMBER` in any case, anywhere: `{&LINE-NUMBER}` expands to the line;
- holds a control byte other than tab, line feed and carriage return (it may read as
  encrypted), does not decode, or is not readable;
- holds a reference whose name holds a reference (`{&a-{1}}`), which can compute a name
  the text does not spell;
- holds a token that the lexer cannot read (an open string or comment at the end), a lone
  `{`, a `//` comment with no line end at the end of the file, or a string that the
  preprocessor, which knows only the `~` escape, ends elsewhere than the lexer;
- holds a reference (a token that starts with `{`) that touches a `/`, `*`, quote, `~`,
  `\` or another reference: its value could join that token into a comment, a string or an
  escape (`{&a}/* c */`);
- holds a directive line with an include file reference (a `{` that no `&`, digit or `*`
  follows): a define value that holds one expands the include where the define is used,
  perhaps inside a string, where the comments and the white space of the include are text;
- holds a directive line or an include reference whose text could expand to an open quote
  or comment where it lands: both kinds of quote, a string over a line end, a `~` or `\`
  that escapes anything but a line end, a comment marker or a `~` in an include reference,
  a `\` before a quote, a brace or white space in one, or a quote inside a quoted include
  argument.

A stored analysis that read a file whose token hash is equal is kept only when, also:

- the file of the node and every file it read have a token hash. A file without one could
  expand text that changes how the edited file reads (a define with an open quote before a
  comment), and the node's own file is one of them when the edit is in an include it reads;
- no `unmodelled` place it holds is in a file whose token hash is equal. The line ends
  between tokens are in the hash, so a line cannot move, but a column can (a longer comment
  before a statement on its line);
- neither the file of the node nor a file it read has a quote or a `~` in its canonical path (`{&FILE-NAME}` expands to the
  name that an include reference or a `RUN` wrote for it), and the `[workspace.preprocessor]`
  values are plain words.

A token hash made under another analysis identity never equals one made under this one, so
a hash is compared only with one that the same lexer made from the same decoding. A change
of the token hash rules therefore needs no new `STORE_FORMAT`: a new binary changes the
identity. A file whose stat did not change keeps its stored token hash, so after a change of
the identity the first edit of each file analyses again what read it.

The token hash costs one lex of each file that the refresh hashes: every file of a refresh
with no store, and only the edited files after that. A file that the analysis reads first
(an include) gets its token hash from the text that the analysis read.

A kept analysis can still differ from the one a new analysis would give in one way: the
preprocessor stops at `MAX_EXPANSION_BYTES` of expanded text, and a longer include could
pass that limit and make a new analysis degraded. The kept analysis is then the complete
analysis of a text with the same tokens, which is what the compiler reads, so it stays
correct.

### The observation set

The analysis of one node observes:

- **read**: each file whose bytes it read: the node, its includes at any depth, and each
  class or program source whose facts it took from the index;
- **absent**: each path it checked and did not find: the search path entries before the
  hit for an include, a class or a `RUN` target, and every entry for a name that did not
  resolve;
- **listed**: each directory that a case-insensitive lookup listed.

`oxabl_workspace` records these in an observing wrapper around the `FileSystem` trait. A
memoized index entry keeps the observations made while it was computed, and every node
that uses the entry adds them to its own set. Without that, the second node to use a
shared class would have an incomplete set, because the shared index reads the class only
once.

So a new file that now shadows an include (it appears in an earlier search directory) is a
change to an absent path, and every node that searched there is analysed again. The same
holds for a deleted include, a new class file and a renamed directory.

## Concurrency

- **One writer.** `oxabl build` takes an exclusive `flock` on `<state>/build.lock` before it
  opens the store for writing, and holds it to the end. The file holds the process id for
  the message. The kernel releases the lock when the process dies, so a stale lock is not
  possible. A build that ends unlocks the file before it closes it: a child that another
  thread forked meanwhile holds a copy of the descriptor until it execs, and a close alone
  would leave the lock taken for that long. A second `oxabl build` stops at once with exit code 3: `another oxabl build
  (pid 4711) holds .oxabl/build/build.lock`. `--wait-lock <seconds>` waits instead. A first build that runs
  with `--yield` is the exception: a second build without `--yield` stops it, and a second build with
  `--yield` waits for it with `--wait-lock`, or stops with exit code 3 without it
  ([The lock and `--yield`](../../build-output.md#the-lock-and---yield)).
- **Readers.** `oxabl build --plan` tries the lock without waiting. With the lock, it runs the
  refresh and commits it, and the next build starts from there. Without the lock, it runs
  the refresh in memory on a read snapshot and commits nothing. Its output is correct for
  the working tree either way.
- **One write connection.** In the writer process, one thread owns the write connection
  and takes write jobs from a channel. Parallel stages read through their own read-only
  connections. No transaction is open while a compile runs.
- **Output directory.** The output directory has its own lock file,
  `<output>/.oxabl-build.lock`, held for the whole build. Two workspaces that point at one
  output directory cannot build at the same time.

## Crash safety

Every write is in a transaction. WAL with `synchronous = NORMAL` can lose the last
transactions after a power loss, but it does not corrupt the file. Each loss is in the safe
direction, because the store never records a fact before it is true on disk:

| Lost write | Effect at the next build |
| --- | --- |
| A refresh | The stats are old, so the files are hashed again and the nodes analysed again. |
| A result | The unit has no result, so it compiles again or is fetched again. |
| A result delete (after a failure) | Not possible: the old outputs are deleted before the result changes, and the planner checks outputs. |

Output durability: the store records a result only after the outputs are at their final
paths. Results are committed in batches (every 500 units or every 2 seconds), on a thread
of their own so that no worker waits for a commit. Before each
batch commit, oxabl calls `syncfs(2)` on the output filesystem on Linux, or `fsync` on
each new output file elsewhere (on Windows, `FlushFileBuffers` through `File::sync_all`;
`files::flush_batch`). A rename or a delete of an output that another process holds open
retries 10 times, 20 ms apart, on Windows (`files::rename_replacing`). Windows has no
directory flush: NTFS journals the rename, so `files::sync_directory` does nothing there. A
committed result therefore never names an output whose bytes are not durable.

Nothing in the stage is synced file by file: the worker writes compiled outputs without
`fsync`, and the cache client installs fetched sets with `Durability::Caller`. The stage and
the outputs are on one filesystem in the normal case, so the one `syncfs` before the batch
commit covers both. When they are not, oxabl also calls `syncfs` on the stage filesystem
before it promotes the batch. A cold fetch of 30,000 files therefore costs a few `syncfs`
calls, not 30,000 `fsync` calls. Slice 7 measures promotion on a cold fetch and reports it.

## Memory and size

For about 28,000 files and an average of 300 edges and observations per analysed node:

- `analyses` blobs: about 28,000 x 300 x 2 bytes = about 17 MB.
- `files` rows including absent probes: about 80,000 rows, about 10 MB.
- In memory after load: the forward and reverse adjacency as `u32` arrays (CSR layout),
  about 70 MB.

Slice 2 measures the real numbers on the corpus and reports them in the pull request.
