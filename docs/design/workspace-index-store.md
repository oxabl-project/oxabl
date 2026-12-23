# The workspace index store

Status: implemented (issue #455), but for the usage file (step 6), which is a later step.

The daemon keeps the facts of the last workspace pass in memory (`docs/design/workspace-pass.md`). A copy of those facts on disk lets a new process start on an unchanged workspace and analyse no file.

One rule decides each choice below: a stale answer is the worst defect. Every doubt analyses again.

## The one idea

The store is not a second source of answers. The daemon reads it, builds a kept pass (`KeptPass`) from it, and runs the incremental pass on that kept pass. The incremental pass already finds what changed: changed, removed and new files, a file that appeared earlier on the include path, a changed map of `SHARED` producers. There is no second set of invalidation rules.

Two things follow. An old store is safe: it only gives the incremental pass more files to analyse. So the daemon does not need to write it after every edit.

## What is stored

For each file, the part that it gives to a pass. Never a tree and never source text.

- The rows of the graph (`FilePart`): subjects, edge kinds and spans, unresolved references, dynamic calls.
- The rows of the symbol search and the built-in uses.
- The inputs, as numbers in one table of paths, and the `SHARED` names when the pass scanned the file.
- No usage rows in this version ("Limits").

The table of paths has one record for each input:

| Record | Stored | Check at the start |
| --- | --- | --- |
| Text that was read | content hash, token hash | read the file, compare the hash, then the token hash ("Token-equal edits") |
| Existence only | nothing more | look for the path |
| Looked for, not found | nothing more | look for the path |
| Directory that was listed | hash of the sorted names and their kinds | list it, compare the hash |

The store holds no disk stamp. The loader takes a new stamp before each read or listing, as `Stamping` does, so the records in memory are the same as after a normal pass.

Each stored value is what the pass saw, never what the writer finds later. So `Stamping` records the hash of a listing when the pass lists the directory, before the lookup, as it takes the stamp. A record of a path that a buffer held has the hash of the buffer: when the buffer was not saved, the file on disk differs at the next start and is analysed again.

Not stored: the graph (`ReverseGraph::from_parts` joins it from the parts), the walk, what a watch says of a path, and the configuration. The second start resolves the configuration and walks as the first one does.

A file whose analysis failed, and a file that read a path that could not be read, are left out. The pass analyses them again.

## The key

The store is used only when all of these are equal to what the running daemon has:

- the identity of the build, made as the schema cache makes it (the version, and the size, times, inode and device of the executable);
- the canonical path of the workspace root;
- a hash of the fields of `ConfigKey`, without the usage flag, and of each other field of the resolved configuration that an analysis can read.

The key must cover everything that an analysis reads and that is not a record in the table of paths. It names every field of the configuration, so a new field is a decision there. The content of a file that the configuration loads is in the fields: the schema, and the .NET catalog (`[dotnet].catalog`), whose hash `ConfigKey` holds. The hash needs a canonical encoding: maps in sorted order. The test "a second start analyses no file" fails when it is not stable between two processes.

## Where

`<cache>/oxabl/index/<hash of the root>/`, where `<cache>` is the directory that holds the schema cache (`docs/overview.md`, "The schema cache"). The rules are those of the schema cache:

- off with `OXABL_INDEX_STORE=off`, and in a cache mode other than `developer` (so off when `CI` is set and `OXABL_CACHE_MODE` is not);
- `OXABL_INDEX_STORE_DIR` names another directory. A test build writes only there, so a test never writes to the home of the user;
- directory mode `0700` (on Windows a DACL for the user), not used when another user owns it or can write it; files mode `0600`; a link, a FIFO or a device is not read.

The store has names and paths from the code of the user, so the private directory also protects those.

The directory, the build identity, the hashed entry and the write through a temporary file are in `crates/oxabl/src/schema_cache.rs`. They move to a module that both caches use. `oxabl_daemon` owns the format and a trait with `load` and `store`; `oxabl` implements the trait and installs it, as it does for `SchemaCache`. A library user of the daemon has no store.

## The file

`<build>.facts` holds all of the above. The name has the build identity, so two builds on one root (the binary of an editor extension and the one on `PATH`) do not replace the store of each other.

The usage rows are a later step, in a file of their own (`<build>.usage`) that names the facts file it belongs to.

## The file is untrusted input

- The file is an entry of the cache directory module: a BLAKE3 hash of the key and the content, then the content, which starts with a magic value and a layout version.
- The codec is written by hand, like `crates/oxabl_schema/src/schema/codec.rs`: every count and length is checked against the bytes that remain, every id against the size of its table, every span against order.
- `decode` gives `None` for anything it does not fully understand. It does not panic.
- A file larger than 256 MiB is not read and not written.
- A fuzz target, `fuzz/fuzz_targets/index_store.rs`, runs `decode`.

A damaged, short or foreign file costs one cold pass and nothing else.

The hash finds damage, not an attacker who runs as the user. The store trusts every process of the user, as the two other caches do.

## When it is read

Before the first pass of a session. `oxabl/reindex` reads no store: it analyses every file and then writes a new one. A session that asks for the usage reads none. A change of the configuration or the schema gives another key, so the next start is cold.

The step "for each input, has it changed" must run on the analysis threads for a loaded pass. One thread is too slow (table below).

## When it is written

After a pass that the daemon stored, on a thread that no request waits for. The thread holds the `Arc` of that pass, which does not change.

- After a pass that analysed every file: at once.
- After another pass that analysed a file: 30 seconds after the last such pass, and at the end of the process. A process waits at most 10 seconds for its writes before it exits, so a slow disk loses them.
- After a pass that analysed nothing: not at all.
- One write at a time in a process. A newer pass of a root replaces the one of that root that waits.
- Not with less than 1 GiB free on the file system of the store. This is asked on Unix only: on Windows the question needs a new dependency.

The write goes to a temporary file with a random name, then a rename. Two daemons on one root need no lock: the last rename wins, and each file is whole and checks itself. On Windows a rename over an open file can fail; the write is then skipped.

## Old stores

At each write, also one that the free space rule skips: keep the two builds of this root that were used last, remove the directory of a root that was not used for 30 days, and remove the oldest other roots while all stores together exceed 2 GiB. A temporary file that is a day old has no writer and goes too. A read sets the time of a file, so a root that only is read stays. Only files with the names above are removed, in a directory with the name of a root that is private to the user, and a directory only when it is empty after that. One removal looks at 4,096 roots at most.

## The warm start: hash every file

The issue proposes to compare size and modified time first and to hash only the files whose time moved. This design hashes every file that was read.

Size and modified time miss a file with new content and an old time: a restored backup, `rsync -a`, `cp -p`, an archive. The full stamp of the daemon also has the change time and the file identity, which those tools cannot set (measured on btrfs: a same-size replacement with the old time changed both). Some filesystems have no true change time or stable identity (FAT, exFAT, some FUSE mounts, a Windows drive in WSL). A hash depends on none of this.

The cost for 14,380 files (213 MB):

| Check | In the page cache | After the page cache was dropped |
| --- | --- | --- |
| `stat` of each file | 18 to 22 ms | not measured |
| Read and hash, 1 thread | 195 to 700 ms | 3.8 to 12.3 s |
| Read and hash, 8 threads | 28 to 52 ms | 1.4 to 1.7 s |

In the page cache the safe way costs about 30 ms more. After a reboot it costs at most the time in the last column, and a cold pass would read the same files.

## Measurements

The workspace is `scripts/bench/gen-workspace --preset erp`: 10,386 root files, 25,153 input paths (13,431 reads, 11,722 looked for and not found), 607,582 input references, 55,882 symbol rows, 904,360 edge rows. A release build on a 24-thread Linux machine that other work loaded heavily (load average 12 to 60), so read the times as upper values. The sizes come from a temporary encoder of the same facts, not from a codec that exists.

Size of the facts:

| Part | Bytes |
| --- | --- |
| Edge rows, unresolved references, dynamic calls | 17,981,918 |
| Input ids and `SHARED` names | 2,739,049 |
| Table of paths | 1,851,537 |
| Symbol rows | 1,428,613 |
| All | 24,001,117 |

For each file the facts take 1.9 KB at the median, 4.3 KB at the 90th percentile, 6.2 KB at the 99th and 21.8 KB at most.

The usage rows (151,598 file rows, 372,884 units, 753,725 effects, 1,507,450 fields, 2,899,846 tables) add about 139 MB. This is a model (a fixed size for each row), not an encoding.

A full pass:

| Part | Wall time |
| --- | --- |
| Analyse | 2.3 to 3.4 s |
| Install | 0.35 to 0.6 s |
| Finish | 0.23 to 0.4 s |
| All | 3.1 to 4.5 s (38 to 56 s of user CPU) |
| All, with usage rows | 6.9 s |

An incremental pass that walks the workspace takes 0.3 to 0.4 s (up to 1.1 s under load).

The store:

| Step | Time |
| --- | --- |
| Encode the facts | 176 to 330 ms |
| BLAKE3 of the file | 5 to 7 ms |
| Write and rename | 9 to 27 ms |
| Decode (estimate: the time of a deep copy of the facts) | 80 to 140 ms |

The times of the store table are of the temporary encoder. The file of the codec is 20.9 MB.

The warm start, measured with a release build on the same machine and workspace: the time of the first find references request of a new `oxabl lsp` and its daemon, three runs for each row. Other work loaded the machine very heavily (load average 44 to 70), so read the times as upper values.

| Start | Wall time | CPU time of the daemon | Peak RSS |
| --- | --- | --- | --- |
| No store, files in the page cache | 4.9 to 6.8 s | 42 to 46 s | 583 to 627 MiB |
| Cold with a store, which it writes, files in the page cache | 4.6 to 6.1 s | 41 to 47 s | 639 to 651 MiB |
| Warm, files in the page cache | 0.74 to 0.99 s | 1.5 to 1.8 s | 443 to 482 MiB |
| No store, page cache dropped | 3.3 to 6.3 s | 44 to 47 s | 591 to 795 MiB |
| Cold with a store, page cache dropped | 4.2 to 7.4 s | 45 to 51 s | 593 to 750 MiB |
| Warm, page cache dropped | 0.80 to 1.02 s | 2.0 to 2.1 s | 422 to 550 MiB |

A warm start gave the same answer as a cold pass in each run. "Page cache dropped" is `posix_fadvise` with `DONTNEED` on each file of the workspace and of the store (checked with `fincore`): the names and attributes of the files stay in the memory, so a start after a reboot can take longer.

No compression in the first version, which needs no new dependency. An earlier text form of the facts (28.7 MB) became 3.0 MB with zstd level 3. The compressed size of the binary form is not measured.

## Limits

- The store holds no usage rows, so a session that asks for the usage analyses every file at its start, as with no store. On the workspace of "Measurements" the rows add about 139 MB to the 24 MB of the facts.
- A process that a signal ends can lose its last write. The older store is then checked against the disk like any other.
- A file that is written twice during one pass can give two analyses two texts; the record keeps the first hash (`docs/design/workspace-pass.md`, "Fail closed"). When the file then returns to the first text, no check sees it. This is so in memory today, and the store keeps it across a restart. `oxabl/reindex` clears it.
- Partial answers before the first pass ends are not part of this design.

## Tests

Through `oxabl lsp`, with the counts of `OXABL_TEST_PASS_COUNTS`:

- a second start on an unchanged workspace analyses no file and gives the same answers as the first;
- a changed program, a changed include, a removed file, a new file, a new include earlier on the include path, and a same-size rewrite with the old time each analyse what a running daemon analyses;
- a changed `oxabl.toml`, `.df` file, .NET catalog, and another build (a copy of the binary) each give a cold pass;
- an empty store, a truncated one and a changed byte each give a cold pass;
- `OXABL_INDEX_STORE=off` and `CI` write nothing;
- a change waits for its write, and the end of the process or the end of the delay writes it;
- the removal of old stores, the two builds of a root, the limit of all stores, and the free space rule.

`OXABL_TEST_INDEX_STORE_DELAY_MS` and `OXABL_TEST_INDEX_STORE_FREE_BYTES` set the delay and the free space in a test build.

In the simulation tests (`crates/oxabl_daemon/tests/integration/dst/`): a restart is a new step, and the pass that follows it equals a full pass from the same files.

## Steps

One commit for each.

1. The .NET catalog in `ConfigKey`, with a test.
2. The cache directory rules as a module that the schema cache and the store use. No change of behaviour.
3. The codec of the facts, its round-trip test and the fuzz target.
4. The load before a full pass, on the analysis threads, and the black-box tests.
5. The delay of the writes after an incremental pass, and the removal of old stores.
6. The usage file (later, not in the first version).
7. The measurement of the warm start, and the docs (`docs/overview.md`, `docs/design/workspace-pass.md`, `docs/agents/architecture.md`).

## Later users

`oxabl mcp` connects to the workspace daemon as `oxabl lsp` does (`docs/design/mcp-server.md`), so it gains the warm start with no code of its own. `oxabl build` has its own SQLite store with token hashes and compiler results (`docs/design/build-tool/store.md`); one store for both is a later decision. `oxabl check` analyses every file that it reports on, because the store holds no diagnostics; it could use the graph only to choose which files a change reaches.
