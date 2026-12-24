---
title: "oxabl build: where the time of a plan goes, and what to change"
status: proposed
date: 2026-12-14
---

# Where the time of a plan goes, and what to change

Part of [the oxabl build PRD](../build-tool.md). This file measures the claim of issue #913
that on-save validation takes 2 to 4 s on a workspace of several million lines. It says
which parts of #913 (the single-file local cache, the flat store that replaces SQLite) and
of #914 §4 (a dependency-only scanner for the refresh) the numbers justify, and in which
order to do them. Each stage below ships alone and has a benchmark that gates it.

## The input and the method

- Workspace: `scripts/bench/gen-workspace --preset erp` (14,380 files, 10,386 units,
  5.49 M lines, 213 MB; [performance.md](../../performance.md#the-erp-preset)).
- Workers: the fake AVM (`crates/oxabl_fake_avm`), 8 workers, through a
  `--config-overlay` that sets `[build.workers].command`, `proversion = "12.8"` and
  `[build].output`. Its `--env` file names one database `app` with a `db` record.
- Machine: 12 threads, btrfs on NVMe, Linux 7.3. No syscall hook: `openat` costs 3.4 to
  3.7 µs a call and `openat2` 4.1 µs, and no `perf` profile shows a `__bpf_prog_enter` or
  `trace_syscall_enter` frame.
- Binary: release, `-C force-frame-pointers=yes`, line tables.
- Wall times are `hyperfine -N` means at a load average under 2.5. A second agent shared
  the machine for part of the work, so CPU comparisons use instructions (`perf stat`) and
  task-clock, and say so.

The editor runs `oxabl build --root R --events --wait-lock N --report X --files <saved>`
on save (`clients/vscode/src/buildToolModel.ts`), so the numbers below cover both `--plan`
and a build.

## The numbers

| Case | Wall | CPU |
| --- | --- | --- |
| Plan, no store (cold) | 5.4 to 5.8 s | 54.6 s user, 284 MB RSS |
| First build (10,386 compiles with the fake AVM) | 9.4 s | 50.4 s user |
| Plan, no change | 190 ms | 239 ms task-clock |
| Build, no change | 265 ms | 474 ms task-clock |
| Plan after a comment added to a leaf include (1 includer) | 209 ms | |
| On-save build of that includer, 1 compile, 1 cache store | 315 to 381 ms (292 ms of it before the compile) | |
| Plan after a comment added to `inc/hot/h0.i` (5,037 includers) | 4.23 s | 41.5 s user, 290 MB RSS |
| Plan, store present but no result (never built) | 100 ms | |

The rows "no change" and "leaf include" include the fix of [stage 0](#stage-0-the-declared-name-done).

So the claim holds in three cases, and in no other:

1. A plan with no store: 5.4 s. This also happens once after each new `oxabl` binary,
   because the analysis identity holds the hash of the executable
   ([store.md](store.md#analysis-identity)).
2. An edit of a file that thousands of units include: 4.2 s, all of it analysis.
3. A loaded machine. The first measurements of this work were made on another host under a
   load average of 5 to 36 and gave 0.7 to 1 s for a plan with no change.

An edit that reaches few units costs about 0.2 s for a plan and 0.3 s for an on-save
build, on 5.5 M lines.

### A plan with no change

Phases from `perf record` timestamps (20 kHz, all threads), in order:

| Phase | Code | Wall |
| --- | --- | --- |
| Start, open the store, load the results | `Store::open_writer`, `Reading::results` | 25 ms |
| Load paths, files, listings and observed closures | `Reading::load` | 30 ms |
| Configuration, analysis identity, executable hash | `refresh::identity`, `refresh::binary` | 6 ms |
| Walk the source directories | `refresh::walk::walk_units` (one thread) | 30 ms |
| Stat sweep | `Files::probe_all` (parallel) | 15 ms |
| Load and decode every analysis | `Reading::analyses`, `StoredAnalysis::decode` | 32 ms |
| Assemble the outcome | `refresh::assemble` | 14 ms |
| Place the units | `key::layout::skips` | 10 ms |
| Decide | `plan::decide`, `Stored::reasons`, `Graph::closure` | 27 ms |

SQLite and the blob decoding take about 82 ms of 190 ms (43%). The rest is the walk (30 ms),
the stat sweep (15 ms) and the in-memory work of the refresh and the planner (about 60 ms).
A plan with a store and no result takes 100 ms, because it decodes no analysis and decides
nothing (`Request::need_graph` is false, `plan/run.rs`, `widen`).

Instructions (callgrind, user space, 1.26 G in all): `Reading::load` 18%, decode of the
analyses 12%, `Reading::results` 10%, `walk_units` 13%, `PathMap::canonical` 9%,
`plan::decide` 8%, jemalloc `realloc` 10% (mostly the row and blob vectors of the load).
The kernel adds 0.43 G instructions: 27,374 `statx` (11,727 of them absent paths), 23,855
`newfstatat` and 2,563 `openat` (`strace -c -f`).

### What runs side by side

The phases in the table ran one after the other. Since 2026-12-24:

- The walk runs beside `Reading::load` (`refresh::session`).
- `Reading::analyses` and the decode run beside the stat sweep, when the request needs the graph or the keys.
- `plan::decide` judges the units on the threads of `refresh::parallel`, so the stats of the outputs are spread over them.
- A compile key is encoded once for the key and its section digests (`key::compile_key::identity`).

On the `erp` preset, on another machine (24 threads) under a load average of 14 to 18, mean of two medians of 7 runs: a plan with no change went from 262 to 184 ms, a build with no change from 414 to 296 ms, and an on-save build of one changed unit from 460 to 333 ms. The instructions of that last build went from 2.61 G to 2.22 G. The CPU time did not go down: the threads compete on a loaded machine.

With the load and the analyses behind other work, a flat file could save little more than the time of `Reading::results`, which runs alone. SQLite and `rusqlite` are 11% of the instructions of the one-unit build.

The editor starts the build of a save at once. Only a save that follows another one within `oxabl.build.debounce` (500 ms) waits ([vscode-extension.md](../vscode-extension.md#coalescing)).

### An edit of a widely included file

The 5,037 includers of `h0.i` observed it, so each is analysed again
([store.md](store.md#steps), step 6). CPU samples of that plan: preprocessing and lexing
13.5%, `Parser::parse_program` 34%, `oxabl_semantic::analyze` (resolve) 32%, the rest the
facts of the index and the store. About 10 of the 12 threads are busy for 4 s.

The edit was a comment, which cannot change the edges or observations of an includer. Their
compile keys change anyway, because a key holds the content hash of every closure
file ([compile-key.md](compile-key.md)). The analysis is the waste; the rebuild is correct.

### The local cache

`cargo run --release -p oxabl_build --example local_cache_harness -- <new dir> <n>` stores
N sets of two files (12 KB of r-code and 4 KB of XREF), fetches them twice, fetches one,
and stores one set over the limit (eviction to 45% of the total) and one under it. On
btrfs, load average 4:

| Operation | N = 1,000 | N = 10,000 |
| --- | --- | --- |
| Store (one uploader, batches of 500) | 459 ms | 2,176 ms |
| Store again, all present | 1 ms | 9 ms |
| Fetch all (8 readers) | 22 to 28 ms | 723 to 728 ms |
| Fetch one | 0.19 ms | 0.21 ms |
| Store one over the limit (walk all, delete 55%) | 295 ms | 1,419 ms |
| Store one under the limit | 18 ms | 49 ms |

A first run at a load average of 6 took two to six times longer (store 10,000 in 4.1 s,
fetch in 1.5 s, eviction 1.7 s). The time of "store one" is mostly `syncfs`, which flushes
every dirty page of the file system, including the pages of other processes: 13.6 ms a
call on average under `strace`. A run of 10,000 makes about 29 `openat`, 20 `mkdir` (12
of which fail on an existing directory) and 2 `FICLONE` calls a set.

On the save path the cache costs one store of one set (one `syncfs`) and, on a hit, one
fetch of one set: under 50 ms together. A fetch of thousands of sets happens after a
branch switch, and eviction happens at the end of a build that passed the limit
(`accounting.rs`, `evict`). Eviction reads every manifest, so its cost grows with the
number of entries, not with the number it removes: at 20 GiB and 16 KB a set, the default
limit holds about 1.3 M entries, and the walk at the measured 140 µs an entry would take
minutes under the cache lock.

## What the numbers justify

| Proposal | What it would remove | Verdict |
| --- | --- | --- |
| #913 Part 2, flat SoA+CSR file in place of SQLite | At most the 82 ms of load and decode of a plan with no change. The walk, the stat sweep and the planner stay. | Not justified now. See [below](#why-not-the-flat-store). |
| #913 Part 2, graph kept in memory by the daemon, dirty set from a watcher | The load (82 ms), the walk (30 ms) and the stat sweep (15 ms): all of the O(workspace) work before the planner. | Justified as stage 3, with SQLite kept as the store on disk. |
| #913 Part 1, single-file ring cache | Some of the per-set file system calls of a batch fetch, and the O(N) eviction walk. | Not justified as written. Fix the eviction walk alone (stage 2). |
| #914 §4, dependency-only scanner | Up to 66% of a re-analysis (parse and resolve). | Justified only after stage 1, and only with a superset test. Stage 4. |
| Early cutoff on an edit that leaves the tokens equal | All of the re-analysis after a comment or blank-line edit of an include. | Justified: stage 1. |

### Why not the flat store

The flat file would make the load faster, and nothing else. A plan with no change would go
from about 190 ms to about 110 ms, not to the 100 ms target of #913, because the walk, the
stat sweep and the planner do not depend on the store. A resident graph removes the load
entirely, so once stage 3 is done the file format matters only when the daemon starts.

The costs are real:

- **Crash safety.** SQLite in WAL mode gives atomic commits and a snapshot reader for a
  plan that runs without the lock ([store.md](store.md#concurrency)). A dual-superblock file
  must give both, on Linux and NTFS, and must be crash-tested again.
- **Versioning.** Each change of a section is a new `STORE_FORMAT` and a new row in
  `crates/oxabl_build/tests/store_format.rs`; the fingerprint test would have to hash the
  section layout instead of the DDL.
- **Windows.** An image that another process reads while a writer replaces it needs the
  rename and sharing rules of `files::rename_replacing`; SQLite already handles this.
- **Small writes.** A build commits its results in batches, every 500 units or 2 s
  ([store.md](store.md#crash-safety)), and a refresh writes only the rows that changed. A
  flat image must be written again whole for each commit, or carry a log of its own.

### Why not the ring cache

- The ring evicts in write order, not by last use. An entry that every build fetches dies
  as soon as the ring wraps, unless the cache adds the promotion that #913 calls optional.
- One damaged superblock or index makes every entry a miss at once; a damaged directory
  entry today loses one set ([cache.md](cache.md#read)).
- It gives up reflinks and hard links when it stores (`local/place.rs`). On btrfs and XFS a
  store is now a reflink, and on one NTFS volume a hard link; in a ring it is a copy of
  every byte.
- The verification rules do not change either way. V1 to V3 run before the uploader takes
  a set ([cache.md](cache.md#verification)), and the remote cache sits behind the same
  `ArtifactCache` seam, so neither is an argument for or against the ring.
- The save path costs under 50 ms in the cache today. The costs worth removing are the
  eviction walk and the `syncfs` of a large shared file system, and neither needs a new
  layout.

## The stages

### Stage 0: the declared name (done)

`key::layout::read_declared` read every class unit whole, decoded it with
`String::from_utf8_lossy` and lexed it whole with `tokenize`, on every plan and every
build, to find the name in its `CLASS` statement. That was 59% of the instructions of a
plan with no change. Now `declared_name` lexes only as far as the statement
(`oxabl_index::declared`), and `read_declared` reads and decodes the first 4 KiB, cut at a
line end, and reads the rest only when the head shows no statement (the rule that
`oxabl_index::search::search_base` already uses).

| Plan with no change | Before | Lazy lex | Lazy lex and head read |
| --- | --- | --- | --- |
| Instructions, user | 2.80 G | 1.43 G | 1.24 G |
| Task-clock | 457 ms | 271 ms | 239 ms |
| Cycles | 1.82 G | 1.08 G | 0.95 G |
| Wall | 212 ms | 194 ms | 190 ms |

A build with no change goes from 4.02 G to 2.46 G instructions, from 686 ms to 474 ms of
task-clock, from 66 ms to 44 ms of `keys_ms` in its report, and from 279 ms to 265 ms of
wall time. The peak heap does not change (58 MB, heaptrack with the system allocator). The
number of allocation calls grows by 2% (998,638 to 1,019,887), because the token buffer of
`declared_name` now grows as it lexes; the bytes allocated fall by the size of every class
unit and two token vectors of it.

Gate: `crates/oxabl_index/tests/declared_head.rs` (the bytes lexed for a class named at its
top) and the tests of `key::layout` (the bytes read, and the same answer as the whole text
wherever the header is).

### Stage 1: no re-analysis when the tokens of a file are equal (done)

Done in `oxabl_pipeline::tokens` (shared with the daemon's workspace pass) and `refresh/cutoff.rs`, with `STORE_FORMAT` 8 (`files.tokens`); [store.md](store.md) has the rules. One change to the plan below: the line ends after the last token count only as empty or not, so a comment line added at the end of an include keeps its token hash. The plan after a comment line in `inc/hot/h0.i` on `erp` went from 4.2 to 4.8 s to 0.254 s (196.8 G to 3.07 G instructions, peak heap 143 MB to 62 MB). A plan with no change costs 0.8% more instructions. A plan with no store costs 8.7% more instructions and 2.9% more wall time, because it lexes each file once more. The first edit of a file after a new binary is not cut off, because the token hash is keyed by the analysis identity. The gate is `scripts/bench/build-plan.sh` (`hot-comment`), and the tests are in `crates/oxabl/tests/build_tests/build_plan_cutoff.rs`.

The plan as written before the work:


Store a second hash for each file: the hash of its tokens without comments, with the
number of line ends between two tokens. When the content hash of a file changes and its
token hash does not, the refresh does not count it as changed for the analyses that
observed it (step 6 in [store.md](store.md#steps)). The file still gets its new content
hash and `changed_gen`, so every compile key that holds it changes and the units rebuild
as now.

- It needs `STORE_FORMAT` 8 (a column of `files`) and a new row in `store_format.rs`.
- The token hash is computed only for a file whose content hash changed: one lex of the
  edited file.
- A file whose text uses `{&LINE-NUMBER}` gets no token hash, because its expansion depends
  on its line numbers. So does a file that oxabl reads as encrypted.
- A stored analysis holds positions (`unmodelled` holds `file:line:column`). After a
  cutoff these can be stale. Either the cutoff leaves out a unit whose analysis holds a
  position in the edited file, or the positions are kept by token index. The first is
  simpler; take it.
- Test: a black-box test through `oxabl build --plan` that a comment added to an include
  analyses no includer (a test-build count of analyses, as `OXABL_TEST_PARSES` does) and
  that an edit of one token analyses all of them.

Gate: the plan after a comment in `inc/hot/h0.i` on `erp` takes less than twice the plan
with no change (from 4.2 s to under 0.4 s). A new bench measures it, or the harness of
`scripts/bench/` grows a case.

### Stage 2: eviction without a walk

Keep one small index file of the local cache under its lock: key, bytes and last use of
each entry, written when an entry is stored and updated in batches on a hit. Eviction
reads the index, sorts it and deletes the oldest entries. A missing or damaged index is
rebuilt from the manifests, as `size` is now. Entries, manifests, reflinks and the
quarantine stay as they are, so stage 2 needs no new cache version.

Gate: the harness at N = 10,000 and N = 100,000. Eviction costs O(removed) file system
operations plus one read of the index, and it takes less than 10% of the time of the walk
it replaces.

### Stage 3: the resident graph

The daemon (`oxabl_daemon`) keeps the loaded graph, the file rows and the results of the
workspace in memory and takes the dirty set from its file watcher and from the files the
editor saves, as #913 Part 2 steps 1 to 3 propose. It falls back to the walk on start and
on a watcher overflow. SQLite stays the store on disk and the snapshot for a plan from the
command line; the daemon commits to it as `oxabl build` does now.

Risks: the dirty set must never miss a change. The watcher drops events on overflow,
inotify does not see a change that another host makes on a network file system, and
ReadDirectoryChangesW reports a rename in two events. Each of these must fall back to the full stat sweep, and a
test must show it for each.

Gate: a plan with no change, and a plan after an edit of a leaf include, through the
daemon on `erp`, under 50 ms.

### Stage 4: the dependency-only scanner

Only when edits that change tokens in widely included files still cost seconds after
stage 1. The scanner of #914 §4 must give a superset of the edges and observations of the
full analysis for every unit; a smaller set means a stale build that nothing reports.

Gate: a differential test over the `erp` preset and over a large real-world codebase kept
outside the repository: for each unit, the scanner's edges and observations contain the
full analysis's. Then the hot-include plan with a code edit must take less than half of
its time before.

## What stays open

- Real r-code sizes, to place the default limit of 20 GiB in entries. The harness uses
  16 KB a set.
- The `syncfs` cost on a busy file system is the largest part of a one-set store. A
  `sync_data` of the files of the batch could cost less there; measure before changing.
- `walk_units` is one thread. It runs beside the load, which takes about as long, so a parallel walk saves little until the load is shorter. The parallel walk of `oxabl_workspace` is other work; when it lands, measure the plan again.
