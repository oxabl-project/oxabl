# The workspace pass after an edit

The daemon keeps one workspace pass for each workspace root: the reverse
dependency graph (`ReverseGraph`), the dynamic calls of the workspace and the
rows of the symbol search. Find references, the call hierarchy, the reference
lenses, `oxabl/impact` and `workspace/symbol` read it. A full pass analyses
each file of the workspace one time. On the generated `erp` workspace (10,386
roots) it costs about 80 CPU seconds.

This document tells how the daemon keeps that cost away from an edit.

## When a pass runs

A request runs a pass when the stored pass is not current
(`ensure_workspace` in `crates/oxabl_daemon/src/methods.rs`):

- The configuration or the schema of the session changed. The pass is full.
- An open buffer changed. The pass runs only when the buffers now give other
  text for a file that the pass read or looked for (below). Else the stored
  pass stays and the daemon marks it current.
- A file changed on disk (the stamps of the freshness check). The pass
  analyses only the files that changed and the files that read them.
- `oxabl/reindex`. The pass is full.

The first pass of a session starts from the facts that an earlier process stored, when there are any. It is then an incremental pass, which finds what changed since (`docs/design/workspace-index-store.md`).

A `workspace/didChangeWatchedFiles` event starts a pass only through these
rules. The server registers plain globs, and a client such as VS Code applies
them to every workspace folder, so the server of one folder also gets the
events of the other folders. The server drops an event for a file that the
session does not read (`WatchScope` in `crates/oxabl_lsp/src/watch_scope.rs`).
It keeps an event when the path is:

- under the workspace root;
- under an include path, a `.df` file or schema directory, or a directory of
  `[workspace.sources].directories`, also when it lies outside the root;
- an `oxabl.toml` in the root or in a directory above it;
- a file that an analysis read (an indexed file or an include), an open buffer,
  a file in the directory of an open buffer, or an include of an open buffer.

A known boundary: with `root_relative_include_paths = ["."]`, a class file whose
package segments name the directories of the workspace root itself (`CLASS
alpha.Foo:` in `<parent>/alpha`) searches from the directory above the root. A
file that only the workspace pass reads there, and no open buffer, is not a
place, so its event is dropped. Making `["."]` keep every event would defeat
the filter for the common setup.

A client that declares no root, and a configuration with a
`root_relative_include_paths` entry that is absolute or leaves the directory of
its file, keep every event. Without this filter, a `.df` or `oxabl.toml` event
of a sibling folder re-resolved the configuration, republished the diagnostics
of every open buffer and made the next pass full.

The list of the files of the workspace comes from a walk (below, "The file
list"), or from the pass before.

A pass that completes after a buffer moved is not dropped when the pass read
every file as the buffers give it now.

## The parts of a pass

Each file gives one part to a pass (`crates/oxabl_daemon/src/pass.rs`):

- its rows of the graph (`oxabl_pipeline::FilePart`): the subjects it depends
  on, with the kind and the span of each edge, the references it could not
  resolve, why its edge set is incomplete, and its dynamic calls;
- its rows of the symbol search, which the pass keeps one by one and shares
  with the next pass (a row of a file that was not analysed again is not
  copied);
- its built-in uses (`Semantic::builtin_uses`): the types and the member rows of
  the catalog that its analysis minted a symbol for, each list sorted, for find
  references of a built-in name. A file with no built-in use keeps nothing for
  them; a file with some keeps 4 bytes for each. The pass makes no index of them:
  the first search for a built-in name after the pass sorts the pairs (id,
  file) of the kept parts once (`KeptPass::builtin_holders`), and an edit that
  makes a new pass makes a new index at its first search;
- its inputs: the paths that its analysis read, the paths it looked for and
  did not find, and the directories it listed;
- when the pass built the map of `SHARED` producers (below): the `SHARED` names
  the file produces, and the inputs of its scan, added to its inputs.

The pass reads through an `ObservingFileSystem`, which records the inputs of
each analysis. That includes the include files at any depth and the class and
program files whose facts the analysis took from the index, also when the
index read them for another file. A layer under it keeps, for each path read,
the hash (BLAKE3) of the text and the disk stamp before the read.

The daemon keeps the parts of the last pass. `ReverseGraph::from_parts` joins
them into the graph that `ReverseGraph::build_with` gives for the same text.
The daemon also keeps the graph of the last pass. After an edit,
`ReverseGraph::updated` starts from that graph and replaces the rows of the
files that were analysed again, and of the files that are gone, in the lists of
only the subjects that those files name now or named before. Every other list
of rows is shared with the earlier graph. The graph is equal to the one that
`from_parts` gives (`an_updated_graph_is_the_graph_of_the_whole_join` compares
them after 300 edits). When two files have one normalised path, the join is the
whole join.

The graph names each file by a `GraphFileId`: the place of its path in one
table of the graph, which is sorted in the order of `cmp_paths` and has no
repeats. The order of two ids is therefore the order of their paths, and the
rows of a subject, the sets of a search and the sorts of an answer work on
integers. A path appears only when the graph answers a caller
(`ReverseGraph::file_path`, `ReverseGraph::dependents`). The lists of rows are
shared with the earlier graph only when both graphs have one table of files.
When a file is added or removed, `updated` gives each row the id of the same
path in the new table, and drops the rows of a file that the new table lacks.

### The map of `SHARED` producers

A pass builds the map of `SHARED` producers on the first question of any
analysis (`DeferredProducers`), and not before. A pass in which no file asks
for a producer never scans the files for `SHARED` names. The pass gives the
map its own scan of each file (`DeferredProducers::with_scan`), so it keeps the
names and the inputs of each scan.

- When the pass built the map, each kept part has its `SHARED` names and the
  inputs of its scan. The next pass scans the files it analyses again, and
  compares the map with the kept one.
- When the pass did not build the map, no analysis read it, so no kept part
  depends on it. The next pass gives its analyses a new lazy map. When one
  asks, the pass scans every file, and keeps the names and the inputs for the
  next pass.

### The table of paths

Each input is a path with a record of what the pass read there: the hash of
the text, its token hash (below, "Token-equal edits") and the disk stamp,
that the path was looked for and not found, or the stamp of the directory when
it was listed. The records are kept for the paths that a kept part reads and
for no others. The pass cuts the table to those paths before it checks the
inputs and when it ends, so:

- a record of a path that no kept file reads cannot go stale. Such a record was
  not checked, and a later file that read the path again would have taken the
  hash of text that is gone as the hash of what it read;
- the table has at most one record for each input of a kept part. It does not
  grow with the paths that edits read once and forgot, such as the include
  candidates of a name that was typed and removed.

The table is shared between passes while no path comes or goes, and the
records are shared one by one, so a pass does not copy the paths or the stamps.

## The file list

The files of a pass are the files that a walk of the workspace finds. The list
is part of the kept pass (`KeptPass::files`, shared with `Arc`). A pass that
follows a move of the buffers (`Refresh::IfMoved`) keeps the list of the pass
before when all of these are true:

- a client watches the files. The language server registers
  `workspace/didChangeWatchedFiles` for a client that announced
  `workspace.didChangeWatchedFiles.dynamicRegistration`, and counts the client
  in its session (`Session::watch_files`) once the client confirms the
  registration. A client that cannot register a watch, refuses it, or never
  confirms it sends no event, so nothing tells a pass that its list is stale,
  and each pass walks. The count ends when the server detaches (including on
  unwind via `Drop`);
- the walk that produced the list met no symbolic link below the root
  (`KeptPass::walk_met_link`). Client file watchers do not reliably follow
  symlinked directories and `WatchScope` drops events spelled with paths outside
  the root, so a tree with a symlinked entry below the root always walks;
- the watch names every extension of the root files. It has one glob for each
  of `oxabl_workspace::ROOT_EXTENSIONS`. A configuration with another
  `root_extensions` entry makes each pass walk. The globs are the same for
  every configuration, so a change of the configuration needs no new
  registration;
- no client said that a file was created or deleted since the pass before. The
  language server counts each such event of `workspace/didChangeWatchedFiles`
  (a created or deleted file, or a folder, whatever its name) in
  `Session::note_files_changed`. A stored pass that was taken before the event
  is not current, so the next request that checks for a current pass runs a
  pass that walks, with no edit in between;
- the pass reuses the configuration of the pass before (the same
  `Arc<PipelineConfig>`), so the extensions of the root files are the same. A
  change of the configuration walks. The configuration key decides whether the
  pass is full;
- the pass is not full.

The first client that watches moves the epoch, because the daemon heard no
event before it, so the pass that follows walks.

A pass that `reference_graph` forces because its freshness check found the
index stale (`Refresh::Again`) walks. Only the requests that call
`reference_graph` check freshness: find references, the call hierarchy and the
reference lenses. The other requests (`workspace/symbol`, `oxabl/impact` and
the includer contexts) run `ensure_workspace` and read the pass as it is, so
they see a file that came or went through an event only.

A content change needs no walk: see "Quiet passes".

A file that came with no event, from a client that watches the files, is not in
the pass that follows a move of the buffers. It is found by the freshness check
of a references request. A watch also has startup and delivery latency: a file
created while the client is setting up its watcher or right before an edit may
miss that pass, and the pass that the event makes stale walks. A file with an
extension that differs from the glob in its letter case (`A.P`) is also in the
walk and not in the watch of a client that matches globs by case.

A file that went without an event heals on the next pass that runs: its input
reads as moved and no longer exists on disk or in the open buffers, so the pass
drops it from the kept list, removes its graph edges and symbol rows, and does
not leave it counted as unanalysed.

A kept list also makes the pass cheaper in two places. `incremental_pass`
compares the new list with the old one by pointer, and `KeptPass::start` does
not look up each kept entry in the new list.

## The next pass

1. Take the list of files: walk the workspace, or keep the list (above).
2. For each input of a kept part, find out whether it changed (a quiet pass skips the disk for the paths of "Quiet passes"):
   - a path that a buffer holds: compare the hash of the buffer;
   - a path on disk with the same stamp: not changed;
   - a path on disk with a new stamp: read it and compare the hash. A save of
     the text that the pass read changes no part;
   - a path whose text changed and whose token hash did not: token-equal, not
     changed. Its record takes the new text (below);
   - a path that the pass looked for and did not find: changed when it is
     there now;
   - a directory that the pass listed: changed when its stamp changed;
   - a file that could not be read: always changed.
3. Analyse again each new file and each file with a changed input, and each
   file with a token-equal input when that input is the file itself or the
   part cannot be kept (below). Drop the parts of removed files, and the paths
   that no kept part reads. A pass that keeps the list has no new file, so it
   checks only the readers of the changed and token-equal paths ("The readers
   of a path").
4. When the earlier pass built the map of `SHARED` producers, scan the files of
   step 3 for the `SHARED` names they produce. When the map is not the same,
   run a full pass: each file can read that map, and no part records which
   names it asked about.
5. Join the parts. When no file was analysed and the file list is the same,
   the daemon keeps the graph and the symbol rows that it has. A reference lens
   that holds the pass (`references::Pass`) then stays current.

## Quiet passes

A pass that keeps the file list is quiet: it does not look at the disk for a path when nothing says that the path can have changed. Without this, each pass stamps every input and every tracked file, and that grows with the workspace. A pass is not quiet when it walks, when it is full, or when the session has forgotten some of the changes (below).

A quiet pass leaves a path unread and unstamped when all of these are true:

- the watch of the files reports each change of the path (`watched::reporting_dir`): it is below the root, its extension is `i` or one of `ROOT_EXTENSIONS` in lower case, and no symbolic link leads to it (its canonical path is the path itself; for a path that is not there, this holds for the last directory that is there on the way to it). The answer is kept with the record of the path;
- the stamp of that directory did not change (below);
- no file with that name changed since the pass before. The session keeps the names that a `workspace/didChangeWatchedFiles` event reported (changed, created or deleted) and the names of the buffers that were opened, edited or closed (`watched::ChangedFiles`). A buffer counts because its file can be saved with no pass in between. Names are compared without case, so another spelling of a path does not hide a change. The session keeps at most 64 names; past that, the next pass is not quiet.

A file can come or go with no event: an editor can exclude a directory from its watch. So the pass stamps each directory that anchors a path of the first condition, one stamp for each directory and not one for each file. A directory whose stamp changed gets no trust: the pass looks at each path below it that it anchors, and asks the watch about that path again. The directory stamp is taken before the pass last looks for the path, so a change after that look moves the stamp. A pass that does not trust the watch asks about each path again.

A buffer is always compared, and a listed directory is always stamped. A path with another extension (`.inc`, `.f`) or outside the root is always stamped.

A watch can also lose the event of a file whose content changed in place, or give it late. The pass after an edit then misses the change. For a path that a quiet pass did not look at, the snapshot keeps the stamp that was taken before the read, not a new one. So each freshness check still finds the change, and a request for references then runs a pass that is not quiet. The requests that read the pass with no freshness check (`workspace/symbol`, the includer contexts) can give the old answer until such a pass runs.

## The readers of a path

The kept parts have a map from each path to the files that read it (`Readers`). The files are places in the file list, so the map is right only for that list and for the inputs it was made from. A pass drops it when the list is not the list of the pass before, when a file leaves a kept list, when the inputs of an entry change (a new analysis, or the scan of the `SHARED` producers), and when the path table is numbered again. The next pass that needs it makes it again from all the entries. So a pass after an edit that leaves the inputs of the edited file as they were checks only the files that read the edited path, and a pass after an edit that changes them pays one walk of all the inputs, on the next pass. `check_invariants` compares the map with the entries, so the simulation tests check it after each step.

## Token-equal edits

An editor save that touches only the comments or the white space of an include
does not analyse its includers again. Each record of a read keeps the token
hash of the text (`oxabl_pipeline::tokens`, the hash that `oxabl build` stores,
`docs/design/build-tool/store.md`, "Token hashes"): the kind and the bytes of
each token, the number of line ends between two tokens and whether two tokens
touch, with no comment that a reader of the text can see. A text that the
preprocessor could read in another way than its tokens has no token hash
(`{&LINE-NUMBER}`, an open string or comment, a directive line with both
kinds of quote or with an include file reference, a control byte, and the other rules of that section).

When the text at a path changed and both the old and the new text have one
token hash, the path is token-equal. Its record takes the new text and stamp,
so the next pass compares with what is there now, and a return to the old text
is a change. A kept part that read a token-equal path stays when all of these
are true:

- the part is not the part of that path. The edited file is always analysed
  again, because its own symbol rows and edges hold places in its bytes;
- every path that the part read has a token hash. A file without one could
  expand text that makes a dropped comment read in another way (a define with
  an open quote);
- no path that the part read has a quote or a `~` in its name, which
  `{&FILE-NAME}` would expand;
- the predefined names of `[workspace.preprocessor]` hold only letters,
  digits, spaces, `.`, `-` and `_`;
- none of its rows holds a place in a token-equal path. The edges and the
  unresolved references hold spans in the bytes of the file itself, and the
  symbol rows only places in the file itself (`resolve_root_span`), so an
  edit of an include cannot move them. The usage rows hold places in includes,
  and name each include in `FileUsage::files`, so a part whose usage rows name
  the edited include is analysed again.

The token hash keeps the number of line ends between two tokens, so no token
line moves; only a column can. The line ends after the last token count only
as present or not, so a comment line added at the end of an include keeps its
hash. The map of `SHARED` producers is not affected: a token-equal file scans
to the same names, and the edited file, which is analysed again, is scanned
again as before.

A kept part is the part of a text with the same tokens. One limit is not
about tokens: `MAX_EXPANSION_BYTES` counts the bytes of the includes, so a
longer comment could push an expansion over it, and a new analysis would be
degraded. The kept part is then the complete analysis of what the compiler
reads.

The key of the token hashes is fixed in the daemon. The kept parts live in
the memory of one process, so one binary makes every hash. A token hash
depends only on the decoded text, so a pass also takes the token hash of a
text from the pass before when that pass read the same text there, also after
a change of the configuration.

The cost is one lex of each text that a pass reads and that the pass before
did not read (the record of the pass before gives the token hash of a text
with the same content hash), on the analysis threads, and one lex of a
changed text when the next pass checks it. A full pass lexes every text once
more.

On the workspace of `edit_pass_bench` (1,200 roots, 1,450 texts, the hot
include `inc/hot/h0.i`), the instructions of one pass (`perf stat -e
instructions:u`, the difference of 0 and 20 passes) and its wall time:

| Pass | Before | After |
| --- | --- | --- |
| After a comment line in `h0.i` | 2,569 M, 433 ms on one thread, 96 ms on 12 | 36 M, 7.1 ms on one thread, 7.7 ms on 12 |
| After a statement in `h0.i` | 2,571 M | 2,574 M |
| After an edit of a program that two files run | 90.9 M | 91.5 M |
| Full | 2,921 M, 89 to 96 ms on 12 threads | 3,374 M (+15.5%), 98 to 103 ms on 12 threads |

The bench `edit_pass/shared_include_comment` gives 438 ms before and 9.1 ms
after. The pass after a comment line allocates 7.5 thousand times instead of
959 thousand times. A record is 33 bytes larger.

## The facts of the pass

The analyses of a pass run on many threads, and each thread has an index of
its own. The pass gives the indexes one `SharedFacts` (the same type that
`oxabl check` uses, `docs/design/shared-unit.md`), so a file that many analyses
reach (an include, a program that many files run, a class) is read, parsed and
declared once for the pass, by the first thread that reaches it. The facts keep
what their first read observed, and each analysis that takes them adds those
observations to its own inputs, so the inputs of a part are the same as without
the sharing. A pass makes its `SharedFacts` and drops it at its end, because a
file can change between two passes. On the generated `medium` preset (1,357
files, 12 threads) a full pass takes 677 ms and 7.0 CPU seconds, against
780 ms and 8.1 CPU seconds without the sharing, and the pass after an edit of
a hot include 572 ms against 637 ms.

## The usage rows

When a client has asked for the usage of the schema (`docs/design/schema-usage.md`), each analysis of the pass also keeps the usage rows of its file, made from the effects of the same analysis with no lint rule run. `SessionGenerations::usage` and `ConfigKey::usage` make the first pass after the first request a full one, and every later pass incremental. A request that asks while a pass without the rows runs makes that pass stale (the cause `configuration_changed`): the pass does not install as current, not even when the buffers moved in a way that it reads the same, and the caller runs another pass with the rows. A session that never asks runs none of this. The rows are part of `estimated_heap_bytes`.

## What follows a pass

In a session that has asked for a type hierarchy or for go to implementation
once, a pass that the daemon stores starts the build of the subtype index on a
thread of its own (`crates/oxabl_daemon/src/subtypes.rs`,
`docs/design/type-hierarchy.md`). In a session that never asked, a pass starts
no build, so `edit_pass_bench` times the pass alone (it checks that no build
started). The build reads the facts of the class files
and holds a database snapshot, so it follows the rules of this document for
background work: it never holds the sessions lock, a write to a buffer stops
it at the next file (it does not wait for it), and a request for another
feature does not wait for it. An edit does not start a pass by itself. The next
request that needs a pass runs it, and the pass then starts a build for the new
graph.

## Sequence edges

A file that reads a schema sequence (`NEXT-VALUE(s)`, `CURRENT-VALUE(s)`, or a
dynamic form with a string literal) has an edge of kind `schema_sequence` to
the subject `Subject::Sequence(<folded name>)`. The edge holds the name and no
id, so it does not depend on the schema revision. A sequence that the loaded
schema lacks makes no edge: the resolve pass does not bind it.

A call of `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` whose operand is not
one string literal also has an edge to `Subject::any_sequence()`, whose name is
`*`: the operand can be computed, so the call can read any sequence. A caller
that asks for the dependents of a sequence adds the dependents of that subject.
Only these two functions make the edge; a plain `NEXT-VALUE` of another sequence
does not, and a call with a literal name has the edge of that name only.

The edges are in the graph and in the `dependencies` section of `oxabl analyze`
(version 5). The build store keeps none of them, as it keeps no table edge:
its key covers each database as a whole.

## Fail closed

A pass is full when:

- there is no kept pass, or its session generations of the configuration or
  the schema are not the current ones;
- the configuration that the pass resolves from disk is not the same as the
  one of the kept pass (`ConfigKey`), also when no client said that
  `oxabl.toml` changed;
- the map of `SHARED` producers changed.

`ConfigKey` names each field of the configuration that an analysis reads:
the include paths, the preprocessor settings, the file extensions, the
decoding, the lint settings, the features, the schema and the catalog of .NET
types. The schema is a hash of its tables, sequences and files in their order,
so a schema that was parsed and one that the schema cache gave back have the
same key. The catalog is the hash of the bytes of its file: a type name in one
of its namespaces gives no unresolved reference, so the parts of a pass depend
on it. A new field of the configuration needs a line there.

Two writes during one pass can give two analyses different text of one file.
The part keeps the first hash, so the next pass analyses again each file that
read the file.

The freshness check (`oxabl/freshness`, and the check of each find references
request) also looks for the paths that the pass looked for and did not find.
A path that is there now makes the pass stale, with the same rate limit as the
walk for added files. So a new include earlier on the include path, which no
count of root files can see, makes the next request run a pass.

A directory stamp is taken when the directory is first listed: before a
listing, or, for a directory below the first one of a case-insensitive lookup,
as soon as the lookup returns. A file that is added to such a directory during
that lookup is not seen.

## Cost

An edit of one file analyses the file and the files that read it. A file that
`RUN`s a program reads the program (the index reads its parameters), so an
edit of a program also analyses its callers. An edit of an include analyses
each unit that includes it. An edit of a class analyses the files that read
the class, also through inheritance.

On the `erp` preset (`docs/performance.md`), an edit of a program that two
files run analyses 3 files, and the next find references takes 1.4 s and 2.5
CPU seconds, against 8.2 s and 80 CPU seconds with a full pass. An edit of a
program that 570 files read analyses 571 files (2.8 s, 15.5 CPU seconds).
The kept parts take about 55 MB, as many after an edit as after the cold pass.
The schema key (`ConfigKey`) took 15 ms to build on the 1,230 tables of the
`erp` schema, because the hasher gave BLAKE3 a few bytes at a time. It gives
the bytes in blocks of 16 KiB now (`BufferedBlake3`).

What a pass costs after the analysis, whatever the edit, is the fixed cost.
The parts of it, on the `edit_pass` bench (`crates/oxabl_daemon/benches/edit_pass_bench.rs`,
1,200 roots, an edit of a program that two files run, about 29 ms before and
about 17 ms after, on one thread):

- the join of the graph from all the parts: 7 ms, now 2 ms;
- the walk for the files of the workspace: 4 ms, now 0.7 ms, and a pass after
  an edit of a buffer does not walk at all for a client that watches the files
  (the bench runs one). The walk asks for
  the canonical path of each file only when it met a symbolic link, because
  without a link no file has a second spelling;
- the rows of the symbol search are shared and no longer copied at each pass;
- the size estimate of the graph, 1.3 ms, is made when `oxabl/reindex` asks
  and not at each pass;
- what is left is in system calls and in the copy of the table of kept parts:
  the check of each input, the stamps of the tracked files and the stamps that
  the next freshness check reads (a quiet pass leaves out most of these, see
  "Quiet passes"), and the configuration (a pass resolves `oxabl.toml` and the
  schema again, which is needed to see a change that no client reported).

The work of a pass after an edit of one file that no other file reads, for a
client that watches the files, in counts (`pass_cost.rs` of the tests of
`oxabl_daemon`):

| Roots | Files walked | Paths stamped | Of them directories | Entries checked |
| --- | --- | --- | --- | --- |
| 1,000 | 0 | 16 | 11 | 1 |
| 4,000 | 0 | 46 | 41 | 1 |

The directory stamps still follow the workspace: they are how a quiet pass sees
a file that came or went with no event. The copy of the kept parts, the join of
the graph and the sort of the symbol rows also follow it, and no count covers
them. Before quiet passes and the map of readers, the same pass stamped 2,022
paths and checked 1,000 entries at 1,000 roots, and 8,022 and 4,000 at 4,000.

## Tests

`crates/oxabl/tests/lsp_tests/incremental_pass_lsp.rs` runs the real `oxabl lsp`. A test
build of the daemon writes one line to stderr for each pass when
`OXABL_TEST_PASS_COUNTS` is set: `oxabl-test: workspace pass analysed <n> of
<m> files, kept <bytes> bytes, file list <kept|walked>`. The tests check:

- an open of a file with its disk text analyses no file;
- an edit of a procedure file, a class and an include analyses at most four of
  47 files, and the references, the incoming calls and the lens titles are the
  answers of a new daemon on the same text;
- an edit of a `SHARED` producer gives the answers of a new daemon;
- a save of the edited text, and a rewrite of a file with the same text,
  analyse no file;
- `crates/oxabl/tests/lsp_tests/token_cutoff_lsp.rs`: an edit of a comment,
  of white space and a comment line at the end of an include, in a buffer and
  on disk, analyses no includer; an edit of one token or of a line end
  analyses each includer; a comment edit of a program analyses the program
  and not its callers, also when its text goes back; and an includer is
  analysed again when it reads a file with no token hash, a path with a quote,
  with a predefined name that holds a quote, when the include has no token
  hash, and when its usage rows hold a place in the include. Each answer is
  the answer of a new daemon;
- a file changed on disk, and an include that could not be read and then
  reads, give the answers of a new daemon;
- a pass after a change of `oxabl.toml` that no client reported is full;
- a program that 60 files run, changed on disk, makes the pass analyse each of
  the 60 files again. Most of them take the facts of the program from the
  facts of another thread, so the test fails when the sharing drops the
  observations;
- a file created on disk and announced by `workspace/didChangeWatchedFiles` is
  in the next pass, and the rows of a file deleted, or of a deleted folder, are
  not. The test asks `workspace/symbol`, which runs no walk of its own, with
  the query of the file's own row, and fails when the daemon does not hear
  about the event. An event with no edit after it runs the next pass;
- a client that does not register a watch has each pass walk: a file that
  came or went on disk only is seen. A pass logs whether its file list was
  kept or walked, and the test reads it for a client that watches and for one
  that does not;
- `crates/oxabl/tests/daemon_pass_facts.rs` runs a pass on four threads in the
  test process and reads the bytes that the parser counted: a program that 60
  files run is parsed once for the facts of the pass, so it fails when the
  pipelines of the threads stop sharing them.

`crates/oxabl/tests/lsp_tests/watched_files_scope_lsp.rs` sends the events of a sibling
folder (a program, an include, a `.df` file and an `oxabl.toml`) and checks
that the server publishes nothing, runs no pass and sends no `workspace/*/refresh`
request (the session advertises every refresh capability; a control test shows
that an event for the root's own files does send one). It also checks that an
event still reaches the session for a file on an include path outside the
root, for a `.df` file outside the root, for an `oxabl.toml` above the root, and
for an include in a subdirectory of an open buffer outside the root that no
configured place names (kept by the include dependencies of the buffer). No
black-box test shows the registry of files an analysis read (`has_read`) alone:
an open buffer is analysed in the same session. The place rules are also tested
one by one in `watch_scope.rs`.

`crates/oxabl/tests/lsp_tests/incremental_pass_script_lsp.rs` runs a series of edits
(a buffer edit, a write, a removal, a buffer opened or closed) through the
real `oxabl lsp`, and compares the references after each step with a new
daemon on the same text. It tests:

- an include or a file that no kept file reads for a while, and that is read
  again as it was in the first pass, with the include in a buffer, on disk,
  and as a root file that is removed and made again;
- a path that the pass looked for and did not find, and that is made later: an
  include, an include ahead of the one in use, a program and a class (no pass
  has to be asked for by another change), and a buffer opened at such a path;
- a directory that a case-insensitive lookup listed, and in which a file is
  made;
- the bound of the table: after 30 rounds of an include of a name that exists
  nowhere, and its removal, the bytes of the kept parts are those of the first
  rounds;
- a schema from the schema cache and a parsed one: the passes after the cache
  is removed and filled again are not full;
- edits of the comments and the white space of an include, in a buffer and on
  disk, analyse no includer, and a token edit and its return analyse both.

Each step also compares the workspace symbols and the incoming calls of each
open file with the new daemon: the pass keeps their rows, and a search over
files does not read them, so a row of a file that is gone shows only there.

The simulation in `crates/oxabl_daemon/tests/integration/dst/` writes each of
its texts also with another comment and white space (`FileSlot::render`), and
compares the daemon with a new one, so it reaches token-equal edits in random
orders with the other edits.

`crates/oxabl_daemon/tests/integration/incremental_graph.rs` asks the daemon in the process
for `oxabl/impact`, because no language server request reads the edges that it
tests. It tests a file that starts to produce a `SHARED` name that a consumer
used with no producer (the consumer read no file, so only the map of the
producers says that it changed), a path that two include paths both have and
that a `RUN` only checks for, and that is removed, and the same path when
another file reads it later and its text changes.
