# The MCP server

`oxabl mcp` is a Model Context Protocol server over stdio. A coding agent registers it and asks oxabl about ABL code with tool calls, with no editor. It connects to the workspace daemon as `oxabl lsp` does, so it shares the analysis, the caches and the open buffers of an editor that has the workspace open.

The server only adapts. The tools, their schemas and their answers live in the daemon (`oxabl_daemon::tools`) and are reached through two `oxabl/*` methods. The VS Code language model tools send the same two methods to the language server, which answers with the same code, so they give the same answers (`vscode-extension.md`, "Language model tools").

## Transport

MCP over stdio is JSON-RPC 2.0, one message on each line of stdin and of stdout. The server writes nothing else to stdout. Its own diagnostics, and those of the daemon that it starts, go to stderr.

The server speaks these protocol versions: `2025-06-18`, `2025-03-26` and `2024-11-05`. It answers `initialize` with the version the client asked for when it knows it, and with `2025-06-18` otherwise. It implements:

- `initialize`: the capability `tools` (with `listChanged: false`), `serverInfo`, and short `instructions`.
- `notifications/initialized` and every other notification: read and ignored.
- `ping`.
- `tools/list`: the tools of the daemon, with their `inputSchema`.
- `tools/call`: one tool, answered as one `text` content item and `isError`.

- `notifications/cancelled`: the call with that `requestId` is stopped and gets no answer. A call that is cancelled while it waits behind another one never starts.
- `notifications/progress` to the client, for a `tools/call` whose `_meta` has a `progressToken`: one every 5 s while the call waits for the daemon, with a `progress` that grows and a `message` with the seconds waited. A client that resets its own timeout on progress then keeps a slow call alive.

It implements no resources, prompts, logging or sampling. A request for another method is a `-32601` error. A line that is not JSON gives `-32700`, and so does a line that is not UTF-8 (the `id` is `null`, and the server reads the next line). A message that is not an object gives `-32600`. A line over 16 MiB ends the server, because its end cannot be found without reading it all.

### Threads

Three threads serve the connection, so a call that waits never blocks the protocol:

- One reads stdin and queues each line. It never waits for anything else.
- The protocol thread reads the queue. It answers `initialize` and `ping` at once, reads a cancellation, and passes `tools/list` and `tools/call` to the worker.
- The worker runs the calls one at a time, because the server has one connection to the daemon. It looks at the cancellation of the running call every 100 ms while it waits.

When the input ends (the agent exited, or closes stdin to stop the server), the server cancels every call and exits at once: it sends no answer to a call that was not answered by then. When that drops a request that the client did not cancel, the server writes the number of them to stderr and exits 1, so a script that pipes its requests in does not read a partial run as a whole one. Waiting for the call instead would change the meaning of a closed stdin, which is how a client stops the server. A cancelled call drops the connection to the daemon, and the next call connects again (a handshake, which is cheap). The daemon may go on with the work of the cancelled call, which is bounded: a `check` of the workspace stops after 25 s, and a workspace pass ends when it is done. The daemon has no method to cancel a tool call. The language server does: it gives each `oxabl/tool` call a cancel flag that `$/cancelRequest` and the end of the client set, and a call that walks the workspace (`check` with no path, `references`) reads it before each file, and a usage call (`effects`, `table_usage`, `field_usage`, `index_usage`) reads it while it waits for the pass (`vscode-extension.md`, "Language model tools").

## Reaching the daemon

The workspace root is `--root DIR`, or the current directory. It must be a directory. The server uses the root as given, as `oxabl lsp` uses the root of the editor: it does not search upward for an `oxabl.toml`. The daemon, not the server, finds the configuration above the root.

The server finds or starts the daemon by `oxabl_lsp::locate_daemon`, which is the code of `oxabl lsp` (`find_or_start_daemon`): the same registration, the same start lock, the same replacement of an older daemon, the same refusal of a newer one, and the same limit of 60 s. A start that takes more than 1 s is written to stderr. The server connects when the first question needs the daemon, so `initialize` is answered at once, and a start that fails is the error of that call and is tried again at the next.

It then sends `oxabl/handshake` as a `cli` client (it contributes no buffers) and waits for each answer for 10 minutes at most: the first `workspace_symbols` or `references` call of a large workspace runs a workspace pass. A client with a shorter limit of its own cancels the call, or answers `progress` with a longer one.

A call is sent again only when it never reached a live daemon. Before it sends, the server checks that the daemon of the link has not ended and that the connection is open; when it has, the server connects again (for up to 5 s, because a daemon that was stopped can be found for a moment while it ends) and sends the call once. A call that was sent is never sent again:

- A call that gets no answer within 10 minutes is a `-32603` error that says so. The link is dropped, and the next call connects again. A timeout is not a lost connection: the daemon still runs the call, and a second call would run the same work twice, and make the agent wait again.
- A daemon that was alive when the call was sent and ended before it answered may have ended because of the call (a stack overflow in the analysis ends the process, and no panic guard stops it). The call is a `-32603` error that says so, and the next call starts a new daemon. The server does not send it again, so one input cannot end the daemon of an editor twice.

## The daemon methods

`oxabl_daemon_protocol` defines the wire (contract 14):

- `oxabl/tools` takes no arguments and answers a list of `{name, description, inputSchema}`, in the shape of MCP. One list for every client, so none keeps its own copy of a description or a schema. A test of the daemon fails when the list and `ToolCall` name different tools.
- `oxabl/tool` takes a `ToolCall`: the tool name in `tool`, and its arguments beside it. It answers a `ToolResult`: `text`, `truncated` and `is_error`.

`ToolCall` is an enum with one variant for each tool, so an unknown tool, a missing argument, an argument of the wrong type and an unknown argument all fail to deserialize. The daemon answers such a call with `InvalidParams` (`-32602`), and the server passes the code on. The server checks the tool name against the list before it sends the call, and a name outside the list is `-32602` too.

## The tools

A `path` is absolute, or relative to the workspace root, and the file it names (with symlinks resolved) is below the root or below a directory of `include_paths`. A directory that only `root_relative_include_paths` reaches does not count, because the analysis resolves those against the folder of each file: a tool that must read a file there needs the directory in `include_paths` too. The daemon serves one root, so a tool reads no other file: a path outside is an error result (`is outside the workspace`), also for a file an editor has open. This keeps a tool from reading, and the index from registering, a file such as `/etc/passwd` or a key. A `line` and a `column` count from 1, and a column counts characters (Unicode scalar values). A tool reads the open buffers of the attached editors over the files on disk.

| Tool | Arguments | Answer |
| --- | --- | --- |
| `check` | `path?` | The findings of one file, or of each program of the workspace. One line each: `file:line:column: severity CODE: message`, and `help:` below it. A finding in an include names the include. A finding that needs a whole class listing (an unknown class type) is reported only when the walk of the include paths that the call makes is whole (`quick-fixes.md`, "Add a `USING`"). |
| `definition` | `path`, `line`, `column` | Where the name is declared: `file:line:column` and the line of source. |
| `references` | `path`, `line`, `column`, `include_declaration?` | The uses of the name across the workspace, and one `incomplete:` line for each reason the list can miss one. |
| `hover` | `path`, `line`, `column` | The Markdown of the hover, with the effects of a routine. |
| `outline` | `path` | The declarations of the file, nested, with lines. |
| `workspace_symbols` | `query`, `limit?`, `exact?` | The programs, classes, procedures, functions and tables whose name contains the query, or with `exact`, is the query (case is ignored; the limit then applies to the rows of that name only). `limit` is 50 by default and at most 200. |
| `explain` | `path`, `line?` | The text of `oxabl explain`. |
| `expand` | `path` | The compilation unit after preprocessing, as the parser reads it, with a `note:` line for each include that it could not read. |
| `effects` | `table`, `limit?` | The routines of the workspace that read, write or lock the table: `file:line  routine: operations`, from each routine's own statements, at the line where the routine starts. `limit` is 50 by default and at most 200. It reads the usage index (see "The usage tools") and walks no file. |
| `table_usage` | `table`, `limit?` | Each statement that touches the table, one line each: `file:line  unit: operation lock, index (reason), whole index, reads fields, writes fields`. A statement in an include names the root: `lib.i:3 (include of main.p)`. At most 20 statements for each unit. `limit` counts units: 50 by default, at most 200. |
| `field_usage` | `table`, `field`, `limit?` | Each reference to the field: `file:line  unit: read|write name`, an abbreviation as such, and a statement that covers the field as part of a record. `limit` is 50 by default and at most 200. |
| `index_usage` | `table` | Each index with its flags and what the known searches do to it (`N searches, M read the whole index`; `no search uses it, and every search of the workspace is known`; or `no known search uses it, but a search that is not known can have`), the searches of the table whose index is not known, and the places that can hold a search of any index. |
| `schema_diff` | `a`, `b`, `renames?`, `databases?` | The text of `oxabl db diff`: one line for each change (`+ table t`, `- field t.f`, `~ field t.f: FORMAT "x(8)" -> "x(10)"`, `> field t.a -> t.b`), the hints of the rename file that were not applied (`warning: rename hint, ...`), or `The schemas are the same.` |
| `what_if` | `delta?`, `files?`, `deltaDatabases?` | The text of `oxabl/whatIf`: the differences between the current schema and the proposed one (`field t.f: removed`), the count of the affected files, and for each compared file the findings that only the proposed schema gives (`new  file:line:column severity code: message`) and the ones that only the current one gives (`gone`). The proposal is a `delta` (the text of a `.df` of changes) and, or, `files` (`path` and `text` of configured schema files; a relative path is read from the root). With neither, the call is a tool error. With two or more databases, a `delta` needs `deltaDatabases`. |

Each tool runs the analysis that the language server already runs for the same question: `compute_expansion_inspection` for `check`, `compute_navigation` for `definition` and `hover`, `answer_references` for `references`, the outline of the pipeline, the workspace pass for `workspace_symbols`, the memoized effect summaries for `explain`, the expansion of the analysis for `expand`, and the usage index of the workspace pass for `effects`, `table_usage`, `field_usage` and `index_usage`, and the loader and the diff of `oxabl_schema` for `schema_diff`. The tools add no second resolver, so an agent and an editor never disagree about a name.

### The usage tools

`effects`, `table_usage`, `field_usage` and `index_usage` answer from the usage index of the workspace pass (`schema-usage.md`): the same rows, units and gaps that `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage` return to an editor, so an agent and an editor never disagree. They walk no file. A test compares the routines of `effects` with the units of `oxabl/tableUsage`.

The first call of a session asks for the rows (`Session::want_usage`): the stored pass has none, so the pass runs again with usage on, and every later pass is incremental. The call waits for that pass for at most the workspace budget (25 s, moved in test builds by `OXABL-TEST-LIMIT:daemon.workspace-budget@<ms>` in the root path). A thread of the call watches the clock and the cancel flag and sets the flag that the wait reads, so the wait ends at the budget or at the cancel, and the pass goes on in the background for the next call. Past the budget the answer says `The usage pass has not ended after N s`, lists nothing, and sets `truncated`: an unfinished pass is never an answer of "no use". A call that is cancelled returns the error `the call was cancelled`.

A workspace with no loaded schema has no table ids, so these four tools give a tool error (`no schema is loaded`). A table or field that the schema lacks is an answer that says the usage index knows nothing about it. It is not a "no use".

The text keeps three states apart. *Used*: the statements. *Not used*: no statement and no gap, and the text says `No gap hides a use`. *Not known*: a `Not known:` list of the gaps, each with its reason (`dynamic`, `skipped-statement`, `unexpanded-include`, `recovered-parse`, `unplaced-name`, `not analysed: ...`) and its place, at most 20 lines, then `and N more`. A gap is a place that can touch any table, so the list above it can miss a use; the answer is not marked `truncated` for a gap, only when lines were left out. The fields of `field_usage` and the indexes of `index_usage` read the same gaps through their own rows (`gaps` of the field answer, the searches that name no index).

With one database, a `db.` qualifier of `table` is not part of the name. With two or more (`multi-database.md`), `db.table` is split at the first dot when `db` is a database name or a declared alias, and the table is looked up in that database only. A name that can mean more than one table gives the candidates, and no usage.

A routine that an include declares is listed once by `effects`, at its place in the include file, however many roots run it. The line of a routine is the line where it starts (the span of its unit in the usage rows), and the line of a statement in `table_usage` is the statement. `effects` reads at most 5,000 units of the index; when a table has more, the text says so and sets `truncated`.

### `schema_diff`

`schema_diff` loads each side without the built-in OpenEdge tables, as `oxabl db diff` does, and prints `SchemaDiff::to_text`. It reads the files from disk. A `.df` document is never a buffer of the session, and the answer does not depend on the editor. A side is a file or a folder (not searched below the folder), at most 1,000 `.df` files and 64 MiB. A path that leaves the workspace, a link in a folder that leaves it, and a rename file that leaves it are refused as the other tools refuse a path (`is outside the workspace`). With `databases`, each side is a folder, the stem of each `.df` file names its database, and the answer has a section for each database, as `oxabl db diff --databases` prints it. A side that has a load error, or a directive that the loader reads and does not apply, is a tool error with the diagnostics, because no diff of it is true. A hint of the rename file that names nothing is a `warning: rename hint` line.

### `what_if`

`what_if` is `oxabl/whatIf` (`what-if.md`) as text, in `crates/oxabl_daemon/src/tools/what_if.rs`. The first call waits for a pass with usage within the workspace budget of the usage tools (25 s), and past it says that the pass has not ended and lists nothing. It then asks `answer_what_if` for the answer, so the roots, the comparison and the limit (500 roots) are those of the method, and a cancel of the call stops the comparison before the next root. The text has, in this order: the counts, the verdict (`N new findings ...`, or `No new finding ...` with its caveats), at most 50 differences (removed objects first), the findings of each compared root as `new` or `gone` at `file:line:column` (at most 20 of each for a root), and the lists of what the answer cannot see: the files the pass could not read in full, the gaps of the usage rows for a changed table, the programs that call a computed `DYNAMIC-NEXT-VALUE` for a changed sequence or read a field whose data type changes, the roots past the limit and the roots whose comparison failed. A text that has any of these never says that nothing breaks: it says `No new finding ... This is not a proof` and why. A proposal that does not load (a load error in the delta or in a text) is a tool error with the reason, because a schema that does not load cannot say what breaks. A `files` path that `[workspace.schema]` does not name is a tool error. The text is bounded as the other tools' text is.

## Tools that start a worker

`build`, `xref`, `listing` and `debug_listing` run the worker command of `[build.workers]` in `oxabl.toml` (an OpenEdge AVM, which can take a license seat and database connections) and `build` writes r-code. The worker command is code from the workspace folder, and MCP has no prompt in which the person confirms a call. So these tools are **off unless the person starts the server with `oxabl mcp --allow-build`**. The option, and not a key of `oxabl.toml`, is the switch: the file is part of the workspace, and a workspace that could allow its own worker command in an agent's session would make the opt-in empty. Without the option `tools/list` does not show the tools and a call of one is `-32602` (an unknown tool); with it, the server lists them after the tools of the daemon. The option is for a workspace the person trusts, and the `--help` text says so.

They are not tools of the daemon. The server answers them itself, in `crates/oxabl/src/mcp/build.rs`, by running its own program (`std::env::current_exe`) as a child process in the root: `oxabl build --root R --json --wait-lock <s> [--files F...]` for `build`, and `oxabl build --root R --view <xref|listing|debug-list> --json FILE` for the views. A child has the configuration, the store, the compile cache and the workspace lock of the command line, so one build for each root is the lock's rule: the call waits for a build outside the server for 30 s (`OXABL-TEST-LIMIT:mcp.lock-wait@<ms>` in the root path shortens it in test builds) and then answers that a build is running, with `isError`. The server runs its calls one at a time, so two of its own calls never overlap.

| Tool | Arguments | Answer |
| --- | --- | --- |
| `build` | `files?` (at most 200) | `Build of <root> succeeded|failed: N compiled, N fetched from a cache, N up to date, N failed`, the named files, notes, for each failed unit (at most 20) `failed: <unit>` and its messages (at most 20) as `file:line:column: severity: text (number)`, and for each other unit with messages (at most 20, up-to-date and fetched units included) `messages: <unit> (compiled|fetched|up to date)` and its messages. A second call with nothing changed compiles nothing. `files` are treated as changed: the units that reach them compile too (`oxabl build --files`). |
| `xref`, `listing`, `debug_listing` | `path` | `The compiler's <view> view of <unit>. No r-code was written.`, then the notes and the messages of the compile, `---` and the text of the view. |

A file of `files` or a `path` is refused before any child starts when it is not below the root once its links are followed (`is outside the workspace`, `-32602`); a file that is gone is allowed in `files`, because a deletion is a change. Arguments that the tool does not take, and a `path` that is not a file, are `-32602` too. A build with a failed unit is an answer (no `isError`); a call that could not run (a lock that another build holds, no worker command, a bad configuration) is an error result with the reason. The answers are bounded as the others are, and the child's standard output and error are read on threads of their own and bounded (32 MiB and 16 KiB), so a full pipe never stops it.

A cancelled call (`notifications/cancelled`, or the end of the input) sends the child a `SIGINT`, as `Ctrl-C` does: `oxabl build` lets its busy workers finish their unit (for the `cancel_grace` of the project, 30 s by default) and stops them, and exits 130. A child that is still there after 30 s gets a second `SIGINT`, which makes it stop its workers at once, and one that is still there 5 s after that is killed. The kill is the last step, because a killed `oxabl build` leaves its workers (and their AVM licenses) running. The end of the input does not end the server before its build: the server waits for the worker thread, for at most 40 s, so that the signals are sent and the child is reaped. The child also stops when the server ends in any other way: the server gives it a pipe on its stdin and starts it with the hidden flag `--stop-on-stdin-eof`, and `oxabl build` treats the end of that pipe as a `SIGINT`. A server that crashes or is killed closes the pipe, on every system, so no build is left with no owner. Without the flag, an `oxabl build` ignores its stdin. The flag is not inherited, and the workers of the build get a stdin of their own. Progress notifications go to the client every 5 s while the child runs. Windows cannot send `SIGINT` to another process, so there the stop is the end of the pipe: the first stop of a call closes the child's stdin, which `--stop-on-stdin-eof` makes the same stop as a `SIGINT`. The second stop, after 30 s, ends the child at once with `TerminateProcess`: each worker of the build is in a job object of its own that ends with the build, so no worker is left behind. The tools run on Windows as on Linux (`crates/oxabl/tests/lsp_tests/mcp_stdio.rs`, in the `windows-lsp` job).

## Freshness

An agent edits files and asks again. It sends no file event, so the tools do not wait for one. Before each call the daemon does this:

- It resolves the configuration of the root and installs it, when no attached editor has installed one. It remembers the files that the configuration was read from (`oxabl.toml`, schema files), and resolves it again when one changes. A configuration that an attached editor installed is never replaced by a tool: a query must not change the rules that another client chose (`Session::install_config`), and the editor sends file events for its own configuration. When that editor has left, nothing watches the files of the configuration any more, so the configuration is treated as the tools' own: the next call resolves it again (the warnings of the resolution are shown from then on) and follows its files.
- It bumps the index input of each file that changed on disk since it was read. The index keeps the state of each file (`DiskState`: length, times and inode, without the path, which already keys the registry), taken before the file was first read and again at each bump. The paths and states are copied out under the registry lock; the `stat` of each file runs with **no lock held**, because a large workspace registers tens of thousands of files; only the files that changed are bumped, under the session lock. A session whose client watches the files of the workspace (`Session::files_watched`) is not looked at at all: that client says when a file changes. (An include with an extension that the client's watch does not cover, such as `.inc`, is then seen only after an event or a restart.)

`workspace_symbols` runs the workspace pass with `Refresh::Again`, which analyses again the files that changed. The other tools read each file when they run.

## No snapshot across the lock

Every write in the daemon (`didOpen` and `didChange`, a bump, a new configuration) runs under the lock of the session host, and a write waits until every database snapshot is dropped. A thread that holds a snapshot and then asks for the lock waits for the writer, which waits for it, and every later request of every client waits too. A tool call therefore never keeps a snapshot while it calls `SessionHost::with`, and never takes a second one on its thread:

- A call is a `Unit` with no database handle in it: the configuration, the open buffers and the warnings, as the call began.
- `Unit::settle` takes a snapshot for one read and drops it when the read returns, and takes a new one (after a new look at the disk) when an edit cancelled the read, up to three times.
- A `check` of the workspace reads each file with its own `settle`, so an editor's edit waits for one file at most, not for the whole call.
- A call that asks the host for its own snapshot, such as the search of references, runs in `Unit::attempts`, which holds none.

A build with debug assertions checks the rule: a thread is marked (`HeldSnapshot`) while it holds the snapshot of a tool, and while `with_navigation` or `with_hierarchy` reads one, and `SessionHost::with` asserts that its caller is not marked. `every_tool_answers_without_a_lock_under_a_snapshot` calls each tool of the list, so a tool that breaks the rule fails it with no editor and no timing.

The tests `an_edit_during_a_check_of_the_workspace_never_deadlocks_the_daemon` and `an_edit_during_a_search_of_references_never_deadlocks_the_daemon` edit a buffer every 5 ms during the call, on threads of their own, and fail with a message when the call or an edit does not end within 45 s.

## Bounds and truncation

An answer holds at most 32 KiB of text, with its closing line, and 300 characters in a line (a longer line of source ends with `…`). `truncated` is set when lines were left out, when a line was cut, and when a tool stopped at its own limit. When lines were left out, the last line says how many and how to ask for less; the bound keeps room for it. A list that stops at its own limit says `N of M matches`. A `check` of the workspace stops after 25 s or after more findings than an answer can hold, and says how many files it checked.

An answer is never silently short: the gaps of a references search are lines of the answer, and a file that cannot be analysed is a line of the `check` answer. A file whose analysis edits cancelled three times is not counted as checked: the answer says how many files edits skipped, names them, and sets `truncated`.

## Errors

- A path outside the workspace is a `ToolResult` with `is_error`.
- A question that has no answer is a `ToolResult` with `is_error`, and the server returns it as `isError: true` with the reason as text: a path that is not a file, a line or a column outside the file, a file whose preprocessing failed, an analysis that an edit replaced three times in a row, a daemon that panicked on the file (the panic is that request's failure and the daemon keeps serving).
- An unknown tool, a missing or mistyped argument, and `arguments` that is not an object are JSON-RPC errors `-32602`.
- A daemon that cannot be reached is a `-32603` error that names the cause.

## Tests

- `crates/oxabl/tests/lsp_tests/mcp_stdio.rs` spawns `oxabl mcp` with a small MCP client: the handshake, the list of tools, each tool on a fixture workspace, the errors and the bounds, an edit on disk, a daemon that went away, the root from the current directory. Run it with a short `TMPDIR`, as the other tests that start a daemon. The client stops the daemon by its pid at the end.
- `crates/oxabl_daemon/tests/integration/tools.rs` asks the daemon in the process: an open buffer, a configuration that a client installed and one whose editor left, a path outside the workspace, the flag of a cut answer and of a cut line, and an editor's edits during a check and a search.
- The unit tests of `crates/oxabl/src/mcp.rs` run the protocol layer, on threads and channels, on a stub backend: cancellation, the end of the input, progress and a message that is not UTF-8.
- `mcp_stdio.rs` also runs the worker tools against the fake AVM: they are not listed or callable without `--allow-build`, `build` writes r-code and a second call compiles nothing, `files` compile the units that reach them, a failed unit is listed with its message, a path outside the root, a link out of it and an argument the tool does not take are refused before a worker starts, a cancel ends the build and its workers and frees the lock, also when the grace of the project is longer than the server's (the second `SIGINT`), the end of the input during a build and the death of the server stop the build and its workers and free the lock, a build held by another process is not started again (its holder is stopped with `SIGINT`, and no worker is left), the views give the compiler's text and write no r-code, and the input schemas equal those of the extension's tools.
- A test build of the daemon acts on markers in the text of a call (`OXABL-TEST-COUNT:daemon.tool`, `OXABL-TEST-HOLD:daemon.tool@<ms>`, `OXABL-TEST-ABORT:daemon.tool`), `OXABL-TEST-FAULT=daemon.handshake` in a root path makes it refuse the handshake, and `OXABL-TEST-FAULT=daemon.tool-read` in a file name makes each read of that file by `check` end as one that an edit cancelled; and a test build of the server reads `OXABL-TEST-LIMIT:mcp.answer@<ms>`, `OXABL-TEST-LIMIT:mcp.progress@<ms>` and `OXABL-TEST-LIMIT:mcp.stop-grace@<ms>` (the wait before the second `SIGINT` of a cancelled build) from the root path, so `mcp_stdio` reaches a slow call, a timeout and a daemon that aborts. Those of `oxabl_daemon::tools` check the positions, the bound and the list of tools.
