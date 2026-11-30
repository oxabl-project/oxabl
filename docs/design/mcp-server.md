# The MCP server

`oxabl mcp` is a Model Context Protocol server over stdio. A coding agent registers it and asks oxabl about ABL code with tool calls, with no editor. It connects to the workspace daemon as `oxabl lsp` does, so it shares the analysis, the caches and the open buffers of an editor that has the workspace open.

The server only adapts. The tools, their schemas and their answers live in the daemon (`oxabl_daemon::tools`) and are reached through two `oxabl/*` methods, so the VS Code language model tools can call the same methods and give the same answers.

## Transport

MCP over stdio is JSON-RPC 2.0, one message on each line of stdin and of stdout. The server writes nothing else to stdout. Its own diagnostics, and those of the daemon that it starts, go to stderr.

The server speaks these protocol versions: `2025-06-18`, `2025-03-26` and `2024-11-05`. It answers `initialize` with the version the client asked for when it knows it, and with `2025-06-18` otherwise. It implements:

- `initialize`: the capability `tools` (with `listChanged: false`), `serverInfo`, and short `instructions`.
- `notifications/initialized` and every other notification: read and ignored.
- `ping`.
- `tools/list`: the tools of the daemon, with their `inputSchema`.
- `tools/call`: one tool, answered as one `text` content item and `isError`.

It implements no resources, prompts, logging, sampling, progress or cancellation. A request for another method is a `-32601` error. A line that is not JSON gives `-32700`, and a message that is not an object gives `-32600`. The server reads one request at a time, in order. A line over 16 MiB ends the server, because its end cannot be found without reading it all.

## Reaching the daemon

The workspace root is `--root DIR`, or the current directory. It must be a directory. The server uses the root as given, as `oxabl lsp` uses the root of the editor: it does not search upward for an `oxabl.toml`. The daemon, not the server, finds the configuration above the root.

The server finds or starts the daemon by `oxabl_lsp::locate_daemon`, which is the code of `oxabl lsp` (`find_or_start_daemon`): the same registration, the same start lock, the same replacement of an older daemon, the same refusal of a newer one, and the same limit of 60 s. A start that takes more than 1 s is written to stderr. The server connects when the first question needs the daemon, so `initialize` is answered at once, and a start that fails is the error of that call and is tried again at the next.

It then sends `oxabl/handshake` as a `cli` client (it contributes no buffers) and waits for each answer for 10 minutes at most: the first `workspace_symbols` or `references` call of a large workspace runs a workspace pass. When the connection breaks, for example when `oxabl lsp` replaces the daemon with one of its own build or the daemon exits idle, the server connects again once and repeats the request. A tool only reads, so a repeat is safe. When that fails too, the call is a `-32603` error that says why.

## The daemon methods

`oxabl_daemon_protocol` defines the wire (contract 7):

- `oxabl/tools` takes no arguments and answers a list of `{name, description, inputSchema}`, in the shape of MCP. One list for every client, so none keeps its own copy of a description or a schema. A test of the daemon fails when the list and `ToolCall` name different tools.
- `oxabl/tool` takes a `ToolCall`: the tool name in `tool`, and its arguments beside it. It answers a `ToolResult`: `text`, `truncated` and `is_error`.

`ToolCall` is an enum with one variant for each tool, so an unknown tool, a missing argument, an argument of the wrong type and an unknown argument all fail to deserialize. The daemon answers such a call with `InvalidParams` (`-32602`), and the server passes the code on. The server checks the tool name against the list before it sends the call, and a name outside the list is `-32602` too.

## The tools

A `path` is absolute, or relative to the workspace root. A `line` and a `column` count from 1, and a column counts characters (Unicode scalar values). A tool reads the open buffers of the attached editors over the files on disk.

| Tool | Arguments | Answer |
| --- | --- | --- |
| `check` | `path?` | The findings of one file, or of each program of the workspace. One line each: `file:line:column: severity CODE: message`, and `help:` below it. A finding in an include names the include. |
| `definition` | `path`, `line`, `column` | Where the name is declared: `file:line:column` and the line of source. |
| `references` | `path`, `line`, `column`, `include_declaration?` | The uses of the name across the workspace, and one `incomplete:` line for each reason the list can miss one. |
| `hover` | `path`, `line`, `column` | The Markdown of the hover, with the effects of a routine. |
| `outline` | `path` | The declarations of the file, nested, with lines. |
| `workspace_symbols` | `query`, `limit?` | The programs, classes, procedures, functions and tables whose name matches. `limit` is 50 by default and at most 200. |
| `explain` | `path`, `line?` | The text of `oxabl explain`. |

Each tool runs the analysis that the language server already runs for the same question: `compute_expansion_inspection` for `check`, `compute_navigation` for `definition` and `hover`, `answer_references` for `references`, the outline of the pipeline, the workspace pass for `workspace_symbols`, and the memoized effect summaries for `explain`. The tools add no second resolver, so an agent and an editor never disagree about a name.

Not in this version, because the daemon cannot answer them yet: `build` (it needs a compile through OpenEdge workers), the effects of a table (the pass keeps no index of the programs that touch a table) and the expanded text of a file.

## Freshness

An agent edits files and asks again. It sends no file event, so the tools do not wait for one. Before each call the daemon does this under the session lock:

- It resolves the configuration of the root and installs it, when no client has installed one. It remembers the files that the configuration was read from (`oxabl.toml`, schema files), and resolves it again when one changes. A configuration that a client installed (an editor) is never replaced by a tool: a query must not change the rules that another client chose (`Session::install_config`).
- It bumps the index input of each file that changed on disk since it was read (`IndexHandle::refresh_disk`). The index keeps the stamp of each file, taken before the file was first read and again at each bump, so the check is one `stat` for each registered file.

`workspace_symbols` runs the workspace pass with `Refresh::Again`, which analyses again the files that changed. The other tools read each file when they run.

## Bounds and truncation

An answer holds at most 32 KiB of text and 300 characters in a line (a longer line of source ends with `…`). When lines were left out, the last line says how many and how to ask for less, and `truncated` is set. A list that stops at its own limit says `N of M matches`. A `check` of the workspace stops after 25 s or after more findings than an answer can hold, and says how many files it checked.

An answer is never silently short: the gaps of a references search are lines of the answer, and a file that cannot be analysed is a line of the `check` answer.

## Errors

- A question that has no answer is a `ToolResult` with `is_error`, and the server returns it as `isError: true` with the reason as text: a path that is not a file, a line or a column outside the file, a file whose preprocessing failed, an analysis that an edit replaced three times in a row, a daemon that panicked on the file (the panic is that request's failure and the daemon keeps serving).
- An unknown tool, a missing or mistyped argument, and `arguments` that is not an object are JSON-RPC errors `-32602`.
- A daemon that cannot be reached is a `-32603` error that names the cause.

## Tests

- `crates/oxabl/tests/mcp_stdio.rs` spawns `oxabl mcp` with a small MCP client: the handshake, the list of tools, each tool on a fixture workspace, the errors and the bounds, an edit on disk, a daemon that went away, the root from the current directory. Run it with a short `TMPDIR`, as the other tests that start a daemon. The client stops the daemon by its pid at the end.
- `crates/oxabl_daemon/tests/integration/tools.rs` asks the daemon in the process: an open buffer, a configuration that a client installed, and the flag of a cut answer.
- The unit tests of `crates/oxabl/src/mcp.rs` run the protocol layer on a stub backend. Those of `oxabl_daemon::tools` check the positions, the bound and the list of tools.
