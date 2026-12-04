# oxabl mcp

Read this when your host can register an MCP server and you want to ask oxabl about ABL code with tool calls. The server answers from the same analysis as an editor that has the workspace open, and it reads that editor's unsaved text. It needs no OpenEdge.

## Register the server

Add this to the host's MCP configuration. Use the workspace root: the folder with `oxabl.toml`, or the project folder.

```json
{
  "mcpServers": {
    "oxabl": {
      "command": "oxabl",
      "args": ["mcp", "--root", "/path/to/workspace"]
    }
  }
}
```

Without `--root` the server uses the current directory of the process that the host starts. The host starts `oxabl mcp` and talks to it over stdio: do not run it in a shell. The server starts the oxabl daemon of the workspace when none runs, as `oxabl lsp` does. The daemon writes to the stderr of the server, which the host keeps as a log.

## Tools

A `path` is absolute or relative to the workspace root, and it names a file below the root or below an include path of `oxabl.toml`: any other file is refused with an error result. A `line` and a `column` count from 1, and a column counts characters.

- `check`: findings of one file (`path`), or of every program in the workspace when `path` is absent, as `file:line:column: severity CODE: message`. A finding in an include file names the include.
- `definition` (`path`, `line`, `column`): where the name is declared.
- `references` (`path`, `line`, `column`, `include_declaration`): where the name is used, across the workspace. Lines that start with `incomplete:` say why the list can miss a use. Do not read the list as complete then.
- `hover` (`path`, `line`, `column`): what the name or keyword is, as Markdown. The effects of a routine are included.
- `outline` (`path`): the declarations of one file, nested, with lines.
- `workspace_symbols` (`query`, `limit`, `exact`): programs, classes, procedures, functions and tables whose name contains `query`, or with `exact: true`, is `query`. The first call can take as long as a workspace pass.
- `explain` (`path`, `line`): the database effects of a program, as `oxabl explain` gives them. The `line` selects the routine at that line of the file.
- `expand` (`path`): the file after preprocessing: its includes, `&IF` branches and `{&name}` references resolved as the compiler reads them. A `note:` line names each include that could not be read.
- `effects` (`table`, `limit`): the routines of the workspace that read, write or lock the table, as `file:line  routine: operations`. It analyses every program, so it takes about as long as `check` of the workspace, and it says when it stopped early.

### Tools that start a worker

`build`, `xref`, `listing` and `debug_listing` run the worker command of `[build.workers]` in `oxabl.toml`: an OpenEdge AVM, which can take a license seat. A worker command is code from the workspace folder and MCP has no prompt to ask the person, so these tools exist only when the person starts the server with `--allow-build`. Do not add the option yourself. Without it `tools/list` does not show them and a call of one is `-32602`.

- `build` (`files`): runs `oxabl build` in the root, as the editor's build does: it compiles the units that changed and the units that depend on them, and writes r-code to the output of the project. `files` names files to treat as changed (absolute, or relative to the root, below the root); the units that reach them compile too. The answer counts the units compiled, fetched from a cache, up to date and failed, and lists the messages of each failed unit as `file:line:column: severity: text (number)`. A second call with nothing changed compiles nothing. A failed unit is an answer, not an error result. A build that could not run (no worker command, a bad configuration, a lock that another build holds) is an error result with the reason. The call waits up to 30 s for a build outside the server, then says that a build is running. A cancellation stops the build as `Ctrl-C` does (on Windows, where one process cannot send `Ctrl-C` to another, the server ends the build through its standard input, which is the same stop).
- `xref`, `listing`, `debug_listing` (`path`): the XREF (text), the compiler listing and the debug listing of one file from the compiler, after the messages of the compile and `---`. They write no r-code. The answer is cut as the others are.

```json
{
  "mcpServers": {
    "oxabl": {
      "command": "oxabl",
      "args": ["mcp", "--allow-build", "--root", "/path/to/workspace"]
    }
  }
}
```

On Windows, write the root as a Windows path with doubled backslashes in JSON (`"C:\\work\\erp"`). A drive letter in either case and a path with forward slashes name the same workspace.

## Answers and errors

- An answer is text of at most 32 KiB. When it is cut, its last line starts with `[output truncated:` and says how to ask for less. A list that stops at its `limit` says `N of M matches`.
- A question that has no answer comes back as a tool result with `isError: true` and the reason in the text: a file that does not exist, a line outside the file, a file that does not preprocess.
- An unknown tool, or arguments of the wrong shape, are JSON-RPC errors (`-32602`).
- A call waits for the daemon for 10 minutes at most. The first `workspace_symbols` or `references` call of a large workspace runs a workspace pass and can take a while. The server answers a `ping` and reads a cancellation while a call runs, and sends a `notifications/progress` every 5 s when the call has a `progressToken`. A call that the client cancels gets no answer, and the daemon may finish its work. A call that times out is an error that is not sent again.
- The server ends when its input ends.
- The tools read the files as they are on disk, and the unsaved buffers of an attached editor over them. You need not tell the server that a file changed.
- Do not set a rule to `off` to make `check` pass. The tools only read: the files are yours to change.
