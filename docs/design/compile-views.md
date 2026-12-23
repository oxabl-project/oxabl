# Compile views and check syntax

A compile view is the output of one compile of one file: the listing (`LISTING`), the debug list (`DEBUG-LIST`), the XREF (`XREF` or `XREF-XML`) or the preprocessed text (`PREPROCESS`). Check syntax is a compile that shows none of these and no r-code: only the messages of the compiler. The compile runs on an AVM worker that `[build.workers]` starts, the same worker program as `oxabl build`.

Three clients use it: `oxabl build --view` and `oxabl build --check-syntax` on the command line, the requests `oxabl/compileView` and `oxabl/checkSyntax` of the language server, and the commands of the VS Code extension. The tools of coding agents reach it too: the VS Code language model tools `oxabl_compile`, `oxabl_xref`, `oxabl_listing` and `oxabl_debug_listing` send the language server's requests, and `oxabl mcp --allow-build` runs `oxabl build --view` for `xref`, `listing` and `debug_listing`. They ask the person first (VS Code) or need the option of the person (MCP), because a compile starts the worker command of `oxabl.toml` (`vscode-extension.md`, `mcp-server.md`).

## One request

One request means "compile this file with this output". It has a file, an optional text for the file (an unsaved buffer) and a kind:

| Kind | Option of `COMPILE` | Output |
| --- | --- | --- |
| `listing` | `LISTING` | The listing of the compiler. |
| `debug-list` | `DEBUG-LIST` | The source with the includes expanded and each line numbered. |
| `xref` | `XREF` | The text XREF. |
| `xref-xml` | `XREF-XML` | The XML XREF. |
| `preprocess` | `PREPROCESS` | The source after the preprocessor. |
| `syntax` | `LISTING` | None. Only the messages. |

The answer holds `ok` (no message of type error), the text of the view (none for `syntax`, and none when the compiler wrote no output file), the messages, the links of an XREF, and notes. A note is something the person must know and that is not an error: for example that the file is not where a build compiles it.

`oxabl_build::view::compile_view` is the one function. The CLI and the server call it and render the answer.

## The worker

A view is a compile on a worker, so it uses the code that `oxabl build` uses to start one worker: the handshake checks the environment, so a worker with other predefined names than `[workspace.preprocessor]` fails the view as it fails a build. A view needs no database image, so `Pool::start_one` starts one worker and stops after the handshake. It starts no second worker, takes no workspace lock and writes nothing to the store. A build and a view can run at the same time.

### Protocol

The worker protocol gets one request, `VIEW`, with one unit:

```text
VIEW req propath-id options-id stage kind unit
```

The answer is the answer of `COMPILE`: `MSG` lines, one `DONE` and `END`. The shape of `COMPILE` does not change, so the protocol version stays `1`. The compile key does not change either, for two reasons:

- The compile for a view is in its own part of the worker program, `resources/oxabl_worker_view.p` (the header, the compile part, the view part, the startup part and the driver part are joined). The compile key hashes the compile part and not the view part, so a change of the view part moves no key. `crates/oxabl_build/tests/worker_program.rs` keeps the golden digest of the compile part and shows that the key still holds the released digest.
- A view never stores anything in a cache and never records a result. It calls no code of the build: no plan, no key, no verification, no promotion.

The view part writes one procedure for each shape (the options id and the kind) into the stage, as the compile part does, because the phrases of `COMPILE` are keywords. The statement is `COMPILE VALUE(pcName) [LISTING|DEBUG-LIST|XREF|XREF-XML|PREPROCESS VALUE(pcOut)] NO-ERROR`. It has no `SAVE`, so the compiler makes no r-code. A test refuses `SAVE`, `GENERATE-MD5` and `MIN-SIZE` in the view part.

The `syntax` shape uses `LISTING` too. A `COMPILE` with no `SAVE` and no output phrase is a bare compile, and OpenEdge aborts it with error 468 when the r-code of the source exists, as it does beside a source that a build compiled with `[build].rcode = "beside-source"`. `LISTING` runs the full compiler and writes no r-code, so the check gets the real messages and leaves the existing r-code untouched. `oxabl_build` therefore asks the worker for `listing` when the kind is `syntax`, and reads no output file for it.

The options of a view are the options of `[build.compile]` that change what a view shows: `stream-io`, `v6frame` and `options`. The others (`languages`, `min-size`, `generate-md5`, `attr-space`) change r-code only, and the worker does not get them. A view sends them as options set 1 of its own worker session.

### The id of a view

Each view is a build for the worker command. Its random id is the `{build}` of the command (the stage and the log directory use it too), so two views at the same time, and a view and a build, never get the same `{build}`. A wrapper can use it for a container name or a lock file. `{worker}` is `1`, as the first worker of a build. The log of the worker is `<state>/logs/view/<id>/worker-1.log`. The ten newest view logs stay; a build never counts or removes them. A view that still runs keeps its log directory too: it holds the lock `running.lock` in it, and the kernel releases the lock when the process ends, so a killed view leaves no lock behind.

### The stage

The output files are in `<state>/view/<id>/out/<kind>/<compile name>.out`, below the state directory (`.oxabl/build` by default). A syntax check asks for a listing and reads none, so it leaves only the listing of the `listing` kind in the stage, and the stage is removed when the view ends. A build removes `<state>/stage` when it starts, so a view keeps its files elsewhere. The directory is removed when the view ends, also when the compile failed. A worker that compiles several views one after another (`ViewWorker`, the scratch worker of `--check-delta`) keeps one stage until it is stopped: the view part writes the procedure of a shape once, in the stage of the first view, and runs that path for every later view of the shape, so a stage removed between two views stops the worker (error 293, no reply). The stage as the worker sees it starts with `./`, as the stage of a build does: OpenEdge removes a leading `.` from a relative XREF file name.

The worker writes the output files in its `-cpstream`, the stream code page of the worker environment (`ENV cpstream` of the handshake). The view reads them in that code page. A code page that oxabl does not know is read as UTF-8. The code page is found with `SourceEncoding::from_code_page` of `oxabl_workspace` first, so a view reads a file as the sources of a workspace are read: `1250` to `1258`, `874`, `ISO8859-n`, the `IBM` code pages that `oxabl schema` lists (`IBM437`, `IBM850`, `IBM866` and others), `KOI8-R`, `KOI8-U`, `ROMAN-8`, `620-2533` and `UTF-8`. A name it lacks goes through the WHATWG labels, which add the multi-byte code pages (`shift-jis`, `gb2312`, `big5`, `euc-kr`). A byte that the code page cannot read becomes a replacement character, and the answer has a note that says so. `ISO8859-1` is ISO 8859-1: bytes `0x80` to `0x9F` are the C1 control characters, as in a source file, and not the punctuation of windows-1252. This changes the view of a project with `-cpstream ISO8859-1` or `ISO8859-9`, which read the stream as windows-1252 before: a buffer with `€` or a curly quote now gives `?` in the text that the compiler reads, with a note, and the bytes `0x80` to `0x9F` of an output file are C1 controls. The compiler's own table has U+0080 at `0x80` in `ISO8859-1`, so the view follows the compiler. A buffer is compiled from the file on disk when its bytes in the code page are the same as the file, so a file that Windows tools saved as windows-1252 with `0x80` in it no longer matches its buffer under `ISO8859-1`: the buffer is compiled, with `?`.

## Where a file compiles

A view uses the PROPATH of the build and the compile name of the build: the path of the file below the first PROPATH entry that holds it (`oxabl_build::paths::propath::place`). The PROPATH has `$OUT` (the directory for r-code, when the build has one), the root-relative entries, the include paths and the library entries of the worker.

A file that no entry holds, or that another file shadows, is not a unit of a build. A view compiles it by its path with `.` (the root) as the last entry of the PROPATH, and the answer has a note that says why. A file outside the workspace root is a usage error. On the command line the workspace is `--root`, else the one of the nearest `oxabl.toml` at or above the file, else the one of the current directory; the language server and `oxabl mcp` give their own root.

## The unsaved buffer

The text of an unsaved buffer must be what the compiler reads, and the include files of the buffer must still come from disk. So oxabl writes the text to a **shadow directory** in the stage, `<stage>/shadow/<compile name>`, and puts the shadow directory first on the PROPATH. The compile name is the same, so the compiler finds the buffer before the file. The includes are on the PROPATH as always. The text on disk is never touched.

### The encoding of the buffer

The compiler reads a source file in the stream code page of the worker. The text of the buffer must reach it in the same code page:

- The command line writes the bytes of standard input to the copy as they are. They are the text of a file, in the code page of the file.
- The language server holds the buffer as text (UTF-8 on the wire). It encodes the text to the stream code page of the worker, which the handshake reports. A character that the code page cannot hold becomes `?`, and the answer has a note that says so. When the code page is not known to oxabl, the text goes as UTF-8, and the answer has a note, unless the text is ASCII.
- When the encoded text is the same bytes as the file on disk, the server compiles the file, not a copy. A buffer that was only opened is a compile of the saved file: no copy, no note, and a name in the output that is the compiler's own.

A file that is not valid in its code page cannot be shown by the editor as the compiler reads it. The server then compiles a copy of what the editor shows. Save the file and use the file on disk when the exact bytes matter.

The compiler names the buffer by its path in the shadow directory. Oxabl maps it back to the file: a message whose file is below the shadow directory is in the unit. A message in an include file names the include file, relative to the workspace root when it is inside it, and the compiler's own name otherwise (for example a file under `$DLC`). A Windows worker (its root or its `$DLC` has a drive or is a share) writes `.\` and `\` in the names it gives, so oxabl reads such a name with `/` for `\`, matches a Windows root ignoring case, and gives every message the `/` of a unit path; the name of the copy in the text of a message is replaced in both forms. The positions need no mapping: the text is the same text, so line and column are the ones of the buffer.

A message that names the worker's root (a container path) is mapped to the host root, and a leading `./` is removed.

The text of a view is mapped too. The header of a listing and the rows of an XREF name the file that was compiled, and for a buffer that is the copy. Oxabl replaces each name of the copy (relative with or without `./`, and below the worker root or the host root) with the path of the unit, so a view of an unsaved buffer reads like the view of the file. The replacement is exact in the XML XREF, the text XREF, the preprocessed text, the debug list and the text of a message (a name inside quotes or an attribute stays a file name). Only the page header of a listing pads the name to the width of the name column (38), and keeps at least one space before the stamp.

## Messages

A message has a severity (`error` or `warning`), a number, a file, a line and a column. `0` is "none": a message without a position, such as warning 214, has line `0`. A message without a file is in the unit. The exit code of `oxabl build --view` and `--check-syntax` is `1` when the compile had an error and `0` otherwise, also when the view has warnings.

## XREF links

A line of an XREF that names a place in a source file is a **link**: the line of the output, the file and the line of the file. The text XREF is read with the row parser of `oxabl_effects::xref` (the one the oracle harness uses): the second column is the file and the third the line. The links of the XML XREF come in one pass over the text (a running count of the line breaks), so a large program takes time in proportion to its size. The XML XREF is read with `oxabl_effects::xref_xml::references`, in the shape that OpenEdge 12.8.9 writes: a default namespace (`uri:schemas-progress-com:XREFD:0005`), a `Source` element with the `File-name` attribute and `File-num` and `Source-guid` child elements, and in it `Reference` elements whose `File-num` and `Line-num` are child elements too. A reference with no `Line-num` has no link. The file of a link is mapped as the file of a message is, so an XREF of an unsaved buffer links to the buffer.

## The command line

```sh
oxabl build --view listing src/a.p
oxabl build --view xref --json src/a.p
oxabl build --check-syntax src/a.p
oxabl build --check-syntax --stdin src/a.p < buffer.p
```

`--view <listing|debug-list|xref|xref-xml|preprocess> FILE` writes the view to stdout and the messages to stderr, one per line in the form of the build report (`warning 214 src/a.p: text` or `error 1234 src/a.p:3:1: text`). `--check-syntax FILE` writes the messages to stderr and a summary line to stdout. `--json` writes one document with both (`unit`, `view`, `ok`, `output`, `messages`, `links`, `notes`). `--stdin` compiles the text on standard input as the text of `FILE`. The options do not combine with `--plan`, `--probe` or the options of a build.

It is part of `oxabl build` because it needs `[build.workers]` and the PROPATH of the build, which are the settings of that command. The exit codes are the exit codes of `oxabl build`: `2` for a usage or configuration error (no worker command, a file outside the root, a missing file), `3` when no worker can start, `130` when cancelled.

## The language server

`oxabl/compileView` takes `{ textDocument, view }` and `oxabl/checkSyntax` takes `{ textDocument }`. The answer of both is:

```text
{ unit, view, ok, text, messages: [{ severity, number, file, uri, range, message }],
  links: [{ outputLine, uri, file, line }], notes }
```

`range` and `line` are 0-based, as LSP positions are. The server compiles the text of the open buffer when the file is open, and the file on disk otherwise (see "The encoding of the buffer"). It resolves the path of the file as the daemon resolves its root (`oxabl_daemon::canonical_path`), so a workspace that the editor opened through a symbolic link works; the links and the messages name the resolved paths. The compile runs on a thread of its own, since a worker takes seconds to start; the answer goes straight to the client. A compile that could not run (no worker command, a worker that does not start, a file outside the root) is an error response with the reason, and never an empty answer that reads as "no messages". A request with an unknown view is an invalid request (`-32602`).

The views need `oxabl_build`, which `oxabl_lsp` links on every system: the views run on Windows as they do on Unix, and no stub answers in their place. On Windows each worker is in a job object, so a cancel ends the AVM and everything that it started at once (`docs/design/windows.md`, "Job objects").

At most two compiles of one workspace run at the same time, for all the clients of its daemon. Each starts its own AVM, which may take a license seat and database connections. A third request is refused at once (`-32803`, "compiles of this workspace are running already"). `$/cancelRequest` for a compile answers `RequestCancelled` (`-32800`) and stops its worker at once, and so does the end of the client that asked. A compile that has no one waiting never keeps an AVM. The AVM gets `SIGTERM` and, after 5 s, `SIGKILL` (on Windows the job ends at once), so the cancel answer can come up to 5 s late. The place is free before the answer is sent. A panic anywhere in a compile is an error response. Only the directory of the file is resolved (a file that is a link keeps its place in the workspace).

`oxabl/compileCommand` takes no parameters and answers `{ command, env }`: the worker command (`[build.workers].command`, as configured, with its placeholders) and its extra environment (`[build.workers].env`, a table of texts, empty when there is none) that the next compile of the workspace starts, read with the same overlay as the compile (`OXABL_BUILD_OVERLAY` of the daemon's environment); `command` is empty when none is configured. The environment also changes what runs (`LD_PRELOAD`, the `PROPATH`, the startup parameters of the AVM), so a client that asks the person lists it. It starts nothing. A client that asks the person before a compile asks the server for the command, since only the server knows which configuration it compiles with.

The server does not check that the client trusts the workspace. Any client that can send `oxabl/compileView` or `oxabl/checkSyntax` to the daemon makes the server run `[build.workers].command` of the `oxabl.toml` of the workspace, which is code from the folder. The trust check of VS Code is the check of that client only. A client other than VS Code must ask the person before it sends the request, as it asks before it runs a build.

The language server reads `oxabl.toml` for each request, so a change of the worker command applies at once. An overlay named by `OXABL_BUILD_OVERLAY` in the environment of the daemon applies as it does for `oxabl build`.

## VS Code

The extension has six commands: `oxabl.compile.listing`, `oxabl.compile.debugList`, `oxabl.compile.xref`, `oxabl.compile.xrefXml`, `oxabl.compile.preprocess` and `oxabl.checkSyntax`. Each works on the active ABL file and needs a trusted workspace, since the worker command is code from the folder.

- A view opens beside the file in a read-only editor (`oxabl-compile:` documents). The listing and the debug list are text, the XML XREF is XML, and the preprocessed text is ABL. A compile with errors that still wrote its output opens the view with a warning; a compile that wrote none shows the first error and opens nothing.
- In an XREF view each line that names a source line is a link to that line (control-click).
- A command that runs in a view compiles the file of the view, so a person goes from the listing to the XREF without going back to the source. The titles are `oxabl: Show Compiler Listing`, `Show Debug Listing`, `Show XREF (Text)`, `Show XREF (XML)` and `Show Preprocessed Source`.
- Check syntax and each view put the messages of the compiler into a diagnostic collection with the source `oxabl-compiler`, next to the diagnostics of oxabl. The messages of a file are replaced at the next run for the same source file, and the files that the last run marked and the new run does not are cleared.

## Tests

- `crates/oxabl/tests/build_tests/build_view_cli.rs` runs each view and check syntax through the command line with the fake AVM: the content of each view, the links, a message in an include, an unsaved buffer, no r-code and no stage left behind, the compile name, and the usage errors. Check syntax of a unit with r-code beside its source is tested in `beside-source` mode and in `[build].output` mode: the messages are those of the compiler, the fake returns error 468 for a bare compile when that r-code exists, and the r-code keeps its bytes and its modification time. The fake writes the output files in the shape of a real OpenEdge 12.8.9 compile (the listing with its page headers and block table, the debug list, the text XREF rows and the namespaced XML XREF), and the messages a source asks for (`FAKE-FAIL`, `FAKE-FAIL-NAMED`, whose text quotes the file name, `FAKE-WARN`; `FAKE-HANG` keeps the worker busy). With `cpstream` `ISO8859-1` in its `env.json` it reads a source byte by byte and writes each view with one byte for each character, and with `FAKE_AVM_XREF_LOG` it logs the first PROPATH entry of each view. Its tests hold the real text.
- `crates/oxabl/tests/lsp_tests/compile_view_lsp.rs` does the same through `oxabl lsp`, for an open buffer, an include message, the XREF links and the error responses.
- `crates/oxabl_build/tests/worker_program.rs` keeps the compile part pinned. It runs the deny rules of the driver part over the view part too (every build worker loads the view part, and the key does not hash it), allows one `RUN VALUE`, refuses a statement outside a procedure, keeps the view part free of r-code, and makes the `syntax` shape compile with `LISTING`.
- `crates/oxabl/tests/build_openedge/view.rs` is the opt-in case against a real AVM (`#[ignore]`, see [Testing against a real AVM](../overview.md#testing-against-a-real-avm)). It prints `EVIDENCE` lines for each fact that the fake models. Its check-syntax cases put r-code beside the source in `beside-source` mode and in `[build].output` mode, and check the bytes and the modification time after the check.
- `clients/vscode/src/compileViewModel.test.ts` tests what the extension does with an answer.
- The `compile-views` scenario of `clients/vscode/test/e2e` runs a real VS Code with the real language server and the fake AVM: the listing, the preprocessed text and the XREF, a control-click on an XREF line, and the message of the compiler for unsaved text in the Problems panel.

## Open items

- Whether `LISTING` and `XREF` write a file when the compile has errors is not settled; the fake writes no output for a compile with errors.
- The width of the name column of a listing header when the name is longer than 38 characters is not known; the view keeps one space before the stamp.
- The fake writes the block table of the listing as one `Procedure` row, and numbers each line of an include in the `{}` column; the real listing was checked for an include of one line only.
- A view starts a worker for each request. A pool that stays alive for the editor would make the second view fast.
