# End-to-end tests

These tests install the packaged VSIX in a real VS Code and check what a
person sees. They are black-box tests: they read the editor DOM, the
`--list-extensions` output and the requests of a fake GitHub API. They do not
import the extension source.

```bash
cargo build -p oxabl --locked --features oxabl_common/test-panics
OXABL_E2E_OXABL=$PWD/../../target/debug/oxabl OXABL_E2E_RUNTIME=<short dir> xvfb-run -a pnpm run test:e2e
```

Run the second line from `clients/vscode`. The scenarios that use a real `oxabl` need both variables. The build has the test hooks (`OXABL-TEST-HOLD` and `OXABL-TEST-PANIC` in a path), which `multi-root` uses; a plain `cargo build -p oxabl` has none.

`update-skip` edits VS Code's state database with `node:sqlite` (Node 22.13 or newer, no flag) while VS Code is closed. While VS Code runs, it only reads the database, to wait until the stored skip is there before the scenario closes VS Code.

The run needs a display and fails with a message when it has none. The first
run downloads VS Code (the version is `VSCODE_VERSION` in `lib/vscode.mjs`)
into `.vscode-test/`.

| Scenario | What it checks |
| --- | --- |
| `highlight-p`, `highlight-cls` | The language is `ABL`. Token colours equal the Default Dark Modern colours in `lib/colors.mjs`. `highlight-p` also checks that a missing binary is logged to the `oxabl` output channel and that the only message is the offer to install the CLI. |
| `markdown` | Keywords in a fenced `abl` block get colours. Prose around the block does not. |
| `outline` | A real `oxabl` (`OXABL_E2E_OXABL`, with a short `OXABL_E2E_RUNTIME` directory) in `outline.p` and `OutlineDemo.cls`. The Outline view lists the symbols in the right tree (fields under the temp-table, parameter under the function, members under the class) and shows a new procedure after an edit. "Go to Symbol in File" lists the symbols, and choosing one puts the cursor on its name. The breadcrumbs show the class and the method at the cursor. "Go to Symbol in Workspace" lists `ArchiveOrders` from `archive.p`, a file that is not open, and choosing it opens that file with the cursor on the name. In `incdemo.p`, the declarations of `incdefs.i` are children of its reference, `nowhere.i` shows `not found`, choosing a declaration puts the cursor on the reference and Go to Definition opens `incdefs.i`. `oxabl.outline.includes: false` removes the declarations and keeps the reference, and `true` brings them back. It fails without the binary. |
| `include-context` | A real `oxabl` (as `outline`) in a project with `shared.i`, included by `reads.p` and `ignores.p`. The open include shows `oxabl: fragment` in the status bar. **oxabl: Select Include Context** lists fragment mode and both roots. Choosing `ignores.p` shows `oxabl: in ignores.p` and the unused `spare-v` in the Problems panel. Choosing `reads.p` removes it. A root file shows no include context, the selection stays with the include, and fragment mode can be chosen again. |
| `expanded-unit` | A real `oxabl` (as `outline`) with `nested.p`, which includes `mid.i`, which includes `shared.i`. **oxabl: Show Expanded Compilation Unit** opens `nested (expanded).p` beside the file with both includes folded. Unfold All shows the text between `▼` and `▲` lines for each include. Typing does not change the view. The unused `spare-v` of the same analysis is in the Problems panel. F12 on an expanded line opens `shared.i`. An unsaved edit of `nested.p` that reads `spare-v` removes the finding and leaves the disk unchanged. `missing.p` gives a reduced expansion that names `nope.i`. |
| `compile-views` | A real `oxabl` (as `outline`) with the fake AVM (`oxabl_fake_avm`, which the scenario builds next to the binary) as the worker in `oxabl.toml`. **oxabl: Show Compiler Listing** opens `a.p (listing).lst` beside `a.p`, read-only, with the source. **Show Preprocessed Source**, run from the listing, shows the text of the include in place of its reference: a command in a view compiles the file of the view. **Show XREF (Text)** lists the include reference, and a control-click on that line opens `a.p` at line 2. With the text `/* FAKE-FAIL */` typed at the top of `a.p` and not saved, **oxabl: Check Syntax with the Compiler** shows `FAKE-FAIL (1234)` in the Problems panel from the source `oxabl-compiler`, and `a.p` on disk is unchanged. |
| `run` | A real `oxabl` (as `outline`) with the fake AVM (`oxabl_fake_avm`, which the scenario builds next to the binary) as the OpenEdge runtime of `oxabl.toml`, and the DOM terminal renderer (`terminal.integrated.gpuAcceleration: off`) and custom dialogs so that the scenario can read the terminal and the question. **oxabl: Run Program** on `a.p` asks first and shows the command (`-b -p a.p`, `PROPATH=`, `TERM=dumb`). After the answer, the terminal shows `SAYS hello from a`, the program found on the PROPATH (`RUN a.p ... /src/a.p`) and `[oxabl] exited with code 0`. `b.p` runs with the same command and no question. **Run Startup Procedure** with `startup = "missing.p"` shows the message of the runtime and `exited with code 1`. A new variable in `[build.workers].env` asks again, and `Escape` starts nothing. A project with no worker command and no OpenEdge (the default `_progres`, no `DLC`) gives one message, `OpenEdge was not found`, and no question. **Open Data Dictionary** asks, shows `-p _dict.p` with no `-b`, and runs it. |
| `run-untrusted` | An untrusted workspace: **Run Program** and **Open Data Dictionary** say that they need a trusted workspace, and show no question and no terminal. |
| `debug` | A real `oxabl` (as `outline`) with the fake AVM (`oxabl_fake_avm`, which speaks the debug protocol and runs the programs in a small model of ABL) as the OpenEdge runtime of `oxabl.toml`. A breakpoint can be set on a line of `main.p`. **oxabl: Debug Program** asks first and shows the command as it runs (the wrapper in place of `{wrapper}`), the root, the wrapper paths, the host, the variables and `-debugReady`. After the answer, the program stops at the breakpoint: the Call Stack view shows `main.p` at line 10 and "Paused on breakpoint", the editor marks the line, and the stack has no frame of the wrapper. Step Into shows `sub1` above `main.p`, at line 5 ("Paused on step"), Step Over goes to line 6, and Continue runs the program to its end: the session ends and the Debug Console shows `main done`. No AVM is left. The debug entry next to the play button starts a second session with no question; Stop (after the Debug Console is cleared) ends the session and the AVM, and the console shows no `main done` afterwards. F5 with no `launch.json` debugs the active file. A changed command (a new variable in `[build.workers].env`) asks again, and Escape starts no AVM and no session. A `launch.json` configuration with `stopOnEntry` (F5, `${file}`) stops before the first statement, with no question for the approved command, and Stop ends its AVM. |
| `debug-untrusted` | An untrusted workspace: **Debug Program** says that it needs a trusted workspace, and shows no question and no session. No `oxabl debug-adapter` and no AVM starts, and F5 starts nothing either. |
| `inactive-regions` | A real `oxabl` (as `outline`) with `dim.p`, `shared.i`, `cond.p` and `red.p`, and `opsys = "UNIX"`. In `dim.p` only the `WIN32` branch is dimmed: the taken branch and the branch of a `SEARCH` condition are not. `oxabl.inactiveRegions.enable: false` removes the dimming and `true` puts it back, with no restart. `shared.i` alone dims only its `OPSYS = "VMS"` branch, because it does not know `flavour`. In the include context `red.p`, its `&ELSE` branch is dimmed too, and in fragment mode again only the `VMS` branch. In `cond.p`, a false condition on three lines dims its branch, and typing `NOT ` on the middle line removes the dimming. |
| `definition` | A real `oxabl` (as `outline`) with `main.p` and `util/recalc.p`. The `RUN util/recalc.p` target shows as a document link. F12 on it opens `recalc.p`. F12 on a use of a local variable puts the cursor on its `DEFINE`. It fails without a binary that answers both requests. |
| `multi-root` | A real `oxabl` (as `outline`) in a window of a `.code-workspace` file with the folders `alpha`, `beta` and `gamma`, each with its own `oxabl.toml` and `.df` and a `main.p` with an unused variable of its own (its finding in the Problems panel shows that the server of the folder has analysed the file). With only `alpha/main.p` open, the ABL Schema view has a node for each folder; `alpha` lists only `Alpha` and starts no daemon for `beta`, and opening `beta` starts its daemon and lists `Beta`. F12 waits for the finding of the file, then goes to the `.df` of the folder, once; the hover shows the table. The output channel logs the start of each server. `outside.p` is logged as outside every folder and its finding never shows, while the findings of the folder files do. A workspace file without `beta` stops its server and its daemon (idle timeout `8s`), and `alpha` and `gamma` still answer. A folder whose daemon start is held (`OXABL-TEST-HOLD:daemon.ready@12000` in its path) and that leaves the window right after its start is logged leaves no `oxabl lsp` process (found by its working directory). Its stop line must come at least 4 s after the removal was written, which shows that the stop waited for the start under way, and an edit in that folder's file afterwards reaches no stopped client (the channel holds no failed notification). This check needs a binary built with `cargo build -p oxabl --locked --features oxabl_common/test-panics`; the scenario fails when the binary does not hold the marker. Down to one folder, one `oxabl lsp` process remains. A second launch with the folders in the order `beta`, `alpha` gives the same answers. A third launch opens the `beta` schema node with no `beta` file open: **oxabl: Restart Server** starts a new server for `beta`, logs a second start, and the node lists `Beta`. A fourth launch opens the schema node of a folder with 4000 tables that no file started: it lists its tables (this checks the unstarted node, not the order of the schema requests). It then opens the node of a folder whose daemon panics at start (`OXABL-TEST-PANIC:daemon.ready` in its path): over 15 s the output channel has one start line for it and at most the two messages of one failed start appear (no retry loop). The daemons and the fake server are stopped in one outer `finally`. |
| `schema` | A real `oxabl` (as `outline`) with `oxabl.toml` naming `db/shop.df`, the directory `nodf` (no `.df` in it), `../outside/extra.df` and the empty directory `../later`. The ABL Schema view lists both databases and their tables, and the message above it names `nodf`. **oxabl: Filter Schema** with `mobile` keeps only the field whose description holds it, and the view message names the filter. A click on the field opens `shop.df` with the cursor on its `ADD FIELD` line, at the name. **Copy table.field** in its context menu puts `Customer.Phone` on the clipboard. The inline action on a table opens its details page. A filter with no match says so, and a table added to the `.df` on disk then shows in the view; so does a table added to `extra.df`, outside the workspace folder, and a `.df` created in `../later` (named `LATE.DF`: the watcher takes any case of the extension). |
| `schema-config-above` | A real `oxabl` (as `outline`). The workspace folder is `src`, and the `oxabl.toml` that names the schema is one directory above it. The ABL Schema view shows that schema, and an edit of that `oxabl.toml` that adds a `.df` shows the new database in the view. |
| `document-highlight` | A real `oxabl` (as `outline`) with `main.p`. With the cursor on a variable, the editor shows its four writes with the write colour and its two reads with the read colour. With the cursor on a name that does not resolve, it shows no read or write mark. It fails without a binary that answers `textDocument/documentHighlight`. |
| `folding` | A real `oxabl` (as `outline`) with `main.p`, a file with no indentation. **Fold All Block Comments** folds the block comment, so the server gives the kind `comment`. **Fold All** folds the procedure and shows its `END` line, and folds both blocks of an `IF ... THEN DO: ... ELSE DO:` with the `ELSE DO:` line visible. **Fold All Regions** folds the `// #region` and `&ANALYZE-SUSPEND` blocks and not the procedure. **Expand Selection** grows from a string to its statement and its procedure, and each step contains the one before it. In an `IF ... THEN` with a `DO:` block on its own line, it reaches the block and then the `IF` statement. |
| `references` | A real `oxabl` (as `outline`) with `main.p`, `batch.p` and `util/recalc.p`. **Find All References** on a local variable gives its 5 references, and on the `RUN util/recalc.p` target lists `batch.p`, a file that is not open. **Show Call Hierarchy** on `RUN tally` shows `main.p` as its caller. On a keyword outside every routine it shows the program, called by `batch.p`, and **Show Outgoing Calls** lists `recalc.p` and `tally`. VS Code asks for no call hierarchy item where the cursor is on no word. |
| `hierarchy` | A real `oxabl` (as `outline`) with `Shape.cls` and two classes that inherit it and override `Describe`, of which `Square.cls` is open. **oxabl: Go to Super Method** on the override opens `Shape.cls` at the name of the method. **Go to Implementations** on the method in `Shape.cls` lists `Square.cls` and `Circle.cls`, a file that is not open. **Peek Type Hierarchy** on the class shows it and its two subtypes. |
| `reference-lenses` | A real `oxabl` (as `outline`) with `main.p` (two `RUN tally` and the procedure), `batch.p` (runs `main.p`) and `util/recalc.p`. No code lens shows until `oxabl.referenceLenses.enable` is `true`. Then `main.p` shows `1 reference · used by 1 file` above the program and `2+ references · incomplete: calls through a handle are not followed` above `tally`. A click on each opens the references view, and its count and its rows are the places on the lens: two `RUN tally.` rows for the procedure, one `RUN main.p.` row for the program. Setting it to `false` removes the lenses, with no restart. It fails without a binary that answers `codeLens/resolve`. |
| `inlay-hints` | A real `oxabl` (as `outline`) in a project whose `oxabl.toml` enables `strict.locks` and loads a schema. The line of a `FIND` that names no lock shows the inlay hints `SHARE-LOCK` and `index custnum`. Setting `oxabl.inlayHints.locks` to `false` removes the lock hint and keeps the index hint, with no restart. After the lock hint is on again, a rewrite of `oxabl.toml` without the strict rule removes the lock hint and keeps the index hint. |
| `snippets` | No `oxabl` binary. In a project with no style and in a project with `keyword_case = "Lowercase"` in `[workspace.style]`, typing `trycat` and choosing the snippet from the suggest widget inserts the `DO TRANSACTION` block with upper case and lower case keywords. A change of the first project's `oxabl.toml` on disk gives the new case at once, although the extension keeps what it read. |
| `completion` | A real `oxabl` (as `outline`) in a project with a schema and `keyword_case = "Lowercase"`. Typing `fi` on a new line and asking for suggestions shows a `find` row from the server. Typing `trycat` shows exactly one `trycatch` row: the server serves the snippets, and the extension's own snippet provider gives nothing while the server completes. Choosing it inserts the `do transaction` block in lower case. Typing `display Customer.` opens the field list from the trigger character, and Enter writes a new line, not a field: no row is selected (`editor.suggest.selectionMode` of the `[abl]` defaults). |
| `call-fill` | A real `oxabl` (as `outline`) with `main.p`, which declares `DoWork` with an `INPUT` and an `OUTPUT` parameter, and `prog.p`, a program with the same modes. Choosing `DoWork` after `RUN DoW` writes `RUN DoWork (piCount, OUTPUT pcName).`; typing replaces the first placeholder and Tab goes to the second. Choosing `prog.p` after `RUN pro` writes `RUN prog.p (pcIn, OUTPUT piOut).` through the command `oxabl.fillCall`. |
| `lm-tools` | A real `oxabl` (as `outline`) with the fake AVM as the worker. A small driver extension (`driver-extension/`, loaded with `--extensionDevelopmentPath`) calls `vscode.lm.invokeTool` in the extension host, because a scenario cannot, and answers through files; it sets VS Code's test key and the setting `chat.tools.global.autoApprove` so that the confirmation of the compiling tools does not wait for a person. The eleven tools are registered with an input schema and a description. `oxabl_check` (a file, and the workspace), `oxabl_explain`, `oxabl_effects`, `oxabl_expand`, `oxabl_definition` and `oxabl_references` (by position, by name and file, and by name alone) give the answers of the daemon's tools, `oxabl_compile` gives the message of the compiler (`FAKE-FAIL (1234)`) and writes no r-code, `oxabl_xref`, `oxabl_listing` and `oxabl_debug_listing` give the compiler's views and write none either, and a long answer holds at most 32 KiB and says it is cut. A missing input, a `line` of 0, an unknown input, a path outside the workspace and a name that is not there are errors that say why. In a folder with no `oxabl.toml`, `oxabl_check` works with the defaults and the compiling tools say that no worker command is configured. In an untrusted workspace `oxabl_check` works and no compiling tool runs. A file outside the folder, and a link to one, is refused by name-and-file lookups and by every compiling tool. Two more sessions run `oxabl_build` against the fake AVM: the first build writes r-code, a second one compiles nothing, `files` compiles the named file or the unit that includes it, a failed unit is listed with its message, a call cancelled after 3.5 s ends the `oxabl build` process and the next call builds; and with `oxabl.build.enable: true` a call made while the build loop compiles waits for it, finds nothing to compile, and no moment shows two `oxabl build` processes of the project (the processes are read from `/proc`). If this scenario times out (120 s) on `oxabl_build` after a change of `VSCODE_VERSION`, look at the driver's test key first: it is VS Code's own and can be renamed, and without it the confirmation of `oxabl_build` waits for a person. |
| `semantic-tokens` | A real `oxabl` (as `outline`) with `main.p` and a schema, and colours for the token types `variable`, `databaseField` and `table` in `editor.semanticTokenColorCustomizations`. A variable (declaration and use), a database field and the table of a `FOR EACH` have the colour of their type. A name that does not resolve and a keyword keep the colour of the grammar. `oxabl.semanticTokens.enable: false` removes the colours and `true` brings them back, with no restart. It fails without a binary that answers `textDocument/semanticTokens/full`. |
| `diff-view` | A real `oxabl` (as `outline`) in a Git repository whose `main.p` has a committed text and a different working-tree text, with colours for the token types `variable`, `databaseField` and `table`. **Git: Open Changes** opens the diff. The left side, a `git:` document, has the colours of the type of each name, like the right side: a variable, a database field of the schema, the table of a `FOR EACH`. A name that does not resolve keeps the colour of the grammar. Each line that both sides show has the same colours on both. The text of the old side adds no finding to the Problems panel (an unused variable in it never shows), and the finding of the working-tree file stays. `oxabl.semanticTokens.enable: false` removes the colours of both sides and `true` brings them back, with no restart. After the diff closes, the file has the same finding. 36 other modified files of the repository are open as editors, shown in 3 editor groups: Quick Diff marks the changes in the visible editors (the run fails without a mark), and the output channel logs no announcement of a read-only document until the diff opens, and then one. |
| `diff-view-old-server` | The same repository, with a server that does not say `readOnlyDocuments` (a test build with `OXABL_TEST_HIDE_READ_ONLY` set, as an older server). The right side of the diff has the colours of the type, the left side has only the grammar, the client announces no document, no request fails in the output channel, and no error notification shows. It needs the binary with the test hooks (`--features oxabl_common/test-panics`), as `multi-root`. |
| `docs-view` | A real `oxabl` (as `outline`) with a fake documentation API (`lib/fake-docs.mjs`, synthetic pages; the scenario sets `OXABL_DOCS_API_URL`, and every other scenario gets a closed port). `oxabl.toml` says `proversion = "12.8"`. No request goes out before a person opens a page. Hover on `SUBSTRING(` shows the title and the link, no description, and sends no request; after the page is opened, hover also shows its first sentence and still sends no request. **oxabl: Open Documentation at Cursor** (`Shift+F1`) on `SUBSTRING(` asks for `SUBSTRING-function.html` of `openedge-abl-reference-128`, on `hBuf:NAME` for `NAME-attribute.html`, and on `oObj:ToString()` for the class page and then `ToString-method.html`; each page shows in a tab named after its heading, no page asks for a table of contents, and a `<script>` in a page does not run. A link of a page into the 13 bundle opens that page, and the next `F1` still asks the 12.8 bundle. A second open of a saved page makes no request. |
| `update-auto` | The extension installs a newer release from the fake API and sends the right headers. |
| `update-checksum` | A wrong SHA-256 installs nothing and shows no message. |
| `update-notify` | The `notify` mode shows a message and installs nothing. |
| `update-skip` | In `notify` mode, `Skip This Version` stores the version. After the throttle stamp is removed from `state.vscdb`, the next launch checks again and does not offer that version. `oxabl: Check for Updates` offers it. |
| `update-none`, `update-error` | No newer version and an HTTP 500 give no request for a release and no message. |
| `update-autoupdate-off` | Mode `auto` with `extensions.autoUpdate: false` shows the "is available" message and does not download the VSIX. |
| `update-throttle` | A second launch of the same profile makes no tag listing. |
| `update-installed-reload` | After an automatic install, `oxabl: Check for Updates` says the version is installed and asks for a reload. The VSIX is downloaded once. |
| `update-two-profiles` | Two VS Code profiles (`--profile`) share one extensions folder. After the default profile updates to the newer version, the other profile still lists the old one. Its own automatic check installs the new version and shows "updated to v99.0.0", not silence. |
| `update-manual-no-tags` | An empty tag list gives "no extension releases found" and not "up to date". |

The build scenarios run the extension against a fake `oxabl` (`lib/fake-oxabl.mjs`: a
Node script that answers `--version`, `build --help`, `build --print-config --json`
and `lsp`, plays the event stream that the scenario scripts for `build --events`,
and logs each call and each signal to `FAKE_OXABL_LOG`). The fake is the binary
only; the extension is the program under test.

| Scenario | What it checks |
| --- | --- |
| `build-open` | The build at open: the status bar shows `preparing`, then `done/total · N% cached`, then the check mark and hides. One notification names the units and the cache share. The build runs with `--events --yield --wait-lock 3600` in the root, after `--print-config --json`. A save builds again and shows no notification. |
| `build-save-keeps-its-build` | The watcher event that follows a save neither cancels the build of that save nor delays it. |
| `build-burst-save` | Ten saves while a build runs: one `SIGINT` to that build, one new build that completes. |
| `build-burst-disk` | Two hundred files written on disk while a build runs: the same. Files in the output and state directories start no build. |
| `build-beside-source` | A root whose configuration has `build.rcode = "beside-source"` and no `build.output` builds at open. Two hundred `.r` files written into the source directories (and `.R`, and below `pkg/`) start no build; a `.p` written beside them starts one. |
| `build-config-refused` | `--print-config` exits 2 with the error of a binary that does not know `build.rcode`: an error notification gives that reason, and no build runs. |
| `build-diagnostic` | A compiler message shows in the Problems panel. A failed first build gives an error notification, and `oxabl: 1 failed` stays in the status bar. |
| `build-untrusted` | An untrusted workspace runs no `oxabl build`, not even `--print-config`. Granting trust starts the build. |
| `build-external-preemption` | A build that exits 130 without a signal from the extension: the status bar says `running elsewhere` and one more build starts. |
| `build-unkeyed` | A report with units without a compile key gives one warning with the count, the reason and how to finish the setup; a later build with the same reason gives none. |
| `build-too-old` | A binary without `--yield` is not used and not updated when it is not managed. |
| `build-too-old-managed` | A managed binary without `--yield` and without `self-update` is replaced by the newest release, then builds. |
| `build-binary-changed` | A binary that reports a new version restarts the language server once. |
| `build-install` | With no binary, the install prompt shows. `Install` puts the release asset into `OXABL_INSTALL_DIR`, writes the install record (`installer: "vscode"`), leaves no staged file, and the build runs with it. |
| `install-no-project` | No `oxabl.toml` and no binary: the install prompt shows. `Install` starts the language server with the installed CLI. No message is about `oxabl.toml` or a build, and no `oxabl build` runs, not even `--print-config`. |
| `quiet-no-project` | A binary and no `oxabl.toml`: the language server starts, no oxabl message shows, and no `oxabl build` runs. |
| `build-install-bad-checksum` | A wrong checksum installs nothing and writes no record. |
| `cli-update-auto` | In `auto` mode the update check asks a managed binary (`self-update --check --json`), runs `self-update`, says "oxabl CLI updated" in the status bar and restarts the language server. |
| `cli-update-notify` | In `notify` mode the prompt for the CLI has Update, Release Notes and Skip This Version, installs nothing before the answer, and `Update` installs. |
| `cli-update-unmanaged` | A binary that the install record does not name is never asked to update; the output channel says why. |
| `cli-update-check-fails` | A check that fails installs nothing, shows no error on an automatic check, and logs the reason. |
| `cli-update-manual-current` | In `off` mode nothing is asked by itself; `oxabl: Check for Updates` says the CLI is up to date. |

The highlight and markdown scenarios run with `oxabl.updates` set to `off` and
assert that the fake API received no request. Every launch needs
`OXABL_UPDATE_API_URL` on a loopback fake server (`launch` refuses anything
else), so no scenario reaches `api.github.com`.

Every VS Code starts with `OXABL_INSTALL_DIR` and `XDG_DATA_HOME` inside its profile, so
the default install path and the install record are never those of the machine. It also
starts with a `PATH` that holds no `oxabl` executable and with
`VSCODE_CLI=1`, so it does not read the login shell's environment. The run
behaves like a machine with no language server. After each scenario the run
fails when a process with the scenario's profile directory in its command line
is still running, and kills it.

Two more scenarios measure what the extension costs the machine. They run only
when `OXABL_E2E_SCENARIOS` names them, and their settings are in
`scenarios/server.mjs`.

| Scenario | What it measures |
| --- | --- |
| `server-crash-loop` | A server that exits at once: how often the client starts it again. |
| `server-soak` | A real `oxabl` (`OXABL_E2E_OXABL`) on a large fuzzed file. Text is first typed at key-repeat speed (about 39 characters a second): the checks fail when the main thread of the window blocks for more than 1 second, when it is blocked for more than 10% of a sample, or when the window takes fewer than 28 characters a second. Then the scenario types as fast as it can and checks that the window still answers within 30 seconds. Then five window reloads. It reports memory, threads and CPU of the extension host and the server, the number of `oxabl` processes, and how long the window was blocked. Input at that stress speed (about 78 characters a second; the limit is about 45) blocks the window for seconds in every language with a grammar: see "Input faster than VS Code tokenizes" in `docs/design/vscode-extension.md`. |

For example, the soak with the server off, the same text in VS Code's own C
grammar for comparison, and a CPU profile of the window while it types:

```bash
OXABL_E2E_SCENARIOS=server-soak OXABL_E2E_NO_SERVER=1 OXABL_E2E_OXABL=<oxabl> \
  OXABL_E2E_RUNTIME=<short dir> xvfb-run -a pnpm run test:e2e
OXABL_E2E_SCENARIOS=server-soak OXABL_E2E_NO_SERVER=1 OXABL_E2E_OXABL=<oxabl> \
  OXABL_E2E_RUNTIME=<short dir> OXABL_E2E_BIG_FILE=big.c xvfb-run -a pnpm run test:e2e
OXABL_E2E_SCENARIOS=server-soak OXABL_E2E_NO_SERVER=1 OXABL_E2E_OXABL=<oxabl> \
  OXABL_E2E_RUNTIME=<short dir> OXABL_E2E_PROFILE=window.cpuprofile xvfb-run -a pnpm run test:e2e
```

To open the file of `server-soak` by hand, write it from `clients/vscode`:

```bash
node -e 'import("./test/e2e/scenarios/server.mjs").then(m => require("fs").writeFileSync("big.p", m.fuzzedFile(400000)))'
```

Settings through the environment:

- `OXABL_E2E_SCENARIOS=highlight,markdown` runs the scenarios whose name starts
  with one of the prefixes.
- `OXABL_E2E_VSCODE_VERSION=1.147.0` runs another VS Code than the pinned one.
- `OXABL_E2E_VSIX=<file>` tests that VSIX. Without it, the run packages the
  tree with `scripts/package-vsix.sh`.
- `OXABL_E2E_SHARD=<i>/<n>` runs shard `i` of `n`. `lib/shard.mjs` puts the
  scenarios in shards by their weight in `SCENARIO_WEIGHTS`, so the shards end
  at about the same time. CI runs four shards. Give a new slow scenario a weight.
- `OXABL_E2E_JOBS=<n>` runs `n` workers on this machine, each in its own
  `xvfb-run`, with its own work folder under `.work/worker-<i>` and its own
  runtime folder under `OXABL_E2E_RUNTIME`. Run it without `xvfb-run` in front.

The run installs the VSIX once into a template folder and copies it into the
profile of each scenario that installs the same VSIX with no other option.

`runCommand` (`lib/editor.mjs`) runs a command from the Command Palette. It waits for the list of the palette before it types. A try in which the row of the command never gets the focus is closed and made again (three tries), and the error names the input, the rows and the focused row of each try.

Output goes to git-ignored folders: `screenshots/` (one PNG per scenario) and
`.work/` (the VSIX files and one profile per scenario). The run prints the
screenshot folder at the end.

To change a colour constant, read the theme files of the pinned VS Code under
`resources/app/extensions/theme-defaults/themes/`.
