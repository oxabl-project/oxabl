# Native Windows

Oxabl 0.17.0 runs natively on Windows: `check`, `format`, `explain`, the language server, the daemon, the MCP server (also with `--allow-build`), `build`, `run`, the compile views, the debug adapter, `dotnet-catalog` and the VS Code extension. Before, only `check`, `format` and the self-update ran there, and the other commands said "run oxabl in WSL". The one part that stays Unix only is the remote build cache (`remote-cache`): its client, `oxabl-cache-client`, writes identity files with Unix modes, so the Windows binary has no remote cache until the client supports Windows.

This document is the plan that each part of the port follows. It names the rules that every part keeps. A part that needs another rule changes this document first.

Status: the code of every part is written and compiles for the target: `oxabl_sys`, the lock holder file, the named pipe transport (`oxabl_sys::pipe` and `oxabl_daemon::ipc::windows`), the registration on Windows (`oxabl_daemon::registry`), Windows paths and URIs, the daemon, language server and MCP server lifecycle (the stop event, the root watch, the stderr and stdin rules, the spawn), `oxabl_build` (file identity, durability, cache and output code, the worker jobs, the compile views), `oxabl run`, the debug adapter and the fake AVM, the .NET assembly catalog (`oxabl_dotnet`), and the VS Code extension with its bundled VSIX. The test harness runs on Windows too (see "Tests"), and four CI jobs run it on a Windows runner: `windows-binary`, `windows-lsp`, `windows-build` and `vscode-e2e-windows`. The jobs ran on the pull request of this port, and the later commits of the branch fix what those runs found. The steps of `windows-lsp`, `windows-build` and `vscode-e2e-windows` now pass on a Windows 11 virtual machine. No result of the GitHub-hosted `windows-latest` runner exists for the fixed branch yet. Open: that CI run, the opt-in real-AVM suite on a Windows machine with OpenEdge, and the remote cache.

## Scope and limits

- Target: `x86_64-pc-windows-msvc`. No 32-bit target, no ARM, no `-gnu` target.
- Minimum system: Windows 10 version 1809 and Windows Server 2019. This is a support decision. Every call that oxabl makes exists since Windows 8 (`FileIdInfo`, nested job objects, `QueryFullProcessImageNameW`), so the floor is not a technical limit.
- The AVM on Windows is `_progres.exe` (batch, `-b`) for the build workers and `prowin.exe` for `oxabl run`. Both come from an OpenEdge install. Oxabl never ships one.
- Network drives work for `check`, `format` and the language server. The build state and the daemon registration refuse a remote file system, as on Unix.

## The FFI boundary

All calls into the operating system go through one crate: `crates/oxabl_sys`. No other crate has production `unsafe` (only test-only `std::env::set_var` helpers in integration tests), and no other crate depends on `windows-sys`. (`rustix` stays in the crates that use it today. A call moves to `oxabl_sys` when a Windows version of it is needed.)

`oxabl_sys` has safe public functions. On Unix they use `rustix`, which is safe. On Windows they use `windows-sys` 0.61, which is `unsafe` to call. The same function gives the same answer on both systems for the same situation, and the Unix tests state that answer.

Rules for the crate:

- It has its own `[lints]` table. It equals the workspace table, except `unsafe_code = "allow"`. `undocumented_unsafe_blocks = "deny"` stays on, so each `unsafe` block has a `// SAFETY:` comment that states the invariant. A crate cannot extend the workspace table and change one entry, so the table is written out. Keep it equal to the root `Cargo.toml`.
- The tigerstyle ratchet counts `unsafe_code` for each crate. It runs on Linux, where no Windows code is compiled, so `oxabl_sys` has no finding there. A Windows host that runs `cargo xtask tigerstyle` would count each `unsafe` block, because the tool passes `-W unsafe-code` after the crate's own table. The ratchet runs on Linux CI only.
- A handle is a `std::os::windows::io::OwnedHandle` inside the crate, so it closes on drop and moves between threads. A raw handle leaves the crate only where a caller needs it for a wait or a check (`NamedEvent::raw_handle`, `handle_owner_is_current_user`, `cancel_synchronous_io`).
- Memory that the system allocates (`LocalAlloc`, for security descriptors and SID text) has a drop type that calls `LocalFree`.
- A function that opens a path uses `std` where `std` can (`OpenOptionsExt::access_mode`, `share_mode` and `custom_flags`, and `Metadata::file_attributes`). `std` adds the `\\?\` prefix for long paths. A function that needs a raw wide path (`create_private_dir`, the drive type) refuses a NUL and does not add the prefix.
- A fact with no system call (the time conversion, the file id split, the ACE classification, the judgement of a DACL) is a plain function. It compiles on every system and the Linux tests run it.
- Every `#[cfg(windows)]` item must compile with no warning. `cargo check -p oxabl_sys --target x86_64-pc-windows-msvc --all-targets` and the same command with `clippy -- -D warnings` are part of the check of each change. A Linux machine runs them with the `x86_64-pc-windows-msvc` target installed. No CI job runs them yet: a later change adds them to `cargo xtask ci`, and the `windows-binary` job gets the tests that only Windows runs.

The public functions:

| Module | Function | Unix | Windows |
| --- | --- | --- | --- |
| `file_facts` | `file_facts(&File)`, `file_facts_at(&Path)` | `fstat`, `stat` | `FileIdInfo` and `FileBasicInfo` of a handle with attribute access and every share mode |
| `process` | `process_alive(pid)` | `kill(pid, 0)`: `ESRCH` is dead, `EPERM` is alive | `OpenProcess` with query access and `GetExitCodeProcess`; `ERROR_INVALID_PARAMETER` is dead, any other error is alive |
| | `process_image(pid)` | `/proc/<pid>/exe` (Linux), `None` elsewhere | `QueryFullProcessImageNameW`, buffer up to 32,768 wide characters |
| | `terminate_process(pid, force)` | `SIGTERM`, or `SIGKILL` with `force` | `TerminateProcess(handle, 1)` |
| | `wait_process_exited(pid)` | gone, or a zombie in `/proc/<pid>/stat` | `WaitForSingleObject(handle, 0)` on a `SYNCHRONIZE` handle |
| `security` | `current_user_sid()` | the numeric user id | the SID text of the process token |
| | `create_private_dir(path)` | mode `0700` | `CreateDirectoryW` with `D:P(A;;GA;;;<sid>)` |
| | `is_private_dir_owned_by_current_user(path)` | owner and mode, no link | owner, no reparse point, no foreign allow entry in the DACL |
| | `owner_is_current_user(&File)` | `fstat` owner | `GetSecurityInfo` owner |
| | `handle_owner_is_current_user(isize)` | none | the same, for a pipe handle |
| | `is_reparse_point(path)`, `open_no_reparse(path)` | symbolic link, `O_NOFOLLOW` | reparse point attribute, `FILE_FLAG_OPEN_REPARSE_POINT` |
| `filesystem` | `is_remote_filesystem(path)` | `false` (the `statfs` check stays in `oxabl_build`) | UNC path, or `GetDriveTypeW` is `DRIVE_REMOTE` |
| | `cancel_synchronous_io(handle)` | none | `CancelSynchronousIo` |
| | `ThreadHandle::of_current_thread()`, `ThreadHandle::cancel_synchronous_io()` | none | `DuplicateHandle` of the calling thread (with `THREAD_TERMINATE`) that the value owns, and `CancelSynchronousIo` through it |
| `console` | `suppress_crash_dialogs()`, `redirect_stderr_to_null()`, `redirect_stdin_to_null()` | nothing | `SetErrorMode`, `SetStdHandle` of `NUL` (for stdin the old handle is closed too) |
| `named_event` | `NamedEvent` | none | `CreateEventW`, `OpenEventW`, `SetEvent`, `WaitForSingleObject` |
| `job` | `JobObject` | none | `CreateJobObjectW` with `JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE`, and with `JOB_OBJECT_LIMIT_BREAKAWAY_OK` for `new_kill_on_close_with_breakaway` |
| `pipe` | `PipeListener`, `PipeStream`, `probe` | none | `CreateNamedPipeW` and `CreateFileW` with `FILE_FLAG_OVERLAPPED`, one `OVERLAPPED` and one event for each call |

Decisions in the table:

- "I cannot tell" is never "dead" and never "private". `process_alive` is `true` on an unexpected error. `is_private_dir_owned_by_current_user` is `false` for a missing DACL (it allows everybody), for an allow entry of a kind it cannot read (compound, object, callback, or a type it does not know) and for a SID that is not the current user, `SYSTEM` or the Administrators group.
- The owner of a private directory or a pipe is the current user or the Administrators group. A process with an elevated token owns what it creates as the Administrators group. Nobody who is not an administrator can create an object with that owner. The DACL check does the rest.
- `NamedEvent::create` fails with `AlreadyExists` when the name exists. `CreateEventW` returns a handle to an existing event and sets `ERROR_ALREADY_EXISTS`. An event that exists was made by another process, so it is not ours. The event has the same private DACL as the directory: another user can neither signal it nor squat it.
- A `JobObject` has no name. It is a handle, and the processes in it end when the last handle closes, also when the owner is killed.
- `file_facts_at` opens the file for attribute reads only, with every share mode. It never blocks a delete or a rename by another process.

## The daemon transport

The daemon needs an endpoint that only the current user can reach, that a client finds by name, and that goes away with the daemon. A named pipe has all three. It also has `GetNamedPipeClientProcessId` and `GetNamedPipeServerProcessId`, which tell each side which process is on the other end. A socket file would keep the stale-file problem of Unix.

The pipe name is `\\.\pipe\oxabl-<user hash>-<directory hash>-<root hash>`. Each hash is 16 hex digits of the FNV-1a hash (`pipe_name_for`). The user hash is of the SID text (`security::current_user_sid`). The directory hash is of the registration directory, and the root hash is of the canonical root path, both in the Windows path key (no verbatim prefix, `\` separators, ASCII lower case). The user hash keeps two users on one machine from sharing a name. The directory hash does the job that the directory does for a socket on Unix: two registration directories (a test sets `XDG_RUNTIME_DIR`) have two pipes for one root. Clients that share the default `%LOCALAPPDATA%\oxabl\daemon` derive one name.

The server side:

- `CreateNamedPipeW` with `PIPE_ACCESS_DUPLEX | FILE_FLAG_FIRST_PIPE_INSTANCE | FILE_FLAG_OVERLAPPED`. `FILE_FLAG_FIRST_PIPE_INSTANCE` makes the call fail when an instance of the name exists. A daemon that finds the name taken does not start, as a daemon that cannot take the start lock exits with status 75 on Unix.
- `PIPE_TYPE_BYTE | PIPE_READMODE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS`. The frames of the daemon have their own length headers, so a byte pipe is right, and a remote client is never wanted.
- The security descriptor is `D:P(A;;GA;;;<sid>)`, the same as `create_private_dir`. A client of another user cannot open the pipe.
- `FILE_FLAG_OVERLAPPED` is required. A reader thread and a writer thread of one connection share one handle. A synchronous handle serialises the calls of all threads, so a blocked read would block the write of an answer. With overlapped I/O each thread has its own `OVERLAPPED` and its own event, and the two calls run at the same time. The `transport` module keeps its layout: a reader that never waits on the consumer, a writer with a queue, and a high-water mark that closes the connection.
- The accept loop waits on two handles with `WaitForMultipleObjects`: the `OVERLAPPED` event of `ConnectNamedPipe` and the stop event (`NamedEvent::raw_handle`). It makes the next pipe instance before it hands the connected one to a connection, so there is always a listening instance.
- After `ConnectNamedPipe`, the server reads `GetNamedPipeClientProcessId` for its log line.

The client side:

- `CreateFileW` on the pipe name with `SECURITY_SQOS_PRESENT | SECURITY_IDENTIFICATION`. The server can then read the client's identity and cannot act as the client. A pipe that is busy gives `ERROR_PIPE_BUSY`, and the client waits with `WaitNamedPipeW` for a bounded time.
- After the connect, the client checks the pipe it got. `handle_owner_is_current_user(handle)` must be true, and `GetNamedPipeServerProcessId` must name the pid in the registration. A pipe with another owner or another pid is a squatter. The client closes it, reports it, and sends no byte.
- A connection that cannot be made means "not running", as on Unix: the registration is stale, and the client removes it and starts a daemon.

Both sides use the frames of `oxabl_daemon_protocol` with no change. The transport is the only part that knows about the pipe, and `oxabl lsp` and `oxabl mcp` keep their threads.

What the code does, where it differs from the list above:

- `PipeListener::accept_timeout` waits on the event of `ConnectNamedPipe` for at most the timeout, as `ipc/unix.rs` does. The stop event as a second handle belongs to the lifecycle part. A wait that times out cancels the call with `CancelIoEx` and drains it with `GetOverlappedResult(.., TRUE)`, so the kernel never writes to an `OVERLAPPED` that has left the stack. The waiting instance stays for the next call.
- A client that connects and leaves before the server calls `ConnectNamedPipe` makes the call fail with `ERROR_NO_DATA`. It is a client for the caller, as the liveness probe is on Unix: a connection that reads as the end of the input.
- `shutdown_both` sets a flag and cancels every call in flight on the handle with `CancelIoEx`. It does not call `DisconnectNamedPipe`, which discards the data that the client has not read, and the writer of the daemon has just written its last answers. The handle closes with its last clone, and the client reads what is left and then the end of the stream. A read after a shutdown is the end of the input, and a write is `BrokenPipe`.
- `PipeStream::connect` checks the owner of the pipe. The pid check against the registration is made by `probe` (`daemon_state` and `stop_daemon` compare `GetNamedPipeServerProcessId` with the registered pid), because `connect` has no registration.
- The ACE of `D:P(A;;GA;;;<sid>)` has no inheritance flags, so a file in the private directory gets the default DACL of the process token. The directory is the access control.

## The registration directory

The registration holds the pid, the endpoint and the contract. On Unix it is in `$XDG_RUNTIME_DIR/oxabl/daemon`. On Windows it is `%LOCALAPPDATA%\oxabl\daemon`.

- `XDG_RUNTIME_DIR` stays as an override on both systems. The tests set it, so a test never writes in the real directory.
- `%LOCALAPPDATA%` is local to the machine and to the user, and it does not roam. A directory on a remote file system is refused with `is_remote_filesystem`.
- The directory comes from `security::create_private_dir`. An existing one is checked with `is_private_dir_owned_by_current_user`. It is used or refused, never repaired, as on Unix.
- The file stem on Windows is the hash only, `<root hash>.json`. The Unix stem is a flattened path. A Windows path is long and has a drive letter and characters that a file name cannot hold. A hash has a known length and no such character. The registration holds the root in its text.
- Windows has no socket file. The registration names the pipe. The stale check is the check of the pid (`process_alive` and `process_image`) and a failed connect.
- A registration is written to a temporary file, flushed with `sync_all` and renamed over the target.

## Paths and URIs

- Canonical paths come from one helper. It calls `dunce::canonicalize`, which gives `C:\work\x` and not `\\?\C:\work\x` where the short form is valid. `std::fs::canonicalize` gives the verbatim form, and the two forms of one path would give two daemons.
- A drive that `subst` made, or a mapped network drive, is keyed by its canonical path. The daemon serves one canonical root. A client that reaches it through `S:\x` and one that uses `C:\work\x` find the same daemon.
- A client names a document with its own spelling. A URI under the workspace root is rewritten to the client's spelling on the way out: the daemon keeps the canonical path inside, and the answer uses the root as the client sent it. A URI outside the root is never rewritten.
- `WatchScope` compares paths with the case folded on Windows, because the file system does. A file event for `C:\Work\A.p` reaches a buffer that was opened as `c:\work\a.p`. The fold is in one function with a test for each class of character that it handles. Where the fold cannot decide, the scope says "affects the session".
- The `file:` URI of a drive path is `file:///C:/work/x.p`. The percent-coding and the case of the drive letter follow what the client sent, as the Unix code keeps the client's spelling.

## The lifecycle of the daemon

- **Root watch.** On Unix the daemon keeps a descriptor of the root, and a thread looks at it each second. On Windows a directory handle that stays open can block the rename and the delete of the directory. The daemon holds no handle. `RootWatch::new` reads the volume and the file id of the canonical root with `file_facts_at`, which opens the root for attribute reads with every share mode and closes it before it returns. A thread looks at the root once each second the same way. A missing path (`NotFound`) is `Gone` and ends the daemon, also when it has a client. Another file id is `Replaced`, which ends a daemon with no client only. Any other error, `ERROR_ACCESS_DENIED` and `ERROR_SHARING_VIOLATION` included, is `Unknown` and the daemon keeps serving: a directory that is being deleted refuses a new open with an access error until its last handle closes, and a scanner holds a file for a few milliseconds, so neither proves that the root is gone. The next look decides. The rules are a pure function (`judge`), and the tests of the module run on Linux too, against the device and inode that `file_facts_at` gives there.
- **Spawn.** The client starts the daemon with `CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP | CREATE_BREAKAWAY_FROM_JOB`. The first flag keeps a console window from showing. The second keeps a Ctrl+C in the client's console from reaching the daemon. The third keeps the daemon alive when an editor ends the job that holds the client. A job that forbids breakaway makes the spawn fail with `ERROR_ACCESS_DENIED`. The client then spawns again with the first two flags only, and the daemon may end with the job. The fallback is logged on the client's stderr. Any other spawn error is final: a flag does not mend a missing executable.
- **Working directory.** The daemon starts with its registration directory as `current_dir`. A daemon that has the root as its working directory blocks the delete of the root.
- **Standard handles.** The daemon starts with its input and its output at `NUL` and its error inherited from the client, as on Unix: the log of the editor that started it. Nothing on Windows waits for the reader of a pipe to go, as `poll` does on Unix, so the daemon starts no watcher. A write to stderr that fails with `ERROR_BROKEN_PIPE`, `ERROR_NO_DATA` or `ERROR_PIPE_NOT_CONNECTED` points stderr at `NUL` once (`stderr::reader_failed`, `console::redirect_stderr_to_null`), and every later write succeeds. Every log line of the daemon goes through `stderr::log`, so the first one that finds the reader gone is the only one that is lost. Until then stderr is the original handle, so the last message of a daemon that aborts reaches an editor that still reads. The daemon writes no crash report file: a late crash message of a daemon whose editor has gone has no reader, as it has none on Unix.
- **Crash dialogs.** `suppress_crash_dialogs` runs first in `run_daemon`, and in `main` of a test build (`test-panics`), so a test that aborts a process never waits for a click. Each worker that oxabl starts calls it in its own part.
- **Stop.** `oxabl daemon --stop` and the self-update stop a daemon by name: `NamedEvent::open("Local\oxabl-daemon-stop-<pid>")`, then `signal`. The daemon creates the event in `Listener::bind`, before it registers (`listener::stop_event_name` and `registry::end_process` build the same name). A daemon that cannot create it does not start. A thread of the accept loop waits on it with no time limit, and a signal sets the stop flag and wakes the loop with a connection, as the idle watcher does. The daemon then ends without waiting for its clients, as it does when its root is gone, and removes its registration. A thread is used and not a second handle in the wait of `PipeListener::accept_timeout`, so the pipe code of `oxabl_sys` has one wait only; the cost is one thread. The client waits for the pid to go (`wait_process_exited`) for a bounded time. If the daemon does not end, the client checks `process_image` (a reused pid is left alone) and calls `terminate_process`. `TerminateProcess` leaves the registration, which the next client finds stale and removes.
- **Replaced executable.** `executable_replaced(pid)` is `true` on Windows when no file is at the image path of the process (`process_image`). Windows cannot delete or overwrite a running executable, but it can rename it, and then the image path may follow the rename or not. In the second case the build time that the daemon registered tells the new file from the old one (`older_than_this_build`). The path of the image is not compared with the path of the client: two installs of one build would then replace the daemon of each other in turn.
- **High water.** On Unix a connection whose queue passes the high-water mark is closed, and a blocked write fails with the close. On Windows a write on an overlapped handle to a peer that does not read stays pending, so the writer cancels it with `CancelIoEx` on its own handle. The stdio of `oxabl lsp` has a synchronous read on stdin, which no other thread can end by closing the handle. Its reader records a `filesystem::ThreadHandle` of its own thread at the first read. A close sets a flag, cancels the read through that handle (`CancelSynchronousIo`) and points stdin at `NUL` (`console::redirect_stdin_to_null`, which also closes the old handle, so the editor's next write fails). The cancelled read, and every read after it, is the end of the input. The handle is a duplicate that the closure owns, so it stays valid after the reader thread's `JoinHandle` is gone.

## `oxabl build`, the compile views, `oxabl run` and the debug adapter

These need the most from the system.

### File identity

The daemon and the build graph use `file_facts` for what Unix gives with `stat`. `volume` with `file_id_high` and `file_id_low` is the identity. `change_time_ns` is the change time. Two files on one volume never have one id, and a rename keeps the id. NTFS and ReFS have 128-bit ids. A file system without them (FAT32, exFAT) answers with the 64-bit file index in `file_id_low`.

The daemon's `FileIdentity` in `session.rs` is the first user. A rename over a file that keeps its length and its modified time changes the id and the change time, so it is a change.

The change time is the NTFS `ChangeTime`. It moves on any write and on a metadata change, and the calls that set the modified time do not set it. This is the Windows form of `ctime`.

### Durability

Unix flushes a file with `sync_all` and the directory with a second `fsync`. Windows has no directory flush. NTFS journals its metadata, so a rename that succeeded is durable after the next journal write. The rule on Windows is: `sync_all` on each file before its rename, and no directory flush. A comment at the place says why.

A rename on Windows fails with `ERROR_SHARING_VIOLATION` or `ERROR_ACCESS_DENIED` when another process holds the target open without delete sharing. An indexer or a virus scanner does this for a few milliseconds. A rename retries a bounded number of times (10 times, 20 ms apart) on these two errors and no other. The last error is returned.

### The workspace lock and `--yield`

The workspace lock is `LockFileEx`, through `File::try_lock`. A locked region cannot be read by another process, so a pid in the lock file is unreadable for the one process that needs it: the one that finds the lock busy. The lock file stays empty. The holder writes `<pid>` or `<pid> yield` to a sibling file, `<name>.holder` (`build.lock.holder`), and removes it when the lock drops. The text goes to a temporary file and is renamed over the holder file, so a reader never sees half of it. A holder that is killed leaves the file, and the next holder replaces it. A reader of a stale file acts on a pid, so the stop of a yielding build checks the command line first. A lock that an older oxabl took names the holder in the lock file, so the reader falls back to that file when there is no holder file.

`oxabl build --yield` stops an older yielding build with `SIGINT` on Unix. On Windows a process cannot send `SIGINT` to another process. The yielding build creates `Local\oxabl-build-yield-<pid>` at the start. The newer build reads the holder file, checks the pid and the image, opens the event and signals it. The yielding build waits on the event in the thread that already waits for the cancel flag. It stops as `SIGINT` stops it: the workers end, the output goes back, and the exit code is 130.

### Job objects

`oxabl build`, the compile views and `oxabl run` start the AVM in a `JobObject` with `JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE`. The AVM, and each process that it starts, end with the tool when the tool is killed. This replaces the process groups and the `SIGKILL` of the Unix code. A cancel is `JobObject::terminate`. The grace time of a cancel stays: the tool first sends the worker its `quit` message, and calls `terminate` after the grace.

`oxabl build --yield` and the worker processes follow the rules of this section: each worker is in a job of its own (`worker::kill::Group`), the job is the group that a second `Ctrl+C` ends at once, a worker starts with `CREATE_NO_WINDOW`, and the private directory of the startup program is made with `create_private_dir`. A tool that is itself in a job (an editor, CI) is common. Windows 8 and later allow nested jobs, so the assignment works. A build in a job that forbids nesting gets `ERROR_ACCESS_DENIED` from `assign_process`. The build stops with a message that names the cause. It does not start a worker that nothing would end.

### The AVM and its protocol

The worker protocol (`OXW1`) runs over the standard input and output of the AVM. `_progres.exe -b` reads its standard input on OpenEdge 12.8 for Windows: the unnamed input stream that `IMPORT UNFORMATTED` reads gives the lines that the tool wrote. This was checked on that version before this design, and the real-AVM suite must repeat the check. The worker program tests `OPSYS = "WIN32"` where the platform matters. A version that does not give the lines is a hard error at the start, not a hang.

Other differences:

- **PROPATH.** The AVM takes a comma-separated PROPATH, and `_progres.exe` and `prowin.exe` ignore the `PROPATH` variable unless they are started with `-basekey INI -ininame <file>`. The build worker sets the PROPATH with an assignment inside the worker program, which works as it is. `oxabl run` starts a client for a person, so it passes a generated ini file (`<state>/run/oxabl-run-<hash>.ini`, both the `[Startup]` and the `[WinChar Startup]` section) and sets the variable too (`docs/design/build-tool/config.md`, "On Windows").
- **`opsys`.** `[workspace.preprocessor].opsys` defaults to `UNIX` on every system, because the analysis does not know where the code compiles (`docs/overview.md`, the preprocessor). A Windows worker reports `WIN32`, and the handshake stops the build with `the analysis and the worker disagree on predefined names`. So a Windows build sets `opsys = "WIN32"`. The real-AVM test harness writes it for a worker root with a drive letter.
- **Settings.** `showcfgd.exe` gives the settings of an installation (`DLC`, the version, the code page), as it does on Unix. The probe reads its output.
- **Paths.** The AVM accepts a forward slash in a path. The tool writes forward slashes in the paths that it sends (`paths::windows::worker_text`), and reads both. The worker program writes the `dlc` and `cwd` facts and the paths of `HASHTREE` with forward slashes (`slashed`), and tests a root with `isAbsPath` (a slash, a drive or a share). A name that a Windows worker reports (a drive or a share in the `$DLC` or the root of the worker) is compared as a Windows path: backslashes turn into slashes and the directory prefix matches ignoring case (`verify::reads::canonical_name`). The compile part of the worker program is not changed for this: it hashes into every compile key, and it already works with the forward slashes that oxabl sends.
- **Case.** The file system is case-insensitive. The compile key uses the path as the AVM reports it, and the graph compares the folded form.
- **`oxabl run`.** The session for a person is `prowin.exe` (the AppBuilder) or `_progres.exe` in a console, as `[run]` says. `prowin.exe` has its own window, so `run` does not wait on its standard handles. It waits on the process, and puts it in the job as above.
- **The debug adapter.** The AVM listens on the debug port, and the adapter connects over TCP on `127.0.0.1`. The adapter ends the AVM with the debug protocol's `stop`, then kills the process that it started (`TerminateProcess`) after a bounded time. It does not put the AVM in a job object, so when the adapter ends without this stop (it crashes, or the editor kills it), the AVM it started keeps running until its program ends. This is a known issue (oxabl-project/oxabl#868): the fix is a kill-on-close job, as `oxabl run` uses. The wrapper program writes the process id of the AVM, which it gets from `GetCurrentProcessId` of `kernel32.dll` (Linux reads `/proc/self/stat`). When the adapter started `_progres.exe` itself, that id is the id of its child, so a kill of the child confirms the end. A command in front of the AVM (`env.exe`, `cmd.exe`) starts the AVM as a new process, because Windows has no `exec`: the end is then confirmed only with a `terminateCommand` such as `["taskkill", "/F", "/PID", "{pid}"]`. `_progres.exe` ignores the `PROPATH` variable, so for a Windows AVM the adapter writes the launch's PROPATH (and the agent PROPATH of a `pasoe` launch) to an ini file beside the wrapper and adds `-basekey INI -ininame <file>`, as `oxabl run` does (`docs/design/debugger.md`, the `propath` argument).
- **The .NET assembly catalog.** The class catalog for `USING` reads the assemblies that the AVM loads. On Windows the catalog is the list of `.dll` files on the assembly path of the install, and `file_facts` of each file is its key. It reads nothing from the registry and runs no AVM.

## What the first change does not do

- It does not change `listener.rs`, `registry.rs`, `transport.rs` or `lib.rs` of `oxabl_daemon`. The pipe transport, the registration directory and the lifecycle are the next part. That part uses `oxabl_sys` and does not change the public API of the daemon.
- It does not make the build, run and debug commands run on Windows. (The later changes that make `build`, the compile views, `run` and the debug adapter run on Windows are in the sections above, and `oxabl mcp --allow-build` stops its build child with the end of its stdin: see `docs/design/mcp-server.md`.)
- It does not change `crates/oxabl_common/Cargo.toml` or `lib.rs`. The path helper (`dunce`) is in a later part.
- It changes one thing that Windows shares with Unix: the holder of the workspace lock moves to a sibling file (see above). The lock file stays at the same path.

## Tests

The rule is the same as for Unix: a test states the inputs and the outcome of the product, and a check that cannot fail is not a check.

- **Linux, each change.** `cargo test -p oxabl_sys` runs the Unix versions and the pure functions of the Windows versions. `cargo check -p oxabl_sys --target x86_64-pc-windows-msvc --all-targets` proves that every Windows call, struct, constant and `windows-sys` feature compiles. `cargo clippy` with the same target proves the lints. The same two commands run for `oxabl_common`.
- **Windows, in CI.** Four jobs of `.github/workflows/ci.yml` run on `windows-latest`; their steps are in `xtask/src/jobs.rs`, and `xtask/src/changed.rs` selects them on a pull request. The merge queue runs all of them.
  - `windows-binary` builds and packs the release binary, starts it, runs `check`, `format --check`, the self-update and the installer tests, and `cargo test -p oxabl_sys -p oxabl_dotnet -p oxabl_common -p oxabl_daemon_protocol`. `windows_paths.rs` also opens one root under several spellings through `oxabl lsp` (a drive letter in either case, a percent-coded colon, an administrative share) and checks that they reach one daemon, and that an include with a backslash is found. `check_parity_cli.rs` runs the same CRLF, Windows-1252 and include-path expectations on Linux and on Windows.
  - `windows-lsp` runs the tests of `oxabl_daemon` and `oxabl_lsp`, then the binary through real named pipes: the test binary `lsp_tests`, which holds `daemon_cli_smoke`, `lsp_stdio_smoke`, `daemon_start_lsp`, `daemon_exit_lsp`, `connection_queue_daemon`, `open_burst_lsp`, `mcp_stdio` and the feature tests of the language server. A module that `lsp_tests/main.rs` marks `#[cfg(unix)]` does not run there.
  - `windows-build` runs the tests of `oxabl_build`, `oxabl_dap`, `oxabl_debug` and `oxabl_fake_avm`, then the umbrella tests that use the fake AVM: the test binary `build_tests` without its remote-cache and shell-script modules (the real-AVM tests are not in it), and the `debug_*_cli` modules of `cli_tests`.
  - `vscode-e2e-windows` packages the extension, runs its type check and unit tests, and runs the end-to-end scenarios that need no POSIX shell (`WINDOWS_E2E_SCENARIOS` in `xtask/src/jobs.rs`; the sessions of `bundled` that use a fake `oxabl` of another version are the exception, because the fake is a script with a shebang line). The unit tests of the extension (`pnpm test`) run on Windows too. They run with `TEMP` and `TMP` set to the 8.3 short form of a directory with a long name (`clients/vscode/test/short-temp.mjs`, a vitest global setup, on every Windows machine and not only on a runner whose user name is long), because Windows gives a user with a long name such a `TEMP` and the code returns the real long path for it: a fixture makes its directory with `fs.realpathSync.native`, never `fs.realpathSync`, which keeps the short name. The setup fails when the volume has no 8.3 names, and `src/shortTemp.test.ts` fails when the setup stops working. They spell a path as POSIX text through `src/testPaths.ts` (`native`), and a stand-in program (`src/standIn.ts`) is a Node script that starts on every system: a script with a shebang line on Unix, and on Windows a copy of the small launcher `clients/vscode/test/standin/launcher.rs`, which is built once with `rustc` and carries the script at the end of its file. The harness of the end-to-end suite runs the VS Code CLI as `Code.exe` on its `cli.js` with `ELECTRON_RUN_AS_NODE=1`, as `bin\code.cmd` does, because Node refuses to start a `.cmd` file without a shell.
  - The jobs set `TEMP` and `TMP` to a directory below the checkout. The runner's own `%TEMP%` has an 8.3 name (`RUNNER~1`), which the daemon never reads back, so two spellings of one root would give two daemons. The directory is private to the current user (`icacls`: the access list of the user alone, not inherited, so what a test makes below it inherits it), as the runner's own `%TEMP%` is. A directory below the checkout inherits an access list that lets other users in, and the daemon, the build cache and the debug adapter refuse such a directory for their private files, as they must.
  - The pipe tests of `oxabl_sys::pipe`, `tests/integration/ipc.rs` (`windows_only`) and `registry.rs` (`windows_tests`) run in `windows-binary` and `windows-lsp`. The Windows 11 virtual machine ran them with the other steps of these jobs (see "Status"). The Linux checks prove only that every test compiles for the target.
- **The harness.** `tests/lsp/session.rs` starts `oxabl lsp` (or `oxabl mcp`) with its own runtime directory (`XDG_RUNTIME_DIR` and `LOCALAPPDATA`) and, on Windows, puts the process in a job object that ends it when the test ends (`oxabl_sys::job`, `new_kill_on_close_with_breakaway`: the job allows breakaway, so the daemon leaves it as it leaves the job of an editor, and `Session::drop` stops the daemon by the registration of the test). It finds and stops a daemon by pid with `oxabl_sys::process`, not with `/proc` and `kill`. A test that needs a Unix feature carries `#[cfg(unix)]` by itself: a mode bit, a symbolic link (on Windows it needs a privilege), a signal, a FIFO, a Unix socket stand-in, or a half-closed connection. A directory name cannot hold `:` on Windows, so a test marker in a path uses `=` (`OXABL-TEST-HOLD=daemon.ready@3500`): the markers of `oxabl_common` accept both. They check a read that waits next to a write of a megabyte on one connection, the first pipe instance that cannot be taken twice, a shutdown that wakes a read, the end of the input after a peer closes, the pipe name that a registration may advertise, the private registration directory and the stop of a process by its event. These tests run only there: a named event seen by a second handle, a name that cannot be created twice, a job that ends its process when it closes, the exit code of `terminate`, a private directory and its DACL, `file_facts_at` on a file that another process holds open for writing, and `is_remote_filesystem` on a UNC path.
- **Break the thing it protects.** `a_replacement_by_another_file_changes_identity` fails when `file_facts` gives one id for every file. `a_rename_keeps_identity` fails when the id depends on the path. The lock tests fail when the holder goes into the lock file. The daemon test of a rename over a file that keeps its length and its modified time fails when `FileIdentity` ignores the id and the change time.
- **Two processes.** The lock holder test starts the test binary again as a holder, so the reader is another process, as it is on Windows where the lock file cannot be read.
- **A real Windows host.** The real-AVM suite (`#[ignore]`, opt-in) runs the AVM facts above on a Windows machine with OpenEdge: the standard input of `_progres.exe -b`, the comma PROPATH, `showcfgd.exe` and `prowin.exe`.

## Open questions

- A client of the same user can create the pipe name before the daemon starts. `FILE_FLAG_FIRST_PIPE_INSTANCE` does not help then, because the daemon only learns the name is taken. The owner check on the client side catches a pipe of another user. A process of the same user has the same trust as the daemon, so the design accepts this.
- A job without `JOB_OBJECT_LIMIT_BREAKAWAY_OK` refuses `CREATE_BREAKAWAY_FROM_JOB`. The fallback keeps the daemon working. A daemon that ends with the editor's job is a smaller defect than a daemon that does not start.
- `NamedEvent::wait` cuts a limit above about 49 days. This is a limit of `WaitForSingleObject`, and no caller waits that long.
