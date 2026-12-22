# Which build keeps a root

Status: design of record for the take-over of a daemon by a newer build (issue #890).

## The problem

After an update, one window can run the new build and another the old one, both on one root. The client of the newer build stops the older daemon. The client of the older build sees its daemon exit, the editor starts it again, and it can take the start lock before the newer client does. The newer client then meets an old daemon again. Which build serves the root must not depend on who takes the lock first: the newer build keeps it.

## Which build is newer

The order is the version numbers, then the contract, then the time the executable was written (`older_than_this_build`, `oxabl_daemon::marker::order`). Two builds that this order cannot tell apart leave each other's daemon alone. A daemon whose executable was replaced on disk counts as older when the order says they are equal.

## The marker

The marker says that a build claims a root. It is the file with the name of the registration and the extension `.marker`, in the registration directory, with the same checks as the registration and mode 0600. It holds JSON: `daemon_version`, `contract_version`, `build`, `build_modified_ms`, the `pid` of the client that wrote it and `written_ms`.

- **Writer.** A client that is about to stop an older daemon writes the marker first, to a temporary file that it renames over the marker. So the marker is there before any client of the old daemon sees that daemon end. A marker of a newer build is never replaced by an older one, because a client that finds one does not stop anything. Two clients of the newer build can both stop one older daemon: the second finds it gone, also when the replacement already listens, and joins the replacement.
- **Readers.** A client reads it at two points: before it stops a daemon, and before it starts one. A marker of a newer build ends the client with the reload message at both points. A client whose daemon ends during a session also reads it, and the registration, and says to reload when either is newer; it writes that to its stderr. A client never reads the marker to join a daemon of its own build.
- **Removal.** A daemon removes the marker after it has registered, unless the marker is newer than the daemon. The order (register, then remove) leaves no moment in which an older client finds neither.
- **Expiry.** A reader ignores a marker that is older than 60 s, or dated more than 60 s ahead, and one whose writer process has ended. A marker that cannot be read or parsed counts as none: the marker must never be able to lock a root.

## A crash at each step

| The newer client or daemon ends | What is left | What an older client does |
| --- | --- | --- |
| before the marker is written | the old daemon | joins it |
| after the marker, before the stop | the old daemon and a marker of a dead process | joins it |
| after the stop, before its daemon starts | a marker of a dead process | starts its daemon |
| after it started its daemon, before that registered | the new daemon still starts, with no marker that counts | finds the start lock held, waits, then meets the newer daemon and ends with the reload message |
| the new daemon ends before it registers, the client lives | a marker of a live client | ends with the reload message; the newer client reports the failed start |

A newer client that gives up and ends leaves a marker that no longer counts.

## The reload message

A client ends with it when the daemon of its root is strictly newer, or a marker is. It names the newer version and build, says to reload the window (or update this oxabl), and gives the command that stops the daemon.

`oxabl lsp` answers `initialize` with an error (`RequestFailed`, -32803) whose `data` is `{"oxablReason": "newerBuild"}`. It also sends `window/showMessage`, unless `initializationOptions.showsNewerBuild` is true: then the editor shows the error itself. The VS Code extension sets it, shows the message once in a window with a "Reload Window" button, and does not restart that server.

## A client that has no marker code

A released build does not read the marker. It starts a daemon after its own was stopped, and it can win the lock. It never stops a newer daemon. So the newer client does not give up at the second older daemon: it stops up to `MAX_TAKEOVERS` (32) of them in one start, inside the shared limit of 60 s. A released client tries 3 times in one process and can start a daemon on each try, and VS Code starts a crashing server again at most 4 times in 3 minutes. So one old window starts at most 13 daemons, and two old windows are outlasted. Once the newer daemon holds the lock, the old client can only fail.

## The guard against a loop

A client still stops only a daemon that is strictly older than itself. Two builds cannot both be strictly older, so they cannot replace each other in turn. The count of take-overs bounds one start in every case, also when something keeps starting old daemons: the client then ends with "keeps starting".

## A downgrade on purpose

While a newer daemon runs, an older client ends with the reload message, as before. Stop that daemon with the command in the message, or close every window of the newer build and wait for the idle timeout. The marker is gone once the newer daemon has registered, so the older build then starts its daemon. After a take-over that failed half way, the marker stops counting within 60 s.

## Two roots

The marker is per root. A window of the old build on another root keeps its daemon until a client of the newer build opens that root.

## Windows

The marker is in `%LOCALAPPDATA%\oxabl\daemon`, with the checks of the registration there. The writer is checked with `process_alive`. The rename replaces an existing marker. The take-over itself is the stop event of `docs/design/windows.md`.
