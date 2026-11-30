# The classic AVM debugger

This document describes the debug protocol of the classic AVM as oxabl uses it, the crate `oxabl_debug` that speaks it, and the plan for the debug adapter that builds on it.

Progress publishes no specification of the protocol. Every fact here comes from two sources: the MIT-licensed `vscode-abl` extension (`ablDebug.ts`, `messages.ts`, `variables.ts` and `run-debug.p`), and black-box observation of an OpenEdge 12.8 AVM that we run ourselves. We never read or decompile `proDebugger`, `oedbg.war` or any other closed-source debugger. Any new protocol fact needs one of the two sources.

The programs and paths in this document are synthetic. `/work` stands for the work directory of the test programs.

## Overview

An AVM that starts with `-debugReady <port>` listens on that port. A client connects and sends commands. The AVM stops the program, reports where it is, and answers questions about it.

The protocol has these parts:

- Two TCP connections. The AVM sends everything on the first one. It runs the commands of the second one.
- Frames of text that end with a NUL byte.
- A command is one line of text. A reply is a code, a `;`, and a payload.
- Table payloads have one row for each line. String values carry their length, so they can hold `;` and line breaks.

The classic AVM sends no data when it runs a program that does not wait. A wrapper program must make the AVM wait for the client. The order of the start-up matters.

## Enable debugging

OpenEdge 12.8 on Linux refuses `-debugReady` with message 11724 until an administrator runs `proDebugEnable -enable-all` for the installation. The command needs root. It changes no file under `$DLC`. It writes one small state file under `/etc`, outside the installation. A fresh copy of the system needs the command again. `proDebugEnable -disable-all` undoes it.

After that, the AVM prints `Use port <port> for the Debugger to connect to. (11725)` on its standard output and listens.

oxabl does not run `proDebugEnable`. A change to the installation belongs to the person who runs the system.

## Transport and framing

The AVM allows one client for the life of the process. When the client disconnects, the listener is gone.

| Connection | Direction | Use |
| --- | --- | --- |
| First | AVM to client | Every frame the AVM sends. Nothing ever arrived on the second one. |
| Second | Client to AVM | The only connection whose commands run. A command on the first connection is ignored. |

With only the first connection made, the program stays held and the AVM sends nothing until the second connection sends commands. The client opens the first connection, and then the second.

A frame is the bytes up to a NUL. Several frames can arrive in one read, and a frame can arrive in several reads. The largest frame seen was 32 KB. The client buffers until the NUL and limits a frame to 4 MiB.

An AVM frame has the form `CODE;payload`. A few frames have no `;` (`MSG_DISPLAY`). One error came with no code at all (`Command may not begin with a number: 1 (3116)`).

A table payload starts with a line feed. Each row is on its own line and ends with `;`. A frame ends with a line feed, and `STACK-IDE` ends with an extra empty line:

```text
MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\nttX;IMPLICIT TEMP-TABLE ;\n
```

Commands are not case-sensitive and allow repeated blanks. `GET-FIELDS` refuses extra words. `cont` accepts them. The client never sends them.

### Code page

The text of a frame is in the code page of the session (`-cpinternal`). With no parameter file it is ISO8859-1. With `-cpinternal UTF-8` it is UTF-8. The client takes the code page as a setting (`Encoding`). A length in a value counts characters, not bytes, so the client must decode a frame before it reads values.

### String values

A string value is written `\x12<n>"<text>"`. `\x12` is the byte 0x12. `n` is the number of characters after the prefix, with the two quotes. The text can hold `;` and `;\n`:

- A line feed in the text is written `~n`, a carriage return `~r`.
- The AVM puts a raw line feed into a value about every 400 characters. These line feeds are not counted in `n`. A raw line feed is never text, so the client skips it.
- An unset value is a bare `?`. Numbers, `yes` and `no`, dates and handle ids are bare. `DATETIME` and `DATETIME-TZ` are quoted with no prefix.
- A `LONGCHAR` is `\x12<n>(<size>) "<start of the text>..."`. `n` counts everything after the prefix. `size` is the length of the whole text, and the start is cut at 256 characters.

The client reads a value by this length and never splits a row on `;` or on a line feed.

## Launch

`-debugReady <port>` does not make the program wait. A program that runs to its end finishes in milliseconds, before any client can connect. `DEBUGGER:SET-BREAK()` does nothing without a client, and `DEBUGGER:INITIATE()` starts a Java window that needs a display.

A wrapper program makes the AVM wait. The wrapper reads one key (`READKEY`) with the standard input kept open, and then runs the target with `RUN VALUE(<program>)`. The AVM does not read the debug socket during `READKEY` or a long `PAUSE`. It reads it between statements and in a short `PAUSE`. A command that arrives during `READKEY` waits in the socket until the program runs.

When the client has connected and the key arrives, the AVM stops at the first statement of the first procedure that the wrapper runs. It announces that stop (`MSG_ENTER`) only when it has read a second command.

### Start-up order

The AVM clears every breakpoint at its first stop. The client must wait for that stop before it sends breakpoints. The order is:

```text
connect the first socket, connect the second socket
> SETPROP IDE 1
> SETPROP RELPATH 0 GENLISTING 1
write a key to the standard input of the AVM
< MSG_DISPLAY
< MSG_ENTER;
< MSG_LISTING;/work/target.p;/work/target.p (LOCAL);/work/target.p;44151;0;0
> break B;1;E;/work/target.p;36; ;
< MSG_LISTING;…
> cont
```

Rules of the order:

- Two commands go before the key. With only one, the AVM stays stopped and silent.
- The client sends nothing between the key and `MSG_ENTER`.
- `break` goes after `MSG_ENTER`. A `break` before the first stop is cleared.
- `cont` as the first command gets error 11823 (`The Debugger has no current procedure context`), and the program runs to its end.
- `MSG_DISPLAY` comes only at the first stop.

The extension `vscode-abl` writes the key and sends `cont` at once, and sends its breakpoints again in the `MSG_ENTER` handler. The AVM then drops the breakpoints and runs on. oxabl keeps the order above.

## Commands

The client sends these commands. `oxabl_debug::Command` has a variant for each one. The client refuses an argument that holds a NUL, a line break, or (for a path or a name) a `;`, and a blank in a name.

| Command | Reply | Notes |
| --- | --- | --- |
| `SETPROP IDE 1` | none | Switches the AVM to the IDE format of every frame in this document. Without it the listing names a generated file and the rows lose columns. |
| `SETPROP RELPATH 0 GENLISTING 1` | none | `RELPATH 1` writes the PROPATH-relative path in `MSG_LISTING`. `GENLISTING` has no visible effect in IDE mode. The second command is needed for the order. |
| `break B;<id>;E;<path>;<line>; ;…` | `MSG_LISTING` | The whole set. A new `break` replaces the old one. `break;` clears it. The trailing blank and `;` of each entry are required. |
| `cont`, `next`, `step`, `step-out` | stop frames | Run, step over, step into, run to the caller. |
| `interrupt` | stop frames | Stops a running program at the next statement. |
| `show stack-ide` | `STACK-IDE` | The call stack. |
| `list variables`, `list parameters` | `MSG_VARIABLES`, `MSG_PARAMETERS` | The current scope first. |
| `list temp-tables`, `list buffers`, `list datasets` | `MSG_TEMPTABLES`, `MSG_BUFFERS`, `MSG_DATASETS` | They take no argument. |
| `GET-FIELDS <buffer>` | `MSG_FIELDS` | The current record of a buffer. |
| `GET-CLASS-INFO <expr> [DEPTH n]` | `MSG_CLASSINFO` | The members that one class declares. |
| `GET-ARRAY <name>` | `MSG_ARRAY` | The items of an array. |
| `watch <expr>` | none | A name, an array item or a field. An expression gives `UNKNOWN`. |
| `show watch` | `MSG_WATCHPOINTS` | |

The AVM answers a question only while the program is stopped. While the program runs, it drops `show stack-ide`, `list variables` and `cont` and gives no reply. It applies `break` and `interrupt`. The client therefore refuses a question while the program runs, and does not wait for an answer that cannot come.

## Replies

### Stop frames

| Cause | Frames |
| --- | --- |
| First stop | `MSG_DISPLAY`, `MSG_ENTER;`, `MSG_LISTING` |
| Breakpoint | `MSG_STATUS` (`Stopped at <line> in <location>. (3061)`), `MSG_ENTER;`, `MSG_LISTING` |
| `next`, `step`, `step-out` | `MSG_ENTER;`, `MSG_LISTING`. No status, unless the step lands on a breakpoint. |
| `interrupt` | `MSG_ENTER;`, `MSG_LISTING`, `MSG_STATUS` (`Interrupted at <line> in <file>. (20599)`). The status comes after the listing. |
| End of the program | `MSG_EXIT;`, then the end of both streams. |

The line in `MSG_STATUS` is a line of the expanded listing. The client reads the status texts in English. A status in another language is `Other`.

An uncaught error and `STOP` send no frame. The program ends, and the client sees `MSG_EXIT;`. No way was found to stop on an error.

### `MSG_LISTING`

`MSG_LISTING;<file>;<title>;<path>;<id>;<count>;<stopped>;<line>;<bp id>;…`

| Field | Meaning |
| --- | --- |
| file | The file of the stop. In an include file it is the include. For r-code it is the debug-list file. |
| title | `target.p (LOCAL)`. In an include file the title is still the parent. |
| path | Equal to the file in every run. |
| id | Stable for a file. It is not a process id. |
| count | The number of breakpoints of this file. |
| stopped | The stopped line, in source coordinates. 0 before the first statement. |
| pairs | `<line>;<id>` for each breakpoint of this file. |

A listing describes only the current file. A line of `-11` marks a breakpoint that the AVM could not place. A file name with a `;` is not supported.

### `STACK-IDE`

Rows come oldest caller first, the current frame last. Each row has nine fields:

| Field | Meaning |
| --- | --- |
| 0 | `Y` for the current frame, `N` for a caller |
| 1 | The line, in expanded-listing coordinates |
| 2 | `*LOCAL*` in every run |
| 3 | `Y` for an internal procedure, method, constructor or trigger. `N` for a main block. |
| 4 | The compile unit. The debug-list file for r-code. |
| 5 | The program or class |
| 6 | The procedure or method. `*NO_LABEL*` for a main block. |
| 7 | The source file of the line: the include file inside an include |
| 8 | The source line |

With no procedure, the reply is `MSG_STATUS` with message 3066.

### Variables, parameters, tables and fields

`MSG_VARIABLES` rows: `name;type;class;kind;extent;access;value;`

- `type` is `Progress.Lang.Object` for every object. The real class is in `class`, and `?` for a value that is not an object.
- `kind` is `V` for a variable and `P` for a property.
- `extent` is 0 for a scalar, a size for a fixed array, and `-32767` for an array with no fixed size. An array value is `[<n>]`. The items come from `GET-ARRAY`.
- `access` is `RW` or `R`.
- An object value is `<id>  (Class <name>)`, with two blanks.

`MSG_PARAMETERS` rows: `mode;name;type;extent;access;value;`. `mode` is `INPUT`, `OUTPUT` or `INPUT-OUTPUT`. Table and dataset parameters were not tested.

`MSG_TEMPTABLES`, `MSG_BUFFERS` and `MSG_DATASETS` rows: `name;kind;`. A buffer kind keeps its trailing blank (`IMPLICIT TEMP-TABLE `).

`MSG_FIELDS;<buffer>;` and rows `name;type;access;value;` with the values of the current record. With no record the value is `** Unavailable **`.

`MSG_CLASSINFO;<depth>;<expression>;<class>;<has base Y|N>;<base or NULL>;` and six fields for each member that the class declares: `<V|P>;<name>;<type>;<access code>;<R|RW>;<value>;`. The access code is 1 for public, 2 for protected and 4 for private.

`MSG_ARRAY;<name>;` and rows `<index>;W;<value>;`. The first index is 1.

`MSG_WATCHPOINTS` rows: `<n>;<expression>;<type>;0;<access>;<value>;`.

### Errors

| Frame | Meaning |
| --- | --- |
| `MSG_ERROR;\n<text>\n` | A command error, with a message number in parentheses at the end of the text. |
| `<text> (<number>)\n` | The same, with no code. |
| `MSG_FIELDS_ERR;<text>\n`, `MSG_CLASSINFO_ERR;<text>\n`, `MSG_ARRAY_ERR;<text>;\n` | The question named a thing that does not exist. |

`MSG_INFO` is handled by `vscode-abl` and was never seen.

## Coordinates and include files

The AVM uses two coordinate systems:

- Source coordinates: the `break` lines, the stopped line and the breakpoint lines of `MSG_LISTING`, and fields 7 and 8 of `STACK-IDE`. They are lines of the file named in the same frame.
- Expanded-listing coordinates: the line in `MSG_STATUS` and field 1 of `STACK-IDE`. A three-line include on source line 43 makes every later line 4 higher.

A breakpoint in an include file uses the include's own path and a line inside the include. A stop inside an include has the include in `MSG_LISTING` and in fields 7 and 8 of `STACK-IDE`. Field 4 stays the parent. For r-code, a breakpoint takes the source path and the source line, and the stop is in the debug-list file.

The client gives the editor the file and line of fields 7 and 8. It never reads the expanded line.

## Breakpoints

The reply to `break` is the `MSG_LISTING` of the current file. It gives no error, so the client reads it to find what the AVM did:

- The AVM numbers each breakpoint itself. The counter never resets. The client matches by line, not by id.
- The AVM moves a line that is not executable to another line. A moved breakpoint shows as a different line in the reply. No rule is known, only a table.
- The AVM drops a breakpoint in a file it does not know and gives no sign. A class that is not loaded yet looks the same.
- A reply lists only the breakpoints of the current file. A breakpoint in another file is absent from it.
- A breakpoint that the AVM could not place in an include shows as line `-11` in the listing of that include, when a stop happens in it.

The client keeps a table with one entry for each requested breakpoint and sets its status from each listing:

| Status | Meaning |
| --- | --- |
| `Pending` | No listing of its file has come. |
| `Verified` | The AVM set it on the requested line. |
| `Moved` | The AVM set it on another line. |
| `Refused` | The AVM did not set it. |

For a listing of file F, the client reads the pending breakpoints of F:

1. A breakpoint on a line that the listing has is `Verified`, with the AVM id.
2. The other breakpoints and the other listed lines are put in line order and paired. A pair is `Moved`.
3. A breakpoint that is left is `Refused` when the listing is the reply to `break`. For the listing of a stop it is `Refused` only when the listing has a line `-11` for it. Otherwise it stays `Pending`: a stop in r-code lists no breakpoint at all.

A stop never changes a breakpoint that is not `Pending`. The client always sends the whole set, because a new `break` replaces the old one.

Paths match when they are equal, or when one is the other made relative to PROPATH.

## The crate `oxabl_debug`

`oxabl_debug` has no dependency. It uses no salsa and no daemon, and it starts no process. The debug adapter of the next steps builds on it.

| Module | Content |
| --- | --- |
| `frame` | `FrameBuffer` (reads up to a NUL, limit of 4 MiB, frames cut by TCP), `Encoding` |
| `command` | `Command`, the typed encoder, with the checks of the arguments |
| `reply` | `Reply` and its row types, `parse_reply`, `parse_frame` |
| `value` | `Value` and the reader of fields and string values |
| `breakpoints` | The table of requested breakpoints and the mapping above |
| `link` | `Link` (the transport that the session needs) and `TcpLink` (the two sockets) |
| `session` | `Client`, the session state machine |

Errors are values. A frame that cannot be read gives a `ParseError` with the frame text. It is never a panic.

### The session

`Client` keeps one state:

```text
Connected --start--> Stopped --resume--> Running --wait_stop--> Stopped
                                            |                      
                                            +--MSG_EXIT--> Exited
any state --connection lost or frame error--> Closed
```

- `start` sends the two `SETPROP` commands, calls the function that writes the key, and waits for `MSG_ENTER` and its listing. The caller starts the AVM and owns its standard input.
- `set_breakpoints` is allowed when stopped. It sends the whole set and reads the reply.
- `resume` sends `cont`, `next`, `step` or `step-out`. `interrupt` is allowed while the program runs.
- `wait_stop` waits for the next stop or the end, up to a time that the caller gives. A breakpoint status before the listing is part of the stop. A status of an interrupt, which follows its listing, is dropped.
- The questions (`stack`, `variables`, `parameters`, `temp_tables`, `buffers`, `datasets`, `fields`, `class_info`, `array`, `watch`, `watchpoints`) are allowed when stopped. A call in a state that the AVM would leave without an answer is an error.

Every wait has a time limit, and each loop has a bound. A frame over 4 MiB closes the session.

### Tests

The black-box tests are in `crates/oxabl_debug/tests/integration/`. They run the client over real sockets against a fake AVM (`fake_avm.rs`).

The fake plays a script of steps: wait for a command, wait for the key, wait for silence, send frames, send frames in pieces, close. It shares no code with the crate: it reads commands with its own code, so a bug in the crate's framing cannot hide behind the same bug. The frames are those of the observed runs, made synthetic. A command that is not the next one of the script, a key pressed before the commands that precede it, or a command that comes before the first stop fails the play, and the test reads that failure.

The tests cover the start-up order, a breakpoint that moves, a breakpoint refused in an include, a stack in an include, a string with `;`, a long value, a frame cut in two, an interrupt, the exit and the errors. A seeded test damages frames and checks that the parser never panics. The fuzz target `reply` (`fuzz/fuzz_targets/reply.rs`) checks that the frames do not depend on the cuts and that no input panics.

## What is not known

- What `GENLISTING` does in IDE mode, where field 3 of `MSG_LISTING` comes from, and what `*LOCAL*` and the `W` of `MSG_ARRAY` mean.
- A way to stop on an error or `STOP`.
- The rule that moves a line that is not executable.
- How to remove one watch, and whether a watched value refreshes after a step.
- How to set a variable or evaluate an expression.
- Whether a `~` that is not followed by `n` or `r` in a value has a meaning. The client leaves it as it is.
- Table and dataset parameters, and the buffers of a dataset.
- A path that holds `;`.
- Windows, PASOE and programs that wait for events (GUI and `WAIT-FOR`). The observations are from a batch AVM on Linux.

## Plan

The work is tracked in issue #461.

| Step | Content |
| --- | --- |
| D0 | The observations of this document. |
| D1 | `oxabl_debug`: the client, the session, the fake AVM and the tests. |
| D2 | `oxabl debug-adapter`: DAP over standard input and output. Launch a program with the wrapper, attach to a `-debugReady` AVM, set breakpoints in `.p`, `.w` and `.cls`, continue, pause, step in, over and out, the call stack. |
| D3 | Variables, parameters, arrays, buffers and their fields, temp-tables, datasets, object properties with the class hierarchy, watch and evaluate. |
| D4 | Include files: breakpoints in a `.i` and stops shown in it, through the map of the expanded unit. Path maps for an AVM on another machine or in a container. |
| D5 | The VS Code extension: `contributes.debuggers`, launch configurations from `oxabl.toml`, end-to-end scenarios against the fake AVM. |
| D5b | Debug PASOE code in a classic session, with the PROPATH and connections of an agent. |
| D6 | Conditional breakpoints, set a variable, handles, a stop on `CATCH`, `STOP` or error, several sessions, Windows. |

Each step has black-box tests against the fake AVM. An opt-in suite against a real AVM, like `build_openedge.rs`, comes with D2.
