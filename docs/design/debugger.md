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

A frame is the bytes up to a NUL. Several frames can arrive in one read, and a frame can arrive in several reads. The largest frame seen was 32 KB. The client buffers until the NUL and limits a frame to 4 MiB (`Config::frame_bytes_max`). A longer frame is dropped up to its NUL and reported as an error for that call. The session goes on, because the NUL finds the next frame. A `CHARACTER` value is up to about 32 KB, and `list variables` gives every variable of the program in one frame.

An AVM frame has the form `CODE;payload`. A few frames have no `;` (`MSG_DISPLAY`). One error came with no code at all (`Command may not begin with a number: 1 (3116)`).

A table payload starts with a line feed. Each row is on its own line and ends with `;`. A table or message payload ends with a line feed, and `STACK-IDE` ends with an extra empty line. `MSG_ENTER;`, `MSG_EXIT;` and `MSG_LISTING` have no line feed at the end:

```text
MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\nttX;IMPLICIT TEMP-TABLE ;\n
```

Commands are not case-sensitive and allow repeated blanks. `GET-FIELDS` refuses extra words. `cont` accepts them. The client never sends them.

### Code page

The text of a frame is in the code page of the session (`-cpinternal`). With no parameter file it is ISO8859-1. With `-cpinternal UTF-8` it is UTF-8. The client takes the code page as a setting (`Encoding`). A length in a value counts characters, not bytes, so the client must decode a frame before it reads values.

### String values

A string value is written `\x12<n>"<text>"`. `\x12` is the byte 0x12. `n` is the number of characters after the prefix, with the two quotes. The text can hold `;` and line breaks:

- A line feed in the text is written `~n`, a carriage return `~r`.
- The AVM breaks every row into lines of at most 400 bytes. It counts the bytes from the start of the row, in the code page of the session, and counts again after each break (observed on 12.8.9: a row of ASCII had its first break after 372 characters of the value, which is 400 bytes with the 28 bytes of the row before it, and a value of two-byte characters was broken after 187 and 387 characters). The break is a raw line feed, and it is not counted in `n`. A raw line feed is never text, so the client skips it, also when it comes after the last counted character and before the closing `;`. A row prefix is far shorter than 400 bytes, so a break never falls right after the digits of `n`, and the client treats such a line feed as an error: it does not trust a length that may have been cut.
- A tilde and a double quote in the text are not escaped. A text of `x`, a line feed and `y~z"q"` came as `x~ny~z"q"`, so a `~n` or `~r` in a value reads as a line break whether it was one or not. The client leaves a tilde that is not followed by `n` or `r` as it is.
- A `CHARACTER` of 30,000 characters came whole (a `FILL` of 32,000 fails in ABL, with error 9309).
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
| `stop` | `MSG_EXIT` | Ends the program while it is stopped: no further statement runs, and the AVM process ends. Not the same as closing the connection (see "Ending the program"). |
| `show stack-ide` | `STACK-IDE` | The call stack. |
| `up`, `down` | `MSG_LISTING` | Selects the caller or the callee of the selected frame. The answer is the listing of the file of the frame that is selected now. A move past either end gives `MSG_STATUS` 3070 (`Already at the top call level.`) or 3067 (`Already at the bottom call level.`). See "The selected frame". |
| `list variables`, `list parameters` | `MSG_VARIABLES`, `MSG_PARAMETERS` | The selected frame. In the frame of a method, `list variables` runs the getter of each property of the object. |
| `list temp-tables`, `list buffers`, `list datasets` | `MSG_TEMPTABLES`, `MSG_BUFFERS`, `MSG_DATASETS` | They take no argument. |
| `GET-FIELDS <buffer>` | `MSG_FIELDS` | The current record of a buffer. |
| `GET-CLASS-INFO <expr> [DEPTH n]` | `MSG_CLASSINFO` | The members that one class declares. It runs the getter of each property that it lists. |
| `GET-ARRAY <expr>` | `MSG_ARRAY` | The items of an array. |
| `watch <expr>` | none | A name, an array item, a field, a path through the members of objects, or an attribute of a handle or a dataset. An expression with an operator or a method gives `UNKNOWN`. It runs the getter of a property, and the static code of a class that the path names ("What a read runs"). |
| `assign [VARIABLE \| PARAMETER \| FIELD] <target> = <constant>` | none | Sets one variable, parameter, field or array item of the selected frame to one constant. Silent when it takes the value. **It also takes a property, and runs its setter.** See "Set a variable". |
| `display <name>` | `MSG_ERROR` | The value of one name or of one attribute of a handle, in an error frame (see "Set a variable"). **It reads a property by running its getter.** |
| `show watch` | `MSG_WATCHPOINTS` | Every watch, read again in the selected frame, whatever frame it was made in. A watch of a property runs its getter again, also a watch that named a variable in another frame ("What a read runs", 9). |

The AVM answers a question only while the program is stopped. While the program runs:

| Command | What the AVM does |
| --- | --- |
| `interrupt` | Stops the program at the next statement. |
| `break …` | Applies the set at the next statement boundary and then sends its `MSG_LISTING`. The program stopped at the new breakpoint in the run of D0. So a breakpoint can be set while the program runs, with no `interrupt` and no `cont`. |
| `show stack-ide`, `list variables`, `cont` | Dropped, with no reply. |
| Every other command | Not tried. The client treats them as dropped. |

The client refuses a question while the program runs, and does not wait for an answer that cannot come. It allows `interrupt` and `break`.

The reply to a `break` that is sent while the program runs can come late (at the next statement boundary, which can be after a long statement), or together with a stop. The order of the reply and of the stop frames when both come is not known. The client reads a `MSG_LISTING` with no `MSG_ENTER` before it as the reply to a `break` that waits, and a `MSG_LISTING` after `MSG_ENTER` as a stop. A reply that comes after the stop is read with the next call.

### The selected frame

`show stack-ide` marks one row `Y`, the selected frame. It is the newest at a stop. `up` selects the caller and `down` the callee. Observed on 12.8.9:

- Each move is answered with a `MSG_LISTING` of the file of the frame that is selected now (its stopped line is the line of that frame, and its breakpoints are those of that file). A move past the end gives `MSG_STATUS` with 3070 or 3067 and nothing else. The wrapper is a frame: two `up` from a procedure of a program reach it, and its variables are those of the wrapper.
- The selection holds for `list variables`, `list parameters`, `list buffers`, `list temp-tables`, `list datasets`, `GET-FIELDS`, `GET-ARRAY`, `GET-CLASS-INFO` and `watch`. In the frame of a caller, a variable of the callee is not seen (`watch iLocal` gave `UNKNOWN`) and one of the caller is.
- The next stop, or a step, selects the newest frame again (`up` then `next`: the `Y` row was the newest).
- `up 1` was accepted and moved one frame. The client does not use it.
- **`next`, `step` and `step-out` after an `up` that was not undone step from the newest frame, and the next stop selects the newest frame** (observed on 12.8.9 with a procedure `p1` that was stopped at its first statement, one frame above the main block: after `up`, `next` and `step` stopped at the next line of `p1`, and `step-out` stopped at the line after the `RUN` in the main block, as it does with no `up`; the `Y` row of the next `STACK-IDE` was the newest frame in each case). The selection is only for the questions. The fake AVM resets the selection at every resume, as the AVM does.

`oxabl_debug::Client::select_frame(index)` counts from the newest, reads the stack, sends exactly the moves that reach the frame, takes the listing of each, and reads the stack again to check it.

### The variables of a frame of a method

`list variables` in the frame of a method or a constructor gives the locals of the method, then `Next-Sibling` and `Prev-Sibling` (the two properties of `Progress.Lang.Object`, kind `P`), then the members of `THIS-OBJECT` from the root class down: the members of each base class that the class can see (a private member of a base class is left out), then the members of the class. The root class's two properties are always the first of the members, so they mark where the members begin. A frame of a procedure or a main block has the locals and then the variables of its program. `GET-CLASS-INFO THIS-OBJECT` is an error, and `THIS-OBJECT:<member>` works in `GET-CLASS-INFO`, `GET-ARRAY` and `watch`, **but it is read in the class of the object and not in the class of the method** ("Names"): in a method of a base class it reaches a property of a derived class. A member name with no prefix is read in the class of the method, and a local of that name hides it. The adapter uses the plain name only.

The two links of the root class mark the start of the members in every kind of frame (observed on 12.8.9): in the constructor of a class that has no base class (`iMarker = 5.` in a class with `DEFINE PUBLIC VARIABLE`s: the rows were `Next-Sibling`, `Prev-Sibling`, the variables, then the properties), and in a static method (`iLoc` of the method, the two links, then `Prop` (a static property) and `iStat` (a static variable)). A static method lists the static members too.

**`list variables` in the frame of a method runs the getter of each property of the object**, once for each call (observed with a property `Hits` whose `GET` block does `Runs = Runs + 1. RETURN Runs.`: two calls showed `Hits` 3 and 4, and `Runs` 2 and 3). The AVM does this for its own debugger, and the client cannot ask for the locals without it. So the adapter reads a frame once for each stop ("Variables in the adapter").

## Replies

### Stop frames

| Cause | Frames |
| --- | --- |
| First stop | `MSG_DISPLAY`, `MSG_ENTER;`, `MSG_LISTING` |
| Breakpoint | `MSG_STATUS` (`Stopped at <line> in <location>. (3061)`), `MSG_ENTER;`, `MSG_LISTING` |
| `next`, `step`, `step-out` | `MSG_ENTER;`, `MSG_LISTING`. No status, also when the step ends on a line that has a breakpoint (D6 run: `step` onto a breakpoint). `MSG_STATUS` `Stopped at ...` comes when the program meets a breakpoint while it runs, also inside a call that `next` steps over. |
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

`MSG_PARAMETERS` rows: `mode;name;type;extent;access;value;`. `mode` is `INPUT`, `OUTPUT` or `INPUT-OUTPUT`. A parameter that is not a value has a longer mode and the value `...` (observed on 12.8.9): `INPUT TABLE`, `OUTPUT DATASET`, `INPUT-OUTPUT TABLE-HANDLE` and `BUFFER`, with the type `UNKNOWN` and the access `R`. The name of a table or buffer parameter is a buffer name, so `GET-FIELDS <name>` gives its fields. An object parameter has the type `Progress.Lang.Object` and the object value, as a variable has. An array parameter has the value `[n]`.

`MSG_TEMPTABLES`, `MSG_BUFFERS` and `MSG_DATASETS` rows: `name;kind;`. A buffer kind keeps its trailing blank (`IMPLICIT TEMP-TABLE `). The kinds seen: `IMPLICIT TEMP-TABLE `, `EXPLICIT TEMP-TABLE (for <table>)`, `PARAMETER TEMP-TABLE (for <table>)` (a `BUFFER` parameter), `EXPLICIT (for <db table>)` for a buffer of a database table (`DEFINE BUFFER bFile FOR DICTDB._File`) and `IMPLICIT ` for the buffer that a program makes when it uses a database table by its name. The buffers come in the order of their definitions. The tables, buffers and datasets belong to the program file: a frame of a class has none, and a frame of a procedure sees those of its program.

`MSG_FIELDS;<buffer>;` and rows `name;type;access;value;` with the values of the current record. With no record the value is `** Unavailable **` and the access `R`. A field with an extent has the value `[n]` and the access `R` (`_Fil-misc1;INTEGER;R;[8];` of a database table), and `GET-ARRAY <buffer>.<field>` gives its items. The AVM shows only the current record of a buffer: no command lists the rows of a table (`GET-ROWS`, `GET-RECORDS`, `GET-TABLE`, `list records`, `list rows`, `GET-FIELDS` with a second word and `list buffers <name>` were tried on 12.8.9: error 2986, 3079, 3080 or `Invalid syntax for GET-FIELDS command`). A name that is not a buffer, a dataset name and a qualified name (`DICTDB._File`, `ds.table`, `ds:table`) give `MSG_FIELDS_ERR;<name> is an invalid buffer reference`.

`MSG_CLASSINFO;<depth>;<expression>;<class>;<has base Y|N>;<base or NULL>;` and six fields for each member that the class declares: `<V|P>;<name>;<type>;<access code>;<R|RW>;<value>;`. The access code is 1 for public, 2 for protected and 4 for private. The members come with the properties first and then by access code. `DEPTH n` is the n-th class up from the type of the expression: depth 0 is the class that the variable or member declares (not the class of the object it holds), depth 1 its base class, and the last depth is `Progress.Lang.Object` (`N;NULL`, with the members `Next-Sibling` and `Prev-Sibling`, which are links between objects). A member has the type name of its declaration (`Base`, `INTEGER`) and a value as a variable has: `[n]` for an array and `<id>  (Class <name>)` for an object. The expression is a variable, a parameter, a member name seen in the frame, a path through the members (`oHolder:Inner`, `THIS-OBJECT:Inner`), or an array item (`aObj[1]`). A name that is not an object, a null object, `THIS-OBJECT` alone and a path that goes through a value that is not an object (`oHolder:Inner:Memo`) give `MSG_CLASSINFO_ERR;<expression> is an invalid object reference`. A private member of a class shows its value in the runs observed, except one: the private member of a base class of the object in `aObj[1]`, an element of an array of the base type, came as `R;**Unavailable**` (no space inside).

`MSG_ARRAY;<name>;` and rows `<index>;W;<value>;`. The first index is 1. The name is a variable or parameter, `<buffer>.<field>`, `<object>:<member>` or `THIS-OBJECT:<member>` (read in the class of the object: "Names"); a member of an array item (`aObj[1]:ChildList`) gives `MSG_ARRAY_ERR;<name> has an invalid data member name: ChildList`. An array of objects has `?` or the object value in each row. The whole array comes in one frame, so a very large array is bounded by the frame limit of the client.

`MSG_WATCHPOINTS` rows: `<n>;<expression>;<type>;0;<access>;<value>;`. The AVM reads each watch again at every `show watch`, in the selected frame, so a value follows the program after a step (`iCount` was 1 before a `next` over a `RUN` and 3 after it). A watch does not stop the program. What a watch reads, observed on 12.8.9: a variable, an array item (`aInt[2]`, `THIS-OBJECT:Sizes[2]`), `<buffer>.<field>` (but not `DICTDB._File._File-Name`), a path through the members of objects (`oKid:Peer:BaseName`), `THIS-OBJECT:<member>`, and the attributes of a dataset name (`dsOrder:NUM-BUFFERS`, `NUM-RELATIONS`, `NUM-TOP-BUFFERS`, `ERROR`, `NAME`). It gives `UNKNOWN`, access `R` and `** Unavailable **` for anything else: an operator (`iCount + 1`), a function, a method call (`dsOrder:GET-BUFFER-HANDLE(1):NAME`), an attribute of a buffer (`ttOrder:HANDLE`, `BUFFER ttOrder:AVAILABLE`), an index that is a variable (`aInt[iCount]`) and a name that is not in the frame. The type of a watch of an object is not reliable: `THIS-OBJECT:Peer` came as `DECIMAL` with the access `R` and the object value. An expression that goes through a name that is not an object gives the same. The AVM keeps every watch for the life of the session and has no command that removes one.

### What a read runs

A debugger must not change the program by a hover, and the AVM reads each watch again at every `show watch`. These are the results of the experiments on 12.8.9 that decide which expressions the adapter may send (`oxabl_dap::vars::read::plan`). Each one used a program that counts what runs: a property whose `GET` block counts its runs, a method that counts its calls, a static constructor that writes a file, and a record that a `GET-NEXT` or a delete would change. Each case was run on its own AVM, with the counter or the file read at the end of the program and with `watch` read twice (`show watch`).

| # | Expression | Result |
| --- | --- | --- |
| 1 | `oCnt:Hits`, a property with a `GET` block that counts | **The getter runs at every read.** The first `show watch` gave 1, the next 2, 3: each `show watch` and each `GET-CLASS-INFO` that lists the property ran it once, and `list variables` in a method of the class ran it too. The counter at the end of the program was the number of reads. |
| 2 | `hQ:GET-NEXT`, `hBuf:BUFFER-DELETE`, `hBuf:BUFFER-RELEASE`, `hProc:DELETE-ME`, `hQ:QUERY-OPEN`, `hQ:QUERY-CLOSE`, `hBuf:BUFFER-CREATE`, `hQ:CLOSE`: methods of a handle with no parentheses | `UNKNOWN` and `** Unavailable **`, and nothing ran: the record was the same, the persistent procedure was still valid, the query was open. A handle gives its **attributes** with their values: `hQ:NAME` (`""`), `hBuf:NAME`, `hQ:NUM-RESULTS`, `hBuf:AVAILABLE`, `hProc:FILE-NAME`, `hBuf:RECID`, `hBuf:ROWID`, `hQ:TYPE`, `hQ:CURRENT-RESULT-ROW`, `hBuf:NUM-FIELDS`, `hProc:PRIVATE-DATA`, `hProc:INTERNAL-ENTRIES`, `hProc:TYPE` (`"PROCEDURE"`), `hProc:PERSISTENT`, `hBuf:TABLE`, `hBuf:HANDLE`, `hQ:QUERY-OFF-END`, `hBuf:RECORD-LENGTH`, `hBuf:DBNAME`. `hQ:RECID` is `UNKNOWN` (a query has none). |
| 3 | `oCnt:Describe` and `oHolder:Describe`, a method with no parameters and one with, with no parentheses; `oCnt:ToString`, `oCnt:GetClass`, `oCnt:Equals`, `oCnt:Clone` | `UNKNOWN`, and the method did not run (the call counter stayed 0). A method of an object is not a member that a watch reads. |
| 4 | `Pkg.Stat:Prop`, a static property with a getter, in a class that the program had not used | **The class loaded and its static constructor ran (the file that it writes appeared), and the static getter ran** (a second file). `Pkg.Stat:iStat`, a static variable, loaded the class and ran the constructor too. `GET-CLASS-INFO Pkg.Stat` gave an error and ran nothing. `Pkg:Stat` and `Pkg.Stat` alone were `UNKNOWN` and ran nothing. |
| 5 | `DEFINE`, `MESSAGE`, `PAUSE`, `QUIT`, `STOP`, `RETURN`, `NEXT`, `DELETE`, `NOW`, `RANDOM`, a table name, a procedure name, a class name, the name of a user function with no parentheses (it counts its calls) | `UNKNOWN` and nothing ran: the program went on and finished as it does with no watch. Each one takes one of the watches, which cannot be removed. Some names and functions give a value: `ETIME` (`INTEGER`), `SESSION:PARAMETER`, and a name of an object variable (`oCnt`, as type `DECIMAL`, access `R`, with the object value). |
| 6 | `up`, then `next`, `step`, `step-out` | See "The selected frame": the step is from the newest frame. |
| 7 | `list variables` in a static method and in the constructor of a class with no base class | The two links of the root class come first among the members in both: "The variables of a frame of a method". |
| 8 | `OHOLDER:inner:memo` | The row of `show watch` echoed the text as it was written (`OHOLDER:inner:memo`), and the value was read: names are not case-sensitive. A comparison of the echo with the expression that was sent can be exact. `aInt[iCount]` is `UNKNOWN` (an index that is a name has no value), `aInt[2]` and `AINT[2]` have it. |
| 9 | `THIS-OBJECT:Item` watched in a method of class A, where `Item` is a variable; then a stop in a method of class B, where `Item` is a property whose `GET` block counts (`Runs`). The counter was read with no `show watch`, and again after each one. | **A watch is read again in whatever frame is selected, and only by `show watch`.** The stop in B ran nothing: the count before the first list of B's frame was 0, and the list read no watch (`Runs` 0, then the property's row 1). Each `show watch` (one for each `evaluate` that sent a watch) ran B's getter once more: the count read 2, 3, 4 after three of them, against 1, 1, 1 in a run with no watch from A. So a watch of a name that is a variable in one frame runs a getter in any later frame or stop where that name is a property, at the next `show watch`, and the watch cannot be removed. |
| 10 | `Slots`, an array property of 3 items with an indexed getter (`GET(INPUT pIndex AS INTEGER)`) that counts its runs in `SlotRuns`. The frame of the method was listed, then `GET-ARRAY Slots` was sent, then the frame was listed again at the next stop. | **Listing the frame runs no getter of an array property, and `GET-ARRAY` of it runs the indexed getter once for each item.** `SlotRuns` was 0 after the list, and 3 at the next list after one `GET-ARRAY`. So the items of an array property are never read, and a hover over an array property must not open (the editor opens the root of a hover at once). |

So the AVM runs program code for a watch in two cases: the getter of a property (also when the property is on a path, as in `oHolder:Hits`, and when `GET-CLASS-INFO` or `list variables` lists it), and the static code of a class that a path names. It runs no method, no function and no keyword. The adapter cannot ask the AVM which member of an object is a property: `GET-CLASS-INFO` says (kind `P`), and it runs the getters of the class to say it. So a member of an object is answered only from what the person's opening of the object in the Variables view showed, which is the one place that the AVM is asked to list the class ("`evaluate`").

Experiment 9 shows the other half: a watch is not a read of one frame. It stays for the session, and each `show watch` reads all of them in the frame that is selected then. A question that is not kept (`GET-ARRAY`, `GET-FIELDS`, `GET-CLASS-INFO`) is read once, in the frame that was selected for it, and the lists of that frame say what it runs. So the adapter sends a watch only for a form that cannot be a property in any frame, and before each read it checks that no watched name is a property in the frame it reads in ("`evaluate`").

### Set a variable

D6b looked for a command that sets a value. The MIT `vscode-abl` client has none, so the names were found from the AVM's own error replies, which name the commands of the old text debugger. Each form was sent as the whole command at a stop of a small program (a main block, a procedure, a class method), and the program printed its values at the end.

Forms that failed, each with `MSG_ERROR;\nInvalid debugger command: <text> (2986)\n`: `set`, `set iNum 7`, `set iNum = 7`, `iNum = 7`, `setvar`, `set-var`, `set-variable`, `SET-VALUE`, `set-field`, `SET-FIELDS ttA`, `SET-ARRAY aInt`, `eval`, `evaluate`, `print`, `modify`, `put`, `let`, `change`, `exec`, `call`, `go` and `help set`. `?` gives `Command may not begin with a '?'. (3120)`, `show var`, `show variables` and `show value` give 3063, and `update iNum 7` gives `Invalid UPDATE command.`.

Two commands work. Their texts came from the errors of the forms above (`Syntax for ASSIGN command is:   ASSIGN [FIELD | PARAMETER | VARIABLE] target-name = constant (4351)`):

| Command | Result |
| --- | --- |
| `assign [VARIABLE \| PARAMETER \| FIELD] <target> = <constant>` | A good value gives **no frame**. The value stays: the program printed it. |
| `display <name>` | `MSG_ERROR;\n     (<where>) <name> = <value>\n`. `<where>` is `<file>:<line>` in a main block, `<procedure> <file>:<line>` in a procedure and `<method> <class>:<line>` in a method. A string is in the `\x12<n>"…"` form. The frame needs no watch. |

What the words match: `VARIABLE` finds a local or a variable of the program (not a parameter), `PARAMETER` a parameter, and `FIELD` a field of a temp-table (`FIELD ttB.ba`). With no word, each of them is found. `assign PARAMETER iLoc = 54` for a local, and `assign VARIABLE ipA = …` for a parameter, give ` ** No data item matches <name>. (2988)`. That frame has **no `MSG_ERROR;` before it** and a blank before the stars. `assign VARIABLE THIS-OBJECT:Plain = 15` gives `Inconsistant reference of widget:attribute. (6123)`, and `assign THIS-OBJECT:Plain = 14` works, so a member of `THIS-OBJECT` is assigned with no word. An array item takes a constant index (`aInt[2]`, `VARIABLE aInt[3]`); `assign aInt = 5` (2991), `aInt[9]` (2993) and `aInt[iNum]` (2987) fail.

Where it works, and it keeps the value: a local, a variable of the program, an `INPUT`, `OUTPUT` or `INPUT-OUTPUT` parameter, the field of the current record of a temp-table (a buffer with no record gives `Cannot ASSIGN value to bB.bb. Buffer has no record. (4356)`), an array item, and a variable of the frame that `up` selected (`assign VARIABLE iMain = 102` changed it).

The constant is one token. Errors, all as `MSG_ERROR;\n<text>\n` unless noted: no argument `Invalid syntax for the ASSIGN command. (4354)`; a wrong shape (`assign iNum 7`, `assign iNum =`, `assign = 7`, a sum, two constants, a trailing word, `"q""uote"`) the 4351 text; `assign iNum = "abc"` `** Invalid character in numeric input a. (76)`; `99999999999` into an INTEGER `Value 99999999999 too large to fit in INTEGER. (15747)`; `1e3` into a DECIMAL (76); `1.5.` (75); `lFlg = 1` `** Input value: 1 should be yes/no. (87)`; a month of 31 `** The month of a date must be from 1 to 12. (80)`; a LONGCHAR `Incompatible datatypes found during runtime conversion. (5729)`; a handle `Invalid handle. Not initialized or points to a deleted object. (3135)`; a RAW (4358) and a MEMPTR (4370). A sum (`4 + 1`) and a variable name are not constants (76 for the first character).

What the constant can be: an integer with a sign or leading zeros; `3.7` into an INTEGER **rounds** to 4; `?` sets the unknown value; for a string a bare word, `"with space"`, `'single'`, `""`, `42` (the text "42"), `"a;b"`, and the bare word `unknown` (the text "unknown", not the unknown value); `~~` is a tilde and `~"` a quote, but **`~n` becomes the letter `n`**, `~t` the letter `t` and `~012` the text `012`, so a string cannot hold a line break; leading and trailing blanks stay; a logical `yes`, `no`, `true`, `false`; a date `02/20/2026` or `2/3/26` (it reads back as `02/20/26`); a DATETIME `"03/01/2026 11:12:13.000"` (a bare date is midnight) and a DATETIME-TZ with `+01:00`; an INT64 `123456789012`. **`TODAY` for a DATE and `NOW` for a DATETIME are accepted and the AVM runs them as functions** (`12/01/26`), so a word that is not a literal is evaluated. Characters outside the code page of the session are mojibake in an ISO8859-1 session.

**Properties.** In a class method, `assign Prop = 9`, `assign THIS-OBJECT:Prop = 10`, `assign VARIABLE Prop = 11` and an auto-property were accepted with no frame, and a counter in the `SET` block went from 0 up by one for each. In a caller, `assign oCnt:Prop = 32` ran the setter too (`assign oCnt:Plain = 30`, a variable of an object, did not). `display Prop` and `display oCnt:Prop` ran the getter (a counter in the `GET` block). So `assign` and `display` are as unsafe for a property as `watch` is. A property that holds a handle is the same: `display hProp:TYPE` gave error 3135 and ran the getter, and `display THIS-OBJECT:hProp:TYPE` and `display oH:hProp:TYPE` ran it and gave **no reply at all**. **Some failures are silent**, so a client that sends `display` ends the batch with `show stack-ide` and reads up to its answer (`Client::displays`, `Client::assign`).

**Names** (a second round on 12.8.9, with classes whose `GET` and `SET` blocks count their runs; the counters were read with `display` of a variable of the object, which runs no code):

- **Two rows with one name in a frame** (a third round on 12.8.9, `shadow.p` and programs of the same shape, with the debug client and no adapter). In `inner` of `shadow.p`, `list variables` gave the local `iX` (2) and then the variable `iX` of the program (1). `assign VARIABLE iX = 9` and `assign iX = 10` changed the local (the program printed `inner 10`, `outer 1`), and `display iX` read the local each time. In a procedure with `INPUT PARAMETER p` (7) and a variable `p` of the program (1), `list parameters` gave `p` (7) and `list variables` gave `p` (1). **`assign VARIABLE p = 5` set the variable** (`list variables` gave 5, the program printed `outer 5`), **and `display p` still gave 7, the parameter.** `assign PARAMETER p = 6` and `assign p = 11` (no word) set the parameter. With two arrays of that name (an `INPUT PARAMETER p EXTENT 3` of 7, 8, 9 and a variable `p` of 100, 101, 102), `GET-ARRAY p` gave the parameter's items before and after `assign VARIABLE p[1] = 55`, `display p[1]` gave 7, and the program printed `outer 55 101 102`. So a name with no word is read for the parameter first and for the local before the variable of the program, and `assign VARIABLE` skips a parameter: the read-back of a set (`display <name>`) can come from the row that was not set. The adapter does not set any row of a name that another row of the frame has, and it does not open the local that a parameter shares its name with.
- A local that has the name of a property (`DEFINE VARIABLE Prop` in a method of a class with `PROPERTY Prop`) hides it. `assign VARIABLE Prop = 11`, `display Prop`, and for a local `hProp` of type `HANDLE`, `display hProp:TYPE`, read and wrote the local, and no counter moved. A parameter of that name is the same with the word `PARAMETER` and with no word for `display`. **`assign VARIABLE Prop = 13` in that frame ran the setter.** `list variables` of such a frame lists the local and the property, both named `Prop`.
- **`THIS-OBJECT:Name` is read in the class of the object, and a plain name in the class of the method.** In a method of a base class `B2` that has `PRIVATE VARIABLE Tag`, on an object of `D2 INHERITS B2` that has `PUBLIC PROPERTY Tag`, `list variables` gave one row `Tag;INTEGER;?;V` (the variable of `B2`) and no row of `D2`. `assign THIS-OBJECT:Tag = 1` **ran the setter of `D2`** (`Sets` 1) and `display THIS-OBJECT:Tag` its getter (`Gets` 1). `assign Tag = 2` and `display Tag` read and wrote the variable of `B2` (the method printed 2), and no counter moved. So the list of a frame does not show the property that `THIS-OBJECT:` reaches.
- A static method: `assign THIS-OBJECT:iStat = 1` and `display THIS-OBJECT:iStat` worked on a static variable, and so did the plain `assign iStat = 3` and `assign VARIABLE iStat = 4` (in a static and in an instance method, with no counter moved). **`display THIS-OBJECT:Next-Sibling` in an instance method ended the AVM with `SYSTEM ERROR: Memory violation (49)`** (and gave no reply in a static method). The adapter never sends it, and no probe tells a static frame from an instance frame.
- **Reads: the same rule.** A second set of classes (`ReadBase`, `ReadDerived`, `ReadInner` in `crates/oxabl/tests/fixtures/debug`; the first runs used the same shapes under other names): `ReadBase` has `PRIVATE VARIABLE aTag AS INTEGER EXTENT 3` (11, 12, 0) and `PRIVATE VARIABLE oTag AS ReadInner` (`Caption` "base"), `ReadDerived INHERITS ReadBase` has `PROPERTY aTag` (an indexed `GET` that counts in `Gets` and returns 99) and `PROPERTY oTag` (a `GET` that counts and returns an object with `Caption` "derived"). Stopped in `ReadBase:Show`, `list variables` gave `aTag` and `oTag` as variables of the base class and no row of the derived class, `Gets` 0. `GET-ARRAY aTag` gave 11, 12, 0 and `GET-CLASS-INFO oTag` (and with `DEPTH 1`) gave "base": **`Gets` stayed 0 after each**. `GET-ARRAY THIS-OBJECT:aTag` gave 99, 99, 99 and moved `Gets` to 3, and `GET-CLASS-INFO THIS-OBJECT:oTag` gave "derived" and moved it to 4. `display aTag[2]` gave 12 and moved nothing. A method with a local array `aProp` and a local object `oProp` that have the names of two properties of the object (`list variables` gave both the local row and the property row for each name): `GET-ARRAY aProp` gave the local (21) and `GET-CLASS-INFO oProp` the local ("local"), with `Gets` unchanged, and `GET-ARRAY THIS-OBJECT:aProp` ran the getter three times. So the plain name is a form that reads the member of the class of the frame, and a local of that name is read when there is one.
- **A program and a class with the same file stem crash the AVM.** With `v4.p` running `NEW V4()` (class file `V4.cls`) and a stop in the method, `show stack-ide` ended the AVM with `SYSTEM ERROR: Memory violation (49)` and the adapter's `scopes` failed with "the program ended"; the same for `readshadow.p` with `ReadShadow.cls`, and for a trivial class. Renaming the program (`w4.p`) fixed it, and `e10.p` with `B3.cls` never crashed. A test program must not share its stem with a class file (ignoring case).
- `assign` and `display` read no watch. With `watch THIS-OBJECT:Prop` set (a counting getter), `assign VARIABLE Prop = 11`, `display Prop` and `display Gets` left the count at 0, and each `show watch` ran the getter once.
- A `{` in a string is a character: `"{&OPSYS}"` and `"{x.i}"` (with `x.i` on the PROPATH) were kept as typed, and `"~{&OPSYS}"` gave the same text.
- `display aInt[2]` gives the item, and after `assign VARIABLE aInt[2] = 30` it gives 30; `display ttA.fa` gives a field; `display aInt` (a whole array) gives no reply at all. `-E` changed nothing in `assign VARIABLE dDec = 3.25`.

**What the adapter does** ("`setVariable`"): it sends `assign` only for a target that the lists of the frame show as a variable, a parameter or a field of a temp-table, or an item of an array of one of them, and never for a property, a member of an object that the view showed through an object, or a field of a buffer that is not a temp-table (the AVM would run the write triggers of a database record). It names a member of `THIS-OBJECT` by its plain name, never `THIS-OBJECT:name`, and refuses a member whose name another row of the frame has, a local or a parameter whose name another row of the frame has (a parameter, a local, a variable of the program or a property: the AVM answers a name for one row, and the read-back names no word), and a local that a parameter shares its name with opens as the reason ("Names"). It writes the constant itself (`setvar::constant`): from a small grammar for each type, so `TODAY`, `NOW` and `~n` are never sent, and it refuses a LONGCHAR, a RAW, a MEMPTR, a ROWID, a handle and an object before it sends anything.

### Handles

`list variables` shows a handle as its id (`hQ;HANDLE;?;V;0;RW;1002;`). The attributes come from `display <handle>:<ATTRIBUTE>`, which needs no watch. These were read at a stop in a main block, and the counters of the program (a persistent procedure with a function that counts its calls, a query that stayed open) did not move: **no attribute ran code, and no method ran**.

| Type | Attributes that gave a value |
| --- | --- |
| `QUERY` | `TYPE` (`"QUERY"`), `NAME` (`""`), `NUM-RESULTS`, `CURRENT-RESULT-ROW`, `QUERY-OFF-END`, `IS-OPEN`, `PREPARE-STRING`, `FORWARD-ONLY`, `NUM-BUFFERS`, `UNIQUE-ID` |
| `BUFFER` | `TYPE`, `NAME`, `TABLE`, `AVAILABLE`, `RECID`, `ROWID`, `NUM-FIELDS`, `DBNAME`, `RECORD-LENGTH`, `HANDLE`, `TABLE-HANDLE` (`ID` is not a widget reference) |
| `PROCEDURE` | `TYPE`, `NAME`, `FILE-NAME`, `PERSISTENT`, `PROXY` (`no`), `REMOTE` (`no`), `PRIVATE-DATA`, `INTERNAL-ENTRIES`, `UNIQUE-ID` |
| `FRAME` | `TYPE`, `NAME`, `ROW`, `COLUMN`, `VISIBLE`, `TITLE`, `WIDTH-CHARS` |
| `TEMP-TABLE` | `TYPE`, `NAME`, `DEFAULT-BUFFER-HANDLE` (`NUM-FIELDS` is not a widget reference) |
| `DATASET` | `TYPE`, `NAME`, `NUM-BUFFERS` |
| `BUFFER-FIELD` | `TYPE`, `NAME`, `DATA-TYPE`, `BUFFER-VALUE`, `LABEL` |
| `PSEUDO-WIDGET` (`SESSION:HANDLE`) | `TYPE`, `BATCH-MODE`, `NUMERIC-FORMAT`, `DATE-FORMAT`, `CPINTERNAL` |
| `SOCKET` | `TYPE` (`CONNECTED` is not a widget reference) |

`PROXY` and `REMOTE` read `no` for a persistent procedure of the same session; on a query, a buffer and a `SESSION:HANDLE` they are `This expression is not a valid widget reference`. The attributes of a proxy handle of an AppServer were not read (no AppServer was tried), and `INTERNAL-ENTRIES` is the one of the table that may ask a server. So the adapter reads `PROXY` and `REMOTE` first, and reads `INTERNAL-ENTRIES` only when both gave `no`; a handle that gave `yes` or no answer shows its other attributes only.

A method (`hQ:GET-NEXT`, `hQ:GET-NEXT()`, `hB:BUFFER-DELETE`, `hP:fCount`, `hP:fCount()`, `hP:pAny`, `hP:GET-SIGNATURE`, `hQ:QUERY-CLOSE`, `hB:BUFFER-VALUE`) and an unknown name give `This expression is not a valid widget reference` and ran nothing. An unset handle gives error 3135 for every attribute, and so does `CURRENT-WINDOW` in a batch session. Inside a class, a handle that is a variable of a method, a parameter or a variable of the class reads in the same way; **a property of type `HANDLE` runs its getter**, as above. A hover cannot know which a member is, so only a local variable or a parameter opens ("Variables in the adapter").

### Stop on an error, `STOP` or `CATCH`

No form of the `break` message that D6b tried stopped the AVM at an error. D0 found that `E;1;E;-2` and `E;1;E;-1` are accepted. D6b sent them, and the other forms that came from the client source or from the replies, as the whole message of a `break` at a stop in a program that has an error in `RUN … NO-ERROR`, a division by zero in `DO ON ERROR UNDO, LEAVE`, `UNDO, THROW` with a `CATCH`, a second throw, an uncaught `RUN`, `STOP` inside `DO ON STOP`, `INTEGER("abc")` and a bare `STOP`. Each was followed by `cont`.

| Message | Reply | The program |
| --- | --- | --- |
| `break E;1;E;-2`, `break E;1;E;-1`, `E;1;E;-2;E;2;E;-1` | `MSG_LISTING` with count 0 (it clears the breakpoint set) | No stop at any error. It printed its output (also the second throw) and sent `MSG_EXIT`. |
| `break B;1;E;<file>;3; ;E;2;E;-2;E;3;E;-1` (a breakpoint and the error entries) | `…;1;0;3;2`: the breakpoint kept, id 2, and no entry for the others | No stop at `INTEGER("abc")` (`** Invalid character in numeric input a. (76)` on the output, then `MSG_EXIT`), none at `STOP` (`MSG_EXIT` with no frame). |
| `break E;1;E;-2; ;`, `break E;1;E;-2;0; ;` | `MSG_ERROR;\nError in breakpoint list.  Not all breakpoints have been set.\n` | The list is parsed, and these shapes are refused. |
| `break B;1;E;-2;0; ;`, `B;1;E;-1;0; ;` | `MSG_LISTING` with count 0 | No stop. |

Sent before the first `cont`, with no breakpoint set (the first `MSG_ENTER`), `break E;1;E;-2` gave `MSG_LISTING` with count 0 and `INTEGER("abc")` stopped nothing (`MSG_EXIT`). The startup parameter `-debugalert` (alone, with that `break`, and with a bare `STOP`) changed nothing: no stop, `MSG_EXIT`. Other startup parameters, and the break message of the Progress Developer Studio debugger, were not tried. So the adapter has **no exception breakpoint filter** (`exceptionBreakpointFilters` is empty, and `setExceptionBreakpoints` answers with nothing set): a filter that cannot stop would be wrong. To stop at a `CATCH`, set a breakpoint on a line in its block, which works (D0).

### Errors

| Frame | Meaning |
| --- | --- |
| `MSG_ERROR;\n<text>\n` | A command error. Most have a message number in parentheses at the end of the text. `Invalid syntax for SETPROP` and `Invalid syntax for GET-FIELDS command` have none. |
| `<text> (<number>)\n` | The same, with no code. |
| `MSG_FIELDS_ERR;<text>\n`, `MSG_CLASSINFO_ERR;<text>\n`, `MSG_ARRAY_ERR;<text>;\n` | The question named a thing that does not exist. |

`MSG_INFO` is handled by `vscode-abl` and was never seen.

## Coordinates and include files

The AVM uses two coordinate systems:

- Source coordinates: the `break` lines, the stopped line and the breakpoint lines of `MSG_LISTING`, and fields 7 and 8 of `STACK-IDE`. They are lines of the file named in the same frame.
- Expanded-listing coordinates: the line in `MSG_STATUS` and field 1 of `STACK-IDE`. A three-line include on source line 43 makes every later line 4 higher.

A breakpoint in an include file uses the include's own path and a line inside the include. A stop inside an include has the include in `MSG_LISTING` and in fields 7 and 8 of `STACK-IDE`. Field 4 stays the parent. For r-code, a breakpoint takes the source path and the source line, and the stop is in the debug-list file.

The client gives the editor the file and line of fields 7 and 8. It never reads the expanded line.

Observed on OpenEdge 12.8.9 for D4 (the paths are synthetic):

- **A breakpoint in an include stops in every unit that expands it.** One `break B;1;E;<dir>/inc.i;2; ;` stopped in the first expansion in `u1.p`, in the expansion in `u2.p`, which `u1.p` runs, and in the second expansion in `u1.p`. The stop is in the include, at its own line, in all three. The AVM keeps the breakpoints of an include apart from those of the unit.
- **An include with arguments, and nested includes, are the same.** `{args.i &amt=7}`, `{pos.i 5}` and an include that holds `{inner.i}` and `{sub/deep.i}` each stop in their own file at their own line. A compile can not mix named and positional arguments in one reference (`{x.i 5 &amt=7}` gave error 247 in the include).
- **The AVM matches the breakpoint by the name of the file, not by its path.** `break` with `<dir>/zzz/deep.i`, `/other/sub/deep.i`, `<dir>/SUB/DEEP.I`, `<dir>/linkdir/deep.i` (a link to the directory) and `deep.i` all stopped in `<dir>/sub/deep.i`, and `/other/dir/u3.p` and `<dir>/U3.P` stopped in `u3.p`. A relative `xx/sub/deep.i` and a path that ends in a name with a trailing `/` did not. With the files `dup/a/util.i` and `dup/b/util.i` in one unit, a breakpoint in `dup/a/util.i` stopped first in `dup/b/util.i`, and the listing of that stop held the breakpoint twice. The listing and the stack name the file that really stopped.
- **A breakpoint on a line with no statement in an include has no rule that a client can read.** Line 2 of `outer.i`, which holds only `{inner.i}`, was moved to the first line of `inner.i`, and a breakpoint after it in `outer.i` then did not stop (one run: the breakpoint on line 3 was listed and never hit). A comment after the last statement of an include (line 4 of a four-line include) got entries with the same id and the lines 6 and 8, lines that the include does not have: they are lines past the end of the include (experiment 7). The program stopped at the next statement of the unit after the include, line 4 of `inc_a.p`. The `{inner.i}` line of `outer.i` took no id: the ids of the entries after it follow with no gap.
- **D4 fix, experiment 1: a comment line in the middle of a 20-line include** (`long.i`: a statement on each odd line, a comment on each even line; `long_a.p` expands it once; requests for the lines 1, 2, 4 and 8). The listing of the first stop in the include had three entries for four requests: line 1 with id 1, line 3 with id 2 and line 9 with id 3. The program stopped at 1, 3 and 9 and never at 5. So the comment on line 2 was moved to the next statement of the include (line 3), and the request for line 4 was dropped with no entry and no id, or it was merged with another. A client that pairs the entries with the requests by order gives line 9 to the request for line 4 (the adapter showed it as set at line 9) and, at the next stop in the include, gave the entry of line 1 to the request for line 8 (shown as set at line 1).
- **D4 fix, experiment 5: unplaced lines of `twice.i`** (`inc_a.p` expands it twice and runs `inc_b.p`, which expands it once; requests for the lines 2, 1 and 4, in that order). The entries had the ids 1, 2 and 3 in the order of the requests. Id 1 was line 2 each time. Id 2 (the comment on line 1) had the lines 3 and 2, and id 3 (the comment on line 4, after the last statement) had the lines 8 and 6: one id with more than one line, because the listing names the line in the coordinates of each place that expands the include. Which lines came, and how many, changed with the units that were loaded. The program stopped at line 2 of the include in each expansion, and at the statement after the include in the unit (line 4 of `inc_a.p`, line 4 of `inc_b.p` and line 6 of `inc_a.p`) for the request on line 4, never at a line 3 of the include. The adapter paired the two ids of lines 3 and 2 with two requests (one id for two requests) and showed the request for line 4 as set at line 3.
- **The listing of an include holds a breakpoint once for each place that matches it,** each time with the same id and line: `…;2;2;2;1;2;1` is two entries for one breakpoint (the second field after the count is the stopped line). The counts changed with the units that were loaded, and no rule was found.
- **The path of an include in a listing and in `STACK-IDE` is the one that the AVM resolved:** `<propath entry>/<name in the source>`, not the path of the request, and links are not followed. `{sub/deep.i}` gave `<dir>/sub/deep.i` for a request through `linkdir`.
- **With a relative PROPATH entry (`.`) `STACK-IDE` gives `./t1.p` for the unit and the file of the line, with `RELPATH 0` too, and the listing is absolute.** A relative path of a stack row is relative to the work directory of the AVM.
- **R-code with a debug list** (`COMPILE … SAVE INTO rc DEBUG-LIST rc/u3.dbg`): field 4 is the debug-list file, field 5 the full path of the r-code (`<dir>/rc/u3.r`), field 7 the debug-list file for a line of the unit and the include for a line of an include, and field 8 the line of the source (7), not of the debug-list file (23 as the expanded line in field 1). The debug-list file has the expanded listing, with a number before each line and no header: it does not say which source it is of.
- **R-code with no debug list** (`COMPILE … SAVE INTO nodbg`): field 4 and the file of the listing are the source file as the compile saw it (`<dir>/u3.p`), field 5 is the r-code. A breakpoint on a line of the unit did not stop; a breakpoint in an include did. D4 fix, experiment 2: the reply to `break` for the source file, at the first stop, had no entry for the lines 3 and 5 of the unit (both are statements), and the title was the r-code (`<dir>/nodbg/rc_prog.r (LOCAL)`). The program stopped in the include (`twice.i`, with the r-code as the program of the frame), the listing of that stop had one entry for it, and it never stopped at a line of the unit. A client that reads the reply as the rule says (a breakpoint of the listed file with no entry is not set) shows both lines as refused, which is right.
- **The title of a listing is the program of the unit** (D4 fix): the source file for a `.p`, with the full path when the AVM ran it by its full path (`<dir>/long_a.p (LOCAL)`) and the name as the PROPATH gave it otherwise (`inc_b.p (LOCAL)`). In an include it stays the program that expanded it, so it differs from the file. For r-code it is the r-code (`<dir>/rc/rc_prog.r (LOCAL)`) while the file is the debug list. The client tells an include and a debug list from the unit by this.
- **An include with the extension `.inc`** (D4 fix, experiment 6; `stem.p` expands `stem.inc`, and `sub/stem.p` is another program with the same name) stopped in its own file and line like any include, and the listing had the title `<dir>/stem.p (LOCAL)`. A breakpoint on line 1 of `sub/stem.p` stopped `stem.p` at line 2 (matched by the name of the file, and moved to the first statement). Nothing in a listing or in the stack told the extension apart from a source file.
- **D4 fix 2, experiment 7: an include with comments after its last statement, expanded once** (`inc_b.p` expands the 4-line `twice.i` once; `trail_a.p` and `trail_b.p` expand the 6-line `trail.i`, with its only statement on line 1, at the unit lines 3 and 6; `long_a.p` expands the 20-line `long.i`). A request on a line after the last statement got an entry **past the end of the include**, whatever line was asked for and wherever the unit expands it: the requests 4 (`twice.i`), 20 (`long.i`) and 4 (`trail.i`, at both unit lines) gave the lines 6, 22 and 8, which is the number of lines of the include plus 2. Several such requests of one include each gave their own id on that one line (`trail.i`, requests 2 and 4: the ids 2 and 3, both on line 8). A request past the end of the file (5 and 6 of `twice.i`, 22 of `long.i`) is not listed. The program stops at the next statement of the unit (the stopped line 4 of `inc_b.p` for `twice.i`, 4 of `trail_a.p`, 7 of `trail_b.p`). With more than one expansion in one unit (`trail.i` twice: 8 and 12; three times: 8, 12 and 16 or 8, 16 and 12; `tri.i`, 3 lines, three times: 5, 7 and 9) the same id has one line for each expansion, again past the end of the include; no rule for the later values was found, and the order of the entries was not stable. A 10-line include expanded twice gave one entry for the tail, on line 14. So an entry that stands for an unplaced line is never a line that the include has, and it can never equal a line that a request names, because the adapter does not send a line past the end of the file. The exact match of rule 3 is therefore safe in the listing of an include of a procedure; the only rule that reads such an entry is the count rule, and the move to a line past the end is refused by the extent check ("A line past the end of a file").
- **D4 fix 2, experiment 8: an include that a class method expands is listed in lines that are not its own.** `CI10.cls` has the method `Peek` with `{ci10.i}` on its line 4, and `ci10.i` has 10 lines (statements on 1 to 4 and 7 to 10, comments on 5 and 6). Requests for the lines 2 and 6 of `ci10.i` (a statement and a comment) gave the listing title `CI10 (LOCAL)` (the type name), the file `ci10.i`, and the entries 5 (id 1) and 6 (id 2). The program stopped in `ci10.i` at **line 1**, and then in `CI10.cls` at line 6, and never at line 6 of the include. The request for the comment on line 6 was shown as set at line 6 by the first version of the adapter, which is a false "set" (and line 6 is the line of the class that holds `RETURN iSeen.`). The requests 2 and 5 gave the entries 5 and 5 (ids 1 and 2), and the stop in `CI10.cls` at line 5. A smaller case (`ci.i`: a comment and a statement, requests 1 and 2) gave one entry, line 6 with id 1, and a stop at line 2. So the lines of such a listing are not the lines of the include, and no entry of it says where a request stops.
- **D4 fix 2, experiment 9: a moved breakpoint in a class and in a `.w` file.** The title of the listing of a class is its type name, not its file: `Mv (LOCAL)` for `Mv.cls`, `Child (LOCAL)` and `Base (LOCAL)` in an inheriting pair, and `pk.PkMv (LOCAL)` for `pk/PkMv.cls` (the real suite case `a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops` runs it; the frame is `pk.PkMv:PkMv`). `Mv.cls` has a comment on line 4, a blank line on line 5 and `n = 1.` on line 6 of the constructor. Requests 4 and 7 gave the entries 6 (id 1) and 7 (id 2), and the program stopped at 6 and at 7: the comment moved to the next statement, as in a procedure. Requests 4, 5 and 7 gave the entries 6 (id 1) and 7 (id 3): the blank line on line 5 took the id 2 and was not listed (the AVM drops a blank line, and keeps its id). The first version of the adapter read every title that was not the file as an include and showed each move in a class as unclear. The listing of a `.w` has the file as its title (`<dir>/mv.w (LOCAL)`), so it is a unit: with a comment on line 4 and `i = 1.` on line 5, requests 4 and 6 were answered with the entries 5 and 6 and the stops at 5 and 6. Requests 1, 3 and 6 (a comment, a blank line, a statement) gave the entries 5 (id 1) and 6 (id 3): one request dropped, with its id taken.
- **D4 fix 2, experiment 10: the ids are not a key for the requests.** In one session `setBreakpoints` for two files sends two `break` commands. The first numbered 1 to 3 for `Base.cls` and the second numbered the union 4 to 8 (`Base.cls` 4 to 6, `Child.cls` 7 and 8), so the counter runs across the commands; and a listing may leave out the id of a request that the AVM merged into another one on the same statement (`Base.cls` requests 3, 4 and 6: the entries were line 4 with id 4 and line 8 with id 6, and the id 5 is absent) or that it dropped (the blank line above, whose id was used and not listed). A rule that maps the n-th request to the n-th id breaks on the first such request. The adapter does not read the ids for anything but the order of the entries.
- **A launch whose `root` is `cwd` with a `/` at its end, and an include on a PROPATH entry outside `cwd`** (D4 fix, experiments 3 and 4). The first version of the adapter compared `cwd` and `root` as text, made a map of the two, and refused a breakpoint in `<dir>-lib/lib.i` ("not inside a localRoot of the path map"): the breakpoint was never sent, though the AVM finds the include through the PROPATH and stops in it (the run of the fixed adapter, which sends the path as the editor wrote it: the stop was in `<dir>-lib/lib.i`, line 1, confirmed at that stop). The same first version, run against the real AVM with `OXABL_OPENEDGE_WORKSPACE` (a link to the work directory) not equal to `OXABL_OPENEDGE_WORKER_ROOT`, refused every breakpoint of the six include cases of `debug_openedge.rs`: the suite writes the files as the AVM sees them and sets `cwd` to the host path and `root` to the AVM path. With the map made only from `pathMappings`, the whole suite passed with the two variables different (one run).

## Breakpoints

The reply to `break` is the `MSG_LISTING` of the current file. It gives no error, so the client reads it to find what the AVM did:

- The AVM numbers each breakpoint itself. The counter never resets. The client matches a breakpoint by its line first, and pairs a moved breakpoint by the order of the AVM ids (see the rules below).
- The AVM moves a line that is not executable to another line. A moved breakpoint shows as a different line in the reply. No rule is known, only a table. The moves are not in line order: the requests 1, 33 and 65 came back as 23, 32 and 28.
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
| `Unclear` | The listing has entries that cannot be trusted, so no line of it is a line where the breakpoint stops. |

For a listing of file F, the client reads the pending breakpoints of F. The AVM gives no answer for a request that it drops, and the entries of an include come in more than one form, so a breakpoint is `Verified` or `Moved` only when the listing leaves no doubt (observed: "Coordinates and include files", the experiments of D4):

1. An entry whose id was given to another breakpoint of F by an earlier listing is not used again. (Without this, a request that no entry names took the entry of another request at the next stop in F, and showed as moved to its line.)
2. An id is one breakpoint. An id that the listing has with more than one line is in the coordinates of more than one place that expands the include: no line of it is a line of F. It matches no request, and it counts as an entry that cannot be trusted.
3. A breakpoint on a line that the listing has is `Verified`, with the AVM id. When several entries have the line (two requests that end on one line), the breakpoint takes the entry whose id is in its place in the order of the ids: the n-th request takes the n-th id. This holds in every listing except a `Foreign` one (rule 5).
4. The other breakpoints, in the order of the request, are paired with the other entries, in the order of their AVM ids, only when each of them has an entry and each entry has a breakpoint, and no id was set aside by rule 2. A pair is `Moved`, or `Refused` when the entry is the line `-11`. A request that the AVM dropped with no sign would shift every pair after it, and nothing in the listing shows the shift, so a listing with another number of entries leaves all of them `Unclear`.
5. The kind of a listing comes from its file and its title (`Kind`). The title is the unit itself when it is the file, or, for a `.cls` file, the type name of the class (`Mv`, `pk.Mv` for `pk/Mv.cls`, with no case; a name that holds a path separator is not a type name). It is an include of a procedure when it names a `.p`, `.w` or `.r` file that is not the file. Any other title is `Foreign`: the include of a class method (the title is the type name of the class), or a title that is not understood.
   - In the listing of an include of a procedure, a pair of rule 4 is `Unclear` and not `Moved`: the AVM moves a line of an include to a line of the include and to a line of the unit, and the two look the same, also when the line is inside the include. An exact match (rule 3) stays `Verified`: the entries of the lines that the AVM does not place are past the end of the include (experiment 7), so one never has the number of a line that a request may name.
   - In a `Foreign` listing nothing is `Verified` or `Moved`: the entries of an include of a class are not in the lines of the include (experiment 8), so every request of the file that the listing has an entry for is `Unclear`.
6. A breakpoint that is left has no entry. It is `Refused` when the listing is the reply to `break`. For the listing of a stop it stays `Pending`: a stop in r-code lists no breakpoint at all.

**What the rules lose.** A request that the AVM drops (a blank line, a comment that merges into another request's statement) has an id and no entry, and the ids give no way to tell which request it was (experiment 10). Any such request makes the count of rule 4 differ, so every move of that listing is `Unclear`, though the AVM stops at the moved lines (`mv.w` with the requests 1, 3 and 6: the move of the comment to line 5 is real). This is the cost of the failing-closed rule, and the person sees a breakpoint that is not confirmed and still stops. The exact matches of the same listing are `Verified` first and are not lost.

The pairing of rule 4 is observed and not established. D0 shows that the counter gives its ids in the order of the entries of one `break` (`2;1;-11;2;-11;3` for the requests 2, 1 and 99 of an include), and the D4 runs show the same, but no document says that it must.

A stop never changes a breakpoint that is not `Pending`. The client always sends the whole set, because a new `break` replaces the old one.

The client matches the file of a listing to a request when the paths are equal, or when one is the other made relative to PROPATH. A Windows path (a drive letter, or backslashes and no `/`) has `\` as a separator and no case. The adapter always sends an absolute path (the editor's path through the path map), so in a session the paths are equal. The AVM itself matches by the name of the file ("Coordinates and include files"), so a listing can name another file with the same name; the adapter says so ("Include files, r-code and path maps").

The listing of an include holds a breakpoint once for each place that matches it, so the client drops the entries that repeat an id and a line before it pairs. Without it, the line that the AVM did not place takes a repeated entry and shows as moved to a line that it never was. An `Unclear` breakpoint is shown as not set, with a message that says to put it on a line that has a statement, and a stop in its file is never "a stop where you set no breakpoint" (it may be the cause). The program can still stop for it (a comment line in the middle of an include moved to the next statement in experiment 1).

### Breakpoints in r-code

A breakpoint with the source path hits in r-code, but the listing of a stop in r-code names the debug-list file (`/work/rc/dbg1.dbg`) and counts no breakpoint, and the reply to `break` while the program is stopped in r-code names the `.dbg` too. The path of the source never matches it, so such a breakpoint stays `Pending` for the whole session although it works. The client does not know the debug-list file of a source. The adapter finds the source by the name of the r-code and shows the stop there, and a stop on a breakpoint in r-code confirms the breakpoints on that line of the source that the PROPATH gives for the r-code, and of no other file with the same name ("Include files, r-code and path maps"). R-code with no debug list is the other case: the AVM lists no entry for the lines of the unit, so a request on one is `Refused` in the reply at once, and the program never stops there (experiment 2). For r-code with a debug list, fields 7 and 8 of `STACK-IDE` are the debug-list file and the line of the source.

## The crate `oxabl_debug`

`oxabl_debug` has no dependency. It uses no salsa and no daemon, and it starts no process. The debug adapter (`oxabl_dap`) builds on it.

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
Connected --start--> Stopped --resume--> Running --poll / wait_stop--> Stopped
    |                                       |
    |                                       +--MSG_EXIT--> Exited
    +--MSG_EXIT before the first stop--> Exited
any state --connection lost, frame error, a question out of step--> Closed
```

- `start` sends the two `SETPROP` commands, calls the function that writes the key, and waits for `MSG_ENTER` and its listing. The caller starts the AVM and owns its standard input. A start that fails leaves the session `Closed`, and a program that ends before its first stop leaves it `Exited` (`SessionError::Exited`).
- `set_breakpoints` is allowed when stopped and while the program runs. It sends the whole set and replaces the table at once, with every entry `Pending`. When stopped, it waits for the reply. While the program runs, it returns at once and `poll` gives `Event::BreakpointsChanged` when the reply has been read. Only the reply to the newest `break` sets the table and gives the event: the replies before it describe sets that it replaced, and they change nothing. A stop that comes while a reply is due does not set the table. A reply that a question or `wait_stop` reads sets the table too, and the next `poll` still gives the event, once. A reply that a `set_breakpoints` call waits for gives none: the call returned the table. A stop can also set pending breakpoints of its file: read `breakpoints()` after each stop.
- `resume` sends `cont`, `next`, `step` or `step-out`. `interrupt` is allowed while the program runs.
- `stop_program` sends `stop` while the program is stopped and leaves the client waiting for `MSG_EXIT` (`poll` or `wait_stop` gives `Event::Exited`). It is refused while the program runs, because the AVM drops the command.
- `poll(timeout)` reads the frames that the AVM sent and gives the first event: `Stopped`, `Exited` or `BreakpointsChanged`, or `None` for a time-out. `wait_stop(timeout)` waits for a stop or the end only, leaves `BreakpointsChanged` for the next `poll`, and fails with `Timeout` when nothing else comes. The state of a stop that is half read (`MSG_ENTER` and the status) is kept in the client, so a time-out between two frames of a stop loses nothing. A breakpoint status before the listing is part of the stop. A status of an interrupt, which follows its listing, is dropped. A frame that is too long or does not parse while `MSG_ENTER` is read and its listing is not ends the session: the stop cannot be read, and the next listing, which can be the reply to a `break`, would be taken for it.
- The questions (`stack`, `variables`, `parameters`, `temp_tables`, `buffers`, `datasets`, `fields`, `class_info`, `array`, `watchpoints`) are allowed when stopped. They are about the selected frame, the newest at a stop; `select_frame(index)` moves it (see "The selected frame"). A call in a state that the AVM would leave without an answer is an error.
- `watch` sends `watch` and `show watch` and returns the list. D0 saw no answer to a `watch`, but it tried few expressions, so an error frame that comes before the list is the error of the `watch`. The expression must not hold `;`: the AVM echoes it as a bare field, and D0 found no way to remove a watch.

A question that gets no answer in time, or a frame that is not its answer, ends the session (`Closed`). The next answer would be read as the answer to the next question. An error frame is an answer and ends nothing, with one exception. While a `break` reply is due the AVM gives no sign of which command an error answers. The error belongs to the `break` only when exactly one reply is due and no question waits (`poll`, or `set_breakpoints` with one reply due). In any other case (a question, a `watch`, or two replies due) the call returns the error as `Avm` and the session is `Closed`. `MSG_EXIT` during a question or a `break` that waits is `SessionError::Exited`.

Every wait has a time limit, and each loop has a bound. A frame over `frame_bytes_max` is dropped, and the session goes on.

The debug adapter (`oxabl_dap`) runs the client on one thread. A DAP message (`pause`, `setBreakpoints`, `continue`) reaches that thread through a channel, and the thread calls `poll` with a short time limit between the messages. `pause` is `interrupt`. `setBreakpoints` while the program runs is `set_breakpoints`, and the adapter answers the editor at once with the pending table and sends a DAP `breakpoint` event for each change that `BreakpointsChanged` reports. While the program runs, the latency of a message is at most the time limit of `poll`. A question blocks the thread for up to `reply_timeout`, so a message that arrives meanwhile waits that long, and only when the AVM does not answer: a stopped AVM answers in milliseconds. `pause` is not affected, because a question needs a stopped program. `Config::new(encoding)` gives the defaults: `reply_timeout` 5 s, `start_timeout` 60 s and `frame_bytes_max` 4 MiB (`FRAME_BYTES_MAX`). The encoding has no default, because it is the code page of the AVM's stream. `TcpLink` is not split, so the client has one owner.

### Tests

The black-box tests are in `crates/oxabl_debug/tests/integration/`. They run the client over real sockets against a fake AVM (`fake_avm.rs`).

The fake plays a script of steps: wait for a command, wait for the key, wait for silence, send frames, send frames in pieces, close. It shares no code with the crate: it reads commands with its own code, so a bug in the crate's framing cannot hide behind the same bug. The frames are those of the observed runs, made synthetic. A command that is not the next one of the script, a key pressed before the commands that precede it, or a command that comes before the first stop fails the play, and the test reads that failure.

The tests cover the start-up order, a breakpoint that moves, a breakpoint refused in an include, a stack in an include, a string with `;`, a long value, a frame cut in two, an interrupt, the exit and the errors. They also cover the use of the client by an adapter: a wait that ends between `MSG_ENTER` and its listing, a `break` while the program runs, a reply that comes after the stop, a question that times out, and an end of the program during a question. A seeded test damages frames and checks that the parser never panics. The fuzz target `reply` (`fuzz/fuzz_targets/reply.rs`) checks that the frames do not depend on the cuts and that no input panics.

## The debug adapter

`oxabl debug-adapter` is a Debug Adapter Protocol (DAP) server over standard input and output. The crate is `oxabl_dap`, on top of `oxabl_debug`. The standard output carries only protocol messages: the output of the AVM process goes to the editor as `output` events.

### Architecture

One thread runs the loop and owns the client of the AVM and the output to the editor, so no lock guards either. Everything that the loop waits for comes through one bounded queue (64 items): the messages of the editor (a thread reads them), the output of the AVM process (two threads) and the result of the start (a thread). While the program runs, the loop polls the AVM for at most 20 ms between two items, so a message of the editor waits at most that long. While the program is stopped, it polls for 1 ms every 50 ms, to see the end of the program.

| Module | Content |
| --- | --- |
| `framing` | The `Content-Length` messages. A header line is at most 4096 bytes, a header block at most 32 lines, a body at most 256 KiB (the queue of the loop holds 64 messages, so at most 16 MiB wait). An error here is fatal: the next byte is not known to start a message. |
| `message` | A request is parsed from JSON and checked; a body that is not a request gets a failure response with the `seq` it had. |
| `args` | The arguments of `launch`, `attach`, `setBreakpoints`, `stackTrace` and `disconnect`. A field of a wrong type is named in the error. |
| `debuggee` | The command of a launch, the wrapper program (written to a directory of mode 0700 that the adapter makes, in a file that did not exist), the AVM process with the threads that forward its output (decoded in the encoding of the launch, cut at a character), and the end of the AVM: the terminate command, the kill of the process. |
| `session` | The start (a thread of its own: it connects, waits for the first stop, and sends the result to the loop) and the state of a session. |
| `book` | The breakpoints of the editor by file (with the path of the AVM for each), the ids, and what the editor was told about each. |
| `pathmap` | The map between the paths of the editor and of the AVM, in both directions, and the paths in the output of the AVM. |
| `sources` | The file that a frame shows: its path through the map, the source of r-code, and the reason for a file that has none (the `source` request). |
| `stops` | The reason and the frames of a stop. |
| `adapter`, `requests` | The phases and the requests. |
| `rules` | The conditions, hit counts and log messages of breakpoints: `expr` (the small language and its parser), `eval` (the values) and the `Rule` that a `setBreakpoints` request makes. |
| `stop_rules` | What the rules of the breakpoints at a stop come to. |
| `ports` | The claim on a debug port, held for one session. |
| `vars` | The variables view: `Handles` (the references of one stop), `Item` (a child, and what it expands to), `read` (the questions to the AVM), `expr` (which expressions `evaluate` sends), `format` (the text of a value), `handlers` (`scopes`, `variables`, `evaluate`) and `condition` (`FrameScope`, the reads for the rules of a stop). |

The phases are `Idle`, `Starting` (the start thread runs; the loop looks at the process, so a process that exits before the first stop fails the launch at once, with its exit code), `Debugging` and `Over` (the program ended; the adapter tells the editor `exited` and `terminated` once the process and its output are done, or after 5 s). A request that needs a session answers with a failure in the other phases.

### Requests

| Request | What the adapter does |
| --- | --- |
| `initialize` | Gives the capabilities: `configurationDone`, `terminate`, `terminateDebuggee`, conditional breakpoints, hit-count breakpoints and logpoints, `setVariable`, and no exception breakpoint filter ("Stop on an error, `STOP` or `CATCH`"). |
| `launch` | Starts an AVM (below). It answers after the first stop, and then sends `initialized`: the AVM drops the breakpoints at its first stop, so the editor can send them only after it. A launch that fails answers with the output of the process first, so the editor shows why. |
| `attach` | Connects to `host:port` of an AVM that runs with `-debugReady` (it takes `pathMappings`, or `localRoot` and `remoteRoot`, and `propath`, as `launch` does), and waits for its first stop. It writes no key: the AVM must stop when a client connects (a wrapper that has read its key, or a program that reads the socket between statements). |
| `setBreakpoints` | Replaces the breakpoints of one file and sends the union of all files in one `break`, each with the path of the AVM (the path map). The answer has a breakpoint for each line, with the adapter's own id, which stays the same for the same file and line. A file that no root of the map holds, a line past the end of a file on this machine, and a condition, a hit count or a log message that the adapter does not read, are not sent: they are not verified, and say why. See "Conditions, hit counts and log messages". |
| `source` | The reason that a file of the AVM has no copy for the editor (a `sourceReference` of a frame), or the text of a file of the editor that the request names by its path. |
| `configurationDone` | Runs the program on (`cont`), or reports a stop with the reason `entry` when `stopOnEntry` is set. |
| `continue`, `next`, `stepIn`, `stepOut` | `cont`, `next`, `step`, `step-out`. A request while the program runs fails. |
| `pause` | `interrupt`. The `stopped` event has the reason `pause`. |
| `threads` | One thread, id 1. |
| `stackTrace` | `show stack-ide`, newest frame first, without the wrapper. The frame ids are the positions in that list from 1. |
| `scopes`, `variables`, `evaluate` | The variables of a frame, what a value opens to, and a read of a reference. See "Variables in the adapter". |
| `setVariable` | Sets a variable, a parameter, a field of a temp-table or an array item to a constant (`assign`), and answers with the value that the AVM holds after it (`display`, `readBack: true`), then tells an editor that sent `supportsInvalidatedEvent` to ask for the variables again (`invalidated`). See "`setVariable`". |
| `setExceptionBreakpoints` | Answers with nothing set: the adapter has no filter. |
| `terminate` | For a launch: ends the AVM ("Ending the program"), then `exited` and `terminated`. During the start: the launch fails with "the launch was terminated", and `terminated` follows. When the adapter cannot show that the AVM ended, the response is a failure that says so, and an `output` event of the category `important` says it too. For an attach: a failure. |
| `disconnect` | Ends the adapter. `terminateDebuggee` (default true for a launch and false for an attach) decides whether it ends the AVM, in the same way as `terminate`, for an attach too (the protocol `stop` only). With `terminateDebuggee: false` the AVM runs on: the adapter only closes the debug connection and removes the wrapper, and the AVM runs its program to its end with no debugger. Its standard input and output are pipes of the adapter, which close when the adapter exits. |
| any other | A failure that names the request. |

The end of the editor's input also ends the AVM of a launch.

### Launch

The arguments of `launch` are a plain list, so the command can come from `[build.workers].command` of `oxabl.toml`:

| Argument | Meaning |
| --- | --- |
| `command` | The AVM command as a list. `{wrapper}` (the wrapper program as the AVM sees it), `{root}` and `{propath}` are replaced in each argument, in one pass: a value that holds `{propath}` stays text. The adapter adds `-debugReady <port> -param <target>` at the end. |
| `program` or `class` | What to run, as the AVM sees it. A `program` that is a path of the editor under a `localRoot` is changed to the path of the AVM. A class is started with `NEW` (`DYNAMIC-NEW`). Exactly one of the two. |
| `cwd`, `root` | The directory of the process on this machine, and the work directory as the AVM sees it (`{root}`, default `cwd`). |
| `propath` | Entries joined with `,`, in the variable `PROPATH` of the process and in `{propath}`. A command behind `docker exec` needs `env PROPATH={propath}` in front of the AVM executable: the variable does not reach the container. |
| `env` | More variables for the process. |
| `pasoe` | `{instance, application, avmInstance, variables, expectSha256, expectParameterFiles}`: take the PROPATH, the startup parameters and the connections of the agent of a PASOE instance. `propath` then holds the entries that go in front of the agent's. See "PASOE code in a classic session". |
| `wrapperPath`, `wrapperAvmPath` | Where the adapter writes the wrapper on this machine, and the path of the wrapper as the AVM sees it. Default: a new directory of mode 0700 in the temporary directory, removed at the end. A `wrapperPath` must be absolute, and its directory must be owned by the user and not writable by the group or by others (another user could replace the wrapper before the AVM reads it); else the launch fails and nothing is written. A `wrapperPath` that the caller names is removed first only when it is a regular file with the content of the wrapper (an old wrapper): the adapter opens it once with no link followed, checks the descriptor, and reads at most the size of the wrapper plus one byte. Any other file, a link and a FIFO stop the launch and are left as they were. A new file is made and removed at the end. |
| `host`, `port` | The debug port as this machine reaches it. Default: `127.0.0.1` and a free port of this machine. For a `host` that is a container, give `port` too: a free port of this machine says nothing about the container. |
| `encoding` | The code page of the AVM's stream: `utf-8` (default) or `latin1`. |
| `stopOnEntry` | Stop before the first statement. Default false. |
| `startTimeoutSeconds` | The wait for the first stop. Default 60. A launched process that exits before it fails the launch at once. |
| `pathMappings`, `localRoot`, `remoteRoot` | The path map: a list of `{localRoot, remoteRoot}`, or one pair as two fields. With none, every path is its own map: the editor names the files as the AVM sees them, whatever `cwd` and `root` are. `cwd` and `root` never make a pair by themselves (a launch that named files as the AVM sees them before the path map must keep working, so a map needs a word). See "Include files, r-code and path maps". |
| `terminateCommand` | The command that kills the AVM by its process id when the debug protocol cannot stop it, as a list with `{pid}`. Default: for a command that starts with `docker exec` (or `podman exec`), `docker exec [-u <user>] <container> kill -KILL {pid}`; for any other command, none. See "Ending the program". |

The wrapper (`debuggee.rs`) reads `SESSION:PARAMETER`, writes its process id (`oxabl-debug-pid:<pid>`, from `/proc/self/stat`, on Linux; the adapter reads the line and does not show it to the editor; it takes the first such line of the standard output while the session starts, and only then: the program is held at its first stop until the start is over, so the same text in the output of the program is output, and never names the process that is killed), waits for one key with `READKEY`, and runs the target with `RUN VALUE` (or `DYNAMIC-NEW` for `class:<name>`). The target sees `SESSION:PARAMETER` as its own path, because the wrapper takes the parameter; a `launch` has no way to give the target a parameter. The adapter starts the process, connects (a refused connection is tried again every 50 ms until the timeout: the AVM listens a moment after it starts), runs the start-up order of the client, and writes the key. A first stop that is in the wrapper means that the target did not run (a compile error, a name that is not found): the launch fails with the output of the process. The stack hides the frames of the wrapper, found by its file name.

### PASOE code in a classic session

A launch can take the PROPATH, the startup parameters and the database connections of the agent of a PASOE instance, and run a program or a class in a classic AVM with them under the debugger. The classic AVM is not the agent: the agent runs in `_mproapsv`, and the debugger never attaches to it (that is another step) and never starts, stops or changes the instance. It only reads one file, `<instance>/conf/openedge.properties`.

| Field | Meaning |
| --- | --- |
| `pasoe.instance` | The instance directory on this machine. |
| `pasoe.application` | An ABL application of the instance: a name in `applications=` of `[AppServer]`. When the file has no `applications` key, only the instance directory's own name is an application. |
| `pasoe.avmInstance` | The instance directory as the AVM sees it. It is what `${CATALINA_BASE}` and `${catalina.base}` mean. Default: `pasoe.instance`. |
| `pasoe.variables` | A table of values for other `${NAME}` references of the file. `openedge.properties.README` says that the agent can use environment variables only (`${CATALINA_BASE}`, and the README's own sample has `${DLC}` and `${WRKDIR}`), and the reader reads no environment variable of this machine, because that environment is not the agent's: a reference with no value stops the launch and names the variable. |
| `pasoe.expectSha256` | The SHA-256 of `openedge.properties` that a client showed to the person. The adapter reads the file once, and the launch fails when its hash is another. The VS Code extension sets it after its question, so a file that changed between the question and the launch runs nothing. |
| `pasoe.expectParameterFiles` | The `-pf` files of the agent that a client showed to the person: a table from the path of each file to its SHA-256, or to `null` for a file that the client could not read. The launch fails when the files that the adapter reads are not these: a file with another hash, a file shown as read that cannot be read now, a file shown as not read that is read now, a file that was not shown, and a shown file that the agent no longer names. The VS Code extension sets it after its question, from the answer of `--read-pasoe`. The AVM reads the files again when it starts, so the window between the adapter's read and the AVM's read stays; the check closes the window between the question and the launch. |

The reader takes the sections as the file shows them. A child section replaces the key of its parent; it never adds to it.

| Value | Sections, parent first |
| --- | --- |
| The session manager | `sessionMgr` of `[<application>]`, else `sessionMgr` of `[AppServer]`, else the name of the instance directory (the last part of `avmInstance`, else of `instance`). |
| `agentStartupParam` | `[AppServer.SessMgr]`, then `[AppServer.SessMgr.<session manager>]`. The last one that sets it wins. |
| `PROPATH` | `[AppServer.Agent]`, then `[AppServer.Agent.<session manager>]`. The last one that sets it wins. A PROPATH is required. |
| `workDir` | The same sections. It is shown, and not used. |

`openedge.properties.README` (read from a 12.8 installation) says what the table uses: `sessionMgr` of `[AppServer]` "contains the name of the session manager for the server... It defaults to the instance name. Limited to 1 session manager", `[<application>]` can set `sessionMgr` too, and the agent sections are named after the session manager (`[AppServer.Agent.<session manager>]`; every web application shares that one agent). The reader reads only those sections. The file of a real instance has more sections of the same shape, named after its web applications; the reader does not read them (see "What is not known"). The reader never falls back to a parent's value without saying so, because that is a PROPATH or a set of connections that the file did not give to this agent:

- A `sessionMgr` that names a session manager with no `[AppServer.Agent.<name>]` and no `[AppServer.SessMgr.<name>]` section stops the launch and names the line.
- When no `sessionMgr` is set, the session manager is the instance name. If the file has sections for the application's own name and none for the instance name, the launch stops and says to set `sessionMgr` or `avmInstance`.
- A section name is matched exactly. A section whose name differs only in case (`[AppServer.Agent.ERP]` for `erp`) stops the launch. Whether PASOE reads section names with no regard to case is not known.
- The README says that `[AppServer.Agent]` and `[AppServer.SessMgr]` inherit from `[AppServer]`, and lists neither `PROPATH` nor `agentStartupParam` there. A `PROPATH` or `agentStartupParam` in `[AppServer]` stops the launch: what PASOE does with it is not known, and the reader keeps to two levels.

The result joins the launch like this:

- The PROPATH of the AVM is the `propath` of the launch, then the agent's PROPATH. The adapter puts it in the variable `PROPATH` and in `{propath}`, so a `docker exec` command that has `-e PROPATH={propath}` gets it.
- The words of `agentStartupParam` go after the words of `command` and before `-debugReady <port> -param <target>`. They are split at white space, a quote (`"` or `'`) groups, and a `${NAME}` is replaced after the split. A placeholder of `command` is never read in them. The reader does not know whether the agent replaces first and splits after, so a value that the two orders would read differently stops the launch: a value with a comma in a PROPATH entry, and a value with white space or a quote in a startup parameter (this includes an instance directory with white space, even in the default `-T "${catalina.base}/temp"`, because the reader does not know that the quotes protect it). The words are the arguments of the AVM process, so no shell reads them, with one exception: `ssh` hands its arguments to a shell on the other machine. When the first word of `command` is `ssh` (or ends in `/ssh`), a startup word with white space, an empty word, a control character or one of ``;&|<>()$`\"'*?[]{}!~#^`` stops the launch. Any other command is trusted with the words, and the file is as trusted as the person who can write it: the VS Code question shows every word before the first launch and asks again when the file changes.
- A `-pf` file that the words name is read where this machine can read it (an absolute path, at most 64 files, 8 levels, 1 MiB each), and its `-db` connections are shown. When `avmInstance` is not the instance directory of this machine, only a path under `avmInstance` (whole path parts: `/psc/wrk/erp-connect.pf` is not under `/psc/wrk/erp`, and a `..` is refused) is read, from the same place under `instance`; any other absolute path is the AVM's, and the same path on this machine could be another file, so it is not read. A `-pf` that this machine cannot read (the usual case for an instance in a container: the path is the container's) is named, with the reason, and the AVM reads it when it runs. A line of a `-pf` file ends at a `#` that is not in quotes: a real 12.8 AVM reads `-db x -S 1 # -p y` and `-s 5#0` that way (`-s 5`), and a line that is only a comment too. A `#` in quotes stops the launch, because what the AVM does with it was not established (`-s "5#0"` gave "The -s parameter requires a numeric argument").
- A database that is connected twice: a real 12.8 AVM gives only the warning 1012 ("database x is already connected") for a second `-db` of the same name, whether it comes from `-db` words, from a `-pf` that is named twice or from another host, and **keeps the first connection** (`DBPARAM` shows the first one's host and port; the second host is not contacted). A second `-db` that names a database under another physical name with `-ld` gives error 1018 and the AVM exits with 2. So the words of the command come first and shadow the agent's connections without an error. For a command that the VS Code extension derives from `oxabl.toml`, the extension leaves out its `-pf <file>` and `-db <name> [options]` words (the question and the output channel list them), and the agent's parameters connect the databases. A `-pf` file can hold other parameters than connections (`-s`, `-d`, `-cpstream`): the agent's own parameters replace them. A `command` of `launch.json` and a command of another client are not changed: the adapter writes to the debug console that the command's `-db` or `-pf` words come first and win.
- What comes before the agent's words can still reach its databases (a real 12.8 AVM, tried with a database of the container and a `-pf` file whose `-db` had `-ct 12`):
  - **`PROSTARTUP`.** The AVM reads a `PROSTARTUP` file before the command line. A `-db` in it is the first connection, and the `-db` of the same name in a `-pf` gets the warning 1012 and is not used (`DBPARAM` showed the `PROSTARTUP` file's `-ct 11`, and with the files swapped the other one's `-ct 12`). So a `PROSTARTUP` of the command's environment wins over the agent's connection as a `-db` of the command does. For a command that the VS Code extension derives from `oxabl.toml`, the extension leaves out a `PROSTARTUP` in `[build.workers].env`, in a `-e PROSTARTUP=<file>` pair and in a word `PROSTARTUP=<file>`, and lists it with the `-pf` words. The adapter writes to the debug console that a `PROSTARTUP` of `env` or of a word of the command comes first.
  - **Options before a `-db`.** `-ct 11 -pf agent.pf` gave `DBPARAM` of the first database `-ct 11,-db fdm4,-H ...,-S ...,-ct 12`: the AVM gives an option that comes before a `-db` to that connection. A command word that stays in front of the agent's `-pf` can therefore apply to the agent's first database. The extension refuses a command derived from `oxabl.toml` in which a `-db` has an option that it does not know (the words it knows are `-H`, `-S`, `-N`, `-ld`, `-1` and `-RO`; `-b`, `-q`, `-p`, `-pf`, `-db`, `-param` and `-debugReady` end the group), because the list of the AVM's parameters is not complete here and a guess that drops a word is a wrong command. It also refuses a `-U` or a `-P` anywhere in such a command: the user and the password of the project would reach the agent's database. A command of `launch.json` is not changed, and the adapter writes to the debug console that its `-U` or `-P` comes first.
  - **The user.** On the test AVM, `-U` and `-P` fail with the error 16395 ("require an authentication enabled domain") in each position: before a `-pf`, after it, in the `-db` line of a `-pf` file and in the `-db` words of the command. No database of it has such a domain, so which user a `-U` before the agent's `-pf` gives to the agent's database was not seen (see "What is not known"). Without `-U` the user of every connection was the operating system user.
- A word of the agent's parameters that the debugger sets itself (`-p`, `-param`, `-debugReady`), in the string or in a `-pf` file that was read, stops the launch. A `-pf` file that this machine cannot read is not checked, and the AVM takes the **last** value of `-p` and of `-param` (a real 12.8 AVM: `-p a.p -pf x.pf` with `-p b.p` in the file ran `b.p`; `-pf x.pf -p a.p` ran `a.p`; `-param LAST` after the file won over the file's `-param`; a `-debugReady 38471` before a `-pf` with `-debugReady 38472` listened on 38472). The debugger's own words are the last on the command line, so `-debugReady` and `-param` of an unread file lose. The command's `-p <wrapper>` comes before the agent's words, so a `-p` in an unread `-pf` file would win: the AVM would run that program, the wrapper would not run, and the debugger would not stop. The question of the VS Code extension and the debug console say that such a file can change the program that runs.

The reader is a bounded reader of untrusted text: a file of at most 1 MiB and 20,000 lines, a line of at most 16 KiB, a PROPATH of at most 256 entries, at most 256 words, 32 references in a value, and each limit is an error that names it. It opens the file once with no link followed and refuses a FIFO or a device. It does not guess. A line that is neither a comment (`#` or `%` first), a blank, a `[section]`, nor a `key=value` is named: in a section that is read it stops the launch, and elsewhere it is shown in the notes, except a line that starts with `[` (a header that is not closed could be the section that the reader needs), which always stops it. A byte order mark at the start of the file is skipped. A value that ends with a backslash is such a line (the reader has no continuation). A key with `:` as its separator is such a line too (only `=` is read). A value with an `@{...}` (the registry form that `ubroker.properties.README` documents; `openedge.properties.README` does not mention it, and none of the files of the instance or of the installation uses it) stops the launch. A PROPATH entry that is empty (a trailing or doubled comma) stops it: what the agent reads for it is not known. A section that is in the file twice, a key that is twice in a section that is read, and a key that differs from the one the reader needs only in case (`Propath`) stop the launch too.

The adapter tells the editor what it read in an `output` event (the file, the number of PROPATH entries and connections, and the `-pf` files it could not read). `oxabl debug-adapter --read-pasoe <instance> --application <name> [--avm-instance <path>] [--variable NAME=VALUE]...` prints the same result as JSON (`file`, `fileSha256`, `application`, `sessionManager`, `sections`, `propath`, `propathFrom`, `startupParameters`, `startupFrom`, `parameterFiles` (with the `sha256` of each file that was read), `connections`, `variables`, `workDir`, `notes`) and exits 2 with a message when the file cannot be read as the agent of the application. The value after `-P` is `****` in this output and in the question of the editor, and is the real value in the command of the AVM. The VS Code extension uses this output for its question ("Debug" in `vscode-extension.md`).

What the launch runs is the program or the class that it names: a procedure with `program`, or a class with `class`, which the wrapper starts with `NEW`. D5b has no way to call a method by name; a launch that runs a method is a follow-up step.

### Ending the program

A stop must stop. Killing the process that the adapter started is not enough: behind `docker exec`, `sh -c` or `ssh`, the process is a client, and the AVM runs on. Closing the debug connection does not help either: the AVM then runs the program to its end, with its statements and its writes to the database, and exits.

The MIT extension `vscode-abl` has no command that ends a program: it sends `SETPROP`, `break`, `cont`, `next`, `step`, `step-out`, `interrupt`, `watch` and the `show`, `list` and `GET-*` questions, and on a disconnect it only destroys its sockets. So the commands below were tried on the real AVM, one frame at a time, while the program was stopped at a breakpoint (the first statements after the breakpoint print a line and write a file):

| Frame | What the AVM did |
| --- | --- |
| `quit`, `kill`, `terminate`, `disconnect`, `abort` | `MSG_ERROR`, `Invalid debugger command: <word> (2986)`. The program stays stopped. |
| `exit` | `MSG_CLEAR`, `MSG_HIDE`, `MSG_EXIT`. The debugger ends and the program runs on: the next statement ran. |
| `stop` | `MSG_EXIT`, then the connection closes. The AVM process ends (the exit code of `docker exec` is 0), and no statement after the stop ran: no output and no file. A handler `DO ON STOP UNDO, LEAVE:` around the statement did not run. |
| `stop` while the program runs in `PAUSE` | Dropped, as every command except `interrupt` and `break`: the process was still there when the `PAUSE` ended. |

So `stop` is the command, and it works only while the program is stopped. The adapter ends an AVM in this order:

1. The program is stopped: send `stop` and wait for `MSG_EXIT`, then for the process to exit.
2. The program runs: send `interrupt` and wait up to 2 s for the stop, then send `stop`. A program in a long statement (a long `PAUSE`, a query, an `OS-COMMAND`) does not read the connection, so the stop does not come.
3. When the protocol cannot end it: run the terminate command with the process id of the AVM, and wait up to 3 s for the process that was started to exit. This step never runs when the program is known to have ended (`MSG_EXIT` came): the process id may be another process by then, and the adapter only stops the process that it started. The wrapper writes the process id in its first line (see "Launch"), in the process namespace of the AVM, which is where the command runs. The default command is `docker exec [-u <user>] <container> kill -KILL {pid}` for a launch command that starts with `docker exec`; `terminateCommand` sets another one (for `ssh`, `kubectl exec`, ...).
4. Last, kill the process that was started. A process that a kill does not end is waited for 3 s, not longer.

The end is confirmed when the AVM sent `MSG_EXIT`, or when the process that was started exits after the terminate command, or, when no terminate command is set, when the process that was started is the AVM (its process id is the one the wrapper wrote; with a terminate command the two ids can be in different namespaces, so equal numbers prove nothing). In every other case the adapter cannot say that the AVM ended. The text names the step that failed (the interrupt, the stop command, the terminate command, or an attach that has not started and so has nothing to stop). The adapter sends an `output` event of the category `important` ("the AVM was not stopped (...): its program may run on to its end"), and the response of `terminate` or `disconnect` is a failure with the same text. The editor still gets `terminated`.

`disconnect` with `terminateDebuggee: false` leaves the AVM of a launch to run on. On the real AVM behind `docker exec`, the program ran to its end and wrote its file after the adapter had exited.

### Breakpoints

A breakpoint is `verified` only when the AVM took it. A listing describes one file, so a breakpoint in a file other than the one of the AVM's last stop is `Pending` (`verified: false`, with a message) until the program stops in that file; the adapter then sends a `breakpoint` event with `reason: changed`. Such a breakpoint still works. A breakpoint on a line with no statement moves, and the editor gets the new line. A breakpoint set while the program runs gets its answer later, with a `breakpoint` event.

### Conditions, hit counts and log messages

`setBreakpoints` takes a `condition`, a `hitCondition` and a `logMessage` for each breakpoint. The adapter reads them itself. A breakpoint with a rule is an ordinary breakpoint in the AVM. The AVM stops at every hit. The adapter decides at each stop if the editor sees it, and runs the program on (`cont`) when it does not. The editor sees no `stopped` event for a hit that the rule skips.

**A condition, a hit count or a log message never runs program code.** The AVM runs the getter of a property for `watch`, `show watch` and `GET-CLASS-INFO`, and for `list variables` in the frame of a method ("What a read runs"). The adapter never sends the text of a rule to the AVM, and never sends `watch` for a rule. It parses the text in a small language of its own, and it evaluates the tree from values that it reads with questions that run no code:

| Read | Question | When |
| --- | --- | --- |
| A variable or a parameter | `list parameters` and `list variables`, once for each stop | Only when the newest frame is known to be a procedure or a main block (`stops::is_procedure`: the program is a `.p`, `.w` or `.r` file, and neither the unit nor the source file is a class). The list of such a frame holds no object member. |
| `buffer.field` | `list buffers` and `list temp-tables` to know the name, then `GET-FIELDS <buffer>`, once for each buffer and stop | The same frame rule. A buffer with no current record has no value. |
| `name[n]`, `buffer.field[n]` | `GET-ARRAY <name>`, once for each array and stop | The same frame rule. The index is a number from 1, within the extent. |

A read in the frame of a method, or of a frame that is not known to be a procedure, is not made: the decision gets the reason "the stop is in a method" and no question goes to the AVM, apart from `show stack-ide`. A row that `list variables` gives with the kind property is not read either. A value of another type than `INTEGER`, `INT64`, `DECIMAL`, `CHARACTER` and `LOGICAL` (a date, a handle, an object, a `LONGCHAR`) is not read.

**The language** (`rules::expr`). A condition has literals (a number, a string in `"` or `'` with the escapes `~"`, `~'` and `~~`, `yes`, `no`, `true`, `false`, `?`), references (`name`, `name[n]`, `buffer.field`, `buffer.field[n]`), the comparisons `=`, `<>`, `<`, `>`, `<=`, `>=` (and `EQ`, `NE`, `LT`, `GT`, `LE`, `GE`), `AND`, `OR`, `NOT` and parentheses. Nothing else parses: not a function, a method, a property (`:`), a longer path, an operator of arithmetic, a name as an index. A name can have hyphens, as in ABL. The text is at most 256 characters, with at most 64 tokens, nested at most 8 deep, and a string at most 128 characters. A number has at most 18 digits, and it has no exponent and no group separator: `2.50` and `2.5` are one number.

**The values** (`rules::eval`) follow ABL where the adapter can rely on it, and refuse where it cannot:

- `? = ?` is true. A known value is not equal to `?` (`x = ?` is false and `x <> ?` is true). Two unknown values are equal for every comparison (`? <= ?` and `? >= ?` are true, `? < ?` and `? > ?` are false). Any other comparison of `?` with a known value is unknown. `NOT ?` is unknown. `AND` and `OR` follow three values: `false AND ?` is false and `true OR ?` is true. A condition that is unknown does not stop the program. The opt-in test `the_comparisons_that_the_adapter_evaluates_are_those_of_abl` asks the AVM for each of these results.
- Text compares with `=` and `<>` only, and trailing blanks do not count, for ASCII text. Two texts that are equal byte for byte are equal, and two texts that differ in more than case are not. **Two texts that differ only in case are an error**: ABL compares them with case when the variable or the field is `CASE-SENSITIVE`, and the lists do not say that it is, so a guess could hide a stop. The program stops and the note says why (a condition `cName = "abc"` stops at a value `ABC` and says so, and the same condition at the value `abd` does not stop). The order of text depends on the collation of the code page, and the case of a letter outside ASCII depends on the code page, so such a comparison is an error unless the two texts are equal byte for byte.
- A number and a text, or a logical value and a number, are never compared: it is an error. A condition that is not a logical value is an error.
- An error is "not established", never "false". A condition that cannot be read stops the program, and a note in the Debug Console says why (`The condition "x = 1" was not evaluated: ...; the program stops.`). A logpoint never stops: it writes no message and the note says so.

**The hit condition** is `= n` (or `== n`), `>= n` or `% n`, with n a whole number from 1. A text with no operator is refused (`3` could mean the third hit or every hit from the third), and so is any other operator. A hit counts only when the condition passes. The count of a breakpoint goes on when the editor sets the breakpoints of the file again with the same rule, and starts again at 0 when its rule changes or the breakpoint goes. A hit count reads no value. **A condition that cannot be read stops the program at every hit, whatever the hit count says**: it is not known to pass, so the hit count is not asked, and the hit is counted. A condition that is read and fails counts nothing.

**The log message** has text and `{expression}` parts, with the same language as a condition. `\{`, `\}` and `\\` write a brace and a backslash. An expression that cannot be read gives `<not read>` in the message and a note. A value is written as the person reads it: a string with no quotes, a logical value as `yes` or `no`, `?` for the unknown value. A value is data, not a part of the message, so a string is cut at 1000 characters (`...(cut)` ends it), and a control character in it (a line feed, an escape of a terminal) is written as `\n`, `\r`, `\t` or `\u{001b}`. The message goes to the Debug Console as an `output` event of the category `console`, with a line feed at its end, and with the `source` and the `line` of the breakpoint, so the editor shows it beside the line. A breakpoint with a message never stops the program that runs on its own. The condition and the hit count come first: a message is written only for a hit that passes both. The exceptions are the stops that end a step or a pause (see "Stop time").

**Set time.** The text of a rule is read when the breakpoint is set. A text that does not parse is not sent: the breakpoint is not verified, and its message says what is not read. A condition or a message that reads a value is refused for a file that ends in `.cls` ("A condition or a log message that reads a value is not set in a class file"), because every frame of such a file is a frame of a method. A hit count and a message with no `{value}` are set in a class file.

**Stop time.** A stop is decided when the AVM says that it stopped at a breakpoint (`Stopped at ...`), or when the program ran on its own (`continue`, `configurationDone`) with no status, and no pause was asked for. This holds in r-code too: the stop is at a line of a debug list, the source is found by the name of the r-code, and the breakpoint of that source at that line owns the stop (`Book::confirm_in_rcode`). The breakpoints that may own a stop in other code are those of the table that match the file and the line of the listing (`Book::at_stop`). A table that does not answer the book (another number of rows, or a row whose requested line is not the line of its entry: the editor changed the breakpoints while the program ran and the reply of the `break` is not read yet) pairs nothing, and every breakpoint of the file is taken as not confirmed.

- A stop that a rule skips, after `continue`: the program runs on, and the editor sees nothing.
- A breakpoint that the program meets during a step (a `next` over a call that holds one) has the status `Stopped`, as a run has. The rules decide it the same way: the hit is counted and the message is written. The step ends there, so the editor always sees the stop. It is a `breakpoint` stop when a rule says to stop, and a `step` stop when none does. (The adapter does not run the step on: it cannot tell the end of a step from a breakpoint inside a call, and a step that ends inside the call is the safe answer.)
- A step that ends on a line with a breakpoint (`stepIn` onto a line that has one) has no status: it is a step stop with no rule applied and no hit counted. The breakpoint is not met again by the run that follows from that line.
- A stop with a pause that was asked for is shown with no rule applied and no hit counted: the interrupt may still be pending in the AVM.
- A breakpoint without a rule at the same place shows the stop. A breakpoint whose place the AVM did not confirm (its status is `Unclear`: any breakpoint in an include that a class method expands, a move in an include, an id with more than one line) shows the stop, the rule is not applied, and a note says so.

The adapter chooses to stop in each doubtful case, because a stop that is shown when it was not needed costs a click, and a stop that is skipped when it was needed costs the bug.

**Cost.** A skipped stop costs one `show stack-ide`, the lists that the rule needs (two for a variable, up to four more for a field) and a `cont`. A hit count with no value to read costs a `cont` only. A breakpoint that is reached very often with a condition is slower than one with no condition.

**What the real AVM showed (12.8.9, `debug_openedge.rs`).**

- `list parameters`, `list variables`, `GET-FIELDS` and `GET-ARRAY` give `INTEGER`, `INT64`, `DECIMAL`, `LOGICAL` and `CHARACTER` values in the forms that `vars::condition` reads (`12`, `2.5`, `yes` or `no`, a quoted string), and `?` for the unknown value. A decision in the frame of a procedure left the getter count of an object at 0 (`a_condition_in_a_procedure_frame_runs_no_getter`).
- The result of each comparison in `semantics.p` (44 cases: `?` with `?`, with a number, with text and with a logical value, the three-valued `AND`, `OR` and `NOT`, `2.5` and `2.50`, trailing and leading blanks, `CASE-SENSITIVE`) is the one that `rules::eval` gives, except where the adapter does not decide: two texts that differ only in case. `cTag = "beta"` is true for a plain variable (the value is `Beta`), and `cCase = "beta"` is false for a `CASE-SENSITIVE` one, and the two lists look the same. Two unknown values are equal for every comparison: `? <= ?` and `? >= ?` are true, `? < ?` is false.
- `step` onto a line that has a breakpoint sends no `Stopped` status. A `next` over a call that holds a breakpoint does. So the rules decide the second and not the first.
- A rule in r-code with a debug list decides the stop: a hit count that is not reached and a logpoint do not stop the program.
- A local variable of a procedure is listed before a variable of the main block that has the same name: a condition reads the local (`a_local_variable_hides_the_variable_of_the_program`).
- A logpoint in an include that one unit expands is not verified when it is set. At its first hit the AVM stops, the listing of the stop confirms the breakpoint, and the message is written and the program runs on.
- `GET-ARRAY` of an array of objects (what the Variables view sends when the person opens it) ran no getter of the items: the first list of the next method found the count at 0 (`get_array_of_an_array_of_objects_runs_no_getter`). A condition never sends it for such a type: only the five types that are read are asked.
- With `-numsep 46 -numdec 44`, `list variables` writes a `DECIMAL` with a comma (`1234,5`, `1234567,25`) and an `INTEGER` with no separator (`1234`). The adapter does not read the comma, so a condition or a message on such a decimal says "not read", and it never gives another number.

### Several sessions

Two debug sessions at once (two launches of the editor, or a compound launch) are two processes of `oxabl debug-adapter`. They share nothing but the machine, and nothing that they use is the same:

- **The debug port.** A launch with no `port` asks the system for a free port. A bind that is dropped at once can give the same port to the next bind, so each port is also claimed: a lock on a file of the user's own directory (`<temporary directory>/oxabl-debug-ports-<user id>`, mode 0700, one file for each port). The lock is held until the AVM has ended and goes with the adapter's process, also when it is killed. A second session that is offered a claimed port takes the next one (at most 64 tries). A launch that names a `port` for this machine (`127.0.0.1`, `localhost`, `::1`, or no `host`) claims it too, and is refused when another session holds it. **A program that listens on the port is not a reason to refuse**: a container that publishes its port (`docker run -p 3099:3099`) has a proxy of the host on it for as long as the container runs, and the AVM behind the proxy is the one that the debugger reaches. The adapter writes a warning in the Debug Console (`Another program listens on the debug port ...`) and goes on. When the port is not a published one, the start fails with an error that names the port. A `port` of another host is left to the AVM: its number says nothing here.
- **The wrapper.** A launch with no `wrapperPath` makes a new directory for its wrapper (mode 0700, a name with the process id, a counter and the clock). A `wrapperPath` is one file. The adapter locks the file when it writes it and holds the lock until the session ends. A second launch with the same `wrapperPath` finds the lock, and is refused ("is the wrapper of another debug session that is running"): the first session keeps its file. When the first session has ended, the file is removed and the path is free. An old file with the content of the wrapper and no lock (the adapter of an earlier session was killed) is replaced, as before. A system with no `flock` (Windows) has no lock and the old rule.
- **The output.** The output of each AVM goes to the adapter that started it, and from there to its own debug console.
- **The approval.** In VS Code, the question before a launch is asked for each key (the command, the variables, the directory and the files that it reads). Sessions that start together with the same key wait for one question and share its answer. A session with another key asks its own question, and the answer of one never approves the other. An answer of "Debug" is kept for a key with no unverified file, as for a session that starts alone.

### Reasons and frames

| Stop | Reason |
| --- | --- |
| The first stop, with `stopOnEntry` | `entry`. The AVM says line 0, and the editor gets line 1. |
| A status `Stopped at …` | `breakpoint` |
| After `pause` | `pause` (the AVM sends its status after the listing, and the client drops it, so the adapter knows from the request) |
| After a step | `step` |

A stop in the wrapper (the program left its last line) is not shown: the adapter runs on. The editor gets the file and line of fields 7 and 8 of `STACK-IDE`, so a frame in an include file is shown in the include.

### Include files, r-code and path maps

The AVM gives the file and the line of a stop in its own coordinates ("Coordinates and include files"), so an include needs no map of the expanded unit: the adapter reads fields 7 and 8 of `STACK-IDE`, and a breakpoint in an include goes to the AVM with the path of the include and a line of the include. oxabl's preprocessor and `DEBUG-LIST` are not needed for any of this. A breakpoint in an include is not verified when it is set: the reply to `break` lists the file of the current stop only. It is verified when the program first stops in the include, in any unit that expands it, and the editor gets a `breakpoint` event. A line of the include that the AVM did not place stays unverified ("Breakpoints").

**The path map** is a list of pairs, each a directory on this machine (`localRoot`) and the same directory as the AVM names it (`remoteRoot`), for an AVM in a container, on another machine, or on Windows. The same rules hold in both directions (`pathmap.rs`):

- A root holds a path when it is the path or a whole leading part of it (`/w/erp` holds `/w/erp/a.p`, not `/w/erp2/a.p`). The pair with the longest root that holds the path is used, so a narrow pair beats a wide one, whatever the order.
- A path is cleaned first: `.` goes, `..` cancels the name before it, and a path that leaves its root with `..` is not mapped.
- A Windows path (a drive letter, a UNC name, or backslashes and no `/`) takes `\` and `/` as one separator, and its letters have no case. The result has the separator of the side that it is for, and the part after the root keeps its own case. A path of the other kind is compared exactly. The AVM was seen to match breakpoints without regard to case on Linux, but a Linux AVM names a file with its real case, so a map on a Linux AVM is exact.
- A path that no pair holds is not mapped. With no pair, every path is its own map (a local AVM).
- A relative path of the AVM (`./t1.p`, which a relative PROPATH entry gives in `STACK-IDE`) is resolved in `root`, the directory of the launch as the AVM names it (a launch: `root`, or `cwd` when there is no `root`; an attach: its `root` argument). With no `root` it stays as the AVM wrote it when the map has no pair, and it has no file otherwise (the `source` answer says to set `root`).
- Two pairs with the same `localRoot` and different `remoteRoot`s are refused with the map, because a path of the editor would have two maps. Two pairs with the same `remoteRoot` and different `localRoot`s are a map (the editor may open one directory through a link): a path of the editor goes to that one remote root, and a path of the AVM, and the output, get the `localRoot` of the first of the pairs in the list.
- The map is used for: the path of each breakpoint sent to the AVM (and the `program` of a launch), the file of each frame of the stack, the paths in the output of the AVM. A `source` request with a `path` reads that file of the editor as it is (it is a path of this machine already), and one with a `sourceReference` names the reason that a file of the AVM has no copy. The paths in the output are the ones that are absolute and start a word, such as a compile error (`** <path> Could not understand line 2. (198)`); a path that a chunk of the output cuts is left as it is, and a word of the output is never read as a relative path.

Fail closed: a breakpoint in a file that no `localRoot` holds is not sent, is not verified, and says that the map does not hold it. A map that is not well formed (a root that is not absolute, or leaves its root with `..`, one of `localRoot` and `remoteRoot` alone) fails the request that names it.

**A frame in a file that no root holds** (a library of the installation, or a map that is too narrow) has a `source` with a name and a `sourceReference`, and no path. The `source` request with that reference answers with a failure that says which path the AVM runs it as and that no `remoteRoot` holds it. At most 256 such files are named for one session.

**R-code.** A stop in r-code that was compiled with a debug list has the debug-list file as the file of the unit's own lines and the line of the source. The listing of the stop has the debug-list file as its file and the r-code as the program in its title, and the stack row has the debug list as its unit, its file and its line file, and the r-code as its program; the adapter takes a stop as r-code only when the stack row says all of it (`sources::is_debug_list`), so an include with an extension such as `.inc`, `.def` or `.ih` is an include (in r-code too: the listing of such an include has the r-code as its title, like a debug list, so the listing only says that a stop may be in one, and the stack decides for the confirmation and for the note "where you set no breakpoint"). The adapter looks for the source by the name of the r-code: `<name>.p`, `.w` or `.cls` in each entry of `propath` (a launch or attach argument, in the names of the AVM, through the map), and the answer is kept for the program for the rest of the session (a search costs a `stat` for each entry and extension, and each `stackTrace` asks again). With a source, the frame shows it at the line of the source. When the PROPATH has none, a file with a breakpoint that has the name of the r-code is shown for the frame, as a guess that shows the frame and nothing else. Without any, the frame has a `sourceReference`, and the `source` answer says that the code runs as r-code, which debug-list file the AVM names, and that no source was found. R-code with no debug list names the source file as the AVM saw it at the compile, and takes the normal way through the map. A stop on a breakpoint in r-code lists no breakpoint for the debug-list file, so the adapter asks for the stack and confirms the breakpoints on the line of the newest frame, in the file that the PROPATH gave for the r-code and in no other: a source with the same name in another directory may be another program, and a confirmation says that the AVM stops there. A stack that cannot be read ends the session as any failed question does. Which source belongs to the r-code is a guess by name: two sources with the name `u3` in the PROPATH give the first.

**A breakpoint is matched by file name.** The AVM stops at the breakpoint of `dup/a/util.i` in `dup/b/util.i` too. The adapter shows the stop in the file that really stopped, and when no breakpoint of the table is on that line of that file it writes a note to the debug console ("The program stopped at line N of <path>, where you set no breakpoint. The AVM matches a breakpoint by the name of its file…"). It never skips the stop, because a path that the adapter cannot match (a link in the PROPATH) would then lose a stop that the person wants. The path in a listing is the one that the AVM resolved, so a breakpoint set through a link to a directory stays unconfirmed: the editor opens the file at the path of the AVM.

**A line past the end of a file** on this machine is not sent: the AVM moves such a line of an include to a line of the unit, with no sign. A move to a line past the end of the file is not shown as a placed breakpoint either. Both checks need the file on this machine, so they are off for a file that cannot be read. They are a second guard: the first is that a move in an include is never taken as set ("Breakpoints").

### Variables in the adapter

`scopes` for a frame id selects that frame in the AVM (`Client::select_frame`: `up` or `down` to it), asks the lists of the frame (`list parameters`, `list variables`, `list buffers`, `list temp-tables`, `list datasets`), and selects the newest frame again, so the AVM is as the stop left it (`read::at_frame`). If a move fails half way, the call selects the newest frame again all the same, and when that fails too it ends the session (`Client::abandon`): every later answer would be about another frame than the one that the editor names, and the adapter ends the program as it does for any lost session.

The frame ids are the positions of the frames that `stackTrace` shows, the newest first, with the wrapper left out. `stackTrace` keeps, for each id, the AVM index (the place counted from the newest, which the AVM's moves count) of its row in the whole stack, and `scopes` and `evaluate` take the index from that list. An id that no row has, such as the place of the hidden wrapper, fails with "not a frame of this stop": the AVM would give the variables of the wrapper. A request that comes before any `stackTrace` reads the stack itself.

A stop reads the lists of a frame once: `scopes` and `evaluate` keep them until the program runs again. The AVM runs the getter of each property of the object when it lists the frame of a method ("The variables of a frame of a method"), so a second list would run them again. The values of a stop do not change before the program runs. So only the `scopes` request, which the person's Variables view sends, lists the frame of a method. A frame counts as a procedure only when it is known to be one: its program is a `.p`, `.w` or `.r` file, and neither its compile unit nor its source file is a class file. Every other frame counts as a method, so a doubt never makes a list. The source file of a frame is the include file inside an include, so it cannot decide this alone: a method that stops inside an include has the include as its source file. A hover never lists any frame: it answers from the lists that this stop already read, and otherwise fails with "open the Variables view first". Another context of `evaluate` lists a frame that is not a method, and fails for a method in the same way. The scopes are the ones that have something to show: The table keeps at most 16 frames (`FRAMES_KEPT_MAX`). A full table drops the frame that it read first and that is known not to be a method (`Handles::keep_frame`). **It never drops the frame of a method**, because a second list would run the getters again in the same stop. When the table holds only frames of methods, `scopes` and `evaluate` for a frame that it does not hold fail with "too many frames opened in this stop", and the adapter sends nothing to the AVM for them (`Handles::has_room_for_frame`, asked before the read). This holds for a procedure frame too. A frame that the table holds is still answered. The next stop begins with an empty table.

| Scope | From |
| --- | --- |
| `Parameters` | `list parameters`. A parameter shows its mode with its type (`INPUT CHARACTER`). A table or buffer parameter opens as a buffer, a dataset parameter as a dataset, and a table-handle parameter does not open. |
| `Locals` | `list variables`, the rows before the members of `THIS-OBJECT`: the locals of the unit and, in a procedure or a main block, the variables of the program. |
| `THIS-OBJECT` | The rows of `list variables` after the root class's two links (`Next-Sibling` and `Prev-Sibling`, which are not shown), with its plain name as the expression (a read and `setVariable` both use it; `THIS-OBJECT:<name>` is read in the class of the object, see "Names"). |
| `Buffers` | `list buffers`: the kind of each buffer is its value. |
| `Temp-tables` | `list temp-tables`. |
| `Datasets` | `list datasets`. |

What a value opens to is asked from the AVM when the editor opens it, with the frame that the scope was asked for:

| Value | Children | Question |
| --- | --- | --- |
| A buffer, a temp-table or a table parameter | The fields of the current record, with their types. A field with an extent is an array. A buffer with no record shows `** Unavailable **` and its fields are read-only. | `GET-FIELDS <name>` |
| An array (the value `[n]`, or an extent) | `[1]` to `[n]`, with the type of the items. The scope item says `indexedVariables`. | `GET-ARRAY <expression>` |
| An object | The members of the class that the variable declares, with their access (`presentationHint.visibility`), then `<base>`, which is the next class up (`presentationHint.kind` `baseClass`) and opens to its members and its own `<base>`, down to `Progress.Lang.Object`. A member that holds an object or an array opens in turn, and its expression is the path (`oHolder:Inner:Memo`). A null object does not open. | `GET-CLASS-INFO <expression> [DEPTH n]` |
| A handle that is a local variable or a parameter and holds an id | `TYPE` first, then the attributes of that type from a table that holds only the attributes that gave a value on the AVM (`read::HANDLE_TABLE`, "Handles"), each read-only, and left out when the AVM gave none. A handle that holds `?`, a member of `THIS-OBJECT` and a property do not open: a property of type `HANDLE` runs its getter. A hover gives no tree for a handle. | `display <name>:TYPE`, then `display <name>:<ATTRIBUTE>` for the table of the type (at most 64 in one batch) |
| A dataset | `NUM-BUFFERS` and `NUM-RELATIONS`, which the AVM reads through a watch. The tables of a dataset cannot be listed (see "What is not known"); they are in `Buffers` and `Temp-tables` with no sign of the dataset. | `watch <dataset>:<attribute>` |

**No read names `THIS-OBJECT:`.** The AVM reads `THIS-OBJECT:name` in the class of the object and a plain name in the class of the method, and in a method of a base class `list variables` does not show the members of a derived class ("Names"). So in a method frame every read of a member (the items of an array member with `GET-ARRAY`, the members of an object member with `GET-CLASS-INFO`, the expression of the scope item, the `evaluateName`, `evaluate` of `THIS-OBJECT:<member>`, a hover, a watch) uses the plain name, as `setVariable` does, or is refused with its reason. The member of a scope item whose name another row of the frame has opens as the reason (`Expand::Refused`, "shares its name with another row of this frame"), since no form reads it in the class of the frame. A local or a parameter that has the name of a property opens as usual: the plain name reads it (observed). The adapter has no debugger condition or logpoint that reads a member, and the command log of the fake shows that no command carries `THIS-OBJECT`.

A value shows as the AVM writes it, except that a string is in quotes with `~n` and `~r` for its line breaks, an object is `Class (id 1002)`, and a text over 1000 characters is cut with `…`. Each item has `evaluateName`, the expression that names it to the AVM, so an editor can add it to a watch.

The `variablesReference` of an item is the number of its stop, above the place of its node in a table that holds the node and its frame (13 bits for the place, 17 for the stop, so the reference stays under 2^31). The table is emptied at every resume and every stop, as the protocol says, and a request with a reference from an earlier stop fails with "not valid", also when the new stop has handed out a reference with the same place. The number of the stop wraps after 131,071 stops. The AVM answers nothing while the program runs, so the three requests fail when the program runs. The questions of a request block the adapter's loop for at most the `reply_timeout` of the client for each question (5 s), and only when the AVM does not answer.

Every answer is bounded:

| What | Bound |
| --- | --- |
| References of one stop | 4096. An item over the bound shows with reference 0 and does not open. |
| Variables in one response | 1000 (`start` and `count` page through more). A request with no count that has more gets 1000 and a last entry named `…` that says how many it left out, and so does a request with a count over 1000, which is cut to 1000: it would believe that it has them all. A count within the bound gets no entry. |
| A text of the AVM | 1000 characters, for the name, the value (an object too) and the type of each item. An item whose expression is over 256 characters has no `evaluateName` and does not open. |
| Different watch expressions of `evaluate` in a session | 64 (the AVM cannot remove a watch). Only a field of a buffer and an attribute of a handle or a dataset take one. |
| Watches of dataset attributes in a session | 16 more (a dataset takes two), so the expressions of `evaluate` never leave a dataset closed. |
| Frames kept for a stop | 16. A new frame over the bound drops the frame that was kept the longest, and only that one. |
| An expression for `evaluate` | 256 characters. |
| What the AVM sends | The frame limit of the client (4 MiB). A frame over it is dropped and the question fails. |

`filter: indexed` gives the items of an array, `filter: named` gives the children of everything else, and the other filter gives none. The adapter asks `GET-ARRAY` again for each page, because the stop is the only thing that holds the values still, and a cache would hold the memory of the largest array of the session.

#### `setVariable`

The person's edit of a value in the Variables view is the one request that changes the program, and **it never runs program code**: `assign` runs the setter of a property, and the AVM reads `THIS-OBJECT:name` in the class of the object ("Set a variable", "Names"). Each item has a setting (`item::Setting`) that the lists give it, and a request that names an item whose setting is not `Allowed` fails with its reason, before anything is sent:

| Item | Setting |
| --- | --- |
| A local or a program variable of type INTEGER, INT64, DECIMAL, LOGICAL, CHARACTER, DATE, DATETIME or DATETIME-TZ | `assign VARIABLE <name> = <constant>`. Refused when another row of the frame has the name (a property, a parameter, or a local and a variable of the program). |
| A member of `THIS-OBJECT` that is a variable of the class | `assign <name> = <constant>`: **the plain name and no word**, never `THIS-OBJECT:<name>`. The row must be a variable (kind `V`) and no other row of the frame (local, parameter or member) may have its name; a property is refused. |
| A parameter (not a table, dataset or buffer) | `assign PARAMETER <name> = <constant>`. Refused when another row of the frame has the name (a property or a variable). |
| A field of a temp-table or a buffer of one | `assign FIELD <buffer>.<field> = <constant>`. The frame must list the buffer as a temp-table (`FrameData::is_temp_table`): a database buffer runs write triggers. A read-only field (no record) is refused. |
| An item of an array that is one of the above | `assign VARIABLE <array>[<n>] = <constant>` (the word of the array) |
| A property, any member that the view showed through an object (`oHolder:Tag`), a handle attribute, a buffer, a temp-table, a dataset, an object, a handle, LONGCHAR, RAW, MEMPTR, ROWID, RECID, an array as a whole, an array property and its items | Refused |

The value is the text that the person typed, and `setvar::constant` turns it into the constant, or refuses it and sends nothing: `?` for the unknown value, an integer that fits in an INT64 (the AVM refuses what does not fit in an INTEGER with 15747), a decimal with one point, `yes`/`no`/`true`/`false`, a date of three numbers with slashes (`TODAY` is refused), a DATETIME of digits and `/:.+- TZ`, and a string either bare or in quotes. **One rule for a string: the characters between the quotes are the characters of the value, as they stand**, which is what the view shows (it writes a line break as `~n` or `~r` and escapes nothing else), so a value that the view showed and the person sets again keeps its characters (`a~~b` stays two tildes). The adapter writes the constant for the AVM: `~"` for a quote, `~~` for a tilde and `~{` for a brace. A text with `~n` or `~r` is refused, because the view shows a line break so and the AVM turns `~n` into the letter `n`, and so is any control character. A value over 4096 bytes is refused.

The request runs in the frame of the node (`read::at_frame`), after a check of the watches of the session (`Watches::check`: a frame that a watched name makes unsafe is refused, as for every read through the AVM, although `assign` and `display` read no watch): `assign`, then `display <target>` to read the value back, then the newest frame again. The answer is the value that the AVM gave, in the form that the view shows, with `readBack: true`. When `display` gave none, the answer is the constant with `readBack: false`, and an `output` event says that the value was not read back. The adapter then writes the value into every copy that this stop kept for the target in that frame: the node that the view holds, the lists of the frame (a hover and `evaluate` answer from them) and the data member of that path. A lazy node (an array, a buffer) is asked from the AVM again when the editor opens it.

The same storage can be listed in another frame: a variable of a program is listed in each of its procedures, and a member of an object in each of its methods. The adapter does not guess which: for each other frame that this stop kept and whose lists have a variable or parameter of the same name (or a temp-table, for a field), with no property of that name, it asks the AVM for the value of the target in that frame (`display`, in `at_frame`), and writes the answer into the copies of that frame. A frame that gave no value, or that a watch closes, or that lists another row of the same name (`display` could answer for that row), is not read again. A frame that is not a method loses its lists (`Handles::forget_frame`) and the next question reads them again. **A method frame, and a frame that this stop did not read the stack for, never loses its lists**: the lists of a method run the getters of its object and a stop reads them once, so the frame keeps them. **Every row and item of the target's base name in that frame** (a local, a parameter and a member of that name, and the items of an array of that name) shows `(set in another frame; not read again)`, whatever its setting, because the frame may list the name twice and the AVM's answer for a name is for one row only (`Handles::mark_unread`). A field is not marked by name: it has no row of its own. When the editor sent `supportsInvalidatedEvent`, the response is followed by an `invalidated` event with the area `variables`, so the editor asks for the scopes and the variables again. The AVM's text is the failure when it refuses the value (`too large to fit in INTEGER`). A request fails while the program runs, and for an item that this stop did not show.

#### `evaluate`

**A hover, a watch or an evaluate must never run program code.** The AVM runs the getter of a property at each read, and the static code of a class that a path names ("What a read runs"), and it reads every watch again, in the frame that is selected, at every later `show watch`. So the adapter decides in two steps.

The form (`expr::validate`): the contexts `watch`, `hover`, `repl`, `clipboard` and `variables` all read in the same way, in the frame of `frameId` (the newest when there is none), and an expression passes only when it is a reference: names, `[index]` with a number (a name in the brackets has no value on the AVM), `.` and `:` paths, at most 256 characters, with no blank, quote, parenthesis, operator, `;`, `,` or line break. Everything else (`iCount = 5`, `iCount + 1`, a method call, `RUN`, a function, a string) is refused with a message and is never sent to the AVM.

What the reference names (`read::plan`, from the lists of the frame that the stop read). A watch stays for the session, so it is sent only for a form that cannot be a property in any frame. Everything else is answered from the lists and from the view, or refused:

| Reference | What the adapter does |
| --- | --- |
| A name that `list parameters` or `list variables` shows | Answers from the list, with no question: the value of the list, which is the value of this stop. A property of `THIS-OBJECT` is answered from the list too: the list ran its getter already. |
| A name of a buffer, a temp-table or a dataset of the frame | Answers with its kind, which opens as in the scopes. |
| Any other name (a keyword, a procedure, a class, a name that the frame does not have) | Refuses: "is not a variable, parameter, buffer, temp-table or dataset of this frame". It has no value on the AVM, and it used to take a watch that cannot be removed. |
| `name[n]` | Reads the item with `GET-ARRAY name` (a question that is asked once and not kept) when `name` is an array that is a variable or a parameter, or a member that the view showed as a variable, and `n` is within its extent. Refuses an array property: its getter would run. |
| `buffer.field`, `buffer.field[n]` | Sends a watch when `buffer` is a buffer, a temp-table or a table parameter of the frame. A field is never a property. |
| `handle:ATTRIBUTE` | Sends a watch when the root is a local variable or a parameter of type `HANDLE` and the member is on a list of attributes (`HANDLE_ATTRIBUTES`: the ones that the experiments read). A method, or an attribute that is not on the list, is refused: "not an attribute that the adapter reads". A handle that is a member of `THIS-OBJECT` (a property, or a variable of the class) is refused, because the AVM runs the getter of a property to read the handle. |
| `dataset:ATTRIBUTE` | Sends a watch for `ERROR`, `NAME`, `NUM-BUFFERS`, `NUM-RELATIONS` and `NUM-TOP-BUFFERS` of a dataset of the frame. |
| `object:member:member…` | Answers with the item that the Variables view showed, when the root is an object that is a variable or a parameter (not a property) and **every member of the path is one that the view showed as a variable of its class** in this stop and frame. The value is the one that the view showed. Otherwise refuses: "is not known to be a variable of its class: expand its object in the Variables view first". The AVM does not say which member is a property unless it lists the class, and it runs the getters of the class to list it, so only the person's opening of the object does. A property, a method and a name that the class does not have are never read. The members of `THIS-OBJECT` that are variables are known from the list of the frame, and `THIS-OBJECT:<member>` is answered by the item of the member under its plain name: what that item opens to, and an item of it (`THIS-OBJECT:aVar[3]`, which is read with `GET-ARRAY aVar`), is asked with the plain name, because `THIS-OBJECT:<name>` is read in the class of the object ("Names"). A member whose name another row of the frame has (a local, a parameter or another member) is refused with that reason: the plain name would read that row, and no other form is read in the class of the frame. No path of members is sent as a watch: the name of a variable here can be a property in another frame. |
| A path that starts with a qualified name (`Pkg.Stat:Prop`, `a.b.c`) | Refuses: it can load a class and run its static code. |

The watches of a session also say which root names they hold (`handle` of `handle:NAME`, `dataset` of `dataset:NAME`). Before a read that may send a watch or read the watches (`evaluate` and the opening of a dataset), `Watches::bind` compares those names with the lists of the frame that the read is about. The read goes on only when every root name is, in that frame, a local variable of type `HANDLE`, a parameter of type `HANDLE` or a dataset. Otherwise the read is refused with a message that names the root, because the AVM would read every watch in that frame, and a name that the frame shows as a property runs its getter (experiment 9), and a name that the frame does not list can be a class that the AVM loads (its static constructor and static getters run). Watches cannot be removed, so the frame stays closed to those reads. A frame that was not checked is refused too. This blocks only the reads that need a watch (handle attributes, buffer fields, dataset attributes): answers from the lists, `GET-ARRAY` items and the members that the view showed still work.

A value of `UNKNOWN` with `** Unavailable **` is a failure with the message that the reference has no value in this frame. A value that names an object opens as an object when the context is not `hover`, and a value `[n]` opens as an array. A hover gives a `variablesReference` only to what cannot be a property: the items of an array variable, a buffer and a dataset. An object, and every item of kind property (an array property too), gets none, with its class or its extent in the value: the editor shows the children of a hover as a tree at once, with no click, which is `GET-CLASS-INFO` for an object and `GET-ARRAY` for an array property (experiment 10), and each runs the getter of a property. `watch`, `repl` and the Variables view show an object collapsed, and the person opens it. A reference that is sent is handed to `watch` once for the session, and `show watch` gives its value. After 64 different expressions that are sent, a new one fails with the reason, and the expressions already watched still work. The names that are answered from the lists and from the view, the items of arrays and the names that are refused take no watch.

The Variables view reads an object with `GET-CLASS-INFO` when the person opens it. That is the one place where the adapter asks the AVM for the properties of an object, and the getters run: the AVM does it for its own debugger, and the person asked for the values. The VS Code extension registers an `EvaluatableExpressionProvider` for ABL (`clients/vscode/src/evaluatableModel.ts`), because the default text of a hover splits a hyphenated name (`my-var` gives `my`) and stops at a `(`: it keeps the hyphens, evaluates a path up to the part under the cursor, and evaluates nothing for a call, a literal or a comment.

### Observed on OpenEdge 12.8.9

The opt-in suite `crates/oxabl/tests/debug_openedge.rs` runs the scenarios on a real AVM (the container of the environment, `docker exec`). The facts below come from it, and the fake AVM (`oxabl_fake_avm`) has the same rules:

- The first stop is at line 0 of the target. `next` and `step` from there go to the first executable line, with no statement run.
- `step` at `RUN sub1` stops at the first statement of `sub1`, with the caller below it. `next` at that line stops on the next line of the caller, and a breakpoint inside `sub1` still stops it. `step-out` stops at the line after the call.
- `RUN pers.p PERSISTENT SET h` does not stop in `pers.p`, and `RUN proc IN h` stops in the procedure, in the frame `proc` of `pers.p`, with the caller below it.
- `NEW Child("x")` steps into the constructor (frame `Child` of `Child.cls`), `SUPER(...)` into the constructor of the base class (a third frame), and a method call into the method of the class that declares it (`Base:Twice` for a call on a `Child`).
- A trigger (`ON CHOOSE OF h PERSISTENT RUN onChoose IN THIS-PROCEDURE`, then `APPLY "CHOOSE" TO h`) runs as the procedure `onChoose` under the line of the `APPLY`.
- `next` on the last statement of the target ends the program: `MSG_EXIT`, with no stop in the wrapper.
- A class that the wrapper starts with `DYNAMIC-NEW` stops in its constructor (`App:App`).
- A target that does not compile prints its errors on the standard output of the process, and the first stop is in the wrapper.
- `interrupt` stops a program that is in `PAUSE 0.1` inside a `DO` loop, on the line of the `END` of the loop.
- The AVM listens on all addresses of its host: the container is reached by its address on the network of the host.
- Killing the client of `docker exec` does not stop the AVM in the container. When the debug connection closes, the AVM runs the program to its end and exits. The `stop` command ends it ("Ending the program"); the container's `kill -KILL` on the process id that the wrapper wrote ends an AVM that is in a long statement.
- The wrapper can read the process id of the AVM from `/proc/self/stat` (`SEARCH` finds it, `INPUT FROM` and `IMPORT UNFORMATTED` read it) and write it with `MESSAGE` on the standard output: the first field is the id in the namespace of the container, and `kill` there ends the process.
- A launch that is given an AVM argument that it refuses (`-h` with no number) exits at once with error 11996 on its standard output, and the launch fails with the exit code and that output.
- The output of the program (`MESSAGE` in batch mode) is on the standard output of the process, with `Use port <n> for the Debugger to connect to. (11725)` first.

### Using the adapter

The Variables view, and a stop in a method, read the properties of an object, and the AVM runs the `GET` block of each one. An object that is open in the Watch or Variables view stays open, and is read again at each stop.

Any DAP client can start `oxabl debug-adapter` as a subprocess that speaks DAP on its standard input and output.

#### VS Code

Install the extension and the `oxabl` binary. Enable debugging for the AVM (`proDebugEnable -enable-all`, once). Set a breakpoint in a `.p` or `.w` file and run **oxabl: Debug Program**, or press F5. The extension reads the command from `oxabl.toml` (`oxabl run --print-command --json --mode batch`: the `[build.workers]` command with its `.pf`, the `env`, the root and the PROPATH), puts `{wrapper}` where the program was, asks before the first launch of the command, and starts `oxabl debug-adapter`. A `launch.json` with `"type": "oxabl"` sets more (`program` or `class`, `command`, `cwd`, `root`, `propath`, `env`, `pasoe`, `stopOnEntry`, `terminateCommand`, `host`, `port`, `encoding`, `wrapperPath`, `startTimeoutSeconds`) or attaches (`host`, `port`). A debug session needs a trusted workspace. The settings are in the extension's README and in `docs/design/vscode-extension.md`, "Debug".

#### Neovim

For Neovim with `nvim-dap`, give the adapter the same `launch` arguments (the command is a list; a client that has no `oxabl.toml` reader writes it by hand):

```lua
local dap = require("dap")
dap.adapters.oxabl = { type = "executable", command = "oxabl", args = { "debug-adapter" } }
dap.configurations.abl = {
  {
    type = "oxabl",
    request = "launch",
    name = "Run the current program",
    command = { "_progres", "-b", "-q", "-pf", "connect.pf", "-p", "{wrapper}" },
    program = "${file}",
    cwd = "${workspaceFolder}",
    propath = { "${workspaceFolder}" },
  },
  {
    type = "oxabl",
    request = "attach",
    name = "Attach to an AVM with -debugReady",
    host = "127.0.0.1",
    port = function() return tonumber(vim.fn.input("Debug port: ")) end,
  },
}
```

### Tests

`crates/oxabl/tests/debug_adapter_cli.rs` runs the real `oxabl debug-adapter` over its standard input and output with a test client (`common/dap.rs`) and no editor. The AVM is `oxabl_fake_avm`, started as the `launch` command, or started by the test for an `attach`. The fake (`crates/oxabl_fake_avm/src/debug/`) shares no code with the crate: it runs a small model of ABL (the programs of `crates/oxabl/tests/fixtures/debug`) with `RUN` of internal, external and persistent procedures, `NEW`, `SUPER`, method calls, triggers, `MESSAGE` and `PAUSE`, and it is as strict about the start-up as the AVM is (no stop before the key and two commands, breakpoints cleared at the first stop, error 11823 for an early `cont`, an entry with no trailing blank sets nothing). The tests cover a stop at a breakpoint and the run to the end, stepping over and into `RUN`, persistent procedures, constructors and methods, triggers, a breakpoint that moves, a breakpoint in a file that is not current, a breakpoint set while the program runs, `pause`, `stopOnEntry`, `terminate`, a launch that fails, `attach`, malformed messages, a broken header, and the end of the editor's input. The tests of the end of an AVM run it behind a shell that a kill does not reach, as `docker exec` is, and read the process of the fake from a file: a stop at a breakpoint must end it with no further statement (no output of the next line), a program in a long statement (`FAKE-BLOCK`, a statement that does not read the connection) is ended with the terminate command, an end that cannot be shown is reported, `terminate` during the start fails the launch and sends `terminated`, `disconnect` with `terminateDebuggee: false` leaves the process, a process that exits before it listens fails the launch within seconds, and the output is decoded in the encoding of the launch. The fake runs the program to its end when its client is gone, as the AVM does, and ends at `stop`.

`crates/oxabl/tests/debug_paths_cli.rs` does the same for include files, path maps and r-code, with the programs `inc_a.p`, `inc_b.p` and `twice.i` (an include that two units expand, one of them twice), `inc_args.p` with `named.i` and `pos.i`, `inc_nest.p` with `outer.i`, `inner.i` and `sub/deep.i`, `inc_dup.p` with `dup/a/util.i` and `dup/b/util.i`, `long_a.p` with `long.i` (20 lines, a comment on each even line), `stem.p` with `stem.inc` and `sub/stem.p` (an include with an extension that is no source extension, and another program with the name of the first), `rc_prog.p` (r-code with a debug list) and `rc_nodbg.p` (r-code with none). The fake AVM expands includes (`{name}`, `{name 5}`, `{name &key=value}`, alone on a line, nested to depth 8) between two blank lines, as the listing of the AVM has them, so the expanded line of a statement is not its source line, and the stop and the stack name the file and the line in it. It matches a breakpoint by the name of the file with no regard to case, lists the breakpoint of an include once for each expansion, moves a comment line of an include to the next statement of the include, and gives a line after the last statement of an include as the AVM does (one entry for each expansion, in the coordinates of the unit, with the stop at the next statement of the unit). It drops a line of a main file with no statement. It gives the listing of a class (and of an include in a class) the type name as its title, as the real AVM does, and lists a line after the last statement of an include past the end of the include (the length of the include plus 2 for the first expansion, 2 more for each later one: the later real values have no known rule). `FAKE-RCODE <debug list> <r-code>` in a program makes it run as r-code; `FAKE-RCODE - <r-code>` runs it as r-code with no debug list (the source is the file of every line, and no breakpoint is set on a line of the unit). `OXABL_FAKE_AVM_PRESENT=<real>=<shown>` (several pairs joined by `|`) makes the fake name every file under `<real>` as the same file under `<shown>` and read the paths it is given in that form, so a container path (`/u/ws/erp`) and a Windows path (`C:\Work\ERP`, with backslashes, read with no case) test the path map with no second machine. The cases of the includes and of r-code are in `common/include_cases.rs` and run against the real AVM in `debug_openedge.rs` with the same assertions. The real run found that the output rewrite read each word as a relative path when the launch had a `root`. The review of D4 and its experiments (above) added the cases for a comment line in the middle of a long include, an unplaced line after the last statement (the program stops in the unit), an include with the extension `.inc` (a stop in it confirms no other file), r-code with no debug list, and an include on a PROPATH entry outside `cwd` with a `root` that ends in `/`. A launch with `cwd` and `root` apart and no map is a test of its own, and the real suite runs with `OXABL_OPENEDGE_WORKSPACE` and `OXABL_OPENEDGE_WORKER_ROOT` as two different paths too. D4 fix 2 added the cases for a comment after the last statement of an include (`trail.i`), a moved breakpoint in a class, in a class of a package and in a `.w` file, a breakpoint in an include that a class method expands (`CI10.cls`, `ci10.i`), and a stop in an include with an odd extension inside r-code (`rc_dupinc.p`, CLI only: the real run needs a compile with a debug list). The real suite runs all of them but the last one with the same assertions. The client's pairing rules have the cases in `crates/oxabl_debug/tests/integration/breakpoints.rs` (the listings of the experiments).

`crates/oxabl/tests/debug_variables_cli.rs` does the same for the variables, with `values.p`, `Holder.cls` and `HolderBase.cls` (a value of each kind: scalars, an array of 3 and one of 1500, an object with a base class and a nested object, a temp-table with a current record and an explicit buffer with none, a dataset, a procedure with parameters, a method with `THIS-OBJECT`, and a table parameter), and `getter.p` with `Counted.cls`: an object whose property has a `GET` block that counts its runs in a variable, a handle to a persistent procedure, and a method. The count is how the tests show that a hover or a watch runs no code: the view reads the object once, and the count must move by that one run and by nothing else, whatever is hovered or watched in between (the hover of the object itself has no reference, so it cannot be opened; a property, a method and a name that the class does not have are refused; a variable of the class is answered as often as asked, from what the view showed). `share.p` with `ShareB.cls` has a dataset that is watched in the main block and a property of the same name, with a counting getter, in `ShareB:Probe`: a read in the method that needs a watch must be refused and leave the count where the list of the frame left it. Another case reads the count in `Counted:Peek` with no `scopes` request first, to show that no evaluate lists the frame of a method. `Counted.cls` also has an array property `Slots` with an indexed getter that counts in `SlotRuns`: a hover over it must give no reference, and the count after the next list must be 0 (a hover that opened it moved it to 3 on the real AVM). `incl.p` with `Inc.cls` and `incbody.i` stops in a method at a line that an include holds, with no `scopes` request, and sends a `watch` evaluate: it must list nothing (the breakpoint is on line 1 of the include). The same case runs on the real AVM, where a version of the adapter that sent the property as a watch moved the count from 1 to 14. The cases are in `common/variable_cases.rs` and run against the real AVM in `debug_openedge.rs` with the same assertions, so the fake cannot state a fact that the AVM does not give. The fake (`crates/oxabl_fake_avm/src/debug/`) has a small data model for it: `declare.rs` reads the `DEFINE` lines, `data.rs` keeps the values and finds a name as the AVM does (locals, then the members of `THIS-OBJECT`, then the program), `inspect.rs` writes the answers, and `val.rs` writes the values and wraps every row at 400 bytes. With `OXABL_FAKE_AVM_COMMAND_LOG` set to a file, the fake appends each command that it gets, so a test shows that a refused expression was never sent. The fake counts the runs of a getter that has the form `GET(): n = n + 1.` at the reads that run it on the AVM (`watch` and `show watch`, `GET-CLASS-INFO` and `list variables` in a method), and a program with the comment `FAKE-REFUSE-MOVE:<n>` makes it refuse the n-th `up` or `down` (the answer of a move past the end), and `FAKE-REFUSE-MOVES-FROM:<n>` the n-th and every one after it. The tests show that a frame whose move failed half way is selected back and every frame still reads its own variables, and that a session whose way back is refused too ends. The cases that no run of the fake can reach (an error frame that comes while the reply to a `break` is due, and a move that fails at each step) run over a scripted link in `crates/oxabl_dap/src/vars/scripted.rs`. `crates/oxabl_dap/tests/robustness.rs` damages replies and expressions with a seeded generator, and the fuzz target `reply` shows every frame that parses as the variables view does.

`crates/oxabl/tests/debug_rules_cli.rs` does the same for the conditions, hit counts and log messages, with `cond.p`: the procedure `visit` runs five times (the numbers 1 to 5 and the tags `a`, `B`, `c`, `b`, `e`, with a temp-table record and an array item for each) and has three breakpoint lines. The cases (`common/rule_cases.rs`) are a condition that holds at one visit, a condition on a parameter, on a field of the current record, on an array item and on a decimal, with `AND`, `OR` and `NOT` (and a string that differs from its literal only in case), the three forms of a hit count, a hit count that counts only the hits that pass the condition, the unknown value, a logpoint (the text, the file and the line of its `output` event, with a condition and a hit count), a condition that cannot be read (it stops and says why), texts that are not read (not set, never sent), a step onto a breakpoint with a rule (shown, and no hit counted), the count that goes on when the breakpoints of a file are set again and starts again when the rule changes, a step that ends on a breakpoint (a step stop, no rule, no hit), a logpoint that a `next` meets inside a call (written, and the step ends there as a `step`), a rule in r-code (a hit count and a logpoint), a local variable that hides a variable of the program, a logpoint in an include that one unit expands, and the three cases of the safety rule. The safety rule is tested with the counting getter of `getter.p` and `incl.p`: a condition on the main block lists a procedure frame and the next list of a method finds the count at 0, a rule on the breakpoint in the include of a method (which the AVM lists as `Unclear`) is not applied and the person's own first list finds the count at 0, and a condition that reads a value is not set in a class file. With the command log of the fake (`OXABL_FAKE_AVM_COMMAND_LOG`), a test shows that the questions of a decision are `list`, `GET-FIELDS` and `GET-ARRAY` only, never a `watch` or a `GET-CLASS-INFO`, and that a hit count asks nothing. Unit tests are in `rules` (the parser with the forms that it refuses and its bounds, the values with the unknown value, the hit counts) and in `vars::condition` (a scripted link: a procedure frame is listed once, the frame of a class is never listed, a property is never read). The cases also run against a real AVM in `debug_openedge.rs` with the same assertions, and one case that only a real AVM can show asks ABL for the result of each comparison that the evaluation assumes: `semantics.p` has one line `lCnn = (expression).` for each case, the test logs the same expressions with the adapter (one logpoint for each group of eight) and compares each answer with the variable that ABL assigned, and an expression that must fail closed is in `FAIL_CLOSED` (`debug_rules_cli` checks that the adapter parses every one of them). Other cases that only a real AVM can show are the `GET-ARRAY` of an array of objects and a session with `-numdec 44`.

`crates/oxabl/tests/debug_sessions_cli.rs` runs several adapters at once with one `TMPDIR`, so the test sees every wrapper directory and every claim on a port: two sessions (two programs) have their own ports, wrappers and output, and one that ends leaves the other with its AVM and its claim; six sessions that start together have six ports; a second launch with the `wrapperPath` or the `port` of a running session is refused and the first session is not harmed; nothing is left in the directory when the sessions end. `ports.rs` and `debuggee.rs` have the unit tests of the claim (a system that offers the same port again, a lock that is gone with its owner, a directory that others can use) and of the lock on a wrapper. The extension's `debug.test.ts` has the tests of the approval for sessions that start together.

`crates/oxabl/tests/debug_pasoe_cli.rs` tests the agent of a PASOE instance through `oxabl debug-adapter`, with a synthetic `openedge.properties` (two applications, a session manager that another name picks, a parent that a child section replaces, a key that a child leaves to its parent, a `-pf` file that names another `-pf` file, odd lines): the PROPATH, the startup parameters, the connections and the files of `--read-pasoe`; a launch behind a shell that records the arguments and the PROPATH of the AVM (the entries of the launch before the agent's, the startup words before `-debugReady`, a program found only on the agent's PROPATH, the instance directory unchanged afterwards); the cases that must stop the read (an unknown variable, a key or a section in another case, a line that is not a key, a continued value, a repeated key or section, a word that the debugger sets, an open quote, an empty entry, an unknown application, a `sessionMgr` that names nothing, a default session manager that leaves out the application's sections, an `@{` reference, a header that is not closed, a `PROPATH` or `agentStartupParam` in `[AppServer]`, a `#` in quotes in a `-pf` file, a launch variable with a comma or white space that the split would read differently); a file with a byte order mark and `-pf` comments, and a `-pf` path under the AVM's instance that is read here while another path is not; the exact words between the command and `-debugReady` of a launch (a quoted word stays one word); and a launch that must start no AVM (an application that cannot be read, a file that changed after the approval hash, `ssh` with a startup word that a shell would read). `oxabl_dap` unit tests cover the same rules and the `ssh` refusal with a control that passes. The real-AVM test `a_launch_with_the_agent_of_a_pasoe_instance_runs_with_its_propath_and_connections` of `debug_openedge.rs` reads a real instance's file and compares the PROPATH and the number of connected databases that the AVM reports with what the reader read.

The framing and the parsing of requests are also a fuzz target (`fuzz/fuzz_targets/dap.rs`): the messages of a stream never depend on where it is cut, and no input panics. `crates/oxabl_dap/tests/robustness.rs` damages requests with a seeded generator in `cargo test`, and a unit test of `framing` reads streams in every piece size. The target never runs the adapter, because a `launch` in its input would start a process.

The VS Code extension runs the same adapter and the same fake in its end-to-end scenarios `debug` and `debug-untrusted` (`clients/vscode/test/e2e/scenarios/debug.mjs`). The fake finds a program that is a name, and not a file, on the PROPATH, as the AVM does (`a_program_given_by_name_is_found_on_the_propath`).

`setvals.p` with `Setter.cls` is the program of the tests of `setVariable` and of the handles: scalars of each type, an array, a temp-table with a current record, a procedure with an `INPUT-OUTPUT` parameter, an object with a property whose `SET` block counts its runs in `Sets`, and a query and a buffer handle. The cases are in `common/variable_cases.rs` (`set_scalars`, `set_fields_and_items`, `set_parameters_and_caller_frames`, `a_property_of_an_object_is_never_set`, `a_property_of_this_object_is_never_set`, `a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name`, `a_local_that_has_the_name_of_a_property_is_not_set`, `handles_open_as_their_attributes`) and run against the real AVM with the same assertions. `Sets` is how they show that no setter ran. `sethide.p` with `SetBase.cls` and `SetDerived.cls` is the case of `THIS-OBJECT:Tag`: a private variable of the base class and a property of the derived class have the name `Tag`, and a set that went through `THIS-OBJECT:Tag` would count in `Sets` of the derived object (the fake reads a plain name in the class of the frame and a path in the class of the object, as the AVM does, and lists in a method only the members of its class and its bases). `set_parameters_and_caller_frames` sets a variable of the program in the caller and reads it back in the frame of the procedure before the program runs, and the share case shows that a set is refused where a watch closes the frame. `Setter:Shadow` has a local with the name of a property. `readhide.p` with `ReadBase.cls`, `ReadDerived.cls` and `ReadInner.cls` is the case of the reads (`a_member_is_read_by_its_plain_name_in_the_class_of_the_frame`): the array and the object member of the base class open with the base class's values and `Gets`, which the getters of the derived class count in, is 0 at the next stop; the fake counts a getter's run in a variable of the class of the property or of a base class, reads a plain name in the class of the frame and `THIS-OBJECT:name` in the class of the object, and the command log shows that no command names `THIS-OBJECT`. `readlocal.p` with `ReadShadow.cls` has a local array with the name of an array property (`a_member_that_a_local_shares_its_name_with_is_not_read`). `silent.p` (fake only) has the marker `FAKE-SILENT-DISPLAY:iSilent`, which makes the fake give no answer to `display iSilent`, as the AVM does for a name that it fails to read with no error: the test shows `readBack: false`, the typed value and the `output` event. In the fake test, the command log shows what was sent: the `assign` lines that exist, and that none names a property, an object, a handle, a LONGCHAR or a refused value. The fake has `assign` and `display` (`assign.rs`: the words, the silent success and the errors of "Set a variable") and a small model of a query and a buffer handle (`handle.rs`: `CREATE QUERY`, `h = BUFFER t:HANDLE`, `:SET-BUFFERS`, `:QUERY-PREPARE`, `:QUERY-OPEN`), and it counts the runs of a setter of the form `SET(INPUT v AS INTEGER): n = n + 1.` when `assign` takes a property. The client's tests of `assign`, `display` and their frames are in `crates/oxabl_debug/tests/integration/assign.rs`, and the tests of the settings and of the handle table are unit tests of `crates/oxabl_dap/src/vars` (`item.rs`, `read.rs`, `set.rs`, `setvar.rs`).

`shadow.p` and `shareparam.p` hold the cases of a name that two rows of a frame share (`a_name_that_two_rows_of_a_frame_share_is_not_set`, `a_parameter_that_has_the_name_of_a_variable_is_not_set`; they run against a real AVM too). `unread.p` with `Counted.cls` is the case of a method frame that a set in another frame must not list again (`a_set_in_another_frame_never_lists_a_method_frame_again`, fake only: its `FAKE-SILENT-DISPLAY:` marker makes `display` give no answer, and the counting getter shows each listing). The fake follows the AVM's word `VARIABLE` of `assign`, which skips a parameter.

`crates/oxabl/tests/debug_openedge.rs` is the opt-in suite for a real AVM (`#[ignore]`; the variables are in its header and in `docs/overview.md`).

## What is not known

- What `GENLISTING` does in IDE mode, where field 3 of `MSG_LISTING` comes from, and what `*LOCAL*` and the `W` of `MSG_ARRAY` mean.
- A way to stop on an error, `STOP` or a thrown error: no `break` form tried by D6b did ("Stop on an error, `STOP` or `CATCH`"). The startup parameters that change what the AVM does at an error were not tried.
- The rule that moves a line that is not executable.
- How to remove one watch.
- How to run a method or a function in an evaluation (the adapter never asks the AVM for one), how to set a property without running its setter, and how to set a variable of a record that is not a temp-table (the write triggers).
- Whether `display` takes a field with an extent, and a member of an object that is an array.
- Whether a handle attribute other than the ones in "What a read runs" and "Handles" runs code. The adapter reads only the ones that the experiments read, and refuses any other member of a handle; the attributes of a type that is not in the table are not shown (only `NAME`).
- Whether `TODAY` and `NOW` are the only words that `assign` evaluates. The adapter writes literal constants only.
- The attributes of a handle that is the proxy of a persistent procedure on an AppServer: no AppServer was tried. The adapter reads `INTERNAL-ENTRIES` only when `PROXY` and `REMOTE` read `no`, and the other attributes of a procedure handle (`NAME`, `FILE-NAME`, `PERSISTENT`, `PRIVATE-DATA`, `UNIQUE-ID`) are read for every procedure handle.
- Whether `display THIS-OBJECT:<name>` in a static method can reach a static property (a static variable did not).
- Whether `list variables` and `GET-CLASS-INFO` can be asked without the getters of the properties. They run them, and the adapter keeps the lists of a frame for the stop to read them once. A person who opens an object, or stops in a method of a class with a property whose getter has a side effect, runs it.
- How the AVM writes a `"` or a `~` that is in the text of a value that it sends (`~~`, `~"`). The client leaves them as they are; the adapter writes them as the view shows them and escapes them for `assign` ("Set a variable").
- The order of the reply to a `break` and of the frames of a stop, when the program stops at the new breakpoint, and what the AVM does with other commands while the program runs (only `show stack-ide`, `list variables`, `cont`, `break` and `interrupt` were tried).
- Whether a `watch` can get an error frame, and whether a `break` that sets nothing always gets a listing. The client handles an error frame for both, but no run showed one.
- Whether the ids of one `break` follow the order of its entries when the AVM drops an entry (see Breakpoints).
- Whether the AVM keeps two entries or merges them when two requests end on the same line. If it merges them, one request is shown `Refused` although it is set.
- Which source belongs to a piece of r-code. The adapter guesses by the name. Nothing in the stack or the debug-list file names the source.
- How many entries the listing of an include holds, and why the counts changed with the units that were loaded. The adapter drops the repeats and never takes an id with more than one line.
- What the AVM does with a request that it drops (experiment 1: four requests, three ids), and why a comment on line 4 of `long.i` got no entry while the one on line 2 moved to line 3. The adapter shows every request that is not paired one for one as unclear.
- What the lines of an entry past the end of an include are for the second and later expansions in one unit (the first is the length of the include plus 2; 8, 12 and 16 for a 6-line include and 5, 7 and 9 for a 3-line include were seen, in an order that was not stable, with no rule). The adapter does not read them: any entry of an unplaced line is past the end of the include (experiment 7).
- Why an include that a class method expands is listed in lines that are not its own, and why the program stops at line 1 of it for a request on line 2 (experiment 8). A listing of such an include is never trusted.
- Which title the listing of a class has when the type name is spelled in another case than its file, or when the class is a nested one or an interface. Only `Mv`, `pk.PkMv`, `Child` and `Base` were seen. Any other title is not trusted ("Breakpoints", rule 5).
- The rule by which the AVM matches a breakpoint to a file by name (`xx/sub/deep.i` did not match and `/other/sub/deep.i` did). The adapter makes no assumption about it.
- Why a breakpoint after the line of a nested include in the same include stopped no more when that line also had a breakpoint (D4 run, "Coordinates and include files").
- The bytes of a path in a code page other than UTF-8. In an ISO8859-1 session on a UTF-8 file system, `é` becomes the byte 0xE9, and it does not match the bytes on disk, and the path in a listing decodes as mojibake. Only the two code pages `Latin1` and `Utf8` exist, and every other code page reads as Latin-1. D2 keeps paths as bytes or sends them as ASCII.
- The tables of a dataset. `list datasets` gives names only, and no question names the buffers of a dataset (D3 tried `GET-FIELDS <dataset>`, `<dataset>.<table>` and `<dataset>:<table>`, `list dataset`, `GET-DATASET`, `GET-BUFFERS`, and a watch of `GET-BUFFER-HANDLE(n)` and `TOP-NAV-BUFFER`). The temp-tables of a dataset are in `list temp-tables` and `list buffers` with no sign of the dataset.
- Whether `THIS-OBJECT` has a way to its class info with a name that is not a member (`GET-CLASS-INFO THIS-OBJECT` is an error).
- Why the private member of a base class in an array item of the base type came as `**Unavailable**`.
- A path that holds `;`.
- Windows, the PASOE agent process (`_mproapsv`) and programs that wait for events (GUI and `WAIT-FOR`). The observations are from a batch AVM on Linux.
- Whether `stop` also works on a Windows AVM, and whether `/proc/self/stat` has a counterpart there (the wrapper writes no process id on Windows, so only the process that was started is killed, and the adapter says that it cannot confirm the end).
- Whether a `-debugReady` AVM that was not started through the wrapper stops at its next statement when a client connects: `attach` relies on it, and the test only shows it for the fake.
- The stop of `interrupt` in a loop is on the `END` line of the loop in the one run of D2. The line of the statement that a stop in a `PAUSE` shows was not studied.
- Whether a list says that a variable or a field is `CASE-SENSITIVE`. None of the lists was seen to, and the adapter treats two texts that differ only in case as not decided ("Conditions, hit counts and log messages").
- Whether a pause that was asked for, and a breakpoint stop that comes at the same time, leave the interrupt pending in the AVM. The adapter shows such a stop with no rule applied.
- Whether the status `Stopped` also comes for a `next` that ends on a line with a breakpoint, or a `step-out` that ends on one. Only `step` onto a breakpoint was seen (no status).
- What the lists write for a `DECIMAL` with a group separator other than the default, or a `-numdec` other than 44 or 46. The adapter reads a decimal only as `-12.5`, and any other text is not read.
- What PASOE does with a section `[AppServer.Agent.<web application>]` (a real instance's file has one for each of its web applications, next to the one of its session manager), and what a `${NAME}` that the file uses (`${DLC}`, `${WRKDIR}`) means to the agent: the reader reads no environment and names the variable instead.
- Whether PASOE reads section names and `sessionMgr` with no regard to case, whether `[AppServer]` gives `PROPATH` or `agentStartupParam` to the agent sections (the README says that `[AppServer.Agent]` inherits from `[AppServer]`), whether the agent replaces a `${NAME}` before or after it splits a value (the reader refuses the values where it matters), and what it reads for an empty PROPATH entry. The reader stops on each of these and does not guess; the experiments need a PASOE instance that is started with such a file, and this work only read the files.
- What the AVM does with a `#` in quotes in a `-pf` file.
- Which user a `-U` and `-P` before the agent's `-pf` give to its first database where the databases have an authentication domain. The test AVM has none (error 16395), and the reader and the extension refuse `-U` and `-P` in a derived command instead. Whether the AVM of a launch that is not behind `docker exec` takes a `PROSTARTUP` from the environment of the adapter (the command's `env` and the environment of the adapter both reach it): only the `env` of the launch and the words of the command are checked.

## Plan

The work is tracked in issue #461.

| Step | Content |
| --- | --- |
| D0 | The observations of this document. |
| D1 | `oxabl_debug`: the client, the session, the fake AVM and the tests. |
| D2 | `oxabl debug-adapter` (`oxabl_dap`): DAP over standard input and output. Launch a program with the wrapper, attach to a `-debugReady` AVM, set breakpoints in `.p`, `.w` and `.cls`, continue, pause, step in, over and out, the call stack. Done. |
| D3 | Variables, parameters, arrays, buffers and their fields, temp-tables, datasets, object properties with the class hierarchy, watch and evaluate. Done: "Variables in the adapter". |
| D4 | Include files: breakpoints in a `.i`, verified and hit in every unit that expands it, and stops shown in the include at its own line. Path maps for an AVM in a container, on another machine or on Windows, for breakpoints, frames, `source` and output. R-code with and without a source. Done: "Include files, r-code and path maps". |
| D5 | The VS Code extension: `contributes.debuggers`, launch configurations from `oxabl.toml`, end-to-end scenarios against the fake AVM. Done. |
| D5b | Debug PASOE code in a classic session, with the PROPATH and connections of an agent. Done: "PASOE code in a classic session" (a procedure, or a class that the wrapper starts with `NEW`). Not done: a launch that calls a method by name (a follow-up). |
| D6 | Conditional breakpoints, hit counts and log messages, and several sessions at once: done ("Conditions, hit counts and log messages", "Several sessions"). Windows: open. |
| D6b | Set a variable (`setVariable`), the attributes of a handle in the Variables view, and a stop on `CATCH`, `STOP` or an error: the first two are done ("Set a variable", "Handles"); the third has no form that works ("Stop on an error, `STOP` or `CATCH`"), so the adapter has no exception breakpoint filter. |

Each step has black-box tests against the fake AVM. The opt-in suite against a real AVM, `debug_openedge.rs`, came with D2.
