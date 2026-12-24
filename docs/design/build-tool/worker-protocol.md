---
title: "oxabl build: the AVM worker protocol"
status: proposed
date: 2026-11-02
---

# The AVM worker protocol

Part of [the oxabl build PRD](../build-tool.md).

Oxabl compiles through AVM processes that a configured command starts. Each process runs
the oxabl worker program, a small ABL procedure that ships inside oxabl. Oxabl ships no
other Progress code. Without a worker command, `oxabl build` stops with exit code 2.

## Transport: lines over stdin and stdout

Oxabl writes requests to the worker's stdin and reads responses from its stdout. One request
is in flight per worker.

Reasons:

- **Any command works.** `docker exec -i`, `kubectl exec -i`, `ssh`, `podman exec -i` and a
  local `_progres` all carry stdin and stdout. No port, bind address or firewall rule is
  needed, and no address inside a container must be known.
- **No orphans.** When oxabl dies, the pipe closes. The worker reads end-of-file, and it
  quits after its current compile. A container exec forwards the end-of-file. No registry
  of started workers is needed.
- **No attribution problem.** Requests and responses use one channel in strict order. A
  response line carries its request id.

Rejected: **TCP** (the worker listens, or connects back). It needs a free port (a race
between allocation and bind), the address of the container, a firewall opening, and a
registry to find and stop orphan workers after a crash. These were the largest parts of
the downstream worker code. Stdin also avoids a second channel for results.

The worker writes each protocol line with `PUT UNFORMATTED <line> SKIP` to the default
output stream. This output path has been checked on a real AVM in batch mode. `MESSAGE` is
not used, because its batch-mode wrapping and buffering of long lines is not checked.

Known risk: the AVM must read stdin line by line in batch mode (`IMPORT UNFORMATTED` on the
default input stream). Slice 4 checks it on a real AVM first. If it fails, the same line
protocol runs over a TCP connection that the worker opens to oxabl, and this section is
updated.

## The worker command

```toml
[build.workers]
command = ["docker", "exec", "-i", "-w", "{root}", "abl-dev",
           "_progres", "-b", "-q", "-pf", "/work/build.pf", "-p", "{program}"]
root = "/work"
```

`command` is an argument list. Oxabl runs it directly, with no shell. Placeholders in any
argument:

| Placeholder | Value |
| --- | --- |
| `{program}` | The worker program, as the worker sees it: `<worker root>/<state>/worker/<program hash>/oxabl_worker.p`. |
| `{root}` | The worker root: `[build.workers].root`, default the host workspace root. |
| `{worker}` | The worker number in this build, from 1. |
| `{build}` | The build id (a ULID). |

A literal `{` is written `{{`. Any other placeholder is a configuration error.

Oxabl starts the command with its working directory at the host workspace root, in a new
process group, with stdin and stdout as pipes and stderr to the worker log
(`<state>/logs/<build-id>/worker-<n>.log`; oxabl keeps the logs of the last five builds,
and removes a worker log that stayed empty when the build ends: the log holds only what a
worker prints outside the protocol).
The environment is oxabl's own environment plus `[build.workers].env`. The working
directory of the AVM must be the worker root. For a local `_progres` it is, because the
host root and the worker root are equal. A container command must set it (`-w {root}`).
The handshake checks it.

The command connects the databases (through its `.pf` or its arguments). Oxabl never
connects a database and never sees a password.

### The worker program

The program is `crates/oxabl_build/resources/oxabl_worker.p`, embedded in the binary.
Before the first start in a build, oxabl writes it to
`<state>/worker/<BLAKE3 hash in hex>/oxabl_worker.p` with temp-and-rename, when that file
is not already present with the right hash. The state directory is under the root, so the
worker sees the file at `{program}`.

The AVM compiles the program from source at start. It is about 400 lines and compiles in
well under a second.

## Framing

- A line is ASCII. It ends with `LF`. A `CR` before the `LF` is removed.
- A protocol line starts with `OXW1` and a `TAB`. The fields follow, separated by `TAB`.
  The first field is the message type.
- A field is **percent-encoded**: the bytes `%`, `TAB`, `LF`, `CR`, and every byte outside
  `0x20` to `0x7E`, are written as `%` and two upper-case hex digits. Everything else is
  literal.
- The worker encodes the bytes of its strings in its `-cpinternal`. Oxabl decodes a field
  with the code page that the worker reported. The name is read as `SourceEncoding::from_code_page`
  reads it (`UTF-8`, `1251`, `IBM850`, `ISO8859-1`, `ROMAN-8`), then as a WHATWG label, and a byte
  that the code page leaves undefined is an error. A path that oxabl sends must be ASCII unless
  the worker's `cpinternal` is `UTF-8`; otherwise the unit fails at dispatch with
  `path-encoding: <name>` (the code page is known only after the handshake, after the plan).
- A line is at most 30,000 bytes, below the 32,000-byte limit of an ABL `CHARACTER`.
- **Noise.** A stdout line that does not start with `OXW1` and `TAB` is noise (for example a
  message that the AVM prints at start). Oxabl writes it to the worker log and never parses
  it. Oxabl's lines to the worker never contain noise.

## Messages

Oxabl to the worker:

| Type | Fields | Meaning |
| --- | --- | --- |
| `HELLO` | `version` `token` [`startup` `dir` `entry`...] | Start of the session. `version` is `2`. `token` is 32 random hex digits. `startup`, only when `[build.workers].startup` is set, is the path of the startup program as configured, ASCII. `dir` after it is the private directory for the worker's copy of the program (`<state>/startup`, as the worker spells it, ASCII; oxabl made it with mode 0700). Each `entry` after it is one entry of the PROPATH that the program runs on, ASCII, with `$DLC` as in a `PROPATH` request; none means the session's own PROPATH. The worker runs the program before it answers ([The startup program](#the-startup-program)). |
| `SCHEMA` | `ldb` `part` `parts` | Image the share `part` (from 0) of `parts` of one database ([Schema image](#schema-image)). |
| `RAWDIGEST` | `ldb` `part` `parts` `buckets` | Make the share `part` (from 0) of `parts` of the raw digest of one database, in `buckets` pieces ([Raw digest](#raw-digest)). |
| `FINGERPRINT` | `ldb` | Report the fingerprint of one database. |
| `STAMPS` | `ldb` | Report the time stamp of each table of one database, for the [sample check](compile-key.md#verification). |
| `HASH` | `id` `path` | Hash one worker-side file ([Hashing worker-side files](#hashing-worker-side-files)). |
| `HASHTREE` | `id` `path` `limit` `depth` | List the files below one worker-side directory ([Hashing worker-side files](#hashing-worker-side-files)). |
| `HASHSET` | `id` `count` | Hash a set of worker-side files and answer with one digest of the list. `count` `PATH` lines follow. |
| `PATH` | `id` `path` | One path of a `HASHSET`, in sorted order. |
| `PROPATH` | `id` `entry`... | Define a PROPATH. Entries are worker-side paths; a `$DLC/...` entry is sent as written and the worker expands it with `OS-GETENV("DLC")`. |
| `OPTIONS` | `id` `name=value`... | Define a set of compile options. |
| `COMPILE` | `req` `propath-id` `options-id` `stage` `xref` `debug-list` `listing` `count` | Start a request. `xref` is `none`, `xref` or `xref-xml` (slice 7 adds `private`, a private text `XREF` for verification). `debug-list` and `listing` are `0` or `1`. `count` `UNIT` lines follow. `stage` is relative to the worker root and starts with `./` (see [Compiling](#compiling)). |
| `UNIT` | `req` `compile-name` | One unit of the request, in compile order. |
| `VIEW` | `req` `propath-id` `options-id` `stage` `kind` `unit` | Compile one unit to make a view of it and no r-code ([compile-views.md](../compile-views.md)). `kind` is `listing`, `debug-list`, `xref`, `xref-xml`, `preprocess` or `syntax` (the messages only; the worker compiles it with `LISTING`, because a bare compile aborts with error 468 when the r-code of the source exists). The answer is `MSG` lines, one `DONE` and `END`, as for `COMPILE`. The output file is `<stage>/out/<kind>/<unit>.out`. `stage` starts with `./`, as for `COMPILE`. |
| `SCRATCH` | `id` `ldb` `path` [`ldb` `path`...] | Names the scratch databases of a scratch worker ([Dump and load](#dump-and-load)): one pair of logical name and path for each, in the order of connection. Only a worker that `oxabl build` started with `[build.scratch].command` gets it. The worker keeps the pairs and answers `OK <id>`. |
| `DUMPDF` | `req` `ldb` `file` | Dump the schema of the connected database `ldb` to the worker-side `.df` file `file`. |
| `LOADDF` | `req` `ldb` `file` | Load the worker-side `.df` file `file` into the scratch database `ldb`. Refused unless the worker is a scratch worker. |
| `PING` | `n` | Liveness. |
| `QUIT` | | End the session. |

The worker to oxabl:

| Type | Fields | Meaning |
| --- | --- | --- |
| `HELLO` | `version` `token` | The echo of oxabl's `HELLO`. |
| `STARTUP` | `begin` `size` `sha256` or `failed` `codepage` `text` | The startup program, only when `HELLO` named one. `begin` comes first, after the worker copied the program and before it runs the copy: `size` and `sha256` (lower-case hex) are those of the bytes it copied. `failed` ends the session: `text` holds the messages and the output of the program (at most 2,000 characters), or says that the program was not found, in the code page `codepage` (`SESSION:CPINTERNAL`; the handshake has not read the environment yet). A `QUIT` in the program gives no line: the output ends after `begin`. |
| `ENV` | `name` `value` | One environment field. |
| `DB` | `number` `ldb` `dbtype` `aliases` | One connected database, in connection order. `aliases` is comma-separated. |
| `ENV-END` | `count` | End of the environment; `count` is the number of `ENV` and `DB` lines. |
| `NAME` | `ldb` `table` `kind` `more` `text` | A field name (`kind` is `field`) or an ABL text (`kind` is `text`) of the table whose `SENT` comes next ([Schema image](#schema-image)). `more` is `1` when the next `NAME` line goes on with this text, else `0`. |
| `SENT` | `ldb` `kind` `name` `records` `sha256` `names` | One schema image entry: its kind (`db`, `system`, `table`, `sequence`), its name (empty for `db` and `system`), its record count, the lower-case hex SHA-256 of its canonical text ([compile-key.md](compile-key.md#schema-identity)) and the number of `NAME` lines that came for it. |
| `SCHEMA-END` | `ldb` `entries` `tables` | End of a share: the number of `SENT` lines of this share, and the number of user tables of the whole database as this worker counted them. |
| `RAW` | `ldb` `piece` `low` `high` `rows` `sha256` | One piece of a raw digest: `head` or its number, the record ids that bound it (`-` for an open end), its row count and the lower-case hex SHA-256 of its records. |
| `RAW-END` | `ldb` `pieces` `files` `physical` | End of a raw digest share: the number of `RAW` lines, the number of `_File` rows and `PDBNAME` of the database. |
| `FPRINT` | `ldb` `guid` `stamp` | `_Db._Db-guid` and `_DbStatus._DbStatus-CacheStamp`, each `?` when unavailable. |
| `STAMP` | `value` | One `_File._Last-change` of an answer to `STAMPS`, a decimal number. A stamp that is equal to the one before it is left out. |
| `STAMPS-END` | `ldb` `count` | End of an answer to `STAMPS`: the number of `STAMP` lines. |
| `HASHED` | `id` `kind` `size` `sha256` | `kind` is `file`, `dir`, `none` or `unreadable` (a file that exists and that the worker cannot read); `size` and `sha256` (lower-case hex) are `-` unless `kind` is `file`. |
| `HASHSET-DONE` | `id` `sha256` | The digest of a `HASHSET` list. |
| `OK` | `id` | A `PROPATH`, `OPTIONS` or `SCRATCH` is defined. |
| `DUMPED` | `req` `ldb` `bytes` | A `DUMPDF` worked: `bytes` is the size of the file the worker wrote. |
| `FAILED` | `req` `text` | A `DUMPDF` or `LOADDF` did not run: the database is not connected, `prodict/dump_df.p` failed, the worker is not a scratch worker, or an error file of an earlier load is there. The request left nothing behind. |
| `LOADED` | `req` | A `LOADDF` worked. |
| `LOADERR` | `req` `text` | A `LOADDF` ran and the load reported errors: `text` is the text of the error file (at most 6,000 characters; a line break is `LF`), or the message of the error. The load is not done. |
| `MSG` | `req` `compile-name` `type` `number` `file` `row` `column` `text` | One compiler message. `type` is `error` or `warning`. `number`, `row` and `column` are `0` when the compiler gives none (warning 214, for example, has no position). `file` is empty when the compiler names no file; oxabl then uses the unit's path. A Windows worker writes `\` in `file`, and oxabl turns it into `/` (`paths::windows::worker_name`), so the build report, the events and the views name a file with the `/` of a unit path. |
| `DONE` | `req` `compile-name` `status` `ms` `messages` | One unit is complete. `status` is `ok` or `fail`. `messages` is the number of `MSG` lines sent for the unit. |
| `END` | `req` | The request is complete. |
| `PONG` | `n` | Answer to `PING`. |
| `ERROR` | `text` | A protocol error. The worker quits after it. |
| `BYE` | | Answer to `QUIT`. The worker quits after it. |

Any line that breaks this table (an unknown type, a wrong field count, a `DONE` for a unit
that is not in flight, a `count` that does not match, a `DONE` whose `messages` differs from
the number of `MSG` lines that came before it) is a **protocol error**. Oxabl treats it as a
lost worker.

**No line carries an unknown value.** A line that the worker builds with the unknown value
(`?`) in a field would reach oxabl as the bare line `?`, which the reader drops as noise.
`sendLine` therefore refuses it: the worker sends `ERROR` with the text `unknown value in a
protocol line` and quits. Every family of lines that has a body ends in a count (`ENV-END`,
`SCHEMA-END`, `RAW-END`, and now `DONE` for `MSG`), so a dropped line cannot go unnoticed.

## Handshake

1. Oxabl starts the command and sends `HELLO 2 <token>`, with the startup program as a third
   field and its private directory as a fourth when a program is configured.
2. With a startup program, the worker finds it (a path below its working directory first, then
   the PROPATH), copies and hashes it, answers `STARTUP begin <size> <sha256>` and runs the copy
   ([The startup program](#the-startup-program)).
3. The worker answers `HELLO 2 <token>`, then one `ENV` line per field, then one `DB` line per
   database, then `ENV-END`.
4. Oxabl checks:
   - the version and the token are its own;
   - every field below is present once;
   - `cwd` equals the worker root (after removing a trailing `/`);
   - the predefined names equal what oxabl analysed with (see below).
5. Oxabl sends `FINGERPRINT <ldb>` for each database and reads the fingerprints. Schema
   images are not part of the handshake; the pool builds them after it
   ([Schema image](#schema-image)).
6. Oxabl sends `HASH` for each library entry of every unit PROPATH (including the DLC
   default entries from the `propath` field) and for each startup parameter value
   ([compile-key.md](compile-key.md#startup-parameters)), and reads the answers.

The `$DLC/...` closure files are **not** hashed in the handshake: the closures exist only
after the refresh and the closure step. They are hashed in a separate phase (see
[Hashing worker-side files](#hashing-worker-side-files)).

The whole handshake must end within `[build.workers].start_timeout` (default 60 s).

`ENV` fields:

| Name | Value in the worker |
| --- | --- |
| `program` | The program's own version constant (`1`). |
| `dlc` | `OS-GETENV("DLC")` |
| `dlc_version` | The first line of `$DLC/version` |
| `dlc_real` | `FILE-INFO:FULL-PATHNAME` of `$DLC` (a link resolved); empty when `$DLC` is not an absolute path or does not exist. It names the installation of the `$DLC` hash cache and is not part of the environment identity. |
| `proversion` | `PROVERSION` |
| `opsys` | `OPSYS` |
| `window_system` | `SESSION:WINDOW-SYSTEM` |
| `batch_mode` | `STRING(SESSION:BATCH-MODE, "yes/no")` |
| `process_architecture` | `STRING(PROCESS-ARCHITECTURE)` |
| `binary_format` | `elf64-x86-64` when the header of `$DLC/bin/_progres` is that of a 64-bit x86-64 ELF file, else empty. `OPSYS` is `UNIX` on every Unix and does not name the CPU. |
| `cpinternal`, `cpstream`, `cpcoll`, `cpcase` | `SESSION:CPINTERNAL` and the others |
| `date_format`, `year_offset` | `SESSION:DATE-FORMAT`, `STRING(SESSION:YEAR-OFFSET)` |
| `numeric_decimal_point`, `numeric_separator` | `SESSION:NUMERIC-DECIMAL-POINT`, `SESSION:NUMERIC-SEPARATOR` |
| `startup_parameters` | `SESSION:STARTUP-PARAMETERS` |
| `propath` | `PROPATH` at start, before the worker changes it |
| `cwd` | `FILE-INFO:FULL-PATHNAME` of `"."` |

### The startup program

`[build.workers].startup` names an ABL program that each worker runs once, so a project can
set up the session before the compiler runs (a `CREATE ALIAS`, which a `.pf` cannot do).
The worker runs it inside the `HELLO` request, before it writes the environment, so the
`DB` lines list the aliases that the program made.

1. The worker looks for the path below its working directory, then on its PROPATH. When there is no
   such file it answers `STARTUP failed` and quits.
2. It reads the file once into memory, hashes the bytes (SHA-256), and writes them to a private
   file `<dir>/oxstartup<random hex><extension>` (`dir` is the field of `HELLO`; a `HELLO` with
   none fails). The extension is the one of the file it found, so the copy of a `.r` file is
   r-code and the copy of a source is a source. The AVM runs a `.r` beside a source before the
   source, so the worker never runs the file it found: it runs the copy, which has no `.r` beside it.
   It answers `STARTUP begin <size> <sha256>`. The key holds that digest, so it names the bytes
   that run, also when the file changes during the handshake.
3. It makes the PROPATH of the run from the `entry` fields of `HELLO` (see
   [config.md](config.md#the-startup-program)), sends the output of the program to
   `<private file>.out`, and runs the copy with `RUN VALUE(...) NO-ERROR`, in a block that handles
   `STOP`. Then it closes the output and puts the session PROPATH back.
4. It fails when the program ended with an error that reached the `RUN`, with a `RETURN ERROR`
   or with `STOP`, and when a line of the output starts with `**` or ends with a number in
   parentheses. It answers `STARTUP failed <codepage> <messages>` and quits. A program that runs
   `QUIT` ends the AVM: the output stops after `begin`. The worker deletes its private files
   after the run.
5. Otherwise the worker answers `HELLO` and goes on.

The failure is not a worker fault. Oxabl does not start the worker again: the build stops with
exit code 2 and the message holds the messages of the program. A `STARTUP begin` followed by the
end of the output, or by no answer within `start_timeout`, gets the same treatment (the message
says that the program ended the worker, or took too long). The same end without `begin` is an
ordinary lost worker. Oxabl puts the digest of `begin` in the environment identity
([compile-key.md](compile-key.md#the-startup-program)). All workers must report the same digest.
The failure text is decoded in the code page that the line names.

### Predefined names must agree

Oxabl analysed the source with `[workspace.preprocessor]`. The compile uses the AVM's real
values. When they differ, the analysis may have taken the wrong `&IF` branch, so every edge
set is suspect. The build stops with exit code 2 before it compiles anything, and the
message names each difference:

| `[workspace.preprocessor]` | Worker field | Rule |
| --- | --- | --- |
| `opsys` | `opsys` | equal |
| `window-system` | `window_system` | equal |
| `batch-mode` | `batch_mode` | equal |
| `process-architecture` | `process_architecture` | equal |
| `proversion` | `proversion` | equal; an unset `proversion` is a configuration error for `oxabl build` |
| `databases` | `DB` lines | the same logical names in the same order (ASCII case-insensitive); when `databases` is unset, the names inferred from `[workspace.schema]` must be the same set |
| `database-types` | `DB` `dbtype` | equal for each named database; an unnamed one must be `PROGRESS` |

### All workers agree

Every worker does the full handshake, including the fingerprints of every database. The
handshakes run at the same time. All environment profiles must be equal: the fields, the
databases, the library and parameter digests and the fingerprints. When they are not, the
build stops with exit code 2: `workers see different environments`, and the fields that
differ (for example `fingerprint ledger`). This catches a pool where each worker connects
to its own copy of a database. The schema identity inside the environment identity comes
from the imaging step below, which all workers share; the fingerprint agreement is what
ties every worker to the same databases.

## Compiling

For each `UNIT` of a request, the worker:

1. Sets `PROPATH` to the entries of the request's PROPATH, joined with `,`. `$DLC/...`
   entries are expanded with `OS-GETENV("DLC")`.
2. Computes the output paths under the stage directory of the request:
   - r-code: `COMPILE ... SAVE INTO <stage>/r`, so the `.r` is at `<stage>/r/<compile stem>.r`;
   - XREF: `<stage>/xref/<compile name>.xref` (or `.xref.xml`);
   - private XREF (slice 7): `<stage>/verify/<compile name>.xref` (always the text `XREF`);
   - debug list: `<stage>/dbg/<compile name>.dbg`;
   - listing: `<stage>/lst/<compile name>.lst`.
   A class that `[build].entry_classes` lists compiles by its file name
   (`Handler.cls`) on a PROPATH that holds its own directory first after `$OUT`
   ([compile-key.md](compile-key.md#a-class-that-buildentry_classes-lists)), so its
   stage path is `<stage>/r/Handler.r`. Nothing else in the protocol changes: the worker
   cannot tell that the PROPATH is the unit's own.
3. Creates each directory those paths need, with `OS-CREATE-DIR`. `SAVE INTO` creates package
   directories for classes but not directories for procedures.
4. Compiles the unit through a **generated compile procedure**. The phrases of `COMPILE`
   (`MIN-SIZE`, `GENERATE-MD5`, `STREAM-IO`, `V6FRAME`, `ATTR-SPACE`, `XREF`, `XREF-XML`,
   `DEBUG-LIST`, `LISTING`) are keywords, not run-time values, so one fixed statement cannot
   take them. For each **shape** (the options set, the `xref` value and the debug-list and
   listing flags) the worker writes, once per session, a procedure
   `<stage>/gen/c-<options id>-<xref>-<d><l>.p` that holds one
   `COMPILE VALUE(<name>) SAVE INTO VALUE(<dir>) ... NO-ERROR` statement with exactly those
   phrases (and `LANGUAGES (...)` and `OPTIONS "..."` written as literals), and `RUN`s it by
   its absolute path with the compile name and the output paths as parameters.
   `COMPILER:MULTI-COMPILE` is `TRUE` for the whole session. Because the languages and the
   options are written into source, `[build.compile].languages` and `.options` may hold only
   letters, digits and `-`, `_`, `:`, `,` and `.`; any other character is a configuration
   error (exit code 2).
5. Emits one `MSG` line for each message from `COMPILER:NUM-MESSAGES`, with
   `COMPILER:GET-MESSAGE-TYPE`, `GET-NUMBER`, `GET-FILE-NAME`, `GET-ROW`, `GET-COLUMN` and
   `GET-MESSAGE`. The compiler gives some messages no number, file, row or column (those
   attributes are the unknown value); the worker sends `0` for each unknown number, row and
   column. A message is an `error` only when its type is 1; any other value, the unknown value
   included, makes it a `warning`. The unit fails on `COMPILER:ERROR`, not on the type of one message.
6. Emits `DONE` with `fail` when `COMPILER:ERROR` is true, or when any step before the
   compile raised an error (then with a `MSG` line of number `0` that holds the error
   text), and `ok` otherwise, plus the elapsed milliseconds from `ETIME` and the number of
   `MSG` lines it sent for the unit.

**The stage path starts with `./`.** Oxabl sends the stage relative to the worker root and
always with a leading `./` (`./.oxabl/build/stage/<build-id>/w1-1`). OpenEdge 12.8 strips a
leading `.` from a relative `XREF` or `XREF-XML` file name, so `.oxabl/...` would be written
to `oxabl/...` (verified on a real AVM); `./.oxabl/...` is kept as written. `SAVE INTO`,
`LISTING` and `DEBUG-LIST` are not affected, and use the same `./` path for uniformity.

After the last unit, the worker emits `END`.

The stage of a request is `<state>/stage/<build-id>/w<n>-<s>`, where `n` is the worker
number and `s` counts the workers started for that slot. Each worker has a stage of its
own, so a worker that oxabl gave up on can never write into a stage that oxabl still reads.

## Schema image

After the handshake, the pool images every database whose stored image the raw digest
does not confirm ([Raw digest](#raw-digest)), **split across all workers**. The
entry texts, their order and the excluded fields are defined in
[compile-key.md](compile-key.md#schema-identity).

- **Shares.** Oxabl sends each worker `p` (from 0) of `N` ready workers
  `SCHEMA <ldb> <p> <N>` for every database. Worker `p` images the user tables whose place
  `i` (from 0) in the list of user tables sorted by `_File-Name` has `i mod N = p`. Share 0
  also sends the `db` entry, the `system` entry and every `sequence` entry. Each worker
  handles the databases one after the other; the workers run in parallel.
- **Answer.** One `SENT` line per entry, then `SCHEMA-END <ldb> <entries> <tables>`. The
  worker builds each entry's canonical text in a `LONGCHAR` and hashes it with
  `MESSAGE-DIGEST("SHA-256", ...)`; it reads the records with dynamic buffers
  (`CREATE BUFFER ... FOR TABLE "<ldb>._File"`), so one program covers every OpenEdge
  version. It reads all records of a table into a temp-table first, so `RECID` and `ROWID`
  fields can be mapped to the row they point at.
- **Names.** The [schema section of a key](compile-key.md#the-schema-that-a-unit-uses) needs as text what a source file can call a part of the schema, and a hash says only that it changed. Before the `SENT` of a table, the worker sends one `NAME` line for each field name, and the text of each validation expression (`_Valexp` of the table and of its fields) and view-as phrase (`_View-As`) as the database keeps it, in pieces of 2,000 characters. A field that is the unknown value or empty gives no line. The names of the tables and sequences are those of the entries. The names are not part of the entry text, so they do not change the identity. A `SENT` whose `names` differs from the `NAME` lines before it, a `NAME` of another table, a text with no last piece and a `NAME` with no `SENT` are protocol errors.
- **Combine.** Oxabl joins the shares of a database and fails unless all of these hold:
  - every worker reports the same `tables`;
  - no entry occurs in two shares, and no entry repeats in one share;
  - `db`, `system` and `sequence` entries occur only in share 0, and there is exactly one
    `db` entry and exactly one `system` entry;
  - the number of `table` entries equals `tables`;
  - each `SCHEMA-END` count equals the `SENT` lines of its share;
  - every `SENT` names the database of the request and carries a 64-digit lower-case hex
    hash.

  A broken line (a bad hash, an entry of another database, a wrong count) is a protocol
  error, and the worker is lost. Shares that do not add up stop the build with exit code 3:
  `cannot image the databases`. The identity does not depend on the split.
- **A build images a database only when the raw digest differs** from the one stored with
  its last image ([Raw digest](#raw-digest)). The fingerprint is never trusted to skip it
  ([compile-key.md](compile-key.md#database-fingerprints)). The probe always images.
- **Cost, measured on OpenEdge 12.8.9** with 5 databases, the largest with 1,229 entries
  (starting the workers, the handshake and the imaging together):

  | Workers | Probe wall time |
  | --- | --- |
  | 1 | 22.2 s |
  | 4 | 7.2 s |
  | 8 | 6.2 s |

  About 3 s of that is starting the AVM, compiling the worker program and connecting the
  databases; the rest is the largest table's share. More than 8 workers helps little. The
  identity is equal for 1, 4 and 8 workers.

## Raw digest

The raw digest tells whether the image that the last build stored still holds; what it
hashes and how oxabl uses it are in [compile-key.md](compile-key.md#the-raw-digest).

- **Shares.** Oxabl sends `RAWDIGEST <ldb> <p> <N> 16` to each worker `p` of
  `N = min(ready workers, 8)`, for every database. The worker reads every row of the eight
  metaschema tables with `NO-LOCK` through dynamic buffers. Share 0 makes the piece `head`
  (every `_File`, `_Sequence` and `_Db` row). Each worker makes the numbered pieces `i` with
  `i mod N = p`; every worker first scans `_File` for the bounds, so it needs no word from
  the others.
- **Answer.** One `RAW` line per piece, then `RAW-END <ldb> <pieces> <files> <physical>`.
  Only digests cross the pipe; the records stay in the worker.
- **Combine.** Oxabl fails the pass unless `head` and every piece from 0 to 15 are there
  exactly once, `head` comes from share 0, piece 0 starts and piece 15 ends open and the
  bounds of neighbours are equal, and every share reports the same `files` and `physical`.
  A broken line (a bad hash or bound, a piece of another database, a count that differs from
  `RAW-END`) is a protocol error: the worker is out of step and oxabl starts another in its
  place. A failed pass is never "unchanged": the databases are imaged.
- **Cost, measured on OpenEdge 12.8.9** with 5 databases and 59,947 metaschema rows: 372 ms
  with 1 worker, 245 ms with 2, 152 ms with 8 and 188 ms with 16, against 3.6 s for the
  imaging with 16 workers. 16 pieces cost less than 32 or 64.

## Dump and load

`DUMPDF` and `LOADDF` carry `.df` files between a database and the file system
(`oxabl build --schema-drift` dumps, `oxabl build --check-delta` and `oxabl db up` load). `prodict/dump_df.p`
and `prodict/load_df.p` need the alias `DICTDB`, so they live in the **schema part** of the
program ([Five parts](#five-parts)), the one part that creates an alias or runs another program.

- **The files.** `file` is a worker-side path under `<state>/schema/<id>/` (a directory private
  to the current user, made by `SchemaDir` and removed when it drops). A path that starts below
  the root starts with `./`, as a stage path does. Oxabl reads and writes the host copy.
- **`DUMPDF <req> <ldb> <file>`.** The worker checks `CONNECTED(<ldb>)`, makes `DICTDB` for
  `<ldb>`, runs `prodict/dump_df.p ("ALL", <file>, "UTF-8")`, puts `DICTDB` back as it found it (made
  again for the database it named, or deleted when it was not set), and answers
  `DUMPED <req> <ldb> <bytes>` with the size of the file, or `FAILED <req> <text>`. A
  connected database that is not the one the dump names is not dumped: the worker never guesses
  a database. The code page argument is `UTF-8`, so the dump is UTF-8 whatever the `CPSTREAM`
  of the session is; oxabl reads the configured files as `[workspace.sources].encoding` says.
- **`LOADDF` never reaches a database of the project.** A load runs only in a **scratch
  worker**: a worker that `oxabl build` started with `[build.scratch].command` for a database
  that it made in this run ([`[build.scratch]`](config.md#buildscratch)). Two checks hold it, and each
  one fails closed:
  1. *Oxabl's.* After the handshake, oxabl reads the `DB` lines. A scratch worker of one database
     must connect exactly one database, under any logical name. A scratch worker of several must
     connect exactly them, each under its logical name (ASCII case ignored) and in the order of
     `[workspace.preprocessor] databases`. Otherwise the start fails with exit code 2
     (`[build.scratch].command is not a scratch worker`) and oxabl sends no `SCRATCH` and no
     `LOADDF`. Only then does it send `SCRATCH`, with a pair of logical name and path for each
     database it made; the logical name is the one of the `DB` line. The client sends `LOADDF`
     only on a session that got `SCRATCH`, and only for a database of those pairs
     (`DfError::NotScratch` otherwise). A worker of a build's own pool never gets `SCRATCH`.
  2. *The worker's.* On `LOADDF` the worker refuses, with `FAILED`, unless `SCRATCH` named pairs
     (the worker is a scratch worker), there are `NUM-DBS` pairs, each `LDBNAME(i)` and
     `PDBNAME(i)` are those of pair `i`, and `<ldb>` is one of the names. Paths are compared with
     slashes and without a trailing `.db`. The `DB` lines carry no physical path, so this check
     is the one that tells a project database from a scratch database: a scratch command that
     connects one database of the project passes the first check and stops at the second.
- **`LOADDF <req> <ldb> <file>`.** Past both checks, the worker makes `DICTDB` for `<ldb>`, runs
  `prodict/load_df.p (<file>)`, puts `DICTDB` back, and answers `LOADED <req>`, or
  `LOADERR <req> <text>` with the text of the error file. The worker looks for the error file as
  `<ldb>.e` in the working directory, named by the logical name of the database (step WK02). It
  refuses the load (`FAILED`) when that file is there before the load, because an old file could
  not be told from a new one; it reads a file that the load made, and removes it. `load_df.p`
  raises no `ERROR` to its caller in batch mode (an `ERROR-STATUS` of a failed load is clear, and
  `NUM-MESSAGES` is 0), so the error file is the only sign of a failed load. A load with no error
  file and with `ERROR-STATUS:ERROR` set is `LOADERR` with the first message.
- **Order.** Loads run one after the other, in the order oxabl sends them; a `LOADERR` ends the
  run, and oxabl sends no more files.
- **Loads are serialised across runs.** The error file is one file for each working directory
  and logical name, so two runs in one workspace that loaded at once could read each other's
  error file, and one could report a refused load as `LOADED`. `oxabl build --check-delta` holds
  the lock `<state>/scratch/load-<ldb>.lock` for each `LOADDF` and waits for it up to the
  caller's deadline; a lock that stays held is exit 3.
- **Timeouts.** A dump or a load takes the caller's deadline (`[build.workers].unit_timeout` is the
  default of a caller that has no better one).

The results of the OpenEdge 12.8.9 runs of step WK and SD, and what the code does with each:

| Id | Result | What the code does |
| --- | --- | --- |
| WK01 | `prodict/dump_df.p` dumps the database of the alias `DICTDB`; a second `CREATE ALIAS` re-points the alias, and with no alias it dumps the first connected database. | The worker makes `DICTDB` for the named database before each dump and puts the old alias back. |
| WK02 | `prodict/load_df.p` writes its error file as `<logical database name>.e` in the working directory, not beside the database and not beside the `.df` file, and raises no `ERROR` to its caller in batch mode (the text of the file is "Error during ADD FIELD ..." and "Load of ... into database ... was unsuccessful. All the changes were backed out"). | The worker reads `<ldb>.e` in its working directory, removes it, and refuses a load when one is there before it. |
| WK03 | A dump of a database of 500 tables takes 0.25 s (2,000 tables, 0.9 s), the session start included; a load takes about 10 ms for each table. | The caller's deadline; no default of its own. A deadline of 30 s has a hundred-fold margin for a dump; a load of a large schema is the slow side. |
| SD01 | `prodb <dir>/db empty` and `procopy $DLC/empty <dir>/db` both make a scratch database in 0.04 s; `prodb` is quieter. The directory must exist (`prodb` into a missing directory fails with 609 and 12611, exit 12). | `[build.scratch].create` has no default; the user writes the command, and oxabl makes the directory (mode 0700) first. |
| SD02 | A worker started with `-db <dir>/db -1` has `NUM-DBS` 1, `LDBNAME(1)` `db` and `PDBNAME(1)` as it was given on the command line, with no `.db` and no normalisation (an absolute path stays absolute, a relative one stays relative); `-ld` changes only `LDBNAME(1)`. | The worker compares after it removes a trailing `.db` and, on Windows, turns backslashes into slashes; any other difference is a refusal. The token that oxabl passes is an absolute path, as the command line gives it. |

`build_openedge/schema/workers.rs` prints the evidence of each row.

## Hashing worker-side files

Some inputs are files whose compile-time copy only the worker can see: procedure libraries
(the DLC default entries, `$LIB:` entries, a `.pl` under `$DLC`), file-valued startup
parameters, and each `$DLC/...` file in a closure (the host mirror can differ from the copy
the AVM compiles with; [compile-key.md](compile-key.md#hash-function)). For
`HASH <id> <path>`, the worker resolves the path (relative paths against its working
directory, `$DLC/` against `OS-GETENV("DLC")`, `$LIB:<name>` as oxabl expanded it from
`[build.libraries]`), checks it with `FILE-INFO`, and for a file reads its bytes with
`COPY-LOB FROM FILE` into a `MEMPTR` and answers with `MESSAGE-DIGEST("SHA-256", ...)` in
hex. `MESSAGE-DIGEST` with SHA-256 works on OpenEdge 12.8.9 (measured in slice 4); on a
version where it does not, every `HASH` fails and units with a library on their PROPATH are
unkeyable (K6).

Library entries and parameter values are hashed in the handshake by every worker, and the
answers are part of the environment check: all workers must agree.

`$DLC/...` closure files are hashed in the **DLC hash phase**, after the closure step of the
plan ([build-tool.md](../build-tool.md#the-build-flow), step 4) and before the keys are
computed. **Nothing compiles before step 7**: every worker is idle during the phase.

1. The workers share the distinct `$DLC/...` paths of every closure of the whole graph,
   sorted by bytes: worker *i* of *n* takes every *n*-th path from position *i*. Each worker
   hashes its share with `HASH`, at the same time as the others, outside `start_timeout`;
   each answer has `unit_timeout`. These digests go into the keys.
2. Then each worker checks that it sees the same copies, in one round trip: oxabl
   sends `HASHSET <id> <count>` followed by `count` lines `PATH <id> <path>`, with all the
   paths sorted by bytes. The worker hashes each path as for `HASH` and answers
   `HASHSET-DONE <id> <sha256>`, the SHA-256 of the lines `<path> TAB <digest> LF` in that
   order, where `<digest>` is the lower-case hex SHA-256, or `dir` or `none`. Oxabl computes
   the same value from the answers of all shares. Every worker hashed every path once, so
   any difference between two workers shows here. Any difference stops the build with exit
   code 2: `workers see different $DLC files`, with the workers grouped by what they see,
   like the other environment checks. A pool with one worker sends no `HASHSET`. A pool is
   one environment; a command that reaches different containers per slot (for example a
   `kubectl exec` through a service) must reach identical installations.
3. A worker lost during the phase hands its remaining work to another worker; when no
   worker is left, every unit with a `$DLC` file in its closure is unkeyable (K6).

**Directories under `$DLC`.** A unit that reaches encrypted source is keyed by every file that
an include name can reach ([compile-key.md](compile-key.md#encrypted-source-the-propath-tree)),
and the PROPATH of a worker holds directories under `$DLC`. For each such directory entry,
oxabl sends `HASHTREE <id> <path> <limit> <depth>` to one worker. The worker lists every regular file
below the directory, at any depth and with links followed, and answers
`TREE <id> <kind> <count> <now>`: `kind` is `tree`, and then `count` lines
`TREE-FILE <id> <path> <size> <time>` follow (the path below the directory, `/`-separated, the
size in bytes, and the modification time in whole seconds since 1970: the local time of the
file less the offset of the session today, which is UTC only for a file of the same daylight-saving
period), or `none` (not a directory), or `limit` (more than `limit` files or directories; no line
follows), or `deep` (a directory more than `depth` levels below the path; no line follows). The
worker's `FULL-PATHNAME` does not resolve a symbolic link, so it cannot tell that a link leads back
to a directory it read: `depth` (oxabl sends 32, less than the 40 links that one path may cross)
and `limit` bound a link loop, and both fail the listing. The path is in the code page of the worker, and oxabl
decodes it with that code page: a name that the code page cannot give spoils the listing of that
directory (the units that use it get no key), not the build. `now` is the clock of the worker in
the frame of the times, so that oxabl can tell a file that changed in the last 2 s without
comparing two clocks. Oxabl hashes the files that its cache file (one for each installation in the
user cache directory: SHA-256, size and time, see [compile-key.md](compile-key.md)) does not know,
or that changed in the last 2 s, with `HASH` and `HASHSET` in rounds of at most 2,000 paths, as for
a closure file, and a digest of a size other than the listed one is an error. A file that
the listing counts is hashed once, whatever the number of directories that hold it. A file that
the worker cannot read is answered `HASHED <id> unreadable - -` (a `HASHSET` line holds the word
`unreadable`); it is never a failure of the worker.

The phase costs one round trip per distinct `$DLC` path divided by the number of workers,
plus one round trip on each worker, in parallel. Each round trip through a slow transport
(for example `docker exec`) adds its latency: with 2,000 paths, 8 workers and 5 ms a round
trip, a no-op build of 10,300 units on the fake AVM takes 1.6 s (1.3 s of it the phase),
against 10.7 s when one worker hashed every path.

## Pool lifecycle

### Size

`[build.workers].count`, or `--workers`. Default: the number of CPUs, at most 8. Each worker
holds one database connection per database, so the count must fit the database's `-n`.
Oxabl never starts more workers than the plan has jobs.

### Start

Oxabl starts all workers at the same time, in parallel with the refresh. A worker that does
not finish the handshake in time, exits, or sends a protocol error is killed and started
again, at most twice per slot. When no worker finishes the handshake, the build stops with
exit code 3, and the message holds the last 20 lines of the last worker's log. When some
workers start, the build goes on with them and prints a warning.

### Dispatch

An idle worker takes the next ready job ([the scheduler](../build-tool.md#scheduler)). Oxabl sends `PROPATH` and `OPTIONS` lines the first time a
request needs an id that the worker does not know yet, then `COMPILE` and the `UNIT` lines.

### Classes and sessions

`COMPILER:MULTI-COMPILE` keeps each class that a session has compiled, by class name, while
`PROPATH` stays the same. Measured on OpenEdge 12.8.9: after a change of `PROPATH` the next
compile binds the class again. All units also share one `$OUT` tree, where one class name
has one `.r`. The plan keys a unit only when every class name it reaches resolves to the
same file under every PROPATH id, or to the class unit's r-code in `$OUT` (K9,
[compile-key.md](compile-key.md#per-unit-propath-classes)). So whichever session compiles a
keyed unit, it binds the same files. Any worker may compile any unit, as the AVM would.

A session also keeps a class bound to its file while the PROPATH stays the same and the file
does not change (measured). The one session rule: a job of more than one unit (a cycle)
compiles in passes, and before each later pass and after the last one oxabl sends a
**rebind**, a `COMPILE` request with no `UNIT` line on PROPATH id `0`, which is defined with
no entry. The worker sets PROPATH to `""`, and the next request sets the unit PROPATH again,
so the session binds every class again
([compile-key.md](compile-key.md#passes-over-a-cycle)). The worker program has no code of
its own for it.

### Timeouts

`[build.workers].unit_timeout` (default 10 minutes) limits the time from the `COMPILE` line,
or from the previous `DONE`, to the next `DONE`. When it passes, the worker is lost.

### A lost worker

A worker is **lost** when its stdout ends, its process exits, a timeout passes, or it breaks
the protocol. Then oxabl:

1. sends `SIGTERM` to its process group, waits up to 5 s, sends `SIGKILL`, and reaps it;
2. never reads its stage again;
3. puts the unit that was in flight back in the queue, together with the units of the same
   request that had not started, as one job with the lost unit first (a request holds more
   than one unit only for a cycle of classes, which must stay together); only the lost unit
   counts a loss. A loss in a pass over a cycle that reports nothing puts the whole job back
   ([compile-key.md](compile-key.md#passes-over-a-cycle));
4. marks a unit that is lost a second time in one build as failed, with the message
   `worker lost twice while compiling this unit`;
5. starts a new worker in the slot, with a new stage (`w<n>-<s+1>`). The new worker must
   report the same environment profile as the pool. When three starts in a row fail, the
   slot is dead and is left out of later passes. When no worker is left, the build records
   what it finished and stops with exit code 3.

A container exec can leave the AVM running after its client is killed. That AVM finishes
its current compile into its own stage, which oxabl no longer reads. It then reads the
end-of-file and quits. So oxabl can dispatch the unit again at once: the two compiles never
write to one place.

### Cancel

Oxabl catches `SIGINT` and `SIGTERM` alike. On the first signal of either kind, oxabl stops
starting workers and stops dispatching. Busy workers finish their
current unit within `[build.workers].cancel_grace` (default 30 s); their results are
promoted and recorded. Then every worker gets `QUIT`, and any that is still busy is killed.
A second signal kills every worker at once. Oxabl uploads the units that already passed
verification, V2 included, then finishes the uploader; it uploads nothing for units that
were still compiling ([cache.md](cache.md#build-flow-with-a-cache)). The exit code is 130.

### Shutdown

At the end of a build, oxabl sends `QUIT` to each worker, waits up to 10 s for `BYE` and the
process exit, then kills the process group.

### Orphans

When oxabl dies without a shutdown (for example `SIGKILL`), the stdin pipes close. Each
worker reads end-of-file at its next `IMPORT`: the `ENDKEY` condition ends its loop and it
quits. A worker in a long compile quits when that compile ends. Its connection to the
database ends with it.

## The worker program

The program has these parts. Each is one internal procedure.

| Part | Responsibility |
| --- | --- |
| main loop | `REPEAT ON ENDKEY UNDO, LEAVE ON ERROR UNDO, LEAVE`: `IMPORT UNFORMATTED` one line, dispatch on the type, `QUIT` on end-of-file. |
| `emit` | Percent-encode the fields and write one line with `PUT UNFORMATTED ... SKIP`. |
| `decode` | Split a line on `TAB` and decode each field. |
| `hello` | Check the version, echo the token, emit the environment and the databases. |
| `schemaImage` | Image one share of one database: read each table's records with dynamic buffers into a temp-table, map `RECID` and `ROWID` pointers, build each entry's canonical text in a `LONGCHAR`, and send one `SENT` per entry, after the `NAME` lines of a table. |
| `fingerprint` | Answer `FINGERPRINT` from `_Db` and `_DbStatus`. |
| `hashFile` | Answer one `HASH`, or one `HASHSET`. |
| `compileRequest` | Read the `UNIT` lines, compile each unit, emit `MSG` and `DONE`, then `END`. |

### Five parts

The program is five files that oxabl joins into one text: a header line
(`/* oxabl-worker protocol 2 */`), the **compile part**
(`resources/oxabl_worker_compile.p`), the **view part**
(`resources/oxabl_worker_view.p`), the **startup part**
(`resources/oxabl_worker_startup.p`), the **schema part**
(`resources/oxabl_worker_schema.p`) and the **driver part**
(`resources/oxabl_worker_driver.p`). The AVM gets the joined text.

| Part | Holds |
| --- | --- |
| Compile part | What decides how a unit compiles: the session setup (`COMPILER:MULTI-COMPILE`), the PROPATH and the compile options by id, the generator of the compile procedure and the `COMPILE` itself, and the creation of the output directories. It reads no protocol line. |
| View part | The compile of a view (`VIEW`): the procedure that holds the `COMPILE` statement with a `LISTING`, `DEBUG-LIST`, `XREF`, `XREF-XML` or `PREPROCESS` phrase, and no `SAVE`. The `syntax` shape uses `LISTING` too, so it is never a bare compile. The compile key leaves it out, because a view is never cached. A test refuses `SAVE`, `GENERATE-MD5` and `MIN-SIZE` in it. |
| Startup part | The run of `[build.workers].startup`: it finds the program, copies and hashes it, and runs the copy on its own PROPATH and with its own output, in a block that handles `STOP`. It holds the one `RUN VALUE` of the program that is the user's own code. The compile key leaves it out, because it holds no compile logic: the environment identity holds the startup program and what it reads. A test allows it exactly one `RUN VALUE(pcPrivate) NO-ERROR` and no statement outside a procedure. |
| Schema part | `dumpDf` and `loadDf` ([Dump and load](#dump-and-load)): they make the alias `DICTDB` for a database, run `prodict/dump_df.p` or `prodict/load_df.p`, and put the alias back. The compile key leaves it out, because it holds no compile logic and runs in no compile. A test lexes it and allows exactly `CREATE ALIAS DICTDB FOR DATABASE VALUE(<variable>)`, `OS-DELETE VALUE(<variable>)`, `DELETE ALIAS DICTDB` (only `CREATE` may end in `NO-ERROR`: `DELETE ALIAS` has no such option and OpenEdge does not compile it), `RUN prodict/dump_df.p` and `RUN prodict/load_df.p` (no `VALUE`), plain `RUN` of its own procedures, and no statement outside a procedure; it refuses everything else of the driver's list. |
| Driver part | The protocol, the handshake, the schema image, the hashing and the messages. It decodes a request and calls the compile part, and `DUMPDF`, `SCRATCH` and `LOADDF` call the schema part. |

The compile key hashes the compile part and not the driver part
([compile-key.md](compile-key.md#worker-program)), so a fix to the driver moves no key. Two
guards keep that safe. A golden digest of the compile part fails on any edit until the
digest changes in the same diff. A lint of the driver part, which lexes it with
`oxabl_lexer`, fails on `COMPILE`, an assignment to `PROPATH`, `SESSION:` or `COMPILER:`
attributes, `CREATE ALIAS`, `DELETE ALIAS`, `CONNECT`, `DISCONNECT`, `RUN VALUE`,
`OS-COMMAND`, `&GLOBAL-DEFINE`, `&SCOPED-DEFINE`, and the registration of a super or a
persistent procedure. A driver that needs one of these moves it into the compile part. The schema part is the one
exception, for the alias and the two Dictionary programs listed above: adding the part moves
no key, because the golden digest of the compile part does not change.

The program reads no file except the files that `HASH` names, the error file of a load
(`<ldb>.e` in the working directory, which the worker reads and then deletes with
`OS-DELETE VALUE(<variable>)`) and the `.df` files of a load, and writes no file except the
compile outputs in the stage, its generated compile procedures under `<stage>/gen/`, the dump
of a `DUMPDF`, and the `<ldb>.e` that `prodict/load_df.p` writes itself. It connects no
database. It runs no other program than the two Dictionary programs of a dump and a load. The
lint of the schema part also refuses `INPUT THROUGH`, `OUTPUT THROUGH`, any `OS-DELETE` but
that one, and a `RUN` of a name that no procedure of the program has (OpenEdge would run the
file of that name).
