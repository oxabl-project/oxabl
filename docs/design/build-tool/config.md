---
title: "oxabl build: configuration, CLI and the handover"
status: proposed
date: 2026-11-02
---

# Configuration, CLI and the handover

Part of [the oxabl build PRD](../build-tool.md).

## Principles

- One schema. `oxabl.toml`, the overlay file and the JSON Schema that the editor uses all
  come from the same Rust types in `oxabl_workspace::config`. `oxabl_build::config` lowers
  them into typed settings.
- **Strict.** Every build table has `deny_unknown_fields`, and so do the top-level
  `WorkspaceConfig`, `WorkspaceSection`, `[workspace.sources]` and `[workspace.schema]`. A
  misspelled table such as `[biuld]`, or a key such as `include_pahts`, is an error and not
  a silent no-op. The same types serve every client, so a typo in those tables affects
  every command. `oxabl check`, `oxabl format` and `oxabl build` refuse a configuration they
  cannot use: they print the parse error and exit with code 2 (for `format` in every mode;
  that part lands with PR #279). `oxabl analyze`, `explain` and `conformance`, the language
  server and the daemon print it as a warning and use the default configuration. Only keys that were already
  wrong are affected; no valid configuration changes meaning.
- The PROPATH is `[workspace.sources]`. The build adds no second search path, so the
  analysis and the compile search the same entries.
- Secrets are never in a file. Oxabl defines no secret setting. The remote cache client
  reads its credentials from its own environment variables.
- Paths in the file are relative to the directory of `oxabl.toml`, unless a key says it
  takes a host path.
- Key names in `[build]` tables use `snake_case`, like `[workspace.sources]`.
- A duration is an integer and a unit: `"90s"`, `"10m"`, `"1h"`. A size is an integer and a
  unit: `"512MiB"`, `"20GiB"` (`KiB`, `MiB`, `GiB`, `TiB`).

## `oxabl.toml`

### New key in `[workspace.sources]`

```toml
[workspace.sources]
include_paths = ["src", "lib", "$DLC/src", "$LIB:acme-util"]
dlc = "/opt/oe128-sources"   # host path; machine-specific, usually set by OXABL_DLC_SOURCES
```

`dlc` is the host directory that holds the include sources of the OpenEdge installation
that the workers use. An `include_paths` entry that starts with `$DLC/` resolves under it
for the analysis. The worker resolves the same entry under its own `$DLC`. When an entry
needs `dlc` and it is not set, the includes under it do not resolve and the units that use
them are unkeyable (`unresolved-include`). `oxabl check` and the language server use the
same key, so they resolve these includes too.

An entry `$LIB:<name>` names a procedure library from `[build.libraries]`. The analysis does
not search it (a `.pl` holds r-code, not source).

The worker PROPATH also gets the AVM's own default entries under `$DLC` (the `.pl` files of
the installation) after `include_paths`, without listing them
([compile-key.md](compile-key.md#the-unit-propath-and-the-compile-name)). So the minimum
`include_paths` is the workspace's own source directories.

### `[build]`

```toml
[build]
output = "build/r"           # or: rcode = "beside-source", and no output
state = ".oxabl/build"
store = ""
exclude = ["**/test-fixtures/**"]
# Classes that the runtime loads from its configuration (for example PASOE web
# handlers); no code names them.
entry_classes = ["web/OrderHandler.cls", "web/auth/LoginHandler.cls"]

[build.libraries]
acme-util = "/opt/libs/acme-util.pl"

[build.external_packages]
"OpenEdge." = ["$DLC"]
"Progress." = ["$DLC"]
"Acme.Util." = ["$LIB:acme-util"]
```

| Key | Default | Meaning |
| --- | --- | --- |
| `output` | required for `oxabl build` when `rcode` is `directory` | r-code output directory. Must be under the root (the workers put it on their PROPATH through the root). Oxabl owns it: it must be empty at the first build, and oxabl deletes files it did not produce ([output ownership](../build-tool.md#output-ownership)). The same holds for the `[build.outputs]` directories. Must be absent when `rcode` is `beside-source`. |
| `rcode` | `directory` | Where the r-code of a unit goes. `directory`: below `output`. `beside-source`: beside the source of the unit, with no `output` (`a/x.p` gives `a/x.r`, `a/pkg/Foo.cls` gives `a/pkg/Foo.r`). A runtime that searches only the source directories runs that r-code. Both `output` and `beside-source` set is exit code 2, and the message names both keys. See [r-code beside the source](../build-tool.md#r-code-beside-the-source). An overlay may set it. A change of mode deletes the r-code at the place of the other mode and compiles or fetches every unit. |
| `state` | `.oxabl/build` | State directory. Must be under the root. |
| `store` | `""` (in `state`) | Host directory for `state.db` only, for a root on a network filesystem. Absolute or relative. |
| `exclude` | `[]` | Glob patterns (root-relative, `**` allowed) of root files that are not units. |
| `entry_classes` | `[]` | Classes that the runtime loads from its configuration (a PASOE web handler, for example), so that no code names them. Each entry is the exact path of a `.cls` file relative to the root, written with `/`; there is no glob. A listed class whose `CLASS` statement names no package, in a directory that is not on the PROPATH, compiles by its file name with its own directory first on its PROPATH; an unlisted class of that kind stays skipped with `package-root-not-on-propath`. The list is your word that no code names the class. The lint rule `class-missing-package` (LINT0010) is silent for a listed class, in `oxabl check` and in the editor. An entry that cannot compile this way (no such file, excluded, not a class file, a name with a package, a name that is not the file name, a computed or conditional name, a class that compiles by its path already, the same path twice, another unit with the same r-code path) is exit code 2 with a message that names the entry and the reason, in every plan and in a build. A plan with `--probe` and a build also stop with exit code 2 when an analysis contradicts the word: a class edge to the class, an unresolved class name equal to one of its names, or, with the r-code in `output`, another unit whose r-code lands at `$OUT/<name>.r`. An overlay may set it. See [compile-key.md](compile-key.md#a-class-that-buildentry_classes-lists). |
| `class_key` | `signature` | What a compile key holds of a class that a unit only uses. `signature`: the signature of the class, so an edit of a method body, a comment or the layout compiles the class and none of its users, where that is proven (OpenEdge 12.8 on Linux x86-64; `--print-config` lists it as `class_key.proven_environments`); elsewhere the key holds the source. `source`: the bytes everywhere. An overlay may set it. See [compile-key.md](compile-key.md#the-class-entry). |
| `schema_key` | `unit` | What a compile key holds of the database schema. `unit`: the tables and sequences that the unit can name, so a change of another table does not compile it, where that is proven (OpenEdge 12.8.9 on Linux x86-64, a PROGRESS database, a single-byte code page or UTF-8, and `.df` files in `[workspace.schema]` that describe each connected database and load whole; `--print-config` lists the environments as `schema_key.proven_environments`); elsewhere the key holds the whole schema. `whole`: the whole schema everywhere. An overlay may set it. See [compile-key.md](compile-key.md#the-schema-section). |
| `[build.libraries]` | `{}` | Procedure libraries outside the root and outside `$DLC`: a logical name and the library's path **as the worker sees it**. `include_paths` names them as `$LIB:<name>`. The worker reports the SHA-256 of each library's bytes, and the key holds it ([compile-key.md](compile-key.md#the-unit-propath-and-the-compile-name)). A `$LIB:` entry that is a directory (a folder of r-code) has no such hash: every unit with it on its PROPATH is unkeyable (K6). |
| `[build.encrypted_reads]` | `{}` | For an XCODE-encrypted file (root-relative path), the files it reads (root-relative paths), or `[]` when it reads none. The key of a unit that reaches only declared encrypted files holds those files (and the classes of the PROPATH) in place of every file of the tree. A declared file that is encrypted needs its own entry, and so does an encrypted file that a declared file includes; the include closure of a declared file that is not encrypted is in the key too, and a declared file whose includes oxabl cannot read (arguments, preprocessor names, a computed or missing name) takes the tree. The set under such a key is never shared with a remote cache. The build trusts the list, and an overlay cannot set it ([compile-key.md](compile-key.md#declared-reads)). |
| `[build.external_packages]` | `{ "OpenEdge." = ["$DLC"], "Progress." = ["$DLC"] }` | Class name prefix to the library entries that supply it. `"$DLC"` means any `.pl` library under `$DLC` on the unit PROPATH with a `sha256:` digest; directory entries do not count. An unresolved class under a prefix keeps the unit keyable only when one of the listed libraries is on the unit PROPATH (so its bytes are in the key); any other unresolved class makes the unit unkeyable ([compile-key.md](compile-key.md#the-fail-closed-rule)). |

### `[build.outputs]`

```toml
[build.outputs]
xref = "build/xref"
xref_format = "xml"
debug_list = "build/dbg"
listing = ""
```

Each directory is optional (`""` or absent means off) and must be under the root. They
stay directories that oxabl owns also when `[build].rcode` is `beside-source`. Then the
path of a file in them is the unit path (`xref/a/pkg/Foo.cls.xref.xml`), so two classes of
one name in two package roots keep their own files.
`xref_format` is `"xml"` (`XREF-XML`) or `"text"` (`XREF`), default `"xml"`. Either file serves
as the private cross-reference that verification reads, so one compile gives both
([cache.md](cache.md#verification)). The text form is much cheaper for the compiler to write.

### `[build.compile]`

```toml
[build.compile]
min_size = false
generate_md5 = false
stream_io = false
v6frame = false
attr_space = false
languages = []
options = ["require-full-names", "require-field-qualifiers"]
```

These map to the `COMPILE` phrases and to the options of the key
([compile-key.md](compile-key.md#compile-options)). An `options` entry that the AVM
rejects makes each compile fail with the AVM's message.

`generate_md5` adds `GENERATE-MD5`. OpenEdge 12 accepts the phrase and ignores it: each r-code holds a signature (`RCODE-INFO:SIGNATURE-VALUE`), and `MD5-VALUE` is `?`.

### `[build.workers]`

```toml
[build.workers]
command = ["docker", "exec", "-i", "-w", "{root}", "abl-dev",
           "_progres", "-b", "-q", "-pf", "/work/build.pf", "-p", "{program}"]
root = "/work"
count = 8
start_timeout = "60s"
unit_timeout = "10m"
cancel_grace = "30s"
env = { TERM = "dumb" }
startup = "tools/startup.p"
```

| Key | Default | Meaning |
| --- | --- | --- |
| `command` | none; `oxabl build` stops with exit code 2 without it | The argument list that starts one worker ([worker-protocol.md](worker-protocol.md#the-worker-command)). |
| `root` | the host root | The workspace root as the worker sees it. |
| `count` | CPUs, at most 8 | Number of workers. |
| `start_timeout` | `60s` | Time for one handshake. |
| `unit_timeout` | `10m` | Time for one unit. |
| `cancel_grace` | `30s` | Time for busy workers after a cancel. |
| `env` | `{}` | Extra environment variables for the command. Never a secret; values are logged. |
| `startup` | none | An ABL program that each worker runs once, after it starts and before its first compile ([The startup program](#the-startup-program)). |

A Windows worker (`_progres.exe`) needs `opsys = "WIN32"` in `[workspace.preprocessor]`. That key defaults to `UNIX` on every system, and the handshake stops the build when the analysis and the worker disagree on a predefined name ([worker-protocol.md](worker-protocol.md)).

#### The startup program

A program that refers to a database through an alias made at run time compiles only when the
alias exists, and a `.pf` file cannot make one. `startup` names a program that makes it:

```abl
CREATE ALIAS dictdb FOR DATABASE ledger.
```

- The path is relative to the worker root and ASCII (a path that is not ASCII is a usage error:
  the worker's code page is not known before it answers). The worker looks below its working
  directory first, then on its own PROPATH. **Only a source file below the root gives keys.** A
  program that the worker finds only on its PROPATH runs, but the plan cannot hash what it
  includes, so no unit gets a key (`startup-untracked: <path>`). Write the path relative to the
  root.
- Each worker runs the program once, in its handshake, before it reports its environment. So the
  aliases that the program makes show in the `DB` lines and in the environment identity, and the
  schema image, the fingerprints and every compile see them. The view workers of
  `oxabl build --view` and `--check-syntax` run it too. A worker that is lost and replaced during
  a build runs it again, and the replacement must report the same digest as the others.
- **The worker runs what the key holds.** It reads the file once, hashes the bytes it read, copies
  those bytes to a private file `oxstartup<hex><extension>` and runs that copy. The extension is
  the one of the file it found (a `.r` file runs as r-code), and no `.r` beside the copy exists.
  A `.r` beside the source, which the AVM would run instead of the source, and a change of the
  source after the read have no effect on the run. The private files are deleted after the run.
  A program sees the copy as its own name (`THIS-PROCEDURE:FILE-NAME`), so a program that looks
  for sibling files from its own path must use a path from the root.
- **The private directory is `<state>/startup`** (`.oxabl/build/startup` by default). Oxabl sends
  its path in `HELLO` and makes it with mode 0700 before the workers start, also when it exists
  with another mode. It is never the root (the refresh walk would see the copy as a unit) and
  never the session's temporary directory (which is the root without `-T`, and a shared directory
  with it). A `QUIT`, a timeout or an interrupt leaves the copy in it, and a pool removes the
  files of this kind (`oxstartup*`) that are older than one hour plus `start_timeout` when it
  starts. A younger file stays, because a build and a view of one workspace have their own pools
  and the other pool may run its copy now.
- **A program that the startup program runs is not in the key.** The closure holds the includes
  of the startup program, and the files that it names in a `RUN` are not includes. So a
  `RUN tools/aliases.p` inside the startup program runs `tools/aliases.r` when that file exists,
  and a change of `aliases.p` or `aliases.r` changes no key. The plan therefore gives no key
  (`startup-untracked: <path> runs a program file ...`) when the analysis of a `.p` startup program,
  with its includes expanded, holds a `RUN` of a program file: one that resolves, one that does
  not, or a computed one (`RUN VALUE(...)`). The same reason is given when oxabl cannot read the
  program whole (a parse error), because a `RUN` may hide in what it cannot read. A `RUN` of an
  internal procedure is no program file. R-code is not read at all, so the `RUN`s of a `.r`
  startup program are not seen: keep such a program simple, or give the `.p`.
- **The includes resolve on the build PROPATH.** The program runs on the PROPATH that a unit in
  the directory of the program has (`root_relative_include_paths` joined to that directory,
  then `include_paths`; `$OUT` is left out), the same PROPATH on which the plan finds the
  includes it hashes. Then come the entries of the worker's own PROPATH that lie in the OpenEdge
  installation, so that the program can run what the installation ships. An include that
  resolves there is not hashed by the plan. The worker's own PROPATH is back after the run.
- **Errors.** The worker fails when the program ends with an error that reaches the `RUN`
  (`RETURN ERROR` included), raises `STOP`, runs `QUIT` or does not exist, and also when the
  program prints an error message. An error that the program handles with its own block (for
  example a failed `FIND` in its main block, or a `CREATE ALIAS` for a database that is not
  connected) does not reach the `RUN`: the AVM prints its message and the program goes on. The
  worker therefore sends the output of the program to a file of its own and reads it. A line
  that starts with `**` or ends with a number in parentheses, such as `(565)`, is an error
  message. **An error that a block of the program handles still fails the worker** when it
  prints its message, and a program that wants to handle an error silently must use `NO-ERROR`.
  Measured on OpenEdge 12.8.9: a program that runs its own `OUTPUT TO <file>` and `OUTPUT CLOSE`
  returns to the output that the worker set, so its later output and messages are read too; a
  message of 200 characters is one line in the file, and 72 lines give no page break. **Known
  limit:** the worker does not check the compiler warnings of the compile of the copy.
  The build stops with exit code 2 and the message names the program and holds its output (at
  most 2,000 characters). A worker whose startup program failed is not started again. The
  output of the program cannot join the protocol on the standard output: a `PUT` with no `SKIP`
  is harmless.
- The environment identity, and so every compile key, holds the path of the program and the
  SHA-256 of the bytes the worker ran, and the plan adds the files that the program includes
  (the closure of the program in the refreshed graph, each by its content hash). A change of the
  program or of an include of it changes the key of every unit. A program that is not a source
  file below the root gives no key to any unit (`startup-untracked: <path>`); a `.r` file needs no
  closure. The plan also hashes the program file itself (SHA-256) and compares it with the digest
  the worker reported. When they differ (the file changed between the worker's read and the
  plan, for example an editor save during a long refresh), no unit gets a key in this build
  (`startup-changed: <path>`). A project with no startup program has the keys it had before.
- The program may also change anything else in the session (a database connection, a super
  procedure). Only what it does to the aliases is reported. The compiles set their own PROPATH.
  Make the program deterministic: what it reads that is not an include is not in the key.
- The `--config-overlay` file may set `startup`, as it may set `command`.

### `[build.scratch]`

```toml
[build.scratch]
create = ["prodb", "{db}", "empty"]
command = ["_progres", "-b", "-q", "-db", "{db}", "-1", "-p", "{program}"]
```

A scratch database is a throwaway database that oxabl makes and loads `.df` files into. Two
commands use it: `oxabl build --check-delta` makes one and removes it when the run ends, and
`oxabl db up` makes one that stays until `oxabl db down`
([test-databases.md](test-databases.md); its `{db}` is below `<state>/db/<NAME>/`). Both keys are
required to use it, and oxabl guesses neither from `[build.workers].command`. Without them a
command that needs a scratch database stops with exit code 2 and names both keys. **Unix
only:** on another system such a command stops with exit code 2 and says so.

| Key | Default | Meaning |
| --- | --- | --- |
| `create` | none | The argument list that makes an empty database at `{db}`. It runs on the host, in the workspace root, with the environment of oxabl plus `[build.workers].env`, and has `[build.workers].start_timeout` to end. A failure (a non-zero exit) stops the command with exit code 3 and shows the end of its output. |
| `command` | none | The argument list that starts one worker that connects `{db}` and no other database, single-user (`-1`). Placeholders: `{db}`, `{root}` and `{program}`, as for `[build.workers].command` ([worker-protocol.md](worker-protocol.md#the-worker-command)). A literal `{` is `{{`. |

In a run of `oxabl build`, `{db}` is `<state>/scratch/<id>/db`, with no `.db`, and the worker must see that path as it is
(a container command mounts the state directory at the same path). `<state>/scratch/<id>/` is
made with mode 0700 for each run. The run removes it by its name when it ends, also after a failure. A run
that finds directories of earlier runs that no process holds lists them and removes them by name.
A directory that another run still uses has a lock file, and stays.

The scratch worker is not a worker of the build. It runs no `[build.workers].startup` program,
because that program is the project's and may name databases that this worker does not connect.
Its handshake does not compare the databases that `[workspace.preprocessor]` names with the ones
it reports, because it connects the scratch database; every other predefined name is compared.
The worker's logical name for the database is the one its command gives it: the default is
`db`, the last part of `{db}`, and `-ld <name>` sets another. The worker is the only place where a
`.df` file loads, and it refuses unless it is the scratch worker that oxabl started
([worker-protocol.md](worker-protocol.md#dump-and-load)).

A project whose schema files map to two or more databases ([multi-database.md](../multi-database.md#the-mode)) has a scratch database for each one. `create` runs once for each, with `{db}` = `<state>/scratch/<id>/db<i>` (`i` is the position of the database in `[workspace.preprocessor] databases`, never its name) and `{ldb}` = its logical name. `command` starts one worker that connects all of them in the order of `databases`, each with `{db:<name>}` and `-ld <name>`. `<name>` matches a name of `databases` with ASCII case ignored, and a `{db:<name>}` that names no database is a configuration error. `{ldb}` and `{db:<name>}` are placeholders only when `databases` lists two or more names.

```toml
[workspace.preprocessor]
databases = ["ledger", "audit"]

[build.scratch]
create = ["prodb", "{db}", "empty"]
command = ["_progres", "-b", "-q", "-db", "{db:ledger}", "-ld", "ledger", "-1",
           "-db", "{db:audit}", "-ld", "audit", "-1", "-p", "{program}"]
```

An overlay may set `[build.scratch]`, as it may set the rest of `[build]`.

### `[run]`

```toml
[run]
mode = "batch"
startup = "main.p"
parameters = ["-param", "demo"]
command = []
```

`oxabl run` starts an OpenEdge session for a person with the settings of the workers, so
a project sets the command, the databases and the environment once. `[run]` holds only
what differs.

| Key | Default | Meaning |
| --- | --- | --- |
| `mode` | `batch` | `batch` (`-b`), `character` (the character client, which needs a terminal) or `gui` (the graphical client, `prowin.exe`, on Windows only: on another system it is a usage error, exit code 2). Any other value is a configuration error. `--mode` overrides it. |
| `startup` | none | The procedure that `oxabl run` starts when no program is named: a file below the root or a name on the PROPATH. |
| `parameters` | `[]` | Startup parameters that follow the program. |
| `command` | `[]` | The whole command, when the worker command cannot serve (a container exec that needs `-it`, for one). Placeholders: `{root}`, `{propath}` and `{program}`. `mode` and `parameters` are then the command's business. Empty means derive it from `[build.workers].command`. |

An overlay may set `[run]`.

**The derived command.** The command is `[build.workers].command` with its worker program
taken out (`-p {program}`, or a bare `{program}`), `{root}` replaced, `{worker}` set to `1` and
`{build}` to `run`. Then the kind of session: `-b` is added for `batch` and taken out for
`character`. Last come `-p <program>` and `[run].parameters`. A `{program}` inside a longer
argument cannot be taken out, so the command stops with exit code 2 and says to set
`[run].command`. With no worker command, the command is the `_progres` of `$DLC/bin`, or the
one on the `PATH`. The databases come from what the command already connects (its `.pf`).
The command runs in the root, with the oxabl process's environment plus
`[build.workers].env` and `PROPATH`.

**The runtime PROPATH.** The session gets it in the `PROPATH` variable, in this order, with
later duplicates removed: the r-code directory (`[build].output`, unless `rcode` is
`beside-source`), `root_relative_include_paths` joined to the directory of the program,
each `include_paths` entry (a `$DLC/...` entry under `$DLC`, a `$LIB:<name>` entry as the
library path of `[build.libraries]`), and then the entries of the `PROPATH` of the
environment (or of `[build.workers].env`, when it sets one), which hold the installation's own
libraries. A path below the root becomes a path below `[build.workers].root` for a session
that runs in a container.

**The program.** A file below the root is named by its path below the first directory
entry that holds it, as the compile name is, so the session runs the r-code of the output
directory first. A file that no entry holds is named by its whole path, below
`[build.workers].root` when the session runs in a container. Any other text is the name as
written. A class cannot start with `-p`. The runtime takes `x.r` before `x.p` in each PROPATH
entry, so a run can start old r-code. `oxabl run` finds the `.r` that the PROPATH reaches first
for the program, and when it is older than the source it prints `warning: <r-code> is older than
its source <source>, and the session runs the r-code. Run `oxabl build` first.` to standard
error (in `--json` it is also in `warnings`). It does not stop the run, and it does not look at
include files or at other programs that the program runs.

**Tools.** `--tool dictionary|editor|proenv|appbuilder` opens an OpenEdge tool in place of a
program, with the same command, `PROPATH` and parameters: the Data Dictionary (`_dict.p`) and
Procedure Editor (`_edit.p`) and the `proenv` script of `$DLC/bin`. On Unix the Dictionary and
the Editor are the character tools. On Windows they are the graphical tools, started with
`prowin.exe` (`gui` mode), the AppBuilder (`_ab.p`) is too, and `proenv` is `$DLC\bin\proenv.bat`
in a `cmd.exe /k` that stays open. The AppBuilder is graphical, so on Unix `--tool appbuilder`
is a usage error (exit code 2): `AppBuilder requires Windows`.

**On Windows.** The AVM there takes a comma-separated PROPATH, so the `PROPATH` variable, the
`{propath}` placeholder and the `propath` of `--json` are comma-separated, and an entry that has
a comma is a usage error. `_progres.exe` and `prowin.exe` ignore the `PROPATH` variable and read
the registry, unless they are told to read an ini file. So a derived command that starts one of
them (`_progres`, `prowin` or `prowin32`) gets `-basekey INI -ininame <file>` after the program,
unless it names an `-ininame` already. The file is `<state>/run/oxabl-run-<hash>.ini`, with the
PROPATH in the `[Startup]` section of the graphical client and in the `[WinChar Startup]` section
of the character and batch client. The name holds a hash of the text, so a second run with the
same PROPATH writes nothing, and `--print-command` writes the file too, because the command that
it shows must start. It is the only thing that a run writes. A `[run].command` is the command's
own business: it gets no ini file, and `{propath}` gives it the text. A derived command in `gui`
mode takes `_progres.exe` of the worker command out and puts `prowin.exe` in its place, without
`-b`; with no worker command the program is `prowin.exe` (or `prowin32.exe` of a 32-bit
installation) and `_progres.exe` of `$DLC\bin`. Unix replaces the `oxabl` process with the
session. Windows cannot, so `oxabl run` starts the session as its child in a job that ends when
`oxabl run` ends, waits for the process (not for its standard handles: `prowin.exe` has a
window of its own), and exits with its code. Ctrl+C reaches the session and does not end
`oxabl run` first.

**A missing installation.** When the program of the command is not an executable file (on
the `PATH`, in `$DLC/bin`, or at the path given), the command stops with exit code 3 and one
line that names the program and says to install OpenEdge and set `DLC`, or to name the
command. `oxabl run --print-command` gives the same answer. A bare name that only `$DLC/bin`
holds is put in the command as its absolute path, so the command that is shown is the command
that starts.

`oxabl run [--root DIR] [--config-overlay FILE] [--mode MODE | --tool TOOL]
[--print-command [--json]] [PROGRAM]` starts the session, and the session replaces the
`oxabl` process: its terminal, signals and exit code are its own. `--print-command` starts
nothing and prints the variables that it adds and the command, as one shell line, or with
`--json` as `{"command", "env", "cwd", "mode", "program", "tool", "propath", "worker_root",
"program_at", "parameter_files", "warnings"}`. `worker_root` is `[build.workers].root`, or `null` when the project sets none. `program_at` lists the places in `command` where the program
name is, as `oxabl run` put it there: the word after the `-p` that it adds, or a word of
`[run].command` that is exactly `{program}` and comes right after a word that is exactly `-p`.
Any other `{program}` (`sh -e {program}`, `sh -c 'exec "$0"' {program}`) may be a file that a
shell or a wrapper runs, so it is not listed. `parameter_files` lists the files that `-pf` names,
as paths on this host. In text a character that a person cannot see (the Unicode categories Cc,
Cf, Zl and Zp, and the variation selectors) is written out as a `$'...'` string. A `[run].command` with a placeholder that is not `{root}`, `{propath}` or
`{program}` is a configuration error when the configuration loads. The VS Code
extension reads that document and starts the command in its own terminal
([vscode-extension.md](../vscode-extension.md#run-and-the-openedge-tools)).

### `[build.verify]`

```toml
[build.verify]
reads = true
imaging_budget = 30
sample = 0.02
```

`sample` is the part of the units that a [class signature](compile-key.md#the-class-entry) or a [schema key](compile-key.md#a-schema-key-per-unit) keeps which a build compiles all the same, to compare the r-code (the [sample check](compile-key.md#verification)): from `0` to `1`, rounded up to whole units. `0` turns the check off. A `ci` build refuses a value below the default with exit code 2.

`reads` turns on the private XREF and the read check ([cache.md](cache.md#verification)).
With `reads = false`, no cache write happens, in every mode. `imaging_budget` paces the
schema checks (V2): the next one starts no sooner than that many times the duration of the
last imaging after it ended, so the checks cost about 1 / (`imaging_budget` + 1) of the
build, and one always runs at the end ([cache.md](cache.md#the-pace-of-v2)). `0` starts one
whenever a set waits. The cache mode sets the policy that these keys feed
([cache.md](cache.md#the-verification-policy)); `--print-config` shows it as
`verification.mode`.

`batch_units` and `batch_interval` are ignored. Old files that set them still load, and the
build says that they have no effect.

### `[build.cache]`

```toml
[build.cache]
enabled = true
remote = true
idle_timeout = "30s"
local = ""
local_job_dir = ""
local_max_size = "20GiB"
```

| Key | Default | Meaning |
| --- | --- | --- |
| `enabled` | `true` | Both caches. |
| `remote` | `true` when `.oxabl/cache.toml` exists, else `false` | Use the remote cache. `true` without `.oxabl/cache.toml` is a configuration error. |
| `idle_timeout` | `30s` | A remote or local fetch with no progress for this long ends; the keys not yet reported are misses. |
| `local` | the user cache directory | Host path of the shared local cache, used only in `developer` mode. |
| `local_job_dir` | `""` | In `ci` and `read-only` modes, the per-job local cache directory. It must be absent or empty the first time (then oxabl marks it with `.oxabl-cache-job`); the workspace root, its ancestors, `$HOME` and `/` are refused; oxabl deletes only `v1/` beneath it at the start of each build. Empty means no local cache outside `developer` mode ([cache.md](cache.md#trust)). |
| `local_max_size` | `20GiB` | Eviction limit. |

There is no `[build.cache.remote]` table. The remote cache's own settings (`server`,
`cache`, `owner_keys`, `min_roster_version`) are in `.oxabl/cache.toml`, a file that the
oxabl-cache client owns and that the repository commits
([cache.md](cache.md#configuration-and-trust-root)). No oxabl file, overlay, flag or
environment variable can set `tenant`, `owner_keys` or `min_roster_version`; a trust
variable in the environment stops the build with exit code 2
([cache.md](cache.md#configuration-and-trust-root)).

## Environment variables

| Variable | Meaning |
| --- | --- |
| `OXABL_DLC_SOURCES` | Overrides `[workspace.sources].dlc`. Each client reads it once and passes it to the configuration resolution; the resolution reads no environment. |
| `OXABL_BUILD_CACHE_DIR` | Overrides `[build.cache].local`. Oxabl's own variables never use the client's `OXABL_CACHE_` prefix. |
| `OXABL_BUILD_OVERLAY` | A path, as `--config-overlay`. |
| `CI` | When set and `OXABL_CACHE_MODE` is not, the mode is `read-only` and the shared local cache is off ([cache.md](cache.md#trust)). |
| `OXABL_CACHE_MODE` | Read by the client (`ci`, `developer`, `read-only`); oxabl also reads it, because the shared local cache is on only in `developer` mode. CI systems that do not set `CI` must set it. |
| `OXABL_CACHE_SERVER`, `OXABL_CACHE_IDENTITY`, `OXABL_CACHE_TOKEN`, OIDC variables | Read by the client. Oxabl never reads a credential. |

Precedence for one key: CLI flag, then environment variable, then overlay, then
`oxabl.toml`, then the default.

## CLI flags

| Flag | Meaning |
| --- | --- |
| `--plan` | Print the plan; compile nothing; start no worker. |
| `--all` | With `--plan`, also list up-to-date units. In a build, also name every up-to-date unit and each skipped unit in the text; not with `--json`. |
| `--probe` | With `--plan`, start the pool to probe the environment. |
| `--files <path>...` | Treat these files as changed: with `--plan`, list the units that reach them; in a build, compile them as well. |
| `--since <rev>` | Treat the files changed since `<rev>` as changed. |
| `--json` | JSON plan, or JSON summary at the end of a build. |
| `--events` | JSON lines on stdout while the build runs; human output goes to stderr. |
| `--report <file>` | Per-unit results as JSON. |
| `--root <dir>` | Workspace root (default: the nearest `oxabl.toml` at or above the file of `--view` or `--check-syntax`, or the path of `--print-config`; else at or above the current directory). |
| `--config-overlay <file>` | Overlay file. |
| `--print-config [<path>]` | Print the effective configuration, with the source of each value, and stop ([below](#the-effective-configuration)). |
| `--workers <n>` | Overrides `[build.workers].count`. |
| `--schema-drift` | Compare the databases that a worker connects with the `.df` files of `[workspace.schema]` ([below](#schema-drift)). |
| `--physical` | With `--schema-drift`, compare the physical attributes too. |
| `--check-delta <delta.df>` | Load the delta into a scratch database and compile the programs it can affect ([below](#check-delta)). |
| `--database <ldb>` | With `--check-delta`, the database that the delta changes, when the configuration does not say. |
| `--no-cache`, `--no-remote-cache` | Turn off caches. |
| `--fail-fast` | Stop dispatch at the first failure. |
| `--wait-lock <seconds>` | Wait for the workspace lock. |

## Schema drift

`oxabl build --schema-drift [--json] [--physical]` starts one worker of the normal pool, sends
`DUMPDF` for each database that its handshake names (`worker-protocol.md`, "Dump and load"),
and compares the dumps with the configured `[workspace.schema]` files. It loads nothing, makes
no scratch database and needs no `[build.scratch]`. It runs in the umbrella crate
(`crates/oxabl/src/schema_drift.rs`), because `oxabl_build` does not depend on `oxabl_schema`.

- **By database.** When the schema files divide into databases
  ([multi-database.md](../multi-database.md#the-mode)), the dump of each database is compared
  with the files of that database, and the report names each table and sequence
  `database.name`. A table of the same name in two databases is two tables. A database with no
  file is not compared, which is a `note:` line on standard error. The handshake of the worker
  refuses (exit 2) a worker whose databases are not the listed ones, so no database with files
  goes uncompared.
- **Two unions.** Otherwise the dumps, in connection order, are one schema; the configured files, in
  their order, are another. `[workspace.schema]` lists files and does not say which database
  each one describes, so the databases are not compared one by one. A table or sequence of the
  same name in two databases cannot be compared through a union, which keeps one definition of it
  (a drift in the other database would be hidden, or the order of the files would make a false
  one). That is exit 2: the message names the object and its databases, and nothing is compared.
  A definition that two configured files of one comparison both hold is the same refusal.
- **The comparison** is `oxabl_schema::diff` with no rename hints, configured files first, and
  its output is that of `oxabl db diff` (`docs/design/schema-diff.md`) followed by a block that
  names the database of each reported table and sequence (`configured files only` for an object
  that no database has). `--json` adds `mode`, `databases` and `origin`.
- **Logical by default.** A dump holds storage (areas, buffer pools, encryption, LOB areas)
  that a project's `.df` may leave out, so the default drops the attributes of the physical
  class (`SchemaDiff::logical_only`; the class of each attribute is a row of
  `diff/attributes.rs`). `--physical` keeps them.
- **What a dump leaves out.** `dump_df.p ("ALL", ...)` writes no `HIDDEN` table, and a database
  whose tables it all leaves out dumps no sequence either (step PR). So a configured `HIDDEN`
  table is not compared, and the configured sequences are not compared when the dump holds no
  table at all and the files hold a hidden one. Each is a `note:` line on standard error. An
  attribute that the database does not store (`CATEGORY`, `CAN-READ`, `CAN-WRITE`) is never a
  difference, and a configured `SQL-WIDTH` is the `MAX-WIDTH` that the dump shows. A table with
  no `DUMP-NAME` in the files has its own name as the dump name, as the dump has. A field whose files leave out `POSITION`, `ORDER` or `MAX-WIDTH` has the value that the
  database gave it, and one with no `INITIAL` has the default of its type (`""`, `0`, `no`, `?`): neither is a
  difference. A value that the files state is compared as it is.
- **Fail closed.** A schema that did not load whole (an error, a directive that the loader
  does not apply, `SCHEMA0020`, or a duplicate definition in the configured files) makes no comparison: exit 2 for a configured file and exit 3
  for a dump. A dump that fails or a worker that ends is exit 3, and nothing is printed.
- **Exit codes.** 0 the same, 1 a difference, 2 no `[workspace.schema]` file, a configured file
  that did not load whole, an object that two databases both have (in the comparison of two unions), or no connected database, 3 a worker that did not start or a dump
  that failed, 130 cancelled.
- The dumps are written to `<state>/schema/<id>/` (private, removed when the command ends).

It combines with `--json`, `--physical` and `--root`, `--config-overlay`; any other mode is exit 2.

## Check delta

`oxabl build --check-delta <delta.df> [--database <ldb>] [--json]` asks what a delta `.df` breaks,
with the compiler's own answer. It needs `[build.scratch]` (above), at least one `[workspace.schema]` file and a
worker command. **Unix only:** elsewhere it is exit 2. It runs in the umbrella crate
(`crates/oxabl/src/check_delta.rs`).

1. **What changes.** The model loads the configured files, and then the configured files and the
   delta. When the delta is one of the configured files (`[workspace.schema].delta` is usually
   one), the first load holds the files before it, the second holds the files as they are
   listed, and each file is loaded once. `oxabl_schema::diff` of the two, with no rename hints,
   gives the names that the delta touches. A delta that the model does not load whole is exit 2:
   an error, `SCHEMA0020`, or a duplicate definition (`SCHEMA0010`, `SCHEMA0011`: the model keeps
   the last one, and a real load refuses it). A delta that changes nothing in the model is still
   loaded by OpenEdge, and no program is compiled: only the load says that it loads.
2. **What can be affected.** `oxabl_pipeline::schema_impact::affected` over the dependency graph
   of the workspace: the dependents of each changed table and sequence, and the dependents of
   each table that starts with the first character of a new table name (an upper bound: with no
   usage index an added name can make an abbreviated use ambiguous). Every file that the graph
   could not read in full (an unresolved include, a recovered parse, an unreadable file) is a
   root too, because it can use any name; the report says how many roots are there for that
   reason. More than 2,000 roots is exit 2: narrow the delta.
3. **The load.** One scratch database is made for the run, and one scratch worker connects it
   alone. Each configured file, in order, and then the delta, are copied to
   `<state>/schema/<id>/` and sent with `LOADDF`. A load that OpenEdge refuses is exit 1: the
   report names the file and gives the text of the error file, and nothing is compiled.
4. **The compile.** The worker runs the `syntax` view (`ViewKind::CheckSyntax`) for each root,
   with the build's PROPATH and compile options. No r-code is written and no cache is read. A
   program has the messages that the compiler gives it against the changed schema.
5. **The end.** The worker is stopped, and the scratch directory and the schema directory are
   removed, also after a failure or a cancel.

**Several databases.** When the schema files divide into databases
([multi-database.md](../multi-database.md#the-mode)), the steps above run for each database:

- The model loads each database alone, without and with the delta, and pairs the two by name.
  The changed names are `database.name`. The configured delta of a database
  (`[workspace.schema].delta`) is the last of its files.
- The delta belongs to the databases whose files hold it, or else to the database that its
  stem names. When neither says, `--database <ldb>` names it (a file outside
  `[workspace.schema] files` has no entry of `[workspace.schema.database]`). `--database` that differs from that, or that
  names no database, is exit 2, and so is `--database` in a project whose files do not divide.
  A delta of a file with several databases loads into each of them.
- One scratch database is made for each database, each is loaded with its files (and the delta
  in the databases of the delta), and the one scratch worker connects all of them in the order
  of `[workspace.preprocessor].databases` (`{db:<name>}` in `[build.scratch].command`), because
  `DICTDB` and the names that are built at run time follow that order.
- A listed database with no schema file is exit 2: `--check-delta needs a schema file for each
  database of [workspace.preprocessor] databases: audit has none`. An empty scratch database in
  its place would fail every program that names its tables, and leaving it out would move
  `DICTDB` and the order.

- **Exit codes.** 0 the delta loads and every root compiles, 1 OpenEdge refused a load or a
  root has an error, 2 no `[build.scratch]` keys, no `[workspace.schema]` file, a delta or a
  configured file that the model does not load whole, more than one database in a project whose
  files do not divide, a refusal of "Several databases" or a scratch database under another
  logical name than the configured one, more than 2,000 roots, or a system that is not
  Unix, 3 a worker that did not start or ended, or a scratch database that could not be made,
  130 cancelled.
- **`--json`** has `ok` and `roots`, each with `unit`, `ok`, `unanalysed` (the reason, or
  `null`) and `messages` (`severity`, `number`, `file`, `line`, `column`, `text`); a refused
  load has `load` (`file`, `error`, and `database` when there are several) and no roots.
- **One database.** In a project whose files do not divide, every file loads into one scratch
  database under one logical name. When `[workspace.preprocessor].databases` names more
  than one, it is exit 2 before a scratch database is made. When it names one, the scratch worker
  must connect its database under that name (add `-ld <name>` to `[build.scratch].command`), or
  it is exit 2 before any load: a program that names `<name>.<table>` would otherwise fail to
  compile, and the report would blame the delta.
- **What it does not say.** A program that is not a root is not compiled, so a break that the
  affected set misses is not found. The set fails closed for every unknown that the graph
  names, and it is the same set that `oxabl/whatIf` uses.

It combines with `--database`, `--json`, `--root` and `--config-overlay`; any other mode is exit 2.

## The overlay

`--config-overlay <file>` (or `OXABL_BUILD_OVERLAY`) names a TOML file with the same schema.
Oxabl merges it over `oxabl.toml`: tables merge key by key, and an array or a scalar in the
overlay replaces the value. The merged document is then parsed strictly. The overlay may
set only `[workspace]` `name`, `[workspace.sources]`, `[workspace.preprocessor]`,
`[workspace.schema]`, the `[build]` tables and `[run]`; any other table (`[workspace.lint]`,
`[workspace.style]`, a misspelled table) or unknown key is exit code 2, and the error names
the file and the key. When the root has no `oxabl.toml`, the overlay is the whole
configuration, `--root` is required (root discovery looks for `oxabl.toml`), and the overlay
must set `[workspace] name`. Relative paths in the overlay are relative to the root. An
error in the merged document names both files; serde gives no line number for it, because
the merged document has no source text.

Two kinds of key are refused, in the overlay **and** in `oxabl.toml`, with exit code 2:

- **Secret-looking keys.** A key whose name, with `-` and `_` removed and in any case,
  contains `password`, `passwd`, `secret`, `token`, `apikey`, `privatekey`, `accesskey` or
  `credential`, at any depth. It matters most for `[build.workers.env]`, whose keys are
  free. The error never prints the value. The keys below `[workspace.schema]` and
  `[workspace.lint]` are names of the project (a class of fields such as `credential`, a rule,
  a table) and are not judged.
- **Trust keys.** `tenant`, `cache`, `owner_keys` and `min_roster_version` in
  `[build.cache]`, and any `[build.cache.remote]` table. The message says that only
  `.oxabl/cache.toml` sets them ([cache.md](cache.md#configuration-and-trust-root)).

The overlay exists for machine-specific values (worker command, DLC sources, cache
directory) and for a wrapper that generates them per run. A repository commits
`oxabl.toml`; a wrapper writes the overlay. `docs/build-wrapper.md` is the guide for wrapper
authors and `docs/build-output.md` documents every event and the report.

## The effective configuration

`oxabl build --print-config` prints every setting of `[workspace]` `name`, `sources`,
`schema`, `preprocessor` and of `[build]`, sorted by key, with its value and its source:
`flag --workers`, `flag --no-cache`, `flag --no-remote-cache`, `environment
OXABL_DLC_SOURCES`, `environment OXABL_BUILD_CACHE_DIR`, `overlay`, `oxabl.toml` or
`default`. An unset value shows `(unset)`. With `--json` it prints one JSON document with the
same values and sources. `[workspace.lint]` and `[workspace.style]` are not shown, because a
build does not read them. It stops before any lock, worker or store write, and it cannot be
combined with `--plan`, `--probe`, `--all`, `--files`, `--since`, `--events`, `--report`,
`--fail-fast` or `--wait-lock` (exit code 2).

With a path (`--print-config <path>`), it prints the configuration that `oxabl check <path>`
and `oxabl format <path>` use: the workspace is the one of the nearest `oxabl.toml` at or
above the path, and no overlay is read (`OXABL_BUILD_OVERLAY` is ignored, and
`--config-overlay` is a usage error). With no `oxabl.toml` at or above the path it exits 2 and
says that the two commands use the defaults.

## Event stream

With `--events`, each line on stdout is one JSON object. Paths are canonical.

```json
{"event":"build-started","build":"01JC0Z3R6P0B4M6X3V8H1N2K5Q","format":1,"kept_messages":true,"units":20614,"rebuild":42,"workers":8}
{"event":"message","path":"gl/trial.p","type":"warning","number":214,"file":"gl/trial.p","row":40,"column":3,"text":"..."}
{"event":"unit-up-to-date","path":"gl/trial.p"}
{"event":"unit-fetched","path":"ar/post.p","cache":"local"}
{"event":"unit-started","path":"ar/close.p","worker":3}
{"event":"message","path":"ar/close.p","type":"warning","number":214,"file":"ar/close.p","row":12,"column":5,"text":"..."}
{"event":"unit-finished","path":"ar/close.p","status":"ok","ms":812}
{"event":"worker-lost","worker":3,"reason":"timeout","unit":"ar/slow.p"}
{"event":"summary","compiled":30,"fetched":11,"failed":1,"skipped":0,"exit":1}
```

The events are `build-started`, `unit-started`, `message`, `unit-finished`, `unit-fetched`,
`unit-up-to-date`, `worker-lost` and `summary`. `unit-up-to-date` and the `message` events
before it come for an up-to-date unit whose last compile gave messages, with no
`unit-started`; `build-started` says `kept_messages` when the stream does this.

The object shape has a `format` field in `build-started` (`1`). The format does not change
for an addition: new fields, new event kinds and new `status` values of a report unit can
appear in a format, and a reader skips what it does not know. A change to the meaning of an
existing field is a new format. A reader must not count `units` of the report as the rebuild
set, nor `message` events as the messages of a build that compiled: a unit that is up to date
or fetched gives the messages of the compile that made it.

## The handover from the downstream build tool

The downstream build tool becomes an environment wrapper. Per build, it:

1. finds the workspace root;
2. finds or starts the container, and the databases, for the workspace;
3. mirrors the OpenEdge include sources out of the container once per OpenEdge version, and
   passes the host directory as `[workspace.sources].dlc`;
4. writes an overlay with:
   - `[workspace.sources].include_paths` and `root_relative_include_paths`: its PROPATH,
     with root-relative, `$DLC/` and `$LIB:` entries only, and `[build.libraries]` for each
     third-party library at its path in the container;
   - `[workspace.preprocessor]`: `proversion` and `databases` (logical names in connection
     order), and `[workspace.schema].files` (the `.df` dumps for the analysis);
   - `[build.workers]`: `command` (its container exec and `.pf`), `root` (the root inside
     the container) and `count`;
   - `[build]`, `[build.outputs]`, `[build.compile]`: its output directories and options;
   - `[build.cache]`: its local cache settings; the remote cache settings stay in the
     repository's `.oxabl/cache.toml`, and the mode and credentials go in the environment;
5. runs `oxabl build --root <root> --config-overlay <file> --events --report <file>`, shows
   the events in its own interface, and keeps the report.

What stays in the wrapper: container and database lifecycle, its own commands and user
interface, the mapping from its work items to workspaces, and any environment-specific
PROPATH rules (it expresses them as `include_paths` and `root_relative_include_paths`).

What leaves the wrapper: the dependency graph and its stores, closure hashing, the
scheduler, the worker pool and the worker program, the retry pass, crash and orphan
handling, and the drift check (oxabl has one source of truth, so it has nothing to drift
from).

Oxabl reads none of the wrapper's state. The first `oxabl build` in a workspace analyses
everything and compiles every unit that has no output record, unless the local or the
remote cache has its key.
