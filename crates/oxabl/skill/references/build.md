# oxabl build

Read this when you must compile ABL, read a build's results, or set up `[build]` in `oxabl.toml`.

## What it needs

- An `oxabl.toml` at the workspace root: `--root DIR`, else for `--view` and `--check-syntax` the nearest one above the file, else the nearest one above the current directory.
- `[build.workers].command`: the command that starts one batch OpenEdge session. oxabl fills in `{root}` and `{program}`.
- `[build].output = "DIR"` for r-code, or `[build].rcode = "beside-source"`. Not both.
- OpenEdge (an AVM) the command can start: on the host or in a container.

```toml
[workspace]
name = "acme"

[build]
rcode = "beside-source"

[build.workers]
command = ["_progres", "-b", "-q", "-pf", "build.pf", "-p", "{program}"]
unit_timeout = "10m"
```

Never put passwords in `oxabl.toml`; use the project's existing `.pf`.

On Windows the command starts `_progres.exe`, and `[workspace.preprocessor]` must set `opsys = "WIN32"`: the default is `UNIX`, and the build stops with `the analysis and the worker disagree on predefined names` while the two differ.

A class that the runtime loads by its configuration (a PASOE web handler) and that no code names has no package and sits in a directory that is not on the PROPATH, so `oxabl build` skips it with `package-root-not-on-propath: <dir>`. List it to compile it from its own directory:

```toml
[workspace]
name = "acme"

[build]
entry_classes = ["web/OrderHandler.cls", "web/auth/LoginHandler.cls"]
```

Each entry is the exact path of a `.cls` file relative to the root, written with `/` (no glob). It is your word that no code names the class: `oxabl build` and `oxabl build --plan --probe` exit 2 and name the entry when the list is wrong (no such file, excluded, a name with a package, a name that is not the file name) or when a unit, an unresolved class name or another unit's r-code contradicts it. An unlisted class stays skipped.

A program that uses a database alias made at run time (`CREATE ALIAS`) compiles only when the alias exists, and a `.pf` cannot make one. Set `[build.workers].startup = "tools/startup.p"`: each worker runs that program once before its first compile. The path is relative to the root. A program that fails, or prints an error message (also one it handles itself), stops the build with exit 2 and its messages; use `NO-ERROR` for an error it must ignore. The worker runs a private copy of the program, made in `<state>/startup` (mode 0700), never a `.r` beside it; the copy has the extension of the file, so a `.r` program runs as r-code. A change of the program, or of a file it includes, rebuilds every unit. A program that the startup program `RUN`s is not in the key and its `.r` may run, so a `.p` startup program with a `RUN` of a program file, or one that oxabl cannot read whole, gives no key (`startup-untracked`). A program that changes after the worker read it gives no key in that build (`startup-changed`).

## No OpenEdge available

`oxabl build` exits 2 with `oxabl build needs a worker command` when `[build.workers].command` is unset, and 3 when no worker can start. Do not write a worker command you cannot test. Instead:

```sh
oxabl check src/orders/post.p
oxabl build --plan --files src/orders/post.p
```

Then tell the person the code was checked but not compiled, and which units the plan says must rebuild. `check` finds syntax and semantic errors without OpenEdge; it is not the ABL compiler.

## Commands

```sh
oxabl build --print-config
oxabl build --plan --files inc/ledger.i
oxabl build --plan --since origin/main --json
oxabl build --probe
oxabl build
oxabl build --report build-report.json
oxabl build --json
oxabl build --events --fail-fast
oxabl build --check-syntax src/orders/post.p
oxabl build --view listing src/orders/post.p
oxabl build --view xref --json src/orders/post.p
```

- `--print-config`: the effective settings, each with where it came from (flag, environment, overlay, `oxabl.toml`, default). Run it first when a setting looks wrong. `--print-config PATH` shows what `check PATH` and `format PATH` read, without an overlay.
- `--plan`: list the units a change reaches, and why. Compiles nothing, starts no worker. A plan lists each unit that no build compiled as `new` and, after a build, what changed since. Name a change with `--files PATH...` or `--since REV` (needs git; committed, staged, unstaged and untracked files): each unit that the change reaches has a `named` reason, also while it is `new`. `--all` adds the up-to-date units.
- `--probe`: start the workers and print the environment and database schema identity. Use it to test a new `[build.workers].command`.
- `build` alone compiles every unit that changed since its last recorded result (it refreshes the graph from the working tree). `--since` works only with `--plan`; `--files` treats files as changed in a plan and in a build. Failed units are retried once.
- `--check-syntax FILE` asks the real compiler for the messages of one file and makes no r-code, so it is safe in any state of the workspace. `--view listing|debug-list|xref|xref-xml|preprocess FILE` prints one output of that compile. A message in an include names the include file. `--stdin` compiles the text on standard input as the text of FILE. Both need `[build.workers].command`; exit `1` when the compile had an error.
- `--fail-fast` stops at the first failure. `--no-cache` skips the compile caches. `--workers N` overrides the worker count.
- A second build in the same workspace exits 3 while the first holds the lock; `--wait-lock SECONDS` waits instead. Do not use `--yield` (it is for editors).

Plan output (`reason` is the first that applies: `new`, `named`, `source-changed`, `dependency-changed`, `closure-changed`, `failed`, ...):

With `--probe`, a unit can stay unchanged although a class it uses changed. `--all` then shows `same class signature: <class>`. The unit compiles against the declarations of the class, and they did not change. A build compiles a sample of these units (`[build.verify].sample`, default 0.02; `sample` in the report) and compares their r-code. `error[class-signature-mismatch]` means that one differed: the build compiled them all again, and a `ci` build fails. Report it to the oxabl project and set `[build].class_key = "source"` until it is fixed.

A compile key holds only the tables and sequences that its unit can name, where OpenEdge proves it (12.8.9 on Linux x86-64, PROGRESS databases that the `.df` files of `[workspace.schema]` describe). Elsewhere it holds the whole schema, and `schema_key_reason` in the plan says why. After a schema change `--probe --all` shows `same part of the schema` for a unit that stays. A build compiles a sample of these units too. `error[schema-key-mismatch]` means that one differed: report it and set `[build].schema_key = "whole"` until it is fixed.

```text
rebuild    src/update.p  named: inc/defs.i
1 to rebuild, 1 unchanged, store generation 1
```

## Exit codes

| Code | Meaning |
|---|---|
| 0 | Everything compiled or came from a cache, or a plan, probe or config was printed. |
| 1 | A unit failed to compile after the retry. |
| 2 | Usage or configuration error: no worker command, no output setting, unknown key, an output directory oxabl does not own, workers that disagree. Nothing compiled. |
| 3 | The store, the workspace lock or the workers could not be used. Nothing compiled. |
| 130 | Cancelled by a signal. |

## Reading the results

- Text (default) on stdout: one line for each unit the build touched, `<what> <unit>` with `<what>` in 10 columns (`compiled`, `fetched`, `failed`, `not run`, `up to date`), sorted by unit, and one line `skipped N, see --all` when units are skipped. Below a unit, one line per compiler message,
  `  <error|warning> <number> <file>:<row>:<column>: <text>`. The counts come last: `compiled N, failed N, ..., N up to date, N warnings in 1.2s`.
- A warning stays: an up-to-date unit, or a unit from a cache, is listed as `up to date` or `fetched` with the messages of the compile that made its r-code, until a compile no longer gives them.
- `--quiet` lists only failed and not-run units and units with messages. `--all` also lists every up-to-date unit and each skipped unit with its reason; it is a usage error with `--json` in a build.
- Each build also writes its text to `.oxabl/build/logs/<build id>/build.log` and `.oxabl/build/logs/latest.log` (the report's `log` field names the first).
- `--json`: the report as one JSON document on stdout (with `--plan`, the plan; with `--probe`, the probe).
- `--report FILE`: the same report written to a file; works with any output.
- `--events`: one JSON object per line on stdout while the build runs, human text on stderr. Not combinable with `--json`.

Report fields: `exit`, `summary` (`compiled`, `fetched`, `failed`, `skipped`, `not_run`, `up_to_date`, `warnings`, ...), `log`, and `units[]` with `path`, `status` (`ok`, `fail`, `skipped`, `not-run`, `up-to-date`), `reason`, `messages[]` (`type` `warning`|`error`, `number`, `file`, `row`, `column`, `text`). A message's `file` can be an include. Row and column `0` mean no position. An up-to-date unit is listed only when it has messages.

Events: `build-started`, `unit-started`, `message`, `unit-finished` (`status` `ok`|`fail`), `unit-fetched`, `unit-up-to-date`, `worker-lost`, `summary` (last, with `exit`). The `message` events of a unit come before its `unit-finished`, `unit-fetched` or `unit-up-to-date`.

## Files it writes

The graph and state go to `[build].state` (default `.oxabl/build`), also on `--plan`. Keep it out of commits. `.oxabl/cache.toml`, if present, is the project's remote-cache setting and belongs in the repository.

Docs: https://docs.oxabl.org/toolchain/commands/build/

## Remove r-code with no source

`oxabl clean` needs no OpenEdge. It reads no r-code content.

```sh
oxabl clean                 # list the r-code with no source; change no file of the project
oxabl clean --stale --json  # also r-code older than its source or an include
oxabl clean --remove        # remove the files of the last list
```

- Show the person the list and ask before you run `--remove`. It deletes files, and tracked r-code is like any other.
- The list has `candidates` (with `reason` `orphan` or `stale`, and `input` for `stale`) and `not_judged` (with the reason: `unknown-source`, `unresolved-include`, `parse-recovered`, `incomplete-preprocessing`, `off-propath`, `empty-entry` (an entry of `include_paths` is not there or holds no file, so no r-code is an orphan), `source-elsewhere`, `outside-root`, `link`, `not-unicode`, `unreadable`). A file that is not judged is never removed.
- `--remove` removes a listed file only while its reason, size, time and bytes are the listed ones. It prints what it `removed`, what it `kept` and why, and the `new` candidates, which stay. With no list it exits 2: run `oxabl clean` again.
- Name directories of delivered r-code (r-code with no source by design) in `[workspace.sources].rcode_only`. `$DLC`, the r-code of `oxabl build` and r-code outside the root are never removed.
- A checkout sets the times of its files, so `--stale` can be wrong after one.
- Exit codes: `0` a list or a removal, `2` usage or configuration error, `3` a file cannot be removed or a build holds the workspace.

## Run a program

`oxabl run` starts an OpenEdge session with the settings of the project, for a person: the command of `[build.workers]` (its `.pf` connects the databases, its `env` is added), and a PROPATH of the r-code directory and `include_paths`. A `[run]` table holds what differs. It needs OpenEdge; without it the command exits 3 with one line. Do not start a session for a person unless asked, because it may use a license seat and the databases.

```toml
[workspace]
name = "acme"

[run]
mode = "batch"
startup = "main.p"
parameters = ["-param", "demo"]
```

```sh
oxabl run --print-command --json src/orders/post.p
oxabl run --print-command --tool dictionary
oxabl run --mode character src/orders/post.p
```

- `--print-command` shows the command and its added environment and starts nothing; `--json` gives `command`, `env`, `cwd`, `mode`, `program`, `tool`, `propath`, `program_at`, `parameter_files` and `warnings`. Use it to see what a run would do. A warning says that the r-code which the PROPATH reaches first is older than its source: run `oxabl build` first.
- `--tool dictionary|editor|proenv|appbuilder` opens an OpenEdge tool. On Windows the Data Dictionary and the Procedure Editor are the graphical tools and `[run].mode = "gui"` starts `prowin.exe`; the AppBuilder runs only on Windows. On Windows the PROPATH is comma-separated and a generated ini file passes it to the client.
- `[run].command` replaces the derived command (placeholders `{root}`, `{propath}`, `{program}`).

## Schema drift

`oxabl build --schema-drift` asks whether the databases that a worker connects still match the `.df` files of `[workspace.schema]`. One worker dumps each connected database (`prodict/dump_df.p`), and oxabl compares the dumps, in connection order and as one schema, with the configured files, as one schema (with schema files that divide into two or more databases, each dump with the files of its database). It loads nothing into a database. It needs `[build.workers].command` and at least one `[workspace.schema]` file.

```sh
oxabl build --schema-drift
oxabl build --schema-drift --json
oxabl build --schema-drift --physical
```

- The lines are those of `oxabl db diff` (`+ table t`, `- field t.f`, `~ field t.f: FORMAT "x(8)" -> "x(10)"`): the first schema is the configured files, so `+` is in a database and not in the files, and `-` is in the files and not in a database. A last block, `databases`, names the database of each reported table and sequence, or `configured files only`.
- The default compares logical attributes. `--physical` adds areas, buffer pools, encryption and LOB storage, which a dump holds and a project's `.df` may leave out.
- `--json` is the JSON of `oxabl db diff` with `mode` (`logical` or `physical`), `databases` and `origin` (the databases of each reported object).
- A table of the same name in two databases cannot be compared as one schema: exit `2`, and the message names both databases.
- With schema files that divide into databases, each table and sequence is `database.name`, a table of one name in two databases is two tables, and a database with no file is a stderr `note:` and is not compared.
- A `HIDDEN` table of the configured files is not compared (a dump of all tables leaves it out), and a stderr `note:` says so. `CATEGORY` and the `CAN-READ` and `CAN-WRITE` permissions are not stored by a database and are never a difference.
- Exit `0` the same, `1` a difference, `2` no `[workspace.schema]` file, a configured file that does not load whole, or a worker that connects no database, `3` a worker that could not start or could not dump a database (nothing is compared), `130` cancelled.
- The worker start checks that the names of the configured files and the connected databases agree (set `[workspace.preprocessor].databases` when a file name differs from the database name); a disagreement is exit `2` before any dump.

## Check a delta

`oxabl build --check-delta <delta.df>` asks what a delta `.df` breaks, and the compiler answers. It makes a scratch database for the run, loads the `[workspace.schema]` files and then the delta into it, and compiles against it the programs that depend on what the delta changes, with the messages of the compiler and no r-code. It needs `[build.scratch].create` and `[build.scratch].command` (both required; Unix only), a worker command and at least one `[workspace.schema]` file. With schema files that do not divide into databases it checks a project of one database: with `[workspace.preprocessor].databases` naming more than one it is exit 2, and with one the scratch worker must connect under that name (`-ld <name>` in `[build.scratch].command`).

```toml
[workspace]
name = "acme"

[workspace.schema]
files = ["schema/base.df"]

[build.scratch]
create = ["prodb", "{db}", "empty"]
command = ["_progres", "-b", "-q", "-db", "{db}", "-1", "-p", "{program}"]
```

```sh
oxabl build --check-delta delta.df
oxabl build --check-delta delta.df --json
```

- The programs are the dependents of each changed table and sequence, and every file that oxabl could not read in full (an unresolved include, a recovered parse): such a file can use any name. More than 2,000 is exit `2`; narrow the delta.
- With schema files that divide into databases, the run makes one scratch database for each, and `[build.scratch].command` connects them in the order of `databases`, each as `"-db", "{db:<name>}", "-ld", "<name>", "-1"`. `create` runs once for each and may use `{ldb}`. Every listed database needs a schema file.
- A delta that is one of the schema files changes the databases of that file. Any other delta changes the database that its file name gives (`ledger.df`); when the name gives none, use `--database <name>`.
- A delta that changes no object is exit `0` and compiles nothing.
- A load that OpenEdge refuses is exit `1`, with the file and the text of the error file; nothing is compiled.
- A compile error is exit `1`: `error <number> <file>:<line>:<column>: <text>`. `--json` has `ok` and a `roots` list with each unit's `messages`.
- The scratch database, its directory and the `.df` copies are removed when the run ends, also after a failure. A scratch directory of an earlier run that no process holds is listed on stderr and removed.
- `.df` files load only into this scratch database, never into a database of the project. The worker for it connects the scratch database alone, and its logical name is whatever `command` gives it (`-ld <name>` sets one).
- Exit `2` for a missing key of `[build.scratch]`, no `[workspace.schema]` file, a delta or configured file that does not load whole, or Windows; `3` for a worker or the scratch database that could not be made; `130` cancelled.
