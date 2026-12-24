---
name: oxabl
description: Lint, format, analyse and compile Progress ABL (OpenEdge 4GL) code with the oxabl CLI. Use whenever you read, edit, review or refactor ABL source (.p, .w, .cls, .i, .v files) in an OpenEdge or Progress project; See its database effects (which tables a program reads, writes or locks), compile or build it with an OpenEdge AVM; or to set up oxabl.toml, include paths, a .df schema or a lint baseline.
metadata:
  oxabl-version: dev
---

# oxabl

`oxabl` checks, formats, explains and builds Progress ABL. Only `build` and `run` need OpenEdge. Run `oxabl <cmd> --help` when a flag is unclear: it is the reference.

## After you edit ABL

Before you edit a file, record what it already has, so you can tell your findings from old ones:

```sh
oxabl check src/orders/post.p --json
oxabl format src/orders/post.p --check
```

After the edit, run `check` again and fix the findings your change added. Stop when `check` exits 0, or when it reports only the findings it reported before. Do not fix old findings unless the task asks. Run `format` on the file only when `format --check` passed before your edit (the project keeps it formatted) or the person asks; else it puts unrelated layout changes in the diff. Do not format files or apply fixes from check if the users `oxabl.toml` has diagnostics and formatting turned off.

```sh
oxabl format src/orders/post.p
```

- `format` and `check` take **one** path: a file or a directory (with none, `check` and `format --check` take the whole project). Run them once per changed file. Do not pass a directory the task did not touch: `format` rewrites every `.p/.w/.cls/.v` under it.
- `format` only fixes layout (indentation, blank-line runs, comment placement, keyword case when the style asks). It never wraps long lines or moves code.
- A file that does not parse is left unchanged and `format` still exits 0 (`file has parse errors; left unchanged`). Always run `check` after it.
- `check` exits `0` clean, `1` on any finding (even `hint`), on format drift or a file it could not analyse, `2` on a usage or `oxabl.toml` error.
- Read `diagnostics[]` in the JSON: `code`, `severity`, `message`, `help` (when present), `path`, `start.line`, `start.column`. `format.drifted` lists files `oxabl format` would change. `failures` lists files it could not analyse. `preproc` holds include problems; they do not change the exit code.
- Fix the code, not the gate: do not set a rule to `off` or add a baseline entry to make your own change pass.

Text output looks like this:

```text
src/update.p:2:17: warning[LINT0002]: unused variable `iUnused`
    2 | DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.
src/update.p:4:10: warning[LK001]: the `FOR` phrase reads `Customer` with no lock phrase, so it takes SHARE-LOCK, the default
    4 | FOR EACH Customer WHERE Customer.Balance > iLimit:
  help: The record is changed later in its scope: add `EXCLUSIVE-LOCK`, the lock the change takes.
```

Rule codes by prefix: `PARSE` syntax, `PREPROC` preprocessor and includes, `SEM` semantic, `SCHEMA` the `.df` files, `LINT` core rules (always on), `TX` `LK` `DB` `HD` `NL` `CL` opt-in strict groups. Look a code up in `references/rules.md`.

## Before you change a program or a table

See what the program does to the database: reads, creates, updates, deletes, lock modes, loop shape, index choice, and what its `RUN` targets do.

```sh
oxabl explain src/orders/post.p
oxabl explain src/orders/post.p:120 --json
oxabl explain --calls src/orders/Orders.cls
```

`:120` picks the innermost procedure, function or method at that line of the file. Lines in the output are expanded lines (after includes). A unit marked `partial` may miss effects; its reasons say why.

`--calls` shows how the routines of one file are connected: what each calls, who calls it, and the shared buffers and temp-tables it touches. Use it before you split a large class or program. Details of both: `references/explain.md`.

To see what a change of a `.df` schema did, compare the two versions (files or folders). Exit `1` means they differ; `references/schema.md` has the output:

```sh
oxabl db diff db/old.df db/new.df
```

To list the units a change to an include or class reaches (no OpenEdge, no compile; needs an `oxabl.toml`):

```sh
oxabl build --plan --files src/inc/ledger.i
```

To find code that nothing calls (internal procedures, functions, public and protected members):

```sh
oxabl unused
oxabl unused src/orders/post.p --json
```

A row says `nothing calls it`, or that the answer is incomplete and why (`RUN VALUE`, `DYNAMIC-INVOKE`, an override, a `SUBSCRIBE`). Do not delete an incomplete row without reading each reason. A file that oxabl cannot read can call any of them, so no row says it: a note of the report, and `unread_files` in `--json`, give the count of such files and the first of them. No row knows the callers outside the workspace either, so ask before you delete anything that another application can call. `[workspace.unused]` (`entry_files`, `entry_names`) leaves known entry points out.

To read the API of a workspace (classes and their members, procedure parameters, internal procedures, shared definitions, temp-tables and datasets with `LIKE` resolved, doc comments) as one JSON document:

```sh
oxabl doc --json --out api.json
oxabl doc --json src/orders
```

`routes` of the document lists the HTTP routes to the code, with the class and the `Handle<Verb>` method that serve each. They come from `*.handlers` files and, when `[routes]` of `oxabl.toml` names them, from `openedge.properties` handler lines and `[[routes.convention]]` patterns:

```toml
[workspace]
name = "shop"

[routes]
properties = ["conf/openedge.properties"]

[[routes.convention]]
program = "web/{path}.p"
uri = "/cgi/{path}"
```

A route with `complete: false`, or an entry of `route_problems`, means that the list does not say all: do not conclude from it that a URL has no handler.

An item with `complete: false` is not seen whole, and `incomplete` says why: do not treat its lists as all there is. The document of a large workspace is hundreds of megabytes, so write it with `--out` and filter it (`jq`); do not read it into the conversation.

## With an MCP host

When the host has the oxabl MCP server registered, its tools (`check`, `definition`, `references`, `hover`, `outline`, `workspace_symbols`, `explain`) answer the same questions as the commands above, by file and position, and read the editor's unsaved text. Prefer them to a grep for a name's uses. Register the server (`oxabl mcp`) as `references/mcp.md` shows.

## Compile

`oxabl build` compiles in dependency order on OpenEdge workers. It needs `[build.workers].command` and `[build].output` (or `rcode = "beside-source"`) in `oxabl.toml`, and an OpenEdge install that command can start. `build` runs natively on Windows too, with the workers in job objects that end with the build. The remote build cache is the one part that is Unix only for now.

```sh
oxabl build --print-config
oxabl build --plan --since origin/main
oxabl build --report build-report.json
```

Exit codes: `0` compiled (or plan printed), `1` a unit failed to compile, `2` usage or configuration error, `3` store, lock or workers unusable, `130` cancelled. A build compiles every unit changed since its last result; `--files` and `--since` only work with `--plan`. With no worker command it exits 2 and says so. Then do not invent one: run `oxabl check` and `oxabl build --plan`, and say the code was not compiled. Details, `--json`, `--events`: `references/build.md`.

## Configuration

- `check`, `format`, `explain` and `build --view`/`--check-syntax`/`--print-config` use the nearest `oxabl.toml` at or above the path you pass. With no path, `check`, `format --check` and `build` use the nearest one above the current directory (`--root` has priority for `build`). `oxabl build --print-config <path>` shows what `check <path>` reads. Relative paths in it are relative to its directory.
- With no `oxabl.toml`, defaults apply: no include paths, no schema.
- A new `oxabl.toml` needs `[workspace]` with `name = "..."`; without it every command exits 2 (`missing field name`).
- No `oxabl.toml` yet: `oxabl init` writes one. It imports an `openedge-project.json` or a `.propath` when the project has one, and else scans the directory. Read its stderr: it lists what it did not import. It never overwrites a file without `--force`.
- `-I DIR` (repeatable) adds include directories before `[workspace.sources].include_paths`. `--schema PATH` (a `.df` or a directory of them) replaces `[workspace.schema].files`.
- `oxabl.toml` is strict: an unknown key is a config error (exit 2), and the error lists the valid keys. `oxabl schema` prints its JSON Schema.
- `[workspace.lint]` `enable = ["strict"]` or one group (`strict.locks`, ...) turns on strict rules; `rule-name = "off"|"hint"|"info"|"warn"|"error"` sets one rule. `[[workspace.lint.overrides]]` scopes settings to globs.
- Legacy code with many findings: record a baseline once, then gate on new findings only.

```sh
oxabl init --dry-run
oxabl init
oxabl schema
oxabl check src --baseline oxabl-baseline.json --update-baseline
oxabl check src --baseline oxabl-baseline.json
```

Only update a baseline when the person asks; it hides findings. The one exception: after you fix baselined findings in a project with the ratchet (`--ratchet`, or `[workspace.baseline] ratchet = true`), `--update-baseline` removes their entries. Check that it added none.

## Pitfalls

- Missing include paths give `PREPROC007 unresolvable include` and then false `LINT0001 undefined symbol` for everything the include declares. Fix the include path, not the code. `PREPROC007` alone does not fail `check`: read stderr or the JSON `preproc` array, not just the exit code.
- Without a schema, `LINT0003` (unknown field) and most strict rules on database tables (e.g. `LK001`, `TX001`, `DB001`, `NL003`) stay silent, and `explain` cannot pick indexes. A clean `check` with no schema says nothing about field names.
- `check DIR` checks `.i` files only for context-free strict rules. A file you name is always checked, whatever its extension; an `.i` is then a fragment (no unused-variable rules). `--include-findings` reports findings inside includes per including program.
- `oxabl build --plan` writes its graph under `.oxabl/build` (by default). Keep it out of commits.
- `oxabl lsp` is for editors, `oxabl debug-adapter` for debuggers and `oxabl mcp` for an agent host. `check --watch` never ends. Do not run any of them in a shell.

## More

- `references/check.md`: check JSON fields, include files, baselines, format, fix.
- `references/rules.md`: every rule code, group and severity.
- `references/explain.md`: the `explain` text and JSON fields.
- `references/build.md`: build flags, JSON report, events, no-OpenEdge fallback, `oxabl clean` (r-code with no source) and `oxabl run` (a session for a person).
- `references/schema.md`: `oxabl db diff`, the changes between two `.df` schemas, and the rename file; `oxabl db up` and `down`, test databases with the schema of the project.
- `references/mcp.md`: register the MCP server, its tools, bounds and errors.
- Docs: https://docs.oxabl.org/llms.txt, https://docs.oxabl.org/toolchain/configure/oxabl-toml/, https://docs.oxabl.org/toolchain/commands/check/
- This skill ships with oxabl. Print a file of it, or refresh installed copies after an upgrade:

```sh
oxabl skill show references/rules.md
oxabl skill install --refresh
```
