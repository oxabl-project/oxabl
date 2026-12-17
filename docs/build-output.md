# What `oxabl build` reports

This page is for people who run `oxabl build` and for tools that read what it prints. It covers the text, the log file, the event stream (`--events`), the report file (`--report`) and the exit codes. For the other parts of the command, see [`oxabl build`](overview.md#oxabl-build). To drive `oxabl build` from another tool, see the [wrapper guide](build-wrapper.md).

## Where the output goes

| Flag | stdout | stderr |
| --- | --- | --- |
| none | The text of the build (see [The text](#the-text)). | Warnings and errors. |
| `--json` | The report as one JSON document. | Warnings and errors. |
| `--events` | One JSON object per line, while the build runs. | The summary text, warnings and errors. |
| `--report <file>` | No change. | No change. |

`--report <file>` writes the report to a file and works with the other flags. `--events` and `--json` cannot be used together.

A tool that reads the output must read stdout until the end of the stream. It must keep stdout and stderr apart: stdout holds only JSON when `--events` or `--json` is on.

## The text

The text names each unit that the build touched, one line for each unit, sorted by path. The line is the state of the unit in 10 columns, a space and the unit. The messages of a unit are below it, each indented by two spaces. The counts are the last line, and the line of the cache follows them when a cache was used.

```text
compiled   src/ar/close.p
  warning 214 src/ar/close.p:12:1: TRANSACTION keyword given within an actual transaction level.
failed     src/ar/post.p
  error 196 src/ar/post.p:4:9: ** Unable to understand after -- "DISPLAY x". (196)
fetched    src/gl/ledger.p
up to date src/gl/trial.p
  warning 214 src/gl/trial.p:40:3: TRANSACTION keyword given within an actual transaction level.
compiled 1, fetched 1, failed 1, 2305 up to date, 2 warnings in 2.2s
```

| State | Meaning |
| --- | --- |
| `compiled` | The unit compiled. |
| `fetched` | A cache gave the outputs of the unit. Its messages are those of the compile that made them. |
| `failed` | The unit failed after the retry pass. Its errors, or the note that says why, are below it. |
| `not run` | `--fail-fast` or a cancel stopped the build before the unit compiled. |
| `skipped` | The unit cannot compile where it is. The reason is below it. The default text counts these units in one line; `--all` names them. |
| `up to date` | The unit needed no work, and the compile that made its outputs gave messages, which are below it. |

A message is `<type> <number> <file>[:<row>:<column>]: <text>`. A message with no position has no `:<row>:<column>`. A warning shows in every build until a compile of its unit no longer gives it (see [Order of events](#order-of-events)).

Three levels:

- The default names every unit that the build compiled, fetched, failed or did not run, and every up-to-date unit with messages. The other up-to-date units are a count. The skipped units are one line, `skipped <N>, see --all`, before the counts: they stay skipped in every build, and a list of them in each build would hide the units that changed. A first build of 2,000 units prints 2,000 lines: the counts stay the last line, so the end of the output still says how the build went.
- `--quiet` names only the failed and not-run units and the units with messages.
- `--all` also names every up-to-date unit, and each skipped unit with its reason. `--all` and `--json` cannot be used together in a build (the report has every unit the build touched); `--plan --json --all` is the plan.

The list of messages of one unit holds at most 500 messages, in the text, the events, the report, the store and the caches alike. A unit with more shows the first 499 and one message of oxabl, a `warning` with number `0`, that counts the others. That message is not a message of the compiler: `summary.warnings` does not count it.

A message about a file below the `$DLC` of the worker, or in a `[build.libraries]` library, names the file by the path that the worker gives. A cache holds such a name in the form `$DLC/<path>` or `$LIB:<name>...`, and a build gives it back as a path of its own worker, so a set from another machine names no directory of that machine.

With `--events`, the text goes to stderr.

## The log file

Each build writes the default text, with the warnings of the build first (`warning: <text>`), to `<state>/logs/<build id>/build.log`, and copies it to `<state>/logs/latest.log`. `<state>` is `[build].state` (default `.oxabl/build`). The log file has the default level whatever level the command line asks for. The report names it in `log`. Oxabl keeps the log directories of the last five builds; `latest.log` is the log of the last build that ended. If oxabl cannot replace `latest.log`, `build.log` is still written and named in the report, and a note says why. Oxabl removes the staging files (`.latest.log.*`) that a crash left.

A build writes no log file when it ends before it has a report: it stops with an error before it starts, or it ends with a fatal error (the store, the output manifest, the schedule) after it compiled units. The error is on stderr. The warnings that the choice of the cache gives go to stderr before the build and are not in the log or in `notes`.

The same directory holds `worker-<n>.log` for each worker that printed something outside the protocol, such as a message of the AVM at its start. A worker log that stays empty is removed when the build ends.

## The event stream

`--events` writes one JSON object on each line of stdout. Oxabl writes the line and flushes it at once, so a reader sees an event as soon as it happens. Each object has an `event` field. Paths are relative to the workspace root and use `/`.

The order of the keys in an object is not defined. A new field can appear at any time in the same `format`. So can a new kind of event, and a new value of `status` in a unit of the report. A reader skips an event kind and a `status` that it does not know. A change to the meaning of an existing field gets a new `format` number (shown in `build-started`).

Some changes of this kind are in `format` 1 already, and a reader written before them can miscount. `unit-up-to-date` is an event kind, and the `message` events of an up-to-date or fetched unit come with no `unit-started` for it. `units` of the report holds `up-to-date` entries, so its length is not the size of the rebuild set. A warning of an up-to-date unit comes in every build: count the warnings of a build from the `summary` or the report, and read `kept_messages` in `build-started` to know that the stream does this.

### Order of events

1. `build-started`, once.
2. Events for the units, in the order they happen. Units run at the same time on different workers, so events of different units mix.
3. `summary`, once, last.

For one unit, the order is:

- A unit that a cache gives: its `message` events, then `unit-fetched`.
- A unit that compiles: `unit-started`, then its `message` events, then `unit-finished`.
- A unit that is up to date and has messages: its `message` events, then `unit-up-to-date`. These come right after `build-started`. An up-to-date unit with no messages has no event.

The store keeps the messages of the compile that made the outputs of each unit, and a cache keeps them with the outputs. So the messages of a unit come in every build, also when the unit is up to date or comes from a cache, until a compile of the unit no longer gives them. A store of an older oxabl has no messages: the first build with this one replaces it (see [the store](design/build-tool/store.md#versioning)) and compiles or fetches every unit again.

A unit that fails compiles a second time in the retry pass. It then has a second `unit-started`, second `message` events and a second `unit-finished`. A unit that cannot compile where it is (a skipped unit) has no event. It is in the report.

If oxabl stops before the build starts, there is no event. The error goes to stderr and the exit code says why (see [Exit codes](#exit-codes)). This happens for a configuration error, a worker that does not start, or a lock that another build holds. If a signal cancels the build, the stream still ends with a `summary` whose `exit` is `130`.

### `build-started`

The build began. The refresh, the probe and the plan are done.

```json
{"build":"01M6J9YBYMXZSXNTHHPMRGQZG7","event":"build-started","format":1,"kept_messages":true,"rebuild":4,"units":4,"workers":2}
```

| Field | Meaning |
| --- | --- |
| `format` | The version of the event shapes. It is `1`. |
| `build` | The id of this build (26 characters). The same id is in the report and in the log directory of the workers. |
| `units` | The number of compile units in the workspace. |
| `rebuild` | The number of units in the rebuild set. |
| `workers` | The number of workers that started. |
| `kept_messages` | `true`: the stream gives the messages of every unit that has some, also of a fetched or up-to-date unit. An oxabl that does not send it gives no messages for those units. A reader that sees `true` and a `summary` with `exit` `0` knows that a unit with no `message` event has no messages now. |

### `unit-started`

A worker began to compile a unit.

```json
{"event":"unit-started","path":"src/ar/post.p","worker":1}
```

| Field | Meaning |
| --- | --- |
| `path` | The unit. |
| `worker` | The number of the worker, from 1. |

### `message`

The compiler gave a message for a unit. Oxabl writes the messages of a unit just before its `unit-finished`, `unit-fetched` or `unit-up-to-date`. For a fetched or up-to-date unit, they are the messages of the compile that made its outputs.

```json
{"column":1,"event":"message","file":"src/ar/close.p","number":2345,"path":"src/ar/close.p","row":1,"text":"Variable x is not used","type":"warning"}
```

| Field | Meaning |
| --- | --- |
| `path` | The unit. |
| `type` | `warning` or `error`. A warning does not fail the unit. |
| `number` | The number of the compiler message. `0` when the compiler gave none. |
| `file` | The file that the message is about. It can be an include file. It is the unit when the compiler names no file. |
| `row`, `column` | The position in `file`. `0` when the compiler gave none: a message with row `0` and column `0` has no position. The text report prints it with no `:row:column`. |
| `text` | The text of the message. |

### `unit-finished`

A compile ended.

```json
{"event":"unit-finished","ms":812,"path":"src/ar/post.p","status":"ok"}
```

| Field | Meaning |
| --- | --- |
| `path` | The unit. |
| `status` | `ok` or `fail`. |
| `ms` | The time of the compile, in milliseconds. |

A unit with `status` `fail` can still pass in the retry pass. Use the `summary` and the report for the final result.

### `unit-fetched`

A cache gave the outputs of a unit. No compile ran. There is no `unit-started` or `unit-finished` for the unit.

```json
{"cache":"local","event":"unit-fetched","path":"src/ar/post.p"}
```

| Field | Meaning |
| --- | --- |
| `path` | The unit. |
| `cache` | `local` or `remote`. |

### `unit-up-to-date`

The unit needs no work, and the compile that made its outputs gave messages. Its `message` events come just before. Oxabl sends it only for such a unit.

```json
{"event":"unit-up-to-date","path":"src/gl/trial.p"}
```

| Field | Meaning |
| --- | --- |
| `path` | The unit. |

### `worker-lost`

A worker stopped working: it exited, it broke the protocol, or a unit took longer than `unit_timeout`. Oxabl starts another worker and puts the unit back in the queue. A unit that loses its worker twice fails.

```json
{"event":"worker-lost","reason":"timeout","unit":"src/ar/slow.p","worker":3}
```

| Field | Meaning |
| --- | --- |
| `worker` | The number of the worker. |
| `reason` | `timeout`, `exited`, `protocol` or `spawn`. |
| `unit` | The unit that the worker was compiling, or `null` when it was compiling none. |

### `summary`

The build ended.

```json
{"compiled":3,"event":"summary","exit":1,"failed":1,"fetched":0,"skipped":0}
```

| Field | Meaning |
| --- | --- |
| `compiled` | Units that compiled without an error. |
| `fetched` | Units that a cache gave. |
| `failed` | Units that failed after the retry pass. |
| `skipped` | Units that cannot compile where they are. |
| `exit` | The exit code of the build. It equals the exit code of the process. |

The report has more counts (`not_run`, `tainted`, `up_to_date`, `warnings`).

## The report

`--report <file>` writes one JSON document when the build ends. `--json` prints the same document to stdout. A build that stops with an error before it starts writes no report.

```json
{
  "build": "01M6J9YBYMXZSXNTHHPMRGQZG7",
  "cache": {
    "already_present": 0,
    "changed_inputs": 0,
    "label": "none",
    "not_stored": [],
    "offered": 0,
    "schema_dropped": 0,
    "stored": 0,
    "writes": false
  },
  "environment": "a33724bac811a0901d4c94fa2ec3e74d5952dff47a09362e9223a40ffd24fdac",
  "exit": 1,
  "format": 1,
  "log": "/work/acme/.oxabl/build/logs/01M6J9YBYMXZSXNTHHPMRGQZG7/build.log",
  "notes": [],
  "schema_images": { "imaged": ["ledger"], "reused": [] },
  "store": { "generation": 1 },
  "summary": {
    "compiled": 3,
    "failed": 1,
    "fetched": 0,
    "not_run": 0,
    "skipped": 0,
    "tainted": 0,
    "up_to_date": 0,
    "warnings": 0
  },
  "timing": {
    "elapsed_ms": 275,
    "setup": { "dlc_hash_ms": 12, "imaging_ms": 40, "keys_ms": 30, "plan_ms": 5, "prune_ms": 4, "raw_digest_ms": 9, "refresh_ms": 120, "workers_ms": 150 },
    "setup_ms": 249
  },
  "units": [
    {
      "messages": [
        { "column": 1, "file": "src/ar/bad.p", "number": 1234, "row": 1, "text": "Syntax error", "type": "error" }
      ],
      "ms": 4,
      "note": null,
      "origin_unverified": null,
      "path": "src/ar/bad.p",
      "reason": "new",
      "skipped": null,
      "source": "compiled",
      "status": "fail",
      "tainted": false
    }
  ]
}
```

| Field | Meaning |
| --- | --- |
| `format` | The version of the report. It is `1`. |
| `exit` | The exit code of the build. |
| `build` | The id of the build. |
| `environment` | The identity of the compile environment (64 hex characters). |
| `store.generation` | The generation of the graph store after the build. |
| `summary` | The counts: `compiled`, `fetched`, `failed`, `skipped`, `not_run` (units that did not run because of `--fail-fast` or a cancel), `tainted` (units that compiled after a unit in their closure failed), `up_to_date` (units that needed no work), `warnings` (the warnings of the units in `units`, those of up-to-date units included). |
| `log` | The absolute path of the log file of the build (see [The log file](#the-log-file)), or `null` when oxabl could not write it; a note then says why. |
| `timing` | `setup_ms` is the time before the first compile (refresh, probe, keys). `elapsed_ms` is the total. `setup` splits `setup_ms` into phases, in milliseconds: `refresh_ms` (the refresh of the graph), `workers_ms` (the start and the handshake of the workers), `raw_digest_ms` (the raw digest passes that tell whether the schema image of the last build still holds) and `imaging_ms` (the schema image of the databases whose stored image did not hold; `0` when every image was reused), `keys_ms` (the keys, with the `$DLC` hash phase, which `dlc_hash_ms` gives alone), `plan_ms`, and `prune_ms` (the pruning of the output directories). The refresh runs at the same time as the worker start and the imaging, so the phases do not add up to `setup_ms`. |
| `schema_images` | The logical names of the databases whose schema image the build `reused` from the last build (the raw digest was equal) and the ones it `imaged`. |
| `notes` | Warnings of the build, as text. Oxabl prints the same warnings on stderr. |
| `cache` | What the caches did (see below). |
| `units` | One entry for each unit that compiled, was fetched, failed, was skipped or did not run, and for each up-to-date unit with messages. The other up-to-date units are only counted. Its length is not the size of the rebuild set. |

Each entry of `units`:

| Field | Meaning |
| --- | --- |
| `path` | The unit. |
| `status` | `ok`, `fail`, `skipped`, `not-run` or `up-to-date`. |
| `source` | `compiled`, `local-cache` or `remote-cache`. `null` for a skipped unit, for a unit that did not run and for an up-to-date unit. A unit that failed has `compiled`. |
| `reason` | Why the plan put the unit in the rebuild set, for example `new`, `source-changed` or `dependency-changed`. |
| `ms` | The time of the compile, in milliseconds. `0` for a fetched unit. |
| `tainted` | `true` when a unit in its closure failed. Oxabl records a tainted unit but never offers it to a cache. |
| `skipped` | Why a skipped unit cannot compile, or `null`. |
| `note` | Extra information, for example why a unit has no compile key. `null` when there is none. |
| `messages` | The compiler messages. Each one has the fields of the `message` event, without `path`. For a fetched or up-to-date unit, those of the compile that made its outputs. |
| `origin_unverified` | For a unit from the local cache that says it came from a remote cache: `remote <tier> <signer>`. Nothing proves this text. `null` otherwise. |

A failed unit always has a reason in `note` or in its first message. When the compiler gives no message, oxabl writes one.

The `cache` object:

| Field | Meaning |
| --- | --- |
| `label` | The caches in use, or `none`. |
| `writes` | `true` when a cache stores compile results. |
| `offered` | Results that passed verification and went to the cache. |
| `stored` | Results that the cache stored. |
| `already_present` | Results that the cache already had. |
| `not_stored` | A list of `{ "reason": ..., "count": ... }` for results that the cache did not store. |
| `changed_inputs` | Results not offered because a source file changed during the build. |
| `schema_dropped` | Results not offered because the schema check failed. |

## Exit codes

| Code | Meaning |
| --- | --- |
| 0 | Every unit compiled or came from a cache. A skipped unit is not a failure. |
| 1 | At least one unit failed to compile after the retry pass. |
| 2 | A usage or configuration error. For example: no worker command, no `[build].output` (and no `[build].rcode = "beside-source"`), both of them, an unknown key in `oxabl.toml` or in the overlay, an output directory that oxabl does not own, or workers that disagree about the environment. Nothing compiled. |
| 3 | Oxabl could not use something it needs: the store, a lock (another build holds it, and this build did not stop it or wait for it), the workers (none started, or none was left), or, with the r-code beside the source, a source directory it must write or old r-code it must delete, or r-code that it installed and that no unit expects now (in both modes) that it cannot delete. Nothing compiled. |
| 130 | A `SIGINT` or `SIGTERM` cancelled the build. The store is consistent. The next build compiles what was not recorded. A build that runs with `--yield` also exits with 130 when a newer build that does not yield stops it (see [The lock and `--yield`](#the-lock-and---yield)). |

`oxabl build --plan` and `oxabl build --print-config` exit with 0 when they printed their answer, with 2 for a usage or configuration error and with 3 when the store cannot be read.

## The lock and `--yield`

A build holds the workspace lock `<state>/build.lock` to the end. The file holds the pid of the holder. A build that runs with `--yield` writes `<pid> yield` instead (one line). A tool that reads the pid must read the first token only.

- A build without `--yield` that finds the lock busy, and the holder marked `yield`, stops the holder with one `SIGINT` after it checks that the pid is an `oxabl build --yield` process, and then waits for the lock. The holder exits with 130, and its `summary` event has `"exit": 130`. Nothing else tells it from another cancel: a tool that sent no signal itself knows that a newer build took over.
- A build with `--yield` never stops the holder. When the holder is marked `yield`, it waits for the lock with `--wait-lock <seconds>`, or exits with 3 without it, as for a holder that is not marked. Two editors on one root therefore take turns: the second build waits, then finds the work of the first up to date.
- A holder that is not marked is not stopped. The newcomer exits with 3, or waits with `--wait-lock <seconds>`.
- A build that stops a holder waits for the lock for `[build.workers].cancel_grace` plus 30 s, or `--wait-lock`, whichever is longer.
