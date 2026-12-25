# Test databases: `oxabl db up`, `down` and `list`

A test needs a database that has the schema of the project. `oxabl db up` makes one that stays until `oxabl db down` removes it. It uses the parts that `oxabl build --check-delta` uses: `[build.scratch].create` makes an empty database, and the scratch worker loads `.df` files into it ([config.md](config.md#buildscratch), [worker-protocol.md](worker-protocol.md#dump-and-load)).

## Commands

| Command | What it does |
| --- | --- |
| `oxabl db up [NAME] [--replace] [--json]` | Makes the databases `NAME` and loads the schema files into them. |
| `oxabl db down [NAME]`, `oxabl db down --all` | Removes the databases that `up` made. |
| `oxabl db list [--json]` | Lists them: the name, the logical names, and whether the schema files have changed since `up`. |

`NAME` is `default` when it is not given. It has 1 to 32 characters of ASCII letters, digits, `-` and `_`, and it is not a Windows device name (`CON`, `PRN`, `AUX`, `NUL`, `COM0` to `COM9`, `LPT0` to `LPT9`, in any case). Each command takes `--root` and `--config-overlay` as `oxabl build` does.

## What `up` makes

```text
<state>/db/<NAME>.lock      the lock of the name; it stays
<state>/db/<NAME>/          mode 0700
    db                      the database, or db0, db1, ... for several databases
    oxabl-db.json           written when every load has passed
    connect.pf              one line for each database: -db <path> -ld <name>
    oxabl-db.unfinished     the marker; it exists while up or down works
```

`oxabl-db.json`:

```json
{"format": 1, "databases": [{"ldb": "ledger", "path": "/work/.oxabl/build/db/default/db0"}], "schema": "<digest>"}
```

`connect.pf` holds only `-db` and `-ld`. A test that runs with no database server adds `-1` for each database, as `[build.scratch].command` does. A path with white space is in double quotes. `up` refuses (exit 2) a state directory whose path has `#`, a quote or a control character, because what a `.pf` does with it is not established.

**The databases are built in place.** OpenEdge keeps paths in the structure file and the control area of a database, and no record of this repository says that a moved directory still opens without `prostrct repair`. So `up` does not build in a staging directory. It writes the marker first and removes it last. A directory with the marker is unfinished, and `up` treats it as absent. A run that fails or is cancelled removes its directory. A run that is killed leaves the marker, and the next `up` or `down` removes the directory. A run that is killed before it wrote the marker leaves an empty directory: `up` takes it, and `down` leaves it.

## Which files load

The files and their order are those of `--check-delta`, and the code is the same (`crates/oxabl/src/scratch_load.rs`). A project whose schema files divide into databases ([multi-database.md](../multi-database.md#the-mode)) gets one database for each name of `[workspace.preprocessor] databases`, and the configured delta of a database loads last. A listed database with no file is refused, and so is a project of one undivided schema that lists two or more databases. The model reads the files first: a schema that does not load whole stops the run before any database is made.

The digest covers the declared database names and, in load order, the database and the bytes of each file. A second `up` with the same digest does nothing. With another digest it refuses (exit 2) and names `--replace`, which removes the databases and makes them again. A change of `[build.scratch]` does not change the digest: use `--replace`.

## Safety

A `.df` file loads only into a database that the same run has just made.

- `up` loads nothing into a directory that existed before. The directory is new, and `create` makes each database in it.
- The two checks of a load stay as they are: oxabl sends `LOADDF` only to a worker that connects the scratch databases alone, and the worker refuses unless `SCRATCH` named them.

`down` removes only what `up` made. All of these hold, or the directory stays:

- The name passes the rule above, so it has no separator and no `..`. No command takes a path.
- `<state>/db` and `<state>/db/<NAME>` are directories, not links.
- The directory has the marker, or it has an `oxabl-db.json` that parses, has the format number 1, and names only database paths in this directory. A copied or moved directory names other paths.
- No `.lk` file is in the directory, and no process holds the lock of the name. A `.lk` file says that a database is in use. After a crash, remove a stale one by hand.

`down` removes nothing through a link inside the directory: it removes the link. It writes the marker before the first removal and removes it last, so an interrupted `down` leaves a directory that the next one still knows. `up --replace` removes with the same code.

`down` cannot see a program that connects between its check and its removal.

## Exit codes

| Code | When |
| --- | --- |
| 0 | Done, or nothing to do. |
| 2 | A usage or configuration error, a schema that does not load whole (in the model or in OpenEdge), other schema files without `--replace`, or a directory at the name that `up` did not make. |
| 3 | `[build.scratch].create` or the worker failed, or the databases are in use. |
| 130 | Cancelled. |

`up` is Unix only, as scratch databases are: on another system it stops with exit code 2. `down` and `list` work on every system.

## Not built: seed data

A project can want rows in the databases. It would name a program, for example `[build.scratch].seed`, that `up` runs after the last load on a worker that connects the new databases and no other one, before it writes `oxabl-db.json`. The program's error would fail `up`. The digest would then cover the program, the files it includes and the data it reads, or a second `up` would keep old rows. No protocol request runs a program of the project on the scratch worker, so it needs one.
