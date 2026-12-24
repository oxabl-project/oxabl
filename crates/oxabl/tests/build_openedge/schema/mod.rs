//! The schema tracker on a real AVM (opt-in; see the module docs of
//! `build_openedge.rs`): the dump and load through the workers, the canonical
//! printer's fixed point, the delta order, the drift report, the compile of
//! a changed schema and `oxabl db up`. Every test is `#[ignore]` and fails, never skips, without
//! its `OXABL_OPENEDGE_*` variables.
//!
//! | Variable | Meaning |
//! | --- | --- |
//! | `OXABL_OPENEDGE_SCRATCH_CREATE` | The command that makes an empty database at `{db}`, as a JSON array, for example `["prodb","{db}","empty"]`. It runs on the host and the path it gets is the path that the worker command sees. |
//! | `OXABL_OPENEDGE_SCRATCH_COMMAND` | The worker command that connects `{db}` alone, single-user, as a JSON array with the placeholders `{db}`, `{root}` and `{program}`, for example `["_progres","-b","-q","-db","{db}","-1","-p","{program}"]`. It names no `-ld`: the logical name of the scratch database is `db`, which the `check_delta.rs` tests declare as the database of their project. |
//!
//! `multi_database.rs` and `multi_database_changes.rs` make their databases with these two commands, and add
//! `-db <path> -1` to the worker command for each further database.
//!
//! The `delta.rs` fixtures name the area `Data`, so for those tests the create command must make a database that has an area of that name (a structure file with `d "Data":7,64 .`, `prostrct create`, then `procopy $DLC/empty`); `prodb {db} empty` has only `Schema Area`.

#[path = "check_delta.rs"]
mod check_delta;
#[path = "delta.rs"]
mod delta;
#[path = "drift.rs"]
mod drift;
#[path = "multi_database.rs"]
mod multi_database;
#[path = "multi_database_changes.rs"]
mod multi_database_changes;
#[path = "names.rs"]
mod names;
#[path = "print.rs"]
mod print;
#[path = "series.rs"]
mod series;
#[path = "test_databases.rs"]
mod test_databases;
#[path = "workers.rs"]
pub(crate) mod workers;

/// The `[build.scratch]` section of the two scratch commands.
fn scratch_section() -> String {
    let list = |name: &str| {
        let value = crate::var(name);
        let items: Vec<String> = serde_json::from_str(&value)
            .unwrap_or_else(|error| panic!("{name} is a JSON array of strings: {error}"));
        items
            .iter()
            .map(|item| format!("{item:?}"))
            .collect::<Vec<_>>()
            .join(", ")
    };
    format!(
        "[build.scratch]\ncreate = [{}]\ncommand = [{}]\n",
        list("OXABL_OPENEDGE_SCRATCH_CREATE"),
        list("OXABL_OPENEDGE_SCRATCH_COMMAND"),
    )
}
