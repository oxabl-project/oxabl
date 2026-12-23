//! `oxabl build --schema-drift` on a real AVM: the connected databases,
//! dumped by `prodict/dump_df.p`, compared with their own dump as the
//! configured files (no drift), and with a file that was changed behind the
//! database's back (a difference).
//!
//! This test needs only the variables of the other tests of `build_openedge`
//! (no scratch database): it dumps the databases that the worker command
//! connects and never loads anything.
//!
//! The test prints what it saw (the dump of each connected database and its
//! time) as `EVIDENCE` lines.

use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Pool, PoolSpec, SchemaDir};

use crate::common::openedge::compile::{Options, compile_workspace_with};
use crate::setup;

/// Long enough for a dump of a real database.
const TIMEOUT: Duration = Duration::from_secs(600);

/// A table that no database has.
const PROBE_TABLE: &str = "\nADD TABLE \"oxabl_drift_probe\"\n  AREA \"Schema Area\"\n";

/// Each connected database dumps to `schema/<ldb>.df`, which becomes the
/// configured file of that database; the comparison finds no difference. A
/// table that only the configured file holds is a difference, with the name
/// of no database.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_databases_match_their_own_dump_and_a_changed_file_is_drift() {
    let target = setup();
    let workspace = compile_workspace_with(
        &target,
        Options {
            workers: 1,
            ..Options::default()
        },
    );
    let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, "drift");
    dir.create().expect("the schema directory");
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).expect("a worker");
    for ldb in &target.databases {
        let file = format!("{ldb}.df");
        // A dump of the database that the alias names, and the time of the dump.
        let began = std::time::Instant::now();
        let bytes = pool.workers_mut()[0]
            .dump_df(ldb, &dir.worker_file(&file), TIMEOUT)
            .unwrap_or_else(|error| panic!("the dump of {ldb} failed: {error}"));
        eprintln!(
            "EVIDENCE dump of {ldb}: {bytes} bytes in {} ms",
            began.elapsed().as_millis()
        );
        let text = std::fs::read_to_string(dir.host_file(&file)).expect("the dump is a file");
        workspace.write(&format!("schema/{file}"), &text);
    }
    pool.shutdown();

    let files: Vec<String> = target
        .databases
        .iter()
        .map(|ldb| format!("{:?}", format!("schema/{ldb}.df")))
        .collect();
    let toml = workspace.read("oxabl.toml");
    workspace.write(
        "oxabl.toml",
        &format!(
            "{toml}\n[workspace.schema]\nfiles = [{}]\n",
            files.join(", ")
        ),
    );

    let same = workspace.build(&["--schema-drift"], 0);
    eprintln!("EVIDENCE drift {}", String::from_utf8_lossy(&same.stdout));

    let first = format!("schema/{}.df", target.databases[0]);
    // The table goes before the trailer: the loader stops at it. A dump on
    // Windows has CRLF line ends.
    let text = workspace.read(&first);
    let trailer = text
        .rfind(".\nPSC\n")
        .or_else(|| text.rfind(".\r\nPSC\r\n"))
        .expect("the dump ends with a trailer");
    let (tables, end) = text.split_at(trailer);
    workspace.write(&first, &format!("{tables}{PROBE_TABLE}{end}"));
    // A project of two databases names the table with the database of its file.
    let multi = target.databases.len() > 1;
    let probe = match multi {
        true => format!("{}.oxabl_drift_probe", target.databases[0]),
        false => "oxabl_drift_probe".to_string(),
    };
    let drift = workspace.build(&["--schema-drift"], 1);
    let out = String::from_utf8_lossy(&drift.stdout);
    assert!(
        out.contains(&format!("- table {probe}")),
        "the table that only the file has is reported:\n{out}"
    );
    assert!(
        out.contains(&format!("{probe}: configured files only")),
        "and no database holds it:\n{out}"
    );
    let physical = workspace.build(&["--schema-drift", "--physical"], 1);
    assert!(String::from_utf8_lossy(&physical.stdout).contains(&format!("- table {probe}")));
}
