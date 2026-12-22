//! `DUMPDF`, `SCRATCH` and `LOADDF` on a real AVM: the schema of a connected
//! database dumps to a `.df` file, and a `.df` file loads into a scratch
//! database that oxabl makes and dumps back.
//!
//! The scratch tests need `OXABL_OPENEDGE_SCRATCH_CREATE` and
//! `OXABL_OPENEDGE_SCRATCH_COMMAND` (see `schema/mod.rs`). They print what the
//! AVM did (`EVIDENCE ...`): that the dump is of the alias's database, where
//! `load_df.p` writes its error file, the time of a dump, and `NUM-DBS` and
//! `PDBNAME(1)` of the scratch worker.

use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::scratch::ScratchDb;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Load, Pool, PoolSpec, SchemaDir};

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::{setup, var};

/// Long enough for a dump of a real database and a load into a new one.
const TIMEOUT: Duration = Duration::from_secs(600);

/// A small schema with every directive that a load must keep, and no
/// attribute that depends on the release.
const AB_DF: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"customer\"\n\nADD FIELD \"CustName\" OF \"customer\" AS character\n  FORMAT \"x(30)\"\n  INITIAL \"\"\n  POSITION 2\n  ORDER 10\n\nADD FIELD \"Region\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  POSITION 3\n  ORDER 20\n\nADD INDEX \"CustName\" ON \"customer\"\n  AREA \"Schema Area\"\n  PRIMARY\n  INDEX-FIELD \"CustName\" ASCENDING\n\n";

pub(super) fn json_list(name: &str) -> Vec<String> {
    serde_json::from_str(&var(name))
        .unwrap_or_else(|error| panic!("{name} is a JSON array of strings: {error}"))
}

/// A workspace whose `oxabl.toml` has the `[build.scratch]` table that the
/// two variables give.
fn scratch_workspace(target: &Target) -> Compile {
    let quote = |items: Vec<String>| {
        items
            .iter()
            .map(|item| format!("{item:?}"))
            .collect::<Vec<_>>()
            .join(", ")
    };
    let extra = format!(
        "[build.scratch]\ncreate = [{}]\ncommand = [{}]\n",
        quote(json_list("OXABL_OPENEDGE_SCRATCH_CREATE")),
        quote(json_list("OXABL_OPENEDGE_SCRATCH_COMMAND")),
    );
    compile_workspace_with(
        target,
        Options {
            extra,
            workers: 1,
            ..Options::default()
        },
    )
}

fn open(workspace: &Compile) -> (BuildWorkspace, PoolSpec) {
    let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    (config, spec)
}

fn schema_dir(config: &BuildWorkspace) -> SchemaDir {
    let dir = SchemaDir::new(
        &config.settings.state_dir,
        &config.settings.root,
        "openedge",
    );
    dir.create().expect("the schema directory");
    dir
}

/// The schema of each connected database dumps to a file whose size the
/// worker reports, and the dump takes a fraction of a second.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn dump_a_connected_database() {
    let target = setup();
    let workspace = scratch_workspace(&target);
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).expect("a worker");
    let worker = &mut pool.workers_mut()[0];

    for ldb in &target.databases {
        let file = format!("{ldb}.df");
        // The dump is of the alias's database, and a dump of 500 tables takes a
        // fraction of a second.
        let began = std::time::Instant::now();
        let bytes = worker
            .dump_df(ldb, &dir.worker_file(&file), TIMEOUT)
            .unwrap_or_else(|error| panic!("the dump of {ldb} failed: {error}"));
        let text = std::fs::read_to_string(dir.host_file(&file)).expect("the dump is a file");
        eprintln!(
            "EVIDENCE dump of {ldb}: {bytes} bytes in {} ms; the file starts: {:?}",
            began.elapsed().as_millis(),
            &text[..text.len().min(120)]
        );
        assert!(bytes > 0, "{ldb}: an empty dump");
        assert_eq!(
            bytes,
            text.len() as u64,
            "{ldb}: the size the worker reports"
        );
    }
    pool.shutdown();
}

/// A file loads into a database that oxabl made, and a dump of that database
/// holds what was loaded; a file with an error reports the error text.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn load_into_a_scratch_database_and_dump_it_back() {
    let target = setup();
    let workspace = scratch_workspace(&target);
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let scratch = ScratchDb::create(&config, &Cancel::new()).expect("a scratch database");
    let (mut pool, _, _) = scratch
        .start_worker(&spec, &Cancel::new())
        .expect("a scratch worker connects the one database");
    let worker = &mut pool.workers_mut()[0];
    let ldb = worker.scratch_ldb().expect("a scratch worker").to_string();
    // The worker connects one database and `PDBNAME(1)` is the path that the
    // command line gave.
    eprintln!(
        "EVIDENCE scratch worker connects {ldb} at {}",
        scratch.target().paths()[0]
    );

    std::fs::write(dir.host_file("ab.df"), AB_DF).unwrap();
    let loaded = worker.load_df(&ldb, &dir.worker_file("ab.df"), TIMEOUT);
    assert_eq!(loaded, Ok(Load::Loaded), "ab.df loads");
    worker
        .dump_df(&ldb, &dir.worker_file("back.df"), TIMEOUT)
        .expect("the scratch database dumps");
    let back = std::fs::read_to_string(dir.host_file("back.df")).unwrap();
    for name in ["\"customer\"", "\"CustName\"", "\"Region\""] {
        assert!(back.contains(name), "{name} is in the dump:\n{back}");
    }
    assert!(
        back.contains("\ncpstream=UTF-8\n"),
        "the dump is written as UTF-8 whatever the session's code page is:\n{back}"
    );

    std::fs::write(
        dir.host_file("bad.df"),
        "ADD TABLE \"t\"\n  NO-SUCH-ATTRIBUTE 1\n",
    )
    .unwrap();
    let rejected = worker.load_df(&ldb, &dir.worker_file("bad.df"), TIMEOUT);
    // The error text is the file `<ldb>.e` in the working directory.
    eprintln!("EVIDENCE a load error: {rejected:?}");
    let Ok(Load::Rejected(text)) = rejected else {
        panic!("a file with an error must not load: {rejected:?}");
    };
    assert!(!text.trim().is_empty(), "the error text is empty");
    pool.shutdown();
}
