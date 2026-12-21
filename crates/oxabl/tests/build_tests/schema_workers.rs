//! Dumping a database to a `.df` file through the workers (`DUMPDF`), against
//! the fake AVM and through the public `oxabl::build` API. These tests need no
//! scratch database, so they run on every platform; `schema_scratch.rs` holds
//! the Unix-only ones.
//!
//! A load never reaches a database of the project. Two checks hold it: oxabl
//! sends `LOADDF` only to a worker that connects the scratch database alone,
//! and the worker refuses unless `SCRATCH` named the one connected database.
//! The tests here show that a worker of the normal pool gets no `LOADDF`.

use std::fs;
use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, DfError, Pool, PoolSpec, SchemaDir};
use serde_json::json;

use crate::common::{Workspace, fake_avm};

pub(super) const TIMEOUT: Duration = Duration::from_secs(30);

pub(super) const LEDGER: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Id\" OF \"customer\" AS integer\n";
pub(super) const STOCK: &str = "ADD TABLE \"item\"\n  AREA \"Schema Area\"\n";

fn quoted(argv: &[String]) -> String {
    argv.iter()
        .map(|arg| format!("{arg:?}"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// A workspace whose worker command and scratch commands are the fake AVM.
/// `env_extra` is more variables of `[build.workers].env`. The databases
/// `ledger` and `stock` hold the texts above, and `env-one.json` has `ledger`
/// alone.
pub(super) fn workspace(env_extra: &str) -> Workspace {
    workspace_of(env_extra, &["ledger", "stock"])
}

pub(super) fn workspace_of(env_extra: &str, databases: &[&str]) -> Workspace {
    let workspace = Workspace::new(
        &format!(
            "count = 1\nenv = {{ FAKE_AVM_LOG = \"fake-avm.log\", FAKE_AVM_REQUEST_LOG = \"requests.log\"{env_extra} }}\n"
        ),
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(databases);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": LEDGER },
            { "ldb": "stock", "df": STOCK },
        ] }),
    );
    workspace.env_file(
        "env-one.json",
        &json!({ "databases": [{ "ldb": "ledger", "df": LEDGER }] }),
    );
    let fake = fake_avm().to_string_lossy().into_owned();
    let create = quoted(&[fake.clone(), "--create-db".into(), "{db}".into()]);
    let command = quoted(&[
        fake,
        "{program}".into(),
        "--env".into(),
        "{root}/env.json".into(),
        "--db".into(),
        "{db}".into(),
    ]);
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!("{config}\n[build.scratch]\ncreate = [{create}]\ncommand = [{command}]\n"),
    );
    workspace
}

pub(super) fn open(workspace: &Workspace) -> (BuildWorkspace, PoolSpec) {
    let config = BuildWorkspace::open(Some(workspace.root())).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    (config, spec)
}

pub(super) fn requests(workspace: &Workspace) -> Vec<String> {
    fs::read_to_string(workspace.path("requests.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().nth(2).map(str::to_string))
        .collect()
}

pub(super) fn fake_log(workspace: &Workspace) -> String {
    fs::read_to_string(workspace.fake_log()).unwrap_or_default()
}

pub(super) fn schema_dir(config: &BuildWorkspace) -> SchemaDir {
    schema_dir_named(config, "run1")
}

pub(super) fn schema_dir_named(config: &BuildWorkspace, id: &str) -> SchemaDir {
    let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, id);
    dir.create().expect("the schema directory");
    dir
}

#[test]
fn a_dump_writes_the_df_text_of_each_connected_database() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).expect("a worker");
    let worker = &mut pool.workers_mut()[0];

    for (ldb, text) in [("ledger", LEDGER), ("stock", STOCK)] {
        let file = format!("{ldb}.df");
        let bytes = worker
            .dump_df(ldb, &dir.worker_file(&file), TIMEOUT)
            .expect("the dump works");
        assert_eq!(
            bytes,
            text.len() as u64,
            "the worker reports the size it wrote"
        );
        assert_eq!(
            fs::read_to_string(dir.host_file(&file)).unwrap(),
            text,
            "{ldb}"
        );
    }
    assert_eq!(
        requests(&workspace)
            .iter()
            .filter(|r| *r == "DUMPDF")
            .count(),
        2
    );
    pool.shutdown();
}

#[test]
fn a_dump_that_the_worker_cannot_make_is_a_failure_with_its_reason() {
    let workspace = workspace_of("", &["ledger", "broken"]);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": LEDGER },
            { "ldb": "broken", "dump_error": "the dictionary is locked" },
        ] }),
    );
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).unwrap();
    let worker = &mut pool.workers_mut()[0];

    let broken = worker.dump_df("broken", &dir.worker_file("broken.df"), TIMEOUT);
    assert_eq!(
        broken,
        Err(DfError::Failed("the dictionary is locked".into()))
    );
    let missing = worker.dump_df("nodb", &dir.worker_file("nodb.df"), TIMEOUT);
    let Err(DfError::Failed(why)) = missing else {
        panic!("{missing:?}");
    };
    assert!(why.contains("nodb is not connected"), "{why}");
    assert!(!dir.host_file("broken.df").exists() && !dir.host_file("nodb.df").exists());
    let control = worker.dump_df("ledger", &dir.worker_file("ledger.df"), TIMEOUT);
    assert!(
        control.is_ok(),
        "the worker is still fine after a failure: {control:?}"
    );
    pool.shutdown();
}

#[test]
fn a_worker_that_ends_during_a_dump_is_a_worker_failure() {
    let workspace = workspace(", FAKE_AVM_EXIT_ON_DF = \"1\"");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).unwrap();

    let result = pool.workers_mut()[0].dump_df("ledger", &dir.worker_file("l.df"), TIMEOUT);

    assert!(matches!(result, Err(DfError::Worker(_))), "{result:?}");
    pool.kill();
}

#[test]
fn a_worker_of_the_normal_pool_gets_no_loaddf_from_oxabl() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    fs::write(dir.host_file("a.df"), LEDGER).unwrap();
    let (mut pool, _, _) = Pool::start_one(&spec, &Cancel::new()).unwrap();
    let worker = &mut pool.workers_mut()[0];
    assert!(!worker.is_scratch());

    let loaded = worker.load_df("ledger", &dir.worker_file("a.df"), TIMEOUT);

    assert_eq!(loaded, Err(DfError::NotScratch));
    let control = worker.dump_df("ledger", &dir.worker_file("o.df"), TIMEOUT);
    assert!(control.is_ok(), "{control:?}");
    let sent = requests(&workspace);
    assert!(
        sent.contains(&"DUMPDF".to_string()),
        "the log shows requests: {sent:?}"
    );
    assert!(
        !sent.contains(&"LOADDF".to_string()),
        "no LOADDF was sent: {sent:?}"
    );
    assert!(!sent.contains(&"SCRATCH".to_string()), "{sent:?}");
    assert!(!fake_log(&workspace).contains("load "));
    pool.shutdown();
}
