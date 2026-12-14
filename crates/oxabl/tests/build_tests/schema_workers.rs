//! Dumping a database to a `.df` file and loading a `.df` file into a scratch
//! database, through the workers (`DUMPDF`, `SCRATCH`, `LOADDF`), against the
//! fake AVM and through the public `oxabl::build` API.
//!
//! A load never reaches a database of the project. Two checks hold it: oxabl
//! sends `LOADDF` only to a worker that connects the scratch database alone,
//! and the worker refuses unless `SCRATCH` named the one connected database.
//! The tests show each check alone, and what happens when both are gone.

use std::collections::BTreeMap;
use std::fs;
use std::time::{Duration, Instant};

use oxabl::build::config::BuildWorkspace;
use oxabl::build::scratch::{ScratchDb, ScratchError};
use oxabl::build::worker::frame::{Reply, Request};
use oxabl::build::worker::program;
use oxabl::build::worker::random::{build_id, token};
use oxabl::build::worker::session::{Session, SpawnSpec};
use oxabl::build::worker::{
    Cancel, DfError, Load, Pool, PoolError, PoolSpec, SchemaDir, ScratchTarget,
};
use serde_json::json;

use crate::common::{Workspace, fake_avm};

const TIMEOUT: Duration = Duration::from_secs(30);

const LEDGER: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Id\" OF \"customer\" AS integer\n";
const STOCK: &str = "ADD TABLE \"item\"\n  AREA \"Schema Area\"\n";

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
fn workspace(env_extra: &str) -> Workspace {
    workspace_of(env_extra, &["ledger", "stock"])
}

fn workspace_of(env_extra: &str, databases: &[&str]) -> Workspace {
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

fn open(workspace: &Workspace) -> (BuildWorkspace, PoolSpec) {
    let config = BuildWorkspace::open(Some(workspace.root())).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    (config, spec)
}

fn requests(workspace: &Workspace) -> Vec<String> {
    fs::read_to_string(workspace.path("requests.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().nth(2).map(str::to_string))
        .collect()
}

fn fake_log(workspace: &Workspace) -> String {
    fs::read_to_string(workspace.fake_log()).unwrap_or_default()
}

fn schema_dir(config: &BuildWorkspace) -> SchemaDir {
    schema_dir_named(config, "run1")
}

fn schema_dir_named(config: &BuildWorkspace, id: &str) -> SchemaDir {
    let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, id);
    dir.create().expect("the schema directory");
    dir
}

/// A scratch database, the worker that connects it, and the logical name the
/// worker gave the database.
fn scratch_worker(config: &BuildWorkspace, spec: &PoolSpec) -> (ScratchDb, Pool, String) {
    let scratch = ScratchDb::create(config, &Cancel::new()).expect("a scratch database");
    let (mut pool, _, _) = scratch
        .start_worker(spec, &Cancel::new())
        .expect("a scratch worker");
    let ldb = pool.workers_mut()[0]
        .scratch_ldb()
        .expect("a scratch worker")
        .to_string();
    (scratch, pool, ldb)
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
fn a_load_goes_into_the_scratch_database_and_a_dump_of_it_gives_the_text_back() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (_scratch, mut pool, ldb) = scratch_worker(&config, &spec);
    assert_eq!(ldb, "db", "the database is <dir>/db and -db names it so");
    let worker = &mut pool.workers_mut()[0];
    assert!(worker.is_scratch());

    fs::write(dir.host_file("a.df"), LEDGER).unwrap();
    fs::write(dir.host_file("b.df"), STOCK).unwrap();
    for file in ["a.df", "b.df"] {
        let loaded = worker.load_df(&ldb, &dir.worker_file(file), TIMEOUT);
        assert_eq!(loaded, Ok(Load::Loaded), "{file}");
    }
    let bytes = worker
        .dump_df(&ldb, &dir.worker_file("out.df"), TIMEOUT)
        .expect("the scratch database dumps");

    let dumped = fs::read_to_string(dir.host_file("out.df")).unwrap();
    assert_eq!(
        dumped,
        format!("{LEDGER}{STOCK}"),
        "the loads come back in order"
    );
    assert_eq!(bytes, dumped.len() as u64);
    assert_eq!(
        fake_log(&workspace).matches(&format!("load {ldb}")).count(),
        2
    );
    pool.shutdown();
}

#[test]
fn a_load_error_comes_back_with_its_text_and_loads_nothing() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (_scratch, mut pool, ldb) = scratch_worker(&config, &spec);
    let worker = &mut pool.workers_mut()[0];
    fs::write(
        dir.host_file("bad.df"),
        format!("{STOCK}FAKE-LOAD-ERROR unknown attribute \"COLOUR\"\n"),
    )
    .unwrap();

    let loaded = worker.load_df(&ldb, &dir.worker_file("bad.df"), TIMEOUT);

    // pending OpenEdge confirmation (step WK02): where the real load writes
    // its error file is not known; the fake answers `LOADERR` and the test
    // asserts the conservative reading, that a load with an error is never
    // `Loaded` and leaves nothing in the database.
    let Ok(Load::Rejected(text)) = loaded else {
        panic!("{loaded:?}");
    };
    assert!(text.contains("unknown attribute \"COLOUR\""), "{text}");
    assert!(text.contains("line 3"), "the text says where: {text}");
    worker
        .dump_df(&ldb, &dir.worker_file("out.df"), TIMEOUT)
        .unwrap();
    assert_eq!(
        fs::read_to_string(dir.host_file("out.df")).unwrap(),
        "",
        "a file that failed to load left nothing in the database"
    );
    assert!(!fake_log(&workspace).contains("load "), "no load happened");
    let control = fs::write(dir.host_file("ok.df"), STOCK)
        .map(|()| worker.load_df(&ldb, &dir.worker_file("ok.df"), TIMEOUT));
    assert_eq!(control.unwrap(), Ok(Load::Loaded), "the next file loads");
    pool.shutdown();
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

/// A started fake worker with no handshake check of oxabl's: the raw protocol,
/// as oxabl's own code never sends it.
struct Raw {
    session: Session,
    dir: SchemaDir,
}

fn raw_worker(
    workspace: &Workspace,
    config: &BuildWorkspace,
    spec: &PoolSpec,
    id: &str,
    extra: &[String],
) -> Raw {
    let program =
        program::materialize(&spec.state_dir, &spec.host_root, &spec.worker_root).unwrap();
    let mut argv = vec![
        fake_avm().to_string_lossy().into_owned(),
        program.worker_path.clone(),
        "--env".into(),
        workspace.path("env.json").to_string_lossy().into_owned(),
    ];
    argv.extend(extra.iter().cloned());
    let env: BTreeMap<String, String> = spec.env.clone();
    let log = |name: &str| fs::File::create(workspace.path(name)).unwrap();
    let mut session = Session::spawn(
        SpawnSpec {
            argv: &argv,
            cwd: &spec.host_root,
            env: &env,
            stderr: log("raw-stderr.log"),
            noise: log("raw-noise.log"),
        },
        &Cancel::new(),
    )
    .expect("the fake starts");
    session
        .send(&Request::Hello {
            token: &token(),
            startup: None,
        })
        .unwrap();
    let deadline = Instant::now() + TIMEOUT;
    while !matches!(session.recv(deadline).unwrap(), Reply::EnvEnd { .. }) {}
    Raw {
        session,
        dir: schema_dir_named(config, id),
    }
}

impl Raw {
    /// Sends a `LOADDF` of a file that holds `STOCK` and gives the reply.
    fn load(&mut self, ldb: &str) -> Reply {
        fs::write(self.dir.host_file("raw.df"), STOCK).unwrap();
        let file = self.dir.worker_file("raw.df");
        self.session
            .send(&Request::LoadDf {
                req: 77,
                ldb,
                file: &file,
            })
            .unwrap();
        self.session.recv(Instant::now() + TIMEOUT).unwrap()
    }

    fn name_scratch(&mut self, path: &str) {
        self.session
            .send(&Request::Scratch { id: 5, path })
            .unwrap();
        let reply = self.session.recv(Instant::now() + TIMEOUT).unwrap();
        assert!(matches!(reply, Reply::Ok { .. }), "{reply:?}");
    }
}

fn refusal(reply: Reply) -> String {
    match reply {
        Reply::Failed { req, text } => {
            assert_eq!(req, "77");
            String::from_utf8(text).unwrap()
        }
        other => panic!("the worker must refuse: {other:?}"),
    }
}

#[test]
fn a_worker_refuses_a_loaddf_unless_it_is_the_scratch_worker() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);

    // No SCRATCH: a worker of the pool.
    let mut plain = raw_worker(&workspace, &config, &spec, "raw-plain", &[]);
    assert!(refusal(plain.load("ledger")).contains("not a scratch worker"));
    // SCRATCH names a path, but the worker connects two databases.
    plain.name_scratch("/some/where/s1");
    assert!(refusal(plain.load("ledger")).contains("exactly one database"));
    plain.session.kill();

    // A scratch worker: one database, the one that SCRATCH named.
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let target = scratch.target().db.clone();
    let mut worker = raw_worker(
        &workspace,
        &config,
        &spec,
        "raw-scratch",
        &["--db".into(), target.clone()],
    );
    assert!(refusal(worker.load("db")).contains("not a scratch worker"));
    worker.name_scratch("/another/database");
    assert!(refusal(worker.load("db")).contains("not the scratch database"));
    worker.name_scratch(&target);
    assert!(refusal(worker.load("ledger")).contains("not the connected database"));
    assert!(
        !fake_log(&workspace).contains("load "),
        "no refused load happened"
    );
    // The control: the same request, right named, loads.
    assert!(matches!(worker.load("db"), Reply::Loaded { .. }));
    assert!(fake_log(&workspace).contains("load db"));
    worker.session.kill();
}

/// The scratch worker started with `command` in place of the configured one:
/// the pool, or why it did not start.
fn start_with_command(
    scratch: &ScratchDb,
    spec: &PoolSpec,
    command: &[&str],
) -> Result<Pool, PoolError> {
    let mut wrong = spec.clone();
    wrong.command = command.iter().map(|arg| arg.to_string()).collect();
    wrong.count = 1;
    wrong.scratch = Some(ScratchTarget {
        db: scratch.target().db.clone(),
    });
    Pool::start_one(&wrong, &Cancel::new()).map(|(pool, _, _)| pool)
}

fn command_for(env: &str, extra: &[&str]) -> Vec<String> {
    let mut command = vec![
        fake_avm().to_string_lossy().into_owned(),
        "{program}".to_string(),
        "--env".to_string(),
        format!("{{root}}/{env}"),
    ];
    command.extend(extra.iter().map(|arg| arg.to_string()));
    command
}

#[test]
fn a_scratch_command_that_connects_the_project_databases_never_gets_a_scratch_or_a_load() {
    // The worker has no check of its own, so only oxabl's check stands.
    let workspace = workspace(", FAKE_AVM_NO_SCRATCH_CHECK = \"1\"");
    let (config, spec) = open(&workspace);
    let scratch = ScratchDb::create(&config, &Cancel::new()).expect("a scratch database");
    let wrong = command_for("env.json", &[]);

    let started = start_with_command(
        &scratch,
        &spec,
        &wrong.iter().map(String::as_str).collect::<Vec<_>>(),
    );

    let Err(PoolError::Config(why)) = started else {
        panic!("a worker that connects the project's databases must not start");
    };
    assert!(why.contains("not a scratch worker"), "{why}");
    assert!(
        why.contains("ledger, stock"),
        "it names what it connects: {why}"
    );
    let sent = requests(&workspace);
    assert!(
        sent.contains(&"FINGERPRINT".to_string()),
        "the worker did start: {sent:?}"
    );
    assert!(!sent.contains(&"SCRATCH".to_string()), "{sent:?}");
    assert!(!sent.contains(&"LOADDF".to_string()), "{sent:?}");
    assert!(!fake_log(&workspace).contains("load "));
}

#[test]
fn a_scratch_command_that_connects_one_project_database_is_stopped_by_the_worker() {
    // oxabl cannot tell the path from the handshake: one database passes its
    // check. The worker's check is what stops the load.
    let guarded = workspace("");
    let (config, spec) = open(&guarded);
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let one = command_for("env-one.json", &[]);
    let one: Vec<&str> = one.iter().map(String::as_str).collect();
    let mut pool =
        start_with_command(&scratch, &spec, &one).expect("one database passes oxabl's check");
    let dir = schema_dir(&config);
    fs::write(dir.host_file("a.df"), STOCK).unwrap();

    let loaded = pool.workers_mut()[0].load_df("ledger", &dir.worker_file("a.df"), TIMEOUT);

    let Err(DfError::Failed(why)) = loaded else {
        panic!("the worker must refuse: {loaded:?}");
    };
    assert!(why.contains("not the scratch database"), "{why}");
    assert!(
        requests(&guarded).contains(&"LOADDF".to_string()),
        "the request reached the worker"
    );
    assert!(
        !fake_log(&guarded).contains("load "),
        "and nothing was loaded"
    );
    pool.shutdown();

    // The control: the same worker without its check loads into the project's
    // database, so the refusal above was the worker's.
    let unguarded = workspace(", FAKE_AVM_NO_SCRATCH_CHECK = \"1\"");
    let (config, spec) = open(&unguarded);
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let mut pool = start_with_command(&scratch, &spec, &one).unwrap();
    let dir = schema_dir(&config);
    fs::write(dir.host_file("a.df"), STOCK).unwrap();
    let loaded = pool.workers_mut()[0].load_df("ledger", &dir.worker_file("a.df"), TIMEOUT);
    assert_eq!(loaded, Ok(Load::Loaded));
    assert!(fake_log(&unguarded).contains("load ledger"));
    pool.shutdown();
}

#[test]
fn the_logical_name_of_the_scratch_database_is_what_the_command_gives_it() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let named = command_for("env.json", &["--db", "{db}", "--ld", "ledger"]);
    let named: Vec<&str> = named.iter().map(String::as_str).collect();
    let mut pool = start_with_command(&scratch, &spec, &named).expect("a scratch worker");
    let worker = &mut pool.workers_mut()[0];
    assert_eq!(worker.scratch_ldb(), Some("ledger"));
    fs::write(dir.host_file("a.df"), LEDGER).unwrap();

    assert_eq!(
        worker.load_df("ledger", &dir.worker_file("a.df"), TIMEOUT),
        Ok(Load::Loaded)
    );
    // A name that this worker did not connect is not sent at all.
    let other = worker.load_df("db", &dir.worker_file("a.df"), TIMEOUT);
    assert!(matches!(other, Err(DfError::Failed(_))), "{other:?}");
    assert_eq!(fake_log(&workspace).matches("load ").count(), 1);
    assert_eq!(
        requests(&workspace)
            .iter()
            .filter(|r| *r == "LOADDF")
            .count(),
        1
    );
    pool.shutdown();
}

#[test]
fn the_scratch_directory_is_removed_after_a_failed_load() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let (scratch, mut pool, ldb) = scratch_worker(&config, &spec);
    let directory = scratch.dir().to_path_buf();
    fs::write(dir.host_file("bad.df"), "FAKE-LOAD-ERROR broken\n").unwrap();
    let loaded = pool.workers_mut()[0].load_df(&ldb, &dir.worker_file("bad.df"), TIMEOUT);
    assert!(matches!(loaded, Ok(Load::Rejected(_))), "{loaded:?}");
    assert!(
        directory.is_dir(),
        "the directory is there while the run uses it"
    );
    pool.shutdown();

    drop(scratch);

    assert!(!directory.exists(), "{} is removed", directory.display());
    let scratch_root = config.settings.state_dir.join("scratch");
    let left: Vec<String> = fs::read_dir(scratch_root)
        .unwrap()
        .flatten()
        .map(|entry| entry.file_name().to_string_lossy().into_owned())
        .filter(|name| name.len() == 16)
        .collect();
    assert!(left.is_empty(), "no run directory is left: {left:?}");
}

#[test]
fn an_old_scratch_directory_is_listed_and_removed_by_name() {
    let workspace = workspace("");
    let (config, _) = open(&workspace);
    let old = config
        .settings
        .state_dir
        .join("scratch")
        .join("0123456789abcdef");
    fs::create_dir_all(&old).unwrap();
    fs::write(old.join("s0123456789abcdef.db"), b"a run that was killed").unwrap();

    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();

    assert_eq!(scratch.stale(), ["0123456789abcdef"]);
    assert!(!old.exists());
    assert!(scratch.dir().is_dir());
}

#[test]
fn a_create_command_that_fails_is_reported_and_leaves_nothing() {
    let workspace = workspace(", FAKE_AVM_CREATE_FAIL = \"1\"");
    let (config, _) = open(&workspace);

    let made = ScratchDb::create(&config, &Cancel::new());

    let Err(ScratchError::Create(why)) = made else {
        panic!("the create command fails");
    };
    assert!(why.contains("Unable to create database"), "{why}");
    let left = fs::read_dir(config.settings.state_dir.join("scratch"))
        .unwrap()
        .flatten()
        .filter(|entry| entry.path().is_dir())
        .count();
    assert_eq!(left, 0, "no run directory is left");
}
