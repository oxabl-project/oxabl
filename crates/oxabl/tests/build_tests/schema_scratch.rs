//! Loading a `.df` file into a scratch database, through the workers
//! (`SCRATCH`, `LOADDF`), against the fake AVM and through the public
//! `oxabl::build` API. A scratch database is made on Unix only.
//!
//! A load never reaches a database of the project. Two checks hold it: oxabl
//! sends `LOADDF` only to a worker that connects the scratch database alone,
//! and the worker refuses unless `SCRATCH` named the one connected database.
//! The tests show each check alone, and what happens when both are gone.

use crate::common::wait::Deadline;
use std::collections::BTreeMap;
use std::fs;
use std::path::PathBuf;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::error::BuildError;
use oxabl::build::scratch::{ScratchDb, ScratchError};
use oxabl::build::worker::frame::{Reply, Request};
use oxabl::build::worker::program;
use oxabl::build::worker::random::token;
use oxabl::build::worker::session::{Session, SpawnSpec};
use oxabl::build::worker::{
    Cancel, DfError, Load, Pool, PoolError, PoolSpec, SchemaDir, ScratchDatabase, ScratchTarget,
};

use super::schema_workers::{
    LEDGER, STOCK, TIMEOUT, fake_log, open, requests, schema_dir, schema_dir_named, workspace,
};
use crate::common::{Workspace, fake_avm};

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

    // The real load writes `<ldb>.e` in the working directory and raises no
    // `ERROR`; the fake answers `LOADERR` with that text. A load with
    // an error is never `Loaded` and leaves nothing in the database.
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
    let deadline = Deadline::after(TIMEOUT).at();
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
        self.session.recv(Deadline::after(TIMEOUT).at()).unwrap()
    }

    fn name_scratch(&mut self, pairs: &[(&str, &str)]) {
        let pairs: Vec<(String, String)> = pairs
            .iter()
            .map(|(ldb, path)| (ldb.to_string(), path.to_string()))
            .collect();
        self.session
            .send(&Request::Scratch {
                id: 5,
                pairs: &pairs,
            })
            .unwrap();
        let reply = self.session.recv(Deadline::after(TIMEOUT).at()).unwrap();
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
    plain.name_scratch(&[("ledger", "/some/where/s1")]);
    assert!(refusal(plain.load("ledger")).contains("exactly the databases"));
    plain.session.kill();

    // A scratch worker: one database, the one that SCRATCH named.
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let target = scratch.target().paths()[0].to_string();
    let mut worker = raw_worker(
        &workspace,
        &config,
        &spec,
        "raw-scratch",
        &["--db".into(), target.clone()],
    );
    assert!(refusal(worker.load("db")).contains("not a scratch worker"));
    worker.name_scratch(&[("db", "/another/database")]);
    assert!(refusal(worker.load("db")).contains("not the scratch database"));
    worker.name_scratch(&[("ledger", &target)]);
    assert!(refusal(worker.load("db")).contains("not the scratch database"));
    worker.name_scratch(&[("db", &target)]);
    assert!(refusal(worker.load("ledger")).contains("not a connected database"));
    assert!(
        !fake_log(&workspace).contains("load "),
        "no refused load happened"
    );
    // The control: the same request, right named, loads.
    assert!(matches!(worker.load("db"), Reply::Loaded { .. }));
    assert!(fake_log(&workspace).contains("load db"));
    worker.session.kill();
}

/// Two empty databases below the directory of `scratch`, as `create` makes
/// them.
fn two_databases(scratch: &ScratchDb) -> [String; 2] {
    ["db0", "db1"].map(|name| {
        let path = scratch.dir().join(name).to_string_lossy().into_owned();
        fs::write(format!("{path}.db"), b"").unwrap();
        path
    })
}

#[test]
fn a_worker_with_two_scratch_databases_refuses_every_pair_that_does_not_match() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let [first, second] = two_databases(&scratch);
    let connect = [
        "--db", &first, "--ld", "ledger", "--db", &second, "--ld", "stock",
    ]
    .map(str::to_string);
    let mut worker = raw_worker(&workspace, &config, &spec, "raw-two", &connect);

    worker.name_scratch(&[("ledger", &first)]);
    assert!(refusal(worker.load("ledger")).contains("exactly the databases"));
    for pairs in [
        [("stock", second.as_str()), ("ledger", first.as_str())],
        [("ledger", second.as_str()), ("stock", first.as_str())],
        [("ledger", first.as_str()), ("stock", "/another/database")],
        [("ledger", first.as_str()), ("audit", second.as_str())],
    ] {
        worker.name_scratch(&pairs);
        let why = refusal(worker.load("ledger"));
        assert!(why.contains("not the scratch database"), "{pairs:?}: {why}");
    }
    worker.name_scratch(&[("ledger", &first), ("stock", &second)]);
    assert!(refusal(worker.load("audit")).contains("not a connected database"));
    assert!(
        !fake_log(&workspace).contains("load "),
        "no refused load happened"
    );
    for ldb in ["ledger", "stock"] {
        assert!(matches!(worker.load(ldb), Reply::Loaded { .. }), "{ldb}");
        assert!(fake_log(&workspace).contains(&format!("load {ldb}")));
    }
    worker.session.kill();
}

#[test]
fn a_scratch_command_connects_each_named_database_in_the_order_of_the_target() {
    let workspace = workspace("");
    let (config, spec) = open(&workspace);
    let dir = schema_dir(&config);
    let scratch = ScratchDb::create(&config, &Cancel::new()).unwrap();
    let [first, second] = two_databases(&scratch);
    let target = ScratchTarget::Named(vec![
        ScratchDatabase {
            ldb: "ledger".into(),
            db: first,
        },
        ScratchDatabase {
            ldb: "stock".into(),
            db: second,
        },
    ]);
    let start = |databases: &[&str]| {
        let command = command_for("env.json", databases);
        let command: Vec<&str> = command.iter().map(String::as_str).collect();
        start_with_command(target.clone(), &spec, &command)
    };

    // `{db:<name>}` matches a name with ASCII case ignored.
    let mut pool = start(&[
        "--db",
        "{db:Ledger}",
        "--ld",
        "ledger",
        "--db",
        "{db:stock}",
        "--ld",
        "stock",
    ])
    .expect("each scratch database, in order");
    fs::write(dir.host_file("b.df"), STOCK).unwrap();
    let loaded = pool.workers_mut()[0].load_df("Stock", &dir.worker_file("b.df"), TIMEOUT);
    assert_eq!(loaded, Ok(Load::Loaded));
    pool.shutdown();

    let swapped = start(&[
        "--db",
        "{db:stock}",
        "--ld",
        "stock",
        "--db",
        "{db:ledger}",
        "--ld",
        "ledger",
    ]);
    let Err(PoolError::Config(why)) = swapped else {
        panic!("DICTDB would be another database");
    };
    assert!(why.contains("[stock, ledger]"), "{why}");
    for unknown in ["{db:audit}", "{db}"] {
        let Err(PoolError::Config(why)) = start(&["--db", unknown]) else {
            panic!("{unknown} names no scratch database");
        };
        assert!(why.contains("is not a placeholder"), "{why}");
        assert!(why.contains("{db:stock}"), "it names the others: {why}");
    }
}

/// The scratch worker started with `command` in place of the configured one:
/// the pool, or why it did not start.
fn start_with_command(
    target: ScratchTarget,
    spec: &PoolSpec,
    command: &[&str],
) -> Result<Pool, PoolError> {
    let mut wrong = spec.clone();
    wrong.command = command.iter().map(|arg| arg.to_string()).collect();
    wrong.count = 1;
    wrong.scratch = Some(target);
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
        scratch.target().clone(),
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
    let mut pool = start_with_command(scratch.target().clone(), &spec, &one)
        .expect("one database passes oxabl's check");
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
    let mut pool = start_with_command(scratch.target().clone(), &spec, &one).unwrap();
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
    let mut pool =
        start_with_command(scratch.target().clone(), &spec, &named).expect("a scratch worker");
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

/// Replaces `"--db", "{db}"` of `[build.scratch].command` with `connect`.
fn scratch_command_connects(workspace: &Workspace, connect: &str) {
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    let one = "\"--db\", \"{db}\"]";
    assert!(config.contains(one), "{config}");
    workspace.write("oxabl.toml", &config.replace(one, &format!("{connect}]")));
}

#[test]
fn each_named_database_is_made_at_db_and_its_index_whatever_its_name() {
    let workspace = workspace("");
    scratch_command_connects(
        &workspace,
        r#""--db", "{db:Ledger}", "--ld", "ledger", "--db", "{db:stock}", "--ld", "stock""#,
    );
    let (config, spec) = open(&workspace);
    let names = ["ledger".to_string(), "stock".to_string()];

    let scratch = ScratchDb::create_named(&config, &names, &Cancel::new()).unwrap();

    let paths: Vec<PathBuf> = scratch.target().paths().iter().map(PathBuf::from).collect();
    assert_eq!(
        paths,
        [scratch.dir().join("db0"), scratch.dir().join("db1")]
    );
    for path in &paths {
        assert!(path.with_extension("db").is_file(), "create made {path:?}");
    }
    let (mut pool, _, _) = scratch
        .start_worker(&spec, &Cancel::new())
        .expect("a worker of both");
    assert_eq!(pool.workers_mut()[0].scratch_ldb(), Some("ledger"));
    pool.shutdown();
}

#[test]
fn a_placeholder_of_a_database_that_is_not_listed_is_a_configuration_error() {
    let workspace = workspace("");
    scratch_command_connects(&workspace, r#""--db", "{db:other}""#);

    let error =
        BuildWorkspace::open(Some(workspace.root())).expect_err("{db:other} names no database");

    assert!(matches!(error, BuildError::Usage(_)), "{error:?}");
    let error = error.to_string();
    assert!(error.contains("[build.scratch].command"), "{error}");
    assert!(error.contains("`{db:other}`"), "{error}");
    assert!(error.contains("{db:ledger}"), "{error}");
}
