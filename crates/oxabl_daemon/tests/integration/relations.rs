//! `oxabl/relations`, asked of the daemon in the process after the handshake.

use std::fs;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_daemon::relations::answer_relations;
use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    CONTRACT_VERSION, ClientKind, HandshakeRequest, RelationsRequest, RelationsResponse, Sourced,
    TableUsageResponse, method,
};
use oxabl_pipeline::ConfigOverrides;
use serde_json::{Value, json};

use crate::common::wait;

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustNum\" OF \"ordhead\" AS integer\n  ORDER 20\n\n\
    ADD FIELD \"Ref\" OF \"ordhead\" AS integer\n  ORDER 30\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n\
    ADD TABLE \"loose\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"Code\" OF \"loose\" AS character\n  ORDER 10\n\n.\n";

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n";

const OF_JOIN: &str = "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.\n";
const REF_JOIN: &str =
    "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.Ref = customer.CustNum: END.\n";

struct Daemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
}

impl Daemon {
    fn start(root: &Path) -> Daemon {
        Daemon::start_on(root, SessionHost::new())
    }

    fn start_on(root: &Path, host: SessionHost) -> Daemon {
        let dispatch = default_dispatch();
        let mut client = ClientContext::default();
        let answer = dispatch
            .call(
                &host,
                &mut client,
                method::HANDSHAKE,
                serde_json::to_value(HandshakeRequest::new(
                    ClientKind::Editor,
                    root.to_string_lossy(),
                ))
                .unwrap(),
            )
            .expect("the handshake");
        assert_eq!(answer["contract_version"], json!(CONTRACT_VERSION));
        Daemon {
            dispatch,
            host,
            client,
        }
    }

    fn call<T: serde::de::DeserializeOwned>(&mut self, name: &str, params: Value) -> T {
        let answer = self
            .dispatch
            .call(&self.host, &mut self.client, name, params)
            .unwrap_or_else(|error| panic!("{name} failed: {error}"));
        match serde_json::from_value(answer).unwrap() {
            Sourced::Available { value } => value,
            Sourced::Unavailable { reason } => panic!("unavailable: {reason}"),
        }
    }

    fn relations(&mut self, params: Value) -> RelationsResponse {
        self.call(method::RELATIONS, params)
    }
}

fn workspace(programs: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix("rl-").tempdir().unwrap();
    fs::write(dir.path().join("oxabl.toml"), TOML).unwrap();
    fs::write(dir.path().join("schema.df"), DF).unwrap();
    for (name, text) in programs {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

fn summary(answer: &RelationsResponse) -> Vec<(String, String, u16, String)> {
    answer
        .relations
        .iter()
        .map(|r| (r.from.clone(), r.to.clone(), r.confidence, r.state.clone()))
        .collect()
}

#[test]
fn the_relations_of_a_pass_have_their_evidence_and_the_stamps_of_the_pass() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.relations(json!({}));
    assert!(answer.schema.loaded);
    assert_eq!(
        summary(&answer),
        [("ordhead".into(), "customer".into(), 800, "inferred".into())]
    );
    assert_eq!(answer.total, 1);
    assert!(!answer.truncated && answer.warnings.is_empty());
    let relation = &answer.relations[0];
    assert_eq!(relation.key, "CustNum");
    assert_eq!(
        (
            relation.pairs[0].from.as_str(),
            relation.pairs[0].to.as_str()
        ),
        ("CustNum", "CustNum")
    );
    assert_eq!(relation.evidence_count, 2);
    let kinds: Vec<&str> = relation.evidence.iter().map(|e| e.kind.as_str()).collect();
    assert_eq!(kinds, ["of", "name-match"]);
    let of = &relation.evidence[0];
    assert!(of.root.as_ref().unwrap().ends_with("a.p"));
    let place = of.place.as_ref().unwrap();
    assert!(place.path.ends_with("a.p") && !place.include);
    let text = OF_JOIN.as_bytes();
    assert_eq!(
        &text[place.span.start as usize..place.span.end as usize],
        b"OF customer"
    );
    assert!(relation.evidence[1].root.is_none() && relation.evidence[1].place.is_none());
}

#[test]
fn a_table_filter_keeps_the_relations_that_touch_the_table() {
    let dir = workspace(&[("a.p", REF_JOIN)]);
    let mut daemon = Daemon::start(dir.path());
    let all = daemon.relations(json!({}));
    assert_eq!(all.total, 2, "{:?}", summary(&all));
    for name in ["customer", "ORDHEAD"] {
        let one = daemon.relations(json!({"table": name}));
        assert_eq!(one.total, 2, "{name}");
        assert_eq!(one.table.as_deref(), Some(name.to_lowercase().as_str()));
    }
    // A table the relations do not touch, and a table the schema does not have.
    let loose = daemon.relations(json!({"table": "loose"}));
    assert_eq!((loose.table.as_deref(), loose.total), (Some("loose"), 0));
    let unknown = daemon.relations(json!({"table": "nothing"}));
    assert_eq!((unknown.table, unknown.total), (None, 0));
    assert!(unknown.relations.is_empty());
}

#[test]
fn editing_the_overrides_file_changes_the_next_answer_and_runs_no_pass() {
    let dir = workspace(&[("a.p", OF_JOIN), ("b.p", "FIND FIRST customer NO-LOCK.\n")]);
    let mut daemon = Daemon::start(dir.path());
    let before = daemon.relations(json!({}));
    assert_eq!(before.relations[0].state, "inferred");
    // A page cursor names its pass: it stays good while the pass stays.
    let page: TableUsageResponse = daemon.call(
        method::TABLE_USAGE,
        json!({"table": "customer", "limit": 1}),
    );
    let cursor = page.next.expect("a second unit reads the table");

    let overrides = dir.path().join("oxabl-relations.toml");
    fs::write(
        &overrides,
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    )
    .unwrap();
    let rejected = daemon.relations(json!({}));
    assert_eq!(rejected.relations[0].state, "rejected");
    assert_eq!(rejected.relations[0].confidence, 0);
    assert_eq!(
        rejected.relations[0].evidence_count, 2,
        "the evidence stays"
    );

    fs::write(
        &overrides,
        "[[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"Nope\", \"CustNum\"]]\n",
    )
    .unwrap();
    let warned = daemon.relations(json!({}));
    assert_eq!(warned.relations[0].state, "inferred");
    assert_eq!(warned.warnings.len(), 1, "{:?}", warned.warnings);
    assert!(warned.warnings[0].contains("`Nope`"));

    fs::remove_file(&overrides).unwrap();
    let removed = daemon.relations(json!({}));
    assert_eq!(summary(&removed), summary(&before));
    assert!(removed.warnings.is_empty());

    // The same pass served all of these: its cursor still reads.
    let next: TableUsageResponse = daemon.call(
        method::TABLE_USAGE,
        json!({"table": "customer", "limit": 1, "cursor": cursor}),
    );
    assert_eq!(next.units.len(), 1);
}

#[test]
fn a_session_that_never_asks_for_relations_keeps_no_usage() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    let mut daemon = Daemon::start(dir.path());
    daemon
        .dispatch
        .call(&daemon.host, &mut daemon.client, method::REINDEX, json!({}))
        .expect("a pass runs");
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    assert_eq!(
        oxabl_daemon::usage::stored_usage_rows(&daemon.host, &root),
        None
    );
    daemon.relations(json!({}));
    assert!(oxabl_daemon::usage::stored_usage_rows(&daemon.host, &root).is_some());
}

/// The background job of the stored pass, once it has ended. A bound for a
/// failure, not a measure.
fn ended_job(daemon: &Daemon, root: &Path) -> oxabl_daemon::usage::JobStats {
    ended_jobs(daemon, root, 1)
}

/// Holds `site` in the workspace at `dir` until the file `release` exists.
fn hold_until(dir: &Path, site: &str, release: &Path) {
    let marker = format!("# OXABL-TEST-HOLD:{site}@120000|{}|\n", release.display());
    fs::write(dir.join("oxabl-relations.toml"), marker).unwrap();
}

/// The jobs of the stored pass, once `started` of them ran and none runs.
fn ended_jobs(daemon: &Daemon, root: &Path, started: u64) -> oxabl_daemon::usage::JobStats {
    let stats = || oxabl_daemon::usage::job_stats(&daemon.host, root).expect("a pass is stored");
    wait::until("the job of the stored pass ends", || {
        let stats = stats();
        stats.started >= started && !stats.running
    });
    stats()
}

#[test]
fn a_stored_pass_with_usage_gets_one_job_that_builds_its_index_and_relations() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let mut daemon = Daemon::start(&root);
    // The request makes the pass keep usage; the job follows the pass.
    let _: TableUsageResponse = daemon.call(method::TABLE_USAGE, json!({"table": "customer"}));
    let stats = ended_job(&daemon, &root);
    assert_eq!(stats.started, 1, "{stats:?}");
    assert!(stats.index_built && stats.relations_built, "{stats:?}");
    // Requests of every kind read what the job made: no second job.
    for _ in 0..3 {
        daemon.relations(json!({}));
        let _: TableUsageResponse = daemon.call(method::TABLE_USAGE, json!({"table": "customer"}));
    }
    let after = oxabl_daemon::usage::job_stats(&daemon.host, &root).unwrap();
    assert_eq!(after.started, 1, "{after:?}");
}

#[test]
fn an_edit_that_lands_before_the_job_looks_at_its_pass_ends_the_job() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    // The job waits, before it looks at its pass, until the test makes `release`.
    let release = dir.path().join("release");
    hold_until(dir.path(), "daemon.usage-job", &release);
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let mut daemon = Daemon::start(&root);
    let _: TableUsageResponse = daemon.call(method::TABLE_USAGE, json!({"table": "customer"}));
    // An edit of a buffer: the stored pass is behind the session.
    daemon.host.with(|sessions| {
        sessions.for_root(&root).set_buffer(
            "a.p",
            format!("{OF_JOIN}MESSAGE \"edited\".\n"),
            Some(root.join("a.p")),
        );
    });
    fs::write(&release, "").unwrap();
    let stats = ended_job(&daemon, &root);
    assert_eq!(stats.started, 1, "{stats:?}");
    assert!(
        !stats.relations_built,
        "the job built the relations of a pass that an edit left behind: {stats:?}"
    );
    // A request that finds the relations missing starts a job of its own, and
    // an edit does not stop that one: it asks for what the stored pass has.
    oxabl_daemon::usage::start_job(&daemon.host, &root);
    let stats = ended_jobs(&daemon, &root, 2);
    assert_eq!(stats.started, 2, "{stats:?}");
    assert!(stats.relations_built, "{stats:?}");
}

#[test]
fn a_job_runs_for_a_pass_once_however_often_it_is_asked_for() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    // The build of the relations waits until the test makes `release`: the job
    // runs while it is asked for.
    let release = dir.path().join("release");
    hold_until(dir.path(), "daemon.relations", &release);
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let mut daemon = Daemon::start(&root);
    let _: TableUsageResponse = daemon.call(method::TABLE_USAGE, json!({"table": "customer"}));
    for _ in 0..10 {
        oxabl_daemon::usage::start_job(&daemon.host, &root);
    }
    let asked = oxabl_daemon::usage::job_stats(&daemon.host, &root).unwrap();
    assert_eq!((asked.started, asked.running), (1, true), "{asked:?}");
    fs::write(&release, "").unwrap();
    let stats = ended_job(&daemon, &root);
    assert!(stats.relations_built, "{stats:?}");
    // Built and current: no job starts for the pass.
    for _ in 0..10 {
        oxabl_daemon::usage::start_job(&daemon.host, &root);
    }
    let after = oxabl_daemon::usage::job_stats(&daemon.host, &root).unwrap();
    assert_eq!((after.started, after.running), (1, false), "{after:?}");
}

#[test]
fn a_request_that_waits_for_the_build_of_the_relations_ends_when_it_is_cancelled() {
    let dir = workspace(&[("a.p", OF_JOIN)]);
    // The build waits until the test makes `release`.
    let release = dir.path().join("release");
    hold_until(dir.path(), "daemon.relations", &release);
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let mut daemon = Daemon::start(&root);
    // The first request makes the pass keep usage, and the job of the pass
    // starts to build the relations.
    let _: TableUsageResponse = daemon.call(method::TABLE_USAGE, json!({"table": "customer"}));
    wait::until("the build of the relations starts", || {
        oxabl_daemon::usage::job_stats(&daemon.host, &root).is_some_and(|s| s.relations_building)
    });
    // The build is under way: a request that waits for it is cancelled.
    let request: RelationsRequest = serde_json::from_value(json!({})).unwrap();
    let cancel = std::sync::Arc::new(AtomicBool::new(false));
    let waiter = {
        let (host, root, cancel) = (
            daemon.host.clone(),
            root.clone(),
            std::sync::Arc::clone(&cancel),
        );
        std::thread::spawn(move || {
            answer_relations(&host, &root, &request, &cancel)
                .unwrap()
                .is_none()
        })
    };
    std::thread::sleep(std::time::Duration::from_millis(100));
    cancel.store(true, Ordering::Relaxed);
    // The build is held, so only the cancel can end the request.
    assert!(
        waiter.join().unwrap(),
        "the cancelled request waited for the build"
    );
    fs::write(&release, "").unwrap();
    // The job goes on and builds them.
    let stats = ended_job(&daemon, &root);
    assert!(stats.relations_built, "{stats:?}");
}

#[test]
fn with_two_databases_a_relation_and_the_request_name_the_database() {
    let dir = tempfile::Builder::new().prefix("rl2-").tempdir().unwrap();
    let write = |name: &str, text: &str| fs::write(dir.path().join(name), text).unwrap();
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    );
    write("dba.df", DF);
    write("dbb.df", DF);
    write(
        "a.p",
        "FOR EACH dba.customer NO-LOCK, EACH dbb.ordhead NO-LOCK\n\
         WHERE dbb.ordhead.Ref = dba.customer.CustNum: END.\n",
    );
    let host = SessionHost::with_overrides(ConfigOverrides::default());
    let mut daemon = Daemon::start_on(dir.path(), host);

    let answer = daemon.relations(json!({"table": "dbb.ordhead"}));
    assert_eq!(answer.table.as_deref(), Some("dbb.ordhead"));
    let rows = summary(&answer);
    // The join of the program: `Ref` is no name of the key.
    let joined = (
        "dbb.ordhead".into(),
        "dba.customer".into(),
        300,
        "inferred".into(),
    );
    assert!(rows.contains(&joined), "{rows:?}");
    let either =
        |row: &(String, String, u16, String)| row.0 == "dbb.ordhead" || row.1 == "dbb.ordhead";
    assert!(rows.iter().all(either), "{rows:?}");

    // Two databases hold the name, so it means no table.
    let answer = daemon.relations(json!({"table": "ordhead"}));
    assert_eq!((answer.table, answer.total), (None, 0));
}
