//! The delta `.df` that `oxabl db diff --format df` writes, loaded onto a
//! database that holds the old schema: the result equals the new schema, and
//! equals what the delta of `prodict/dump_inc.p` makes. Opt-in; every test is
//! `#[ignore]` and needs the variables of `schema/mod.rs`.
//!
//! For each pair, three scratch databases are made. One loads the old schema
//! and our delta; one loads the new schema; for the pair that has a delta of
//! `dump_inc.p` (`fixtures/delta/dump-inc/delta.df`), one loads the old schema
//! and that delta. Each is dumped, and the dumps are compared with the
//! structural diff. A pair whose delta OpenEdge refuses prints its error text
//! as `EVIDENCE` lines.
//!
//! The delta of `dump_inc.p` and ours make the same schema only for a pair
//! that adds no unique index to an existing table: `dump_inc.p` writes such an
//! index `INACTIVE` (step DL07), ours is active, as the new schema has it. So
//! each is also compared with the new schema on its own.

use std::fs;
use std::path::{Path, PathBuf};
use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::scratch::ScratchDb;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Load, PoolSpec, SchemaDir};
use oxabl_schema::{
    PrintOptions, RenameHints, Schema, SchemaLoader, diff, read_rename_hints, write_delta,
};

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::{setup, var};

/// Long enough for a load of a small schema and a dump.
const TIMEOUT: Duration = Duration::from_secs(600);

/// The trailer of the deltas that the test writes: a file with no trailer may
/// not load (step TR03).
const CODEPAGE: &str = "iso8859-1";

fn json_list(name: &str) -> Vec<String> {
    serde_json::from_str(&var(name))
        .unwrap_or_else(|error| panic!("{name} is a JSON array of strings: {error}"))
}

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

/// What the tests need to make scratch databases.
struct Scratch {
    config: BuildWorkspace,
    spec: PoolSpec,
    dir: SchemaDir,
}

impl Scratch {
    fn new(workspace: &Compile) -> Scratch {
        let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
        let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
        let dir = SchemaDir::new(
            &config.settings.state_dir,
            &config.settings.root,
            "openedge-delta",
        );
        dir.create().expect("the schema directory");
        Scratch { config, spec, dir }
    }

    /// A new empty database with `files` loaded in order, then dumped: the
    /// text of the dump, or the error text of the file that OpenEdge refused.
    fn dump_after(&self, label: &str, files: &[(&str, &str)]) -> Result<String, String> {
        let scratch = ScratchDb::create(&self.config, &Cancel::new()).expect("a scratch database");
        let (mut pool, _, _) = scratch
            .start_worker(&self.spec, &Cancel::new())
            .expect("a scratch worker");
        let worker = &mut pool.workers_mut()[0];
        let ldb = worker.scratch_ldb().expect("a scratch worker").to_string();
        let mut outcome = Ok(());
        for (name, text) in files {
            let file = format!("{label}-{name}.df");
            fs::write(self.dir.host_file(&file), text).expect("the file");
            match worker.load_df(&ldb, &self.dir.worker_file(&file), TIMEOUT) {
                Ok(Load::Loaded) => {}
                Ok(Load::Rejected(text)) => outcome = Err(format!("{name} was refused: {text}")),
                Err(error) => outcome = Err(format!("{name}: {error:?}")),
            }
            if outcome.is_err() {
                break;
            }
        }
        let dump = format!("{label}-dump.df");
        let dumped = outcome.map(|()| {
            worker
                .dump_df(&ldb, &self.dir.worker_file(&dump), TIMEOUT)
                .unwrap_or_else(|error| panic!("the dump of {label} failed: {error:?}"));
            fs::read_to_string(self.dir.host_file(&dump)).expect("the dump is a file")
        });
        pool.shutdown();
        dumped
    }
}

fn load_text(text: &str) -> Schema {
    let tmp = tempfile::tempdir().expect("a temporary directory");
    let path = tmp.path().join("dump.df");
    fs::write(&path, text).expect("the dump");
    let (schema, _) =
        SchemaLoader::load_files_without_metaschema(&[path], &oxabl_workspace::RealFileSystem);
    schema
}

/// The difference of two dumps, without the physical attributes: a dump holds
/// storage that the fixtures do not set.
fn dump_difference(left: &str, right: &str) -> String {
    let d = diff(&load_text(left), &load_text(right), &RenameHints::default());
    d.logical_only().to_text()
}

struct Pair {
    name: String,
    a: String,
    b: String,
    renames: String,
    inc: Option<String>,
}

fn pairs() -> Vec<Pair> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_schema/fixtures");
    let mut out = Vec::new();
    for group in ["delta", "delta-write"] {
        let mut dirs: Vec<PathBuf> = fs::read_dir(root.join(group))
            .expect("the fixtures")
            .map(|entry| entry.expect("an entry").path())
            .filter(|path| path.is_dir())
            .collect();
        dirs.sort();
        for dir in dirs {
            let read = |name: &str| fs::read_to_string(dir.join(name)).ok();
            out.push(Pair {
                name: dir.file_name().unwrap().to_string_lossy().into_owned(),
                a: read("a.df").expect("a.df"),
                b: read("b.df").expect("b.df"),
                renames: read("rename.txt")
                    .or_else(|| read("renames.txt"))
                    .unwrap_or_default(),
                // Only the pair that is the real output of `dump_inc.p`.
                inc: if group == "delta" && dir.ends_with("dump-inc") {
                    read("delta.df")
                } else {
                    None
                },
            });
        }
    }
    out
}

/// Our delta, loaded onto the old schema, dumps to the new schema.
#[test]
#[ignore = "needs a real AVM and a scratch database; see the module docs"]
fn our_delta_loads_onto_a_with_the_result_b() {
    let target = setup();
    let workspace = scratch_workspace(&target);
    let scratch = Scratch::new(&workspace);
    let options = PrintOptions {
        codepage: Some(CODEPAGE.to_string()),
        ..PrintOptions::default()
    };
    let mut wrong = Vec::new();
    for pair in pairs() {
        let (hints, problems) = read_rename_hints(&pair.renames);
        assert!(problems.is_empty(), "{}: {problems:?}", pair.name);
        let (a, b) = (load_text(&pair.a), load_text(&pair.b));
        let delta = match write_delta(&diff(&a, &b, &hints), &a, &b, &options) {
            Ok(delta) => delta,
            Err(error) => panic!("{}: {error}", pair.name),
        };
        let label = pair.name.replace('-', "");
        let ours = scratch.dump_after(
            &format!("{label}o"),
            &[("a", &pair.a), ("delta", &delta.text)],
        );
        let want = scratch.dump_after(&format!("{label}b"), &[("b", &pair.b)]);
        match (ours, want) {
            (Ok(ours), Ok(want)) => {
                let left = dump_difference(&ours, &want);
                eprintln!(
                    "EVIDENCE DL {}: difference of the dumps: {left:?}",
                    pair.name
                );
                if !left.is_empty() {
                    wrong.push(format!("{}:\n{left}", pair.name));
                }
            }
            (Err(refused), _) => {
                eprintln!(
                    "EVIDENCE DL {}: our delta was refused: {refused}",
                    pair.name
                );
                wrong.push(format!("{}: {refused}\n{}", pair.name, delta.text));
            }
            (_, Err(refused)) => panic!("{}: b did not load: {refused}", pair.name),
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

/// The delta of `prodict/dump_inc.p` and ours, each loaded onto the old schema,
/// dump to schemas with no difference from each other (step DL07).
#[test]
#[ignore = "needs a real AVM and a scratch database; see the module docs"]
fn our_delta_and_the_delta_of_dump_inc_make_the_same_schema() {
    let target = setup();
    let workspace = scratch_workspace(&target);
    let scratch = Scratch::new(&workspace);
    let options = PrintOptions {
        codepage: Some(CODEPAGE.to_string()),
        ..PrintOptions::default()
    };
    let pair = pairs()
        .into_iter()
        .find(|pair| pair.inc.is_some())
        .expect("the pair of dump_inc.p");
    let inc = pair.inc.as_deref().expect("its delta");
    let (hints, _) = read_rename_hints(&pair.renames);
    let (a, b) = (load_text(&pair.a), load_text(&pair.b));
    let ours = write_delta(&diff(&a, &b, &hints), &a, &b, &options)
        .unwrap_or_else(|error| panic!("{error}"));

    let with_ours = scratch
        .dump_after("incours", &[("a", &pair.a), ("delta", &ours.text)])
        .expect("our delta loads");
    let with_inc = scratch
        .dump_after("incinc", &[("a", &pair.a), ("delta", inc)])
        .expect("the delta of dump_inc.p loads");
    let with_b = scratch
        .dump_after("incb", &[("b", &pair.b)])
        .expect("b loads");
    assert_eq!(
        dump_difference(&with_ours, &with_inc),
        "",
        "ours and dump_inc.p"
    );
    assert_eq!(dump_difference(&with_ours, &with_b), "", "ours and b");
    assert_eq!(dump_difference(&with_inc, &with_b), "", "dump_inc.p and b");
}
