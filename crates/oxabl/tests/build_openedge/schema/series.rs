//! `oxabl build` with a compile key that holds the part of the schema that a
//! unit uses: after every edit of a series of schema and source edits, the
//! r-code of the incremental build is equal to the r-code of a clean build
//! (`common::openedge::oracle`).
//!
//! One scratch database lives through the series. A schema edit loads a delta
//! `.df` into it and writes its dump as the schema file of the project. Each edit
//! puts one change in, or takes it out when it is in. An edit after which the
//! build fails is taken back.
//!
//! `OXABL_SCHEMA_BUILD_EDITS` is the number of edits (100),
//! `OXABL_SCHEMA_BUILD_EVERY` is the number of edits between two comparisons
//! (10) and `OXABL_SCHEMA_SEED` chooses the edits (1).

use std::collections::BTreeMap;
use std::fs;
use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::scratch::ScratchDb;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Load, PoolSpec, SchemaDir, ScratchTarget};
use serde_json::Value;

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::common::openedge::oracle::{Compared, assert_clean};
use crate::setup;
use crate::signature_campaign::{Random, number};

/// Long enough for a load of a small schema and a dump.
const TIMEOUT: Duration = Duration::from_secs(600);

type Sources = BTreeMap<&'static str, String>;

const BASE_SCHEMA: &str = r#"ADD SEQUENCE "next-cust"
  INITIAL 0
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD SEQUENCE "next-order"
  INITIAL 0
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD TABLE "customer"
  AREA "Schema Area"
  DUMP-NAME "customer"

ADD FIELD "cust-num" OF "customer" AS integer
  ORDER 10

ADD FIELD "name" OF "customer" AS character
  FORMAT "x(8)"
  ORDER 20

ADD FIELD "balance" OF "customer" AS decimal
  ORDER 30

ADD TABLE "orders"
  AREA "Schema Area"
  DUMP-NAME "orders"

ADD FIELD "order-num" OF "orders" AS integer
  ORDER 10

ADD FIELD "order-date" OF "orders" AS date
  ORDER 20

ADD FIELD "total" OF "orders" AS decimal
  ORDER 30

ADD INDEX "by-num" ON "orders"
  AREA "Schema Area"
  PRIMARY
  INDEX-FIELD "order-num" ASCENDING

ADD TABLE "product"
  AREA "Schema Area"
  DUMP-NAME "product"

ADD FIELD "prod-num" OF "product" AS integer
  ORDER 10

ADD FIELD "prod-name" OF "product" AS character
  FORMAT "x(8)"
  ORDER 20

ADD TABLE "region"
  AREA "Schema Area"
  DUMP-NAME "region"

ADD FIELD "region-code" OF "region" AS character
  FORMAT "x(4)"
  ORDER 10

ADD TABLE "depot"
  AREA "Schema Area"
  DUMP-NAME "depot"

ADD FIELD "depot-code" OF "depot" AS character
  FORMAT "x(4)"
  ORDER 10

ADD FIELD "city" OF "depot" AS character
  FORMAT "x(8)"
  ORDER 20

"#;

/// A delta that puts a change in and the delta that takes it out.
struct SchemaChange {
    name: String,
    on: String,
    off: String,
}

fn table(name: &str, field: &str) -> String {
    format!(
        "ADD TABLE \"{name}\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"{name}\"\n\n\
         ADD FIELD \"{field}\" OF \"{name}\" AS character\n  FORMAT \"x(8)\"\n  ORDER 10\n\n"
    )
}

fn field(table: &str, name: &str, order: usize) -> String {
    format!(
        "ADD FIELD \"{name}\" OF \"{table}\" AS character\n  FORMAT \"x(8)\"\n  ORDER {order}\n\n"
    )
}

fn schema_changes() -> Vec<SchemaChange> {
    let mut changes = Vec::new();
    let mut add = |name: &str, on: String, off: String| {
        changes.push(SchemaChange {
            name: name.to_string(),
            on,
            off,
        });
    };
    // Names that no unit has, a name that an abbreviation shares, and a name
    // that a reference completes.
    for (name, column) in [
        ("history", "stamp"),
        ("journal", "entry-text"),
        ("custody", "stamp"),
        ("oldcustomer", "stamp"),
        ("archive", "total"),
    ] {
        add(
            &format!("add table {name}"),
            table(name, column),
            format!("DROP TABLE \"{name}\"\n\n"),
        );
    }
    for (order, of) in ["customer", "orders", "product", "region", "depot"]
        .iter()
        .enumerate()
    {
        let name = format!("extra-{of}");
        add(
            &format!("add field {name}"),
            field(of, &name, 100 + order),
            format!("DROP FIELD \"{name}\" OF \"{of}\"\n\n"),
        );
    }
    // A field name that another table has.
    add(
        "add field city to region",
        field("region", "city", 120),
        "DROP FIELD \"city\" OF \"region\"\n\n".into(),
    );
    for (of, name) in [
        ("customer", "name"),
        ("product", "prod-name"),
        ("depot", "city"),
    ] {
        add(
            &format!("format of {of}.{name}"),
            format!("UPDATE FIELD \"{name}\" OF \"{of}\"\n  FORMAT \"x(20)\"\n\n"),
            format!("UPDATE FIELD \"{name}\" OF \"{of}\"\n  FORMAT \"x(8)\"\n\n"),
        );
    }
    add(
        "add sequence next-depot",
        "ADD SEQUENCE \"next-depot\"\n  INITIAL 0\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n".into(),
        "DROP SEQUENCE \"next-depot\"\n\n".into(),
    );
    add(
        "increment of next-cust",
        "UPDATE SEQUENCE \"next-cust\"\n  INCREMENT 2\n\n".into(),
        "UPDATE SEQUENCE \"next-cust\"\n  INCREMENT 1\n\n".into(),
    );
    add(
        "index of orders",
        "ADD INDEX \"by-date\" ON \"orders\"\n  AREA \"Schema Area\"\n  INDEX-FIELD \"order-date\" ASCENDING\n\n".into(),
        "DROP INDEX \"by-date\" ON \"orders\"\n\n".into(),
    );
    // An expression that brings another table into the units of `customer`.
    add(
        "validation of customer",
        "UPDATE TABLE \"customer\"\n  VALEXP \"CAN-FIND(FIRST region)\"\n  VALMSG \"m\"\n\n".into(),
        "UPDATE TABLE \"customer\"\n  VALEXP ?\n  VALMSG ?\n\n".into(),
    );
    // Changes that a unit cannot compile with.
    add(
        "drop field balance",
        "DROP FIELD \"balance\" OF \"customer\"\n\n".into(),
        "ADD FIELD \"balance\" OF \"customer\" AS decimal\n  ORDER 30\n\n".into(),
    );
    add(
        "drop table depot",
        "DROP TABLE \"depot\"\n\n".into(),
        format!(
            "{}{}",
            table("depot", "depot-code").replace("x(8)", "x(4)"),
            field("depot", "city", 20)
        ),
    );
    changes
}

/// A line of one file that an edit puts in before `marker` (at the end with no
/// marker), or takes out.
struct SourceChange {
    file: &'static str,
    marker: &'static str,
    line: &'static str,
}

const fn line(file: &'static str, marker: &'static str, line: &'static str) -> SourceChange {
    SourceChange { file, marker, line }
}

const SOURCE_CHANGES: [SourceChange; 12] = [
    line("plain.p", "", "MESSAGE \"more\".\n"),
    line("plain.p", "", "FIND FIRST depot NO-LOCK NO-ERROR.\n"),
    line("plain.p", "", "/* customer orders product region */\n"),
    line("list.p", "", "FIND FIRST product NO-LOCK NO-ERROR.\n"),
    line("list.p", "", "MESSAGE CURRENT-VALUE(next-order).\n"),
    line("find_region.i", "", "FIND LAST region NO-LOCK NO-ERROR.\n"),
    line("find_region.i", "", "FIND FIRST orders NO-LOCK NO-ERROR.\n"),
    line(
        "pkg/Base.cls",
        "/*@B*/",
        "FIND FIRST customer NO-LOCK NO-ERROR.\n",
    ),
    line("pkg/Base.cls", "/*@B*/", "MESSAGE \"body\".\n"),
    line(
        "pkg/Base.cls",
        "/*@M*/",
        "METHOD PUBLIC VOID Extra(): END METHOD.\n",
    ),
    line(
        "pkg/Base.cls",
        "/*@M*/",
        "DEFINE PROTECTED TEMP-TABLE ttDepot NO-UNDO LIKE depot.\n",
    ),
    line("like.p", "", "FIND FIRST customer NO-LOCK NO-ERROR.\n"),
];

fn corpus() -> Sources {
    BTreeMap::from([
        ("plain.p", "MESSAGE \"plain\".\n".to_string()),
        (
            "list.p",
            "FOR EACH customer NO-LOCK:\n    DISPLAY customer.name customer.balance.\nEND.\n".into(),
        ),
        (
            "short.p",
            "FOR EACH cust NO-LOCK:\n    DISPLAY cust.cust-num.\nEND.\n".into(),
        ),
        (
            "total.p",
            "FOR EACH orders NO-LOCK:\n    DISPLAY total.\nEND.\n".into(),
        ),
        (
            "city.p",
            "FOR EACH depot NO-LOCK:\n    DISPLAY city.\nEND.\n".into(),
        ),
        ("seq.p", "MESSAGE NEXT-VALUE(next-cust).\n".into()),
        (
            "product.p",
            "FIND FIRST product NO-LOCK NO-ERROR.\nIF AVAILABLE product THEN DISPLAY product.prod-name.\n"
                .into(),
        ),
        ("find_region.i", "FIND FIRST region NO-LOCK NO-ERROR.\n".into()),
        ("region.p", "{find_region.i}\n".into()),
        (
            "joined.p",
            "&SCOPED-DEFINE x omer\nFIND FIRST cust{&x} NO-LOCK NO-ERROR.\n".into(),
        ),
        (
            "like.p",
            "DEFINE TEMP-TABLE tt NO-UNDO LIKE depot.\nFIND FIRST tt NO-ERROR.\n".into(),
        ),
        (
            "buffer.p",
            "DEFINE BUFFER held FOR orders.\nFIND FIRST held NO-LOCK NO-ERROR.\n".into(),
        ),
        (
            "text.p",
            "DEFINE VARIABLE wanted AS CHARACTER NO-UNDO.\nwanted = \"FOR EACH product\".\n".into(),
        ),
        (
            "pkg/Base.cls",
            "CLASS pkg.Base:\n    DEFINE PROTECTED TEMP-TABLE ttStock NO-UNDO LIKE product.\n    \
             METHOD PUBLIC VOID Refresh():\n        FIND FIRST region NO-LOCK NO-ERROR.\n\
             /*@B*/\n    END METHOD.\n/*@M*/\nEND CLASS.\n"
                .into(),
        ),
        (
            "pkg/Child.cls",
            "CLASS pkg.Child INHERITS pkg.Base:\n    METHOD PUBLIC VOID Again():\n        \
             Refresh().\n    END METHOD.\nEND CLASS.\n"
                .into(),
        ),
        (
            "child.p",
            "DEFINE VARIABLE holder AS pkg.Child NO-UNDO.\nholder = NEW pkg.Child().\nholder:Again().\n"
                .into(),
        ),
    ])
}

fn units(sources: &Sources) -> usize {
    sources.keys().filter(|name| !name.ends_with(".i")).count()
}

/// The scratch database of the series and what a load of it needs.
struct Database {
    scratch: ScratchDb,
    spec: PoolSpec,
    dir: SchemaDir,
    loads: usize,
    /// Keeps the directory of the database.
    _workspace: Compile,
}

impl Database {
    fn new(target: &Target) -> Database {
        let options = Options {
            extra: super::scratch_section(),
            workers: 1,
            ..Options::default()
        };
        let workspace = compile_workspace_with(target, options);
        let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
        let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
        let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, "series");
        dir.create().expect("the schema directory");
        let scratch = ScratchDb::create(&config, &Cancel::new()).expect("a scratch database");
        Database {
            scratch,
            spec,
            dir,
            loads: 0,
            _workspace: workspace,
        }
    }

    /// Loads `delta` and returns the dump of the database. No build may run at
    /// the same time: the database is single-user.
    fn load(&mut self, delta: &str) -> String {
        self.loads += 1;
        let file = format!("delta{}.df", self.loads);
        let dump = format!("dump{}.df", self.loads);
        let text = format!("{delta}.\nPSC\ncpstream=UTF-8\n.\n0000000000\n");
        fs::write(self.dir.host_file(&file), &text).expect("the delta");
        let (mut pool, _, _) = self
            .scratch
            .start_worker(&self.spec, &Cancel::new())
            .expect("a scratch worker");
        let worker = &mut pool.workers_mut()[0];
        let ldb = worker.scratch_ldb().expect("a scratch worker").to_string();
        let load = worker
            .load_df(&ldb, &self.dir.worker_file(&file), TIMEOUT)
            .expect("the load");
        assert!(matches!(load, Load::Loaded), "{load:?}\n{delta}");
        worker
            .dump_df(&ldb, &self.dir.worker_file(&dump), TIMEOUT)
            .expect("the dump");
        pool.shutdown();
        fs::read_to_string(self.dir.host_file(&dump)).expect("the dump is a file")
    }

    /// The worker command of the builds: the scratch command on this database.
    fn target(&self, target: &Target) -> Target {
        let ScratchTarget::One { db } = self.scratch.target() else {
            panic!("one database");
        };
        let value = crate::var("OXABL_OPENEDGE_SCRATCH_COMMAND");
        let command: Vec<String> = serde_json::from_str(&value).expect("a JSON array of strings");
        Target {
            command: command.iter().map(|arg| arg.replace("{db}", db)).collect(),
            databases: vec!["db".to_string()],
            ..target.clone()
        }
    }
}

fn workspace_with(target: &Target, sources: &Sources, schema: &str) -> Compile {
    // One worker, as the database is single-user; no cache supplies a unit, and
    // the sample check compiles every kept unit.
    let options = Options {
        extra: "[workspace.schema]\nfiles = [\"schema/db.df\"]\n\n[build.cache]\nenabled = false\n\n[build.verify]\nsample = 1.0"
            .into(),
        workers: 1,
        ..Options::default()
    };
    let workspace = compile_workspace_with(target, options);
    workspace.write("schema/db.df", schema);
    for (name, text) in sources {
        workspace.write(&format!("src/{name}"), text);
    }
    workspace
}

#[derive(Default)]
struct Tally {
    builds: usize,
    compiled: usize,
    sampled: u64,
    not_comparable: usize,
    schema_edits: usize,
    source_edits: usize,
    failed: BTreeMap<String, usize>,
    /// Over the schema edits whose build succeeded.
    compiled_after_schema: usize,
    kept_after_schema: usize,
}

impl Tally {
    /// Builds; returns the exit code and the units that the build compiled.
    fn build(&mut self, workspace: &Compile, what: &str) -> (i32, Vec<String>) {
        let output = workspace.oxabl(&["--json"]).output().expect("oxabl runs");
        let stderr = String::from_utf8_lossy(&output.stderr);
        let report: Value = serde_json::from_slice(&output.stdout)
            .unwrap_or_else(|e| panic!("{what}: {e}:\n{stderr}"));
        let sample = &report["sample"];
        assert_eq!(sample["different"], Value::Null, "{what}: {report}{stderr}");
        let compiled: Vec<String> = report["units"]
            .as_array()
            .expect("units")
            .iter()
            .filter(|unit| unit["source"] == "compiled")
            .map(|unit| {
                let path = unit["path"].as_str().expect("a path");
                path.trim_start_matches("src/").to_owned()
            })
            .collect();
        self.builds += 1;
        self.compiled += compiled.len();
        self.sampled += sample["compared"].as_u64().unwrap_or(0);
        self.not_comparable += sample["not_comparable"].as_array().map_or(0, Vec::len);
        (output.status.code().expect("an exit code"), compiled)
    }
}

fn assert_part_keys(workspace: &Compile, what: &str) {
    let plan = workspace.plan();
    assert_eq!(
        plan.get("schema_key_reason"),
        None,
        "{what}: the keys hold the whole schema: {plan}"
    );
}

/// Puts the line of `change` in its file, or takes it out.
fn toggle(sources: &mut Sources, change: &SourceChange) {
    let text = sources.get_mut(change.file).expect("a file of the corpus");
    if text.contains(change.line) {
        *text = text.replacen(change.line, "", 1);
    } else if change.marker.is_empty() {
        text.push_str(change.line);
    } else {
        assert!(text.contains(change.marker), "{}", change.file);
        *text = text.replacen(
            change.marker,
            &format!("{}{}", change.line, change.marker),
            1,
        );
    }
}

#[test]
#[ignore = "needs a real AVM and a scratch database; see the module docs"]
fn a_series_of_schema_and_source_edits_gives_the_rcode_of_a_clean_build() {
    let target = setup();
    let seed = number("OXABL_SCHEMA_SEED", 1);
    let edits = number("OXABL_SCHEMA_BUILD_EDITS", 100) as usize;
    let every = number("OXABL_SCHEMA_BUILD_EVERY", 10) as usize;
    let mut database = Database::new(&target);
    let mut schema = database.load(BASE_SCHEMA);
    let target = database.target(&target);
    for table in ["customer", "depot", "orders", "product", "region"] {
        assert!(
            schema.contains(&format!("ADD TABLE \"{table}\"")),
            "{schema}"
        );
    }
    let changes = schema_changes();
    let mut applied = vec![false; changes.len()];
    let mut sources = corpus();
    let count = units(&sources);
    let workspace = workspace_with(&target, &sources, &schema);
    let mut tally = Tally::default();
    let first = workspace.build_report();
    assert_eq!(first["summary"]["compiled"], count, "{first}");
    assert_part_keys(&workspace, "first build");

    let mut random = Random(seed);
    let mut compared = Compared::default();
    for done in 1..=edits {
        let of_schema = random.below(2) == 0;
        let (what, code, compiled) = if of_schema {
            let at = random.below(changes.len());
            let change = &changes[at];
            let (there, back) = match applied[at] {
                false => (&change.on, &change.off),
                true => (&change.off, &change.on),
            };
            let what = format!(
                "edit {done}: {} ({})",
                change.name,
                if applied[at] { "out" } else { "in" }
            );
            tally.schema_edits += 1;
            schema = database.load(there);
            workspace.write("schema/db.df", &schema);
            let (code, compiled) = tally.build(&workspace, &what);
            if code == 0 {
                applied[at] = !applied[at];
                tally.compiled_after_schema += compiled.len();
                tally.kept_after_schema += count - compiled.len();
            } else {
                *tally.failed.entry(change.name.clone()).or_default() += 1;
                let mut back = back.clone();
                // A table that is made again lost the changes that were in.
                if change.name == "drop table depot" {
                    let lost = changes
                        .iter()
                        .zip(&applied)
                        .filter(|(other, applied)| **applied && other.on.contains("OF \"depot\""));
                    back.extend(lost.map(|(other, _)| other.on.as_str()));
                }
                schema = database.load(&back);
                workspace.write("schema/db.df", &schema);
            }
            (what, code, compiled)
        } else {
            let change = &SOURCE_CHANGES[random.below(SOURCE_CHANGES.len())];
            let before = sources[change.file].clone();
            let what = format!("edit {done}: {} {:?}", change.file, change.line);
            tally.source_edits += 1;
            toggle(&mut sources, change);
            workspace.write(&format!("src/{}", change.file), &sources[change.file]);
            let (code, compiled) = tally.build(&workspace, &what);
            if code != 0 {
                *tally.failed.entry(change.file.to_string()).or_default() += 1;
                sources.insert(change.file, before);
                workspace.write(&format!("src/{}", change.file), &sources[change.file]);
            }
            (what, code, compiled)
        };
        eprintln!("{what}: exit {code}, compiled {}", compiled.join(" "));
        if code != 0 {
            let (code, _) = tally.build(&workspace, &format!("{what}, taken back"));
            assert_eq!(code, 0, "{what}, taken back");
        }
        if done.is_multiple_of(every) || done == edits {
            assert_part_keys(&workspace, &what);
            let clean = || workspace_with(&target, &sources, &schema);
            assert_clean(clean, &workspace, count, &what, &mut compared);
            eprintln!("{done} edits, {} r-code compared", compared.rcode);
        }
    }

    eprintln!(
        "EVIDENCE schema series seed {seed}: {edits} edits ({} schema, {} source), {} builds, {} units compiled, {} sampled, {} not comparable, {} compiled and {} kept after schema edits that build, {} r-code compared with a clean build ({} by a compile alone), 0 differences",
        tally.schema_edits,
        tally.source_edits,
        tally.builds,
        tally.compiled,
        tally.sampled,
        tally.not_comparable,
        tally.compiled_after_schema,
        tally.kept_after_schema,
        compared.rcode,
        compared.history
    );
    eprintln!("EVIDENCE failed and taken back: {:?}", tally.failed);
    assert!(tally.kept_after_schema > 0, "no schema key kept a unit");
}
