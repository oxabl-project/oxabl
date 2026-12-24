//! `oxabl build` with class keys by signature: after every edit of a series,
//! the r-code of the incremental build is equal to the r-code of a clean build
//! of the same sources (`common::openedge::oracle`).
//!
//! The corpus and the edits are those of `signature_campaign`, one on top of
//! the other. An edit after which the build fails is taken back.
//!
//! `OXABL_SIGNATURE_BUILD_EDITS` is the number of edits (100),
//! `OXABL_SIGNATURE_BUILD_EVERY` is the number of edits between two
//! comparisons (10) and `OXABL_SIGNATURE_SEED` chooses the edits (1).

use std::collections::BTreeMap;

use serde_json::Value;

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::common::openedge::oracle::{Oracle, Verdict};
use crate::setup;
use crate::signature_campaign::{Random, UNITS, corpus, edit, number};

/// Clean builds behind the oracle of each unit.
const CLEAN: usize = 3;
/// Compiles of a unit alone before its difference counts.
const ALONE: usize = 8;

type Sources = BTreeMap<String, String>;

fn workspace_with(target: &Target, sources: &Sources) -> Compile {
    // One worker, so that a full build compiles in one order; the sample check
    // compiles every kept unit.
    let options = Options {
        extra: "[build.verify]\nsample = 1.0".into(),
        workers: 1,
        ..Options::default()
    };
    let workspace = compile_workspace_with(target, options);
    for (name, text) in sources {
        workspace.write(&format!("src/{name}"), text);
    }
    workspace
}

/// The exit code and the report of one build.
fn build(workspace: &Compile) -> (i32, Value, String) {
    let output = workspace.oxabl(&["--json"]).output().expect("oxabl runs");
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    let report =
        serde_json::from_slice(&output.stdout).unwrap_or_else(|e| panic!("{e}:\n{stderr}"));
    (output.status.code().expect("an exit code"), report, stderr)
}

/// The units that the build compiled and installed.
fn compiled(report: &Value) -> Vec<String> {
    report["units"]
        .as_array()
        .expect("units")
        .iter()
        .filter(|unit| unit["source"] == "compiled")
        .map(|unit| unit["path"].as_str().expect("a path").to_owned())
        .collect()
}

#[derive(Default)]
struct Compared {
    rcode: usize,
    /// Units that differ from a clean build of the whole workspace and are
    /// equal to a compile of them alone.
    history: usize,
}

/// Every r-code file of `incremental` is what a clean build of `sources`
/// gives.
fn assert_clean(
    target: &Target,
    sources: &Sources,
    incremental: &Compile,
    what: &str,
    compared: &mut Compared,
) {
    let clean: Vec<Compile> = (0..CLEAN)
        .map(|_| {
            let workspace = workspace_with(target, sources);
            workspace.build(&["--json"], 0);
            workspace
        })
        .collect();
    let builds: Vec<BTreeMap<String, Vec<u8>>> = clean.iter().map(Compile::rcode).collect();
    let kept = incremental.rcode();
    assert_eq!(
        kept.keys().collect::<Vec<_>>(),
        builds[0].keys().collect::<Vec<_>>(),
        "{what}: the r-code files differ"
    );
    assert_eq!(kept.len(), UNITS.len(), "{what}");
    for (name, bytes) in &kept {
        compared.rcode += 1;
        let samples: Vec<&[u8]> = builds.iter().map(|build| build[name].as_slice()).collect();
        if Oracle::new(&samples).is_ok_and(|oracle| oracle.verdict(bytes) == Verdict::Equal) {
            continue;
        }
        // R-code can depend on what its process compiled before; a compile of
        // the unit alone is one such form.
        let mut alone: Vec<Vec<u8>> = Vec::new();
        let mut last = String::new();
        let equal = (0..ALONE).any(|_| {
            clean[0].remove(&format!("build/r/{name}"));
            clean[0].build(&["--json"], 0);
            alone.push(clean[0].bytes(&format!("build/r/{name}")));
            if alone.len() < 2 {
                return false;
            }
            let samples: Vec<&[u8]> = alone.iter().map(Vec::as_slice).collect();
            let verdict = Oracle::new(&samples).map(|oracle| oracle.verdict(bytes));
            last = format!("{verdict:?}");
            verdict == Ok(Verdict::Equal)
        });
        assert!(
            equal,
            "{what}: {name} is not the r-code of a clean build: {last}"
        );
        compared.history += 1;
    }
}

/// A body of the class at the top of the chain changes: only that class
/// compiles, and every r-code file is what a clean build gives.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_body_edit_below_a_chain_of_users_gives_the_rcode_of_a_clean_build() {
    let target = setup();
    let mut sources = corpus();
    let workspace = workspace_with(&target, &sources);
    workspace.build(&["--json"], 0);

    let base = &sources["pkg/Base.cls"];
    assert!(base.contains("/*@B*/"), "the corpus marks a body");
    let edited = base.replacen("/*@B*/", "MESSAGE \"edited\".\n/*@B*/", 1);
    sources.insert("pkg/Base.cls".to_string(), edited);
    workspace.write("src/pkg/Base.cls", &sources["pkg/Base.cls"]);
    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(compiled(&report), ["src/pkg/Base.cls"], "{report}{stderr}");
    let candidates = report["sample"]["candidates"].as_u64().expect("a sample");
    assert!(candidates >= 5, "{report}");
    // The time stamps of the tables came from the worker, and the r-code of
    // the real compiler compared.
    assert_eq!(report["sample"]["compared"], candidates, "{report}");
    assert_eq!(report["sample"]["different"], Value::Null, "{report}");
    assert_eq!(
        report["sample"]["not_comparable"],
        serde_json::json!([]),
        "{report}"
    );
    let mut compared = Compared::default();
    assert_clean(&target, &sources, &workspace, "body edit", &mut compared);
    eprintln!(
        "EVIDENCE body edit: 1 unit compiled, {candidates} kept, {} r-code compared, {} by a compile alone",
        compared.rcode, compared.history
    );
}

#[derive(Default)]
struct Tally {
    built: usize,
    failed: usize,
    compiled: usize,
    kept: usize,
    sampled: u64,
    not_comparable: usize,
    changing: usize,
    lost_signature: usize,
    operations: BTreeMap<&'static str, usize>,
}

impl Tally {
    fn record(&mut self, report: &Value) {
        self.built += 1;
        self.compiled += compiled(report).len();
        let sample = &report["sample"];
        self.kept += sample["candidates"].as_u64().unwrap_or(0) as usize;
        self.sampled += sample["compared"].as_u64().unwrap_or(0);
        self.not_comparable += sample["not_comparable"].as_array().map_or(0, Vec::len);
    }
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_series_of_edits_gives_the_rcode_of_a_clean_build() {
    let target = setup();
    let seed = number("OXABL_SIGNATURE_SEED", 1);
    let edits = number("OXABL_SIGNATURE_BUILD_EDITS", 100) as usize;
    let every = number("OXABL_SIGNATURE_BUILD_EVERY", 10) as usize;
    let mut sources = corpus();
    let workspace = workspace_with(&target, &sources);
    workspace.build(&["--json"], 0);

    let mut random = Random(seed);
    let mut tally = Tally::default();
    let mut compared = Compared::default();
    // The class without a signature, with its text before.
    let mut unsigned: Option<(String, String)> = None;
    let mut index = 0;
    let mut done = 0;
    while done < edits {
        index += 1;
        assert!(index < edits * 5, "too many edits have no place");
        let (file, text) = if done % 20 == 10 {
            // A conditional takes the signature of a class away.
            let classes: Vec<&str> = UNITS
                .iter()
                .copied()
                .filter(|u| u.ends_with(".cls"))
                .collect();
            let file = classes[random.below(classes.len())].to_string();
            let text = format!("{}&IF TRUE &THEN\n&ENDIF\n", sources[&file]);
            unsigned = Some((file.clone(), sources[&file].clone()));
            tally.lost_signature += 1;
            (file, text)
        } else if done % 20 == 13
            && let Some((file, text)) = unsigned.take()
        {
            (file, text)
        } else {
            let Some(edit) = edit(seed, index, &sources) else {
                continue;
            };
            tally.changing += usize::from(edit.changes);
            for operation in &edit.operations {
                *tally.operations.entry(operation).or_default() += 1;
            }
            (edit.file.to_string(), edit.text)
        };
        done += 1;
        let before = sources
            .insert(file.clone(), text)
            .expect("a file of the corpus");
        workspace.write(&format!("src/{file}"), &sources[&file]);
        let (code, report, stderr) = build(&workspace);
        assert_eq!(
            report["sample"]["different"],
            Value::Null,
            "edit {done}: {report}{stderr}"
        );
        tally.record(&report);
        if code != 0 {
            tally.failed += 1;
            sources.insert(file.clone(), before);
            workspace.write(&format!("src/{file}"), &sources[&file]);
            let (code, report, stderr) = build(&workspace);
            assert_eq!(code, 0, "edit {done} taken back: {report}{stderr}");
            assert_eq!(
                report["sample"]["different"],
                Value::Null,
                "{report}{stderr}"
            );
            tally.record(&report);
        }
        if done.is_multiple_of(every) || done == edits {
            let what = format!("edit {done}");
            assert_clean(&target, &sources, &workspace, &what, &mut compared);
            eprintln!("{done} edits, {} r-code compared", compared.rcode);
        }
    }

    eprintln!(
        "EVIDENCE build series seed {seed}: {done} edits ({} change a declaration, {} take a signature away, {} fail and are taken back), {} builds, {} units compiled, {} kept by a signature, {} of them sampled, {} not comparable, {} r-code compared with a clean build ({} by a compile alone), 0 differences",
        tally.changing,
        tally.lost_signature,
        tally.failed,
        tally.built,
        tally.compiled,
        tally.kept,
        tally.sampled,
        tally.not_comparable,
        compared.rcode,
        compared.history
    );
    eprintln!("EVIDENCE operations: {:?}", tally.operations);
    assert!(tally.kept > 0, "no signature kept a unit");
}
