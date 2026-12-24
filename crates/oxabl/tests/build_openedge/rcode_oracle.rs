//! The proof of the r-code oracle (`common::openedge::oracle`): compiles of one
//! source are equal for every unit, and a real change of a unit or of a class
//! it calls is reported. Every compile runs in an AVM process of its own.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_build::worker::program::COMPILE_PART;

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, compile_workspace};
use crate::common::openedge::oracle::{Oracle, Verdict};
use crate::setup;

/// The ABL files of every test fixture of the repository, by their path below
/// `crates/`.
fn fixtures() -> Vec<String> {
    let crates = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let mut found = Vec::new();
    for entry in std::fs::read_dir(crates).unwrap() {
        let fixtures = entry.unwrap().path().join("tests/fixtures");
        if fixtures.is_dir() {
            walk(&fixtures, &mut |path| found.push(path.to_path_buf()));
        }
    }
    let mut names: Vec<String> = found
        .iter()
        .map(|path| {
            path.strip_prefix(crates)
                .unwrap()
                .to_string_lossy()
                .replace('\\', "/")
        })
        .collect();
    names.sort();
    names
}

fn walk(directory: &Path, found: &mut impl FnMut(&Path)) {
    for entry in std::fs::read_dir(directory).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            walk(&path, found);
        } else {
            found(&path);
        }
    }
}

fn is_unit(name: &str) -> bool {
    [".p", ".w", ".cls"].iter().any(|end| name.ends_with(end))
}

/// Every `.r` file below `directory`, by its path there.
fn rcode(directory: &Path) -> BTreeMap<String, Vec<u8>> {
    let mut units = BTreeMap::new();
    if directory.is_dir() {
        walk(directory, &mut |path: &Path| {
            if path.extension().is_some_and(|end| end == "r") {
                let name = path.strip_prefix(directory).unwrap();
                units.insert(
                    name.to_string_lossy().replace('\\', "/"),
                    std::fs::read(path).unwrap(),
                );
            }
        });
    }
    units
}

/// How the oracle judges the units of `after` against the baseline `before`.
#[derive(Debug, Default)]
struct Judged {
    equal: usize,
    different: Vec<String>,
    not_comparable: Vec<String>,
}

fn judge(before: &[BTreeMap<String, Vec<u8>>], after: &[BTreeMap<String, Vec<u8>>]) -> Judged {
    let mut judged = Judged::default();
    for name in before[0].keys() {
        let samples: Option<Vec<&[u8]>> = before
            .iter()
            .map(|build| build.get(name).map(Vec::as_slice))
            .collect();
        let verdicts: Vec<Verdict> = match samples.ok_or("a compile has no r-code".to_string()) {
            Err(why) => vec![Verdict::NotComparable(why)],
            Ok(samples) => match Oracle::new(&samples) {
                Err(why) => vec![Verdict::NotComparable(why)],
                Ok(oracle) => after
                    .iter()
                    .map(|build| match build.get(name) {
                        Some(bytes) => oracle.verdict(bytes),
                        None => Verdict::NotComparable("a compile has no r-code".to_string()),
                    })
                    .collect(),
            },
        };
        match verdicts
            .into_iter()
            .find(|verdict| *verdict != Verdict::Equal)
        {
            None => judged.equal += 1,
            Some(Verdict::NotComparable(why)) => {
                judged.not_comparable.push(format!("{name}: {why}"));
            }
            Some(verdict) => judged.different.push(format!("{name}: {verdict:?}")),
        }
    }
    judged
}

/// The procedures of the worker program that load the built-in generic types:
/// r-code depends on whether the process has met them.
fn worker_loads() -> &'static str {
    let start = COMPILE_PART.find("PROCEDURE loadType:").expect("loadType");
    let end = COMPILE_PART
        .find("PROCEDURE setupCompile:")
        .expect("setupCompile");
    &COMPILE_PART[start..end]
}

/// Compiles every fixture that compiles, each into a directory of its own,
/// with the first PROPATH entry above it that works. The process loads what a
/// worker loads before its first compile.
fn compile_fixtures(target: &Target, workspace: &Compile, names: &[String], backwards: bool) {
    let root = &workspace.worker;
    let mut order: Vec<(usize, &String)> = names
        .iter()
        .enumerate()
        .filter(|(_, name)| is_unit(name))
        .collect();
    if backwards {
        order.reverse();
    }
    let list: String = order
        .iter()
        .map(|(index, name)| format!("{index} {name}\n"))
        .collect();
    workspace.write("units.txt", &list);
    let printed = workspace.run_program(
        target,
        &format!(
            r#"DEFINE VARIABLE iUnit AS INTEGER NO-UNDO.
DEFINE VARIABLE cName AS CHARACTER NO-UNDO.
DEFINE VARIABLE cDlc AS CHARACTER NO-UNDO.
DEFINE VARIABLE iSplit AS INTEGER NO-UNDO.
DEFINE VARIABLE iPart AS INTEGER NO-UNDO.
DEFINE VARIABLE cOut AS CHARACTER NO-UNDO.
DEFINE VARIABLE cRelative AS CHARACTER NO-UNDO.
DEFINE VARIABLE cDirectory AS CHARACTER NO-UNDO.
DEFINE STREAM sUnits.
RUN loadGenericTypes.
cDlc = PROPATH.
OS-CREATE-DIR VALUE("{root}/out").
INPUT STREAM sUnits FROM VALUE("{root}/units.txt").
REPEAT:
    IMPORT STREAM sUnits iUnit cName.
    cOut = "{root}/out/" + STRING(iUnit).
    OS-CREATE-DIR VALUE(cOut).
    DO iSplit = 3 TO NUM-ENTRIES(cName, "/") - 1:
        cRelative = "".
        cDirectory = cOut.
        DO iPart = iSplit + 1 TO NUM-ENTRIES(cName, "/"):
            cRelative = cRelative + (IF cRelative = "" THEN "" ELSE "/") + ENTRY(iPart, cName, "/").
            IF iPart < NUM-ENTRIES(cName, "/") THEN DO:
                cDirectory = cDirectory + "/" + ENTRY(iPart, cName, "/").
                OS-CREATE-DIR VALUE(cDirectory).
            END.
        END.
        cDirectory = "{root}/crates".
        DO iPart = 1 TO iSplit:
            cDirectory = cDirectory + "/" + ENTRY(iPart, cName, "/").
        END.
        PROPATH = cDirectory + "," + cDlc.
        COMPILE VALUE(cRelative) SAVE INTO VALUE(cOut) NO-ERROR.
        IF NOT COMPILER:ERROR THEN LEAVE.
    END.
END.
PUT UNFORMATTED "COMPILED ALL" SKIP.
{loads}
"#,
            loads = worker_loads()
        ),
    );
    assert!(printed.contains("COMPILED ALL"), "{printed}");
}

/// Compiles of every ABL fixture of the repository are equal for every unit,
/// also when the compiles run in the opposite order.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn compiles_of_one_source_are_equal() {
    let target = setup();
    let workspace = compile_workspace(&target);
    let names = fixtures();
    let crates = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    for name in &names {
        let to = workspace.path(&format!("crates/{name}"));
        std::fs::create_dir_all(to.parent().unwrap()).unwrap();
        std::fs::copy(crates.join(name), to).unwrap();
    }
    let builds: Vec<BTreeMap<String, Vec<u8>>> = [false, false, true, true]
        .into_iter()
        .map(|backwards| {
            let _ = std::fs::remove_dir_all(workspace.path("out"));
            compile_fixtures(&target, &workspace, &names, backwards);
            rcode(&workspace.path("out"))
        })
        .collect();
    for build in &builds[1..] {
        assert_eq!(
            builds[0].keys().collect::<Vec<_>>(),
            build.keys().collect::<Vec<_>>(),
            "the compiled units differ between two compiles"
        );
    }
    let judged = judge(&builds[..2], &builds[2..]);
    eprintln!(
        "EVIDENCE fixtures: {} units, {} compile, {} equal, {} different, {} not comparable",
        names.iter().filter(|name| is_unit(name)).count(),
        builds[0].len(),
        judged.equal,
        judged.different.len(),
        judged.not_comparable.len()
    );
    assert!(builds[0].len() >= 50, "{} units compile", builds[0].len());
    assert_eq!(judged.equal, builds[0].len(), "{judged:#?}");
}

const CALC: &str = "CLASS pkg.Calc:
    METHOD PUBLIC INTEGER Add(a AS INTEGER, b AS INTEGER):
        RETURN a + b.
    END METHOD.
END CLASS.
";

const CALLER: &str = "DEFINE TEMP-TABLE ttLine NO-UNDO
    FIELD qty AS INTEGER FORMAT \">>9\"
    FIELD note AS CHARACTER
    INDEX byQty qty.
DEFINE VARIABLE oCalc AS pkg.Calc NO-UNDO.
oCalc = NEW pkg.Calc().
CREATE ttLine.
ttLine.qty = oCalc:Add(1, 2).
MESSAGE \"total \" ttLine.qty.
";

const OTHER: &str = "MESSAGE \"other\".\n";

/// The units of the change cases, in the order they compile.
const UNITS: [&str; 3] = ["pkg/Calc.cls", "caller.p", "other.p"];

/// One AVM process compiles `names` in their order, with the r-code of the
/// ones before on the PROPATH, as `oxabl build` orders a caller after its class.
fn compile_units(
    target: &Target,
    workspace: &Compile,
    names: &[&str],
) -> BTreeMap<String, Vec<u8>> {
    let out: PathBuf = workspace.path("out");
    let _ = std::fs::remove_dir_all(&out);
    std::fs::create_dir_all(out.join("pkg")).unwrap();
    let root = &workspace.worker;
    let compiles: String = names
        .iter()
        .map(|unit| {
            format!(
                "COMPILE VALUE(\"{unit}\") SAVE INTO VALUE(\"{root}/out\") NO-ERROR.\nIF COMPILER:ERROR THEN PUT UNFORMATTED \"{unit} \" COMPILER:GET-MESSAGE(1) SKIP.\n"
            )
        })
        .collect();
    let printed = workspace.run_program(
        target,
        &format!("PROPATH = \"{root}/out,{root}/src,\" + PROPATH.\n{compiles}PUT UNFORMATTED \"COMPILED ALL\" SKIP.\n"),
    );
    assert_eq!(printed.trim(), "COMPILED ALL", "{printed}");
    let units = rcode(&out);
    assert_eq!(units.len(), names.len(), "{:?}", units.keys());
    units
}

/// A `RUN` statement holds the name that it runs in a record whose padding the
/// compiler does not write: here it keeps the top byte of an address, which is
/// another one in some of the processes.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_bytes_behind_a_run_name_are_not_compared() {
    const RUNS: &str = "PROCEDURE proc_aaaaaaa:
END PROCEDURE.
RUN proc_aaaaaaa.
";
    let target = setup();
    let workspace = compile_workspace(&target);
    workspace.write("src/runs.p", RUNS);
    let builds: Vec<Vec<u8>> = (0..16)
        .map(|_| {
            compile_units(&target, &workspace, &["runs.p"])
                .remove("runs.r")
                .expect("runs.r")
        })
        .collect();
    let oracle = Oracle::new(&[&builds[0], &builds[1]]).expect("a baseline");
    for build in &builds[2..] {
        assert_eq!(oracle.verdict(build), Verdict::Equal);
    }
    let padding = |build: &Vec<u8>| {
        let tag = build
            .windows(13)
            .position(|part| part == b"\x04\x01\x08\0\0\0proc_aa")
            .expect("the record of the RUN statement");
        build[tag + 6 + 13..tag + 6 + 16].to_vec()
    };
    let seen: std::collections::BTreeSet<Vec<u8>> = builds.iter().map(padding).collect();
    eprintln!("EVIDENCE behind the name of a RUN: {seen:02x?}");
}

/// One change of one source, and the units it must make different.
struct Change {
    what: &'static str,
    file: &'static str,
    from: &'static str,
    to: &'static str,
    different: &'static [&'static str],
}

const CHANGES: [Change; 6] = [
    Change {
        what: "a format of the same length",
        file: "src/caller.p",
        from: "\">>9\"",
        to: "\"zz9\"",
        different: &["caller.r"],
    },
    Change {
        what: "a field type",
        file: "src/caller.p",
        from: "qty AS INTEGER",
        to: "qty AS INT64",
        different: &["caller.r"],
    },
    Change {
        what: "a called signature",
        file: "src/pkg/Calc.cls",
        from: "PUBLIC INTEGER Add",
        to: "PUBLIC INT64 Add",
        different: &["caller.r", "pkg/Calc.r"],
    },
    Change {
        what: "an index",
        file: "src/caller.p",
        from: "INDEX byQty qty.",
        to: "INDEX byQty IS UNIQUE qty.",
        different: &["caller.r"],
    },
    Change {
        what: "an added statement",
        file: "src/caller.p",
        from: "CREATE ttLine.\n",
        to: "CREATE ttLine.\nMESSAGE \"added\".\n",
        different: &["caller.r"],
    },
    Change {
        what: "a literal of the same length",
        file: "src/caller.p",
        from: "\"total \"",
        to: "\"totaL \"",
        different: &["caller.r"],
    },
];

/// Each real change is reported as different, in the unit that changed and in
/// its caller, and no other unit is.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn every_real_change_is_different() {
    let target = setup();
    let workspace = compile_workspace(&target);
    let restore = || {
        workspace.write("src/pkg/Calc.cls", CALC);
        workspace.write("src/caller.p", CALLER);
        workspace.write("src/other.p", OTHER);
    };
    restore();
    let before: Vec<_> = (0..3)
        .map(|_| compile_units(&target, &workspace, &UNITS))
        .collect();
    let same = judge(&before, &[compile_units(&target, &workspace, &UNITS)]);
    assert_eq!(same.equal, UNITS.len(), "{same:#?}");
    for change in &CHANGES {
        restore();
        let text = workspace.read(change.file);
        assert_eq!(text.matches(change.from).count(), 1, "{}", change.what);
        workspace.write(change.file, &text.replace(change.from, change.to));
        let judged = judge(&before, &[compile_units(&target, &workspace, &UNITS)]);
        eprintln!("EVIDENCE {}: {judged:?}", change.what);
        let reported: Vec<&str> = judged
            .different
            .iter()
            .map(|line| line.split_once(':').unwrap().0)
            .collect();
        assert_eq!(reported, change.different, "{}: {judged:#?}", change.what);
        assert!(judged.not_comparable.is_empty(), "{judged:#?}");
    }
}

/// Judges r-code that is already compiled: `OXABL_OPENEDGE_RCODE_SAMPLES`
/// names four directories, comma-separated, that hold the r-code of four
/// compiles of one code base. The first two are the baseline. Every unit of
/// the baseline must be equal in the other two. For code that does not belong
/// in the repository; only counts and names are printed.
#[test]
#[ignore = "needs r-code of four compiles; see the doc comment"]
fn compiled_samples_are_equal() {
    let directories = std::env::var("OXABL_OPENEDGE_RCODE_SAMPLES")
        .expect("OXABL_OPENEDGE_RCODE_SAMPLES must be set to run this test");
    let builds: Vec<_> = directories
        .split(',')
        .map(|directory| rcode(Path::new(directory)))
        .collect();
    assert_eq!(builds.len(), 4, "four directories");
    assert!(!builds[0].is_empty(), "no r-code");
    let judged = judge(&builds[..2], &builds[2..]);
    eprintln!(
        "EVIDENCE samples: {} units, {} equal, {} different, {} not comparable",
        builds[0].len(),
        judged.equal,
        judged.different.len(),
        judged.not_comparable.len()
    );
    assert_eq!(judged.equal, builds[0].len(), "{judged:#?}");
}
