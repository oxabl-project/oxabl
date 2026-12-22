//! The change rules on a real AVM: each program of
//! `multi_database_changes.cases` is compiled before and after a change of the
//! schema, and `db check` must say of its file what the compiler did.
//! `docs/design/multi-database.md`, "Which changes reach each kind of name",
//! holds the rules.
//!
//! A case fails when the compiler or `db check` does not say what the case says,
//! and always when the answer of the compiler changes and `db check` reports
//! nothing about the file. The variables are those of `multi_database.rs`, and
//! `git` must be on the path. `OXABL_OPENEDGE_CHANGE_CASES` names another case
//! file.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use serde_json::Value;

use super::multi_database::{
    Avm, Compiled, DRIVER, Project, Root, Shared, Suite, Variant, avm, compiled, lines_of, numbers,
    words,
};
use crate::common::openedge::unique_name;
use crate::common::parity::{MULTI_DATABASE, isolated};

const CASES: &str = "tests/build_openedge/schema/multi_database_changes.cases";

/// What a change does to one file.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Effect {
    /// Compiles as before.
    Same,
    /// Compiles and means another object.
    Rebinds,
    /// Does not compile.
    Fails,
    /// `db check` does not know.
    Unsure,
}

fn effect(token: &str) -> Effect {
    match token {
        "same" => Effect::Same,
        "rebinds" => Effect::Rebinds,
        "fails" => Effect::Fails,
        "unsure" => Effect::Unsure,
        _ => panic!("not an effect: {token:?}"),
    }
}

struct Case {
    name: String,
    change: String,
    compiler: Effect,
    oxabl: Effect,
    program: String,
}

struct Changes {
    suite: Suite,
    /// The variant before and after each change.
    changes: BTreeMap<String, (String, String)>,
    cases: Vec<Case>,
}

impl Changes {
    fn read(path: &Path) -> Changes {
        let text =
            fs::read_to_string(path).unwrap_or_else(|error| panic!("{}: {error}", path.display()));
        let mut found = Changes {
            suite: Suite::default(),
            changes: BTreeMap::new(),
            cases: Vec::new(),
        };
        let mut names = BTreeSet::new();
        for line in text.lines() {
            let (first, rest) = words(line);
            if found.suite.declare(first, rest) {
                continue;
            }
            if first == "change" {
                let (name, rest) = words(rest);
                let (before, after) = words(rest);
                for variant in [before, after] {
                    assert!(found.suite.variants.contains_key(variant), "{variant}?");
                }
                let sides = (before.to_string(), after.to_string());
                found.changes.insert(name.into(), sides);
                continue;
            }
            assert!(names.insert(first.to_string()), "two cases named {first}");
            let (change, rest) = words(rest);
            let (effects, program) = words(rest);
            assert!(found.changes.contains_key(change), "{first}: {change}?");
            let (compiler, oxabl) = effects.split_once('/').unwrap_or((effects, effects));
            found.cases.push(Case {
                name: first.into(),
                change: change.into(),
                compiler: effect(compiler),
                oxabl: effect(oxabl),
                program: program.into(),
            });
        }
        assert!(!found.cases.is_empty(), "no case in {}", path.display());
        found
    }
}

/// The programs of one change, compiled against the databases of one side.
fn compile_side(
    avm: &Avm,
    dir: &Shared,
    variant: &Variant,
    paths: &[String],
    programs: &[(String, String)],
) -> Vec<Compiled> {
    for (file, program) in programs {
        dir.write(file, program);
        // Only a name built at run time has an answer that a compile hides.
        if program.contains("CREATE BUFFER") {
            dir.write(&format!("{file}.run"), "");
        }
    }
    let files: Vec<&str> = programs.iter().map(|(file, _)| file.as_str()).collect();
    dir.write("cases.lst", &(files.join("\n") + "\n"));
    let aliases: String = variant
        .session
        .iter()
        .map(|(alias, database)| format!("CREATE ALIAS {alias} FOR DATABASE {database}.\n"))
        .collect();
    dir.write("driver.p", &DRIVER.replace("{ALIASES}", &aliases));
    avm.run(dir, paths, "driver.p");

    let results = dir.read("results.txt");
    let mut names = BTreeMap::from([("dictdb".to_string(), variant.databases[0].name.clone())]);
    names.extend(variant.session.iter().cloned());
    files
        .iter()
        .map(|file| {
            compiled(dir, &results, file, &names)
                .unwrap_or_else(|| panic!("{file} was not compiled"))
        })
        .collect()
}

fn git(repo: &Path, ceiling: &Path, args: &[&str]) {
    let output = Command::new("git")
        .arg("-C")
        .arg(repo)
        .args(["-c", "user.name=test", "-c", "user.email=test@example.com"])
        .args(["-c", "commit.gpgsign=false"])
        .args(args)
        .env("GIT_CEILING_DIRECTORIES", ceiling)
        .output()
        .expect("git runs");
    assert!(
        output.status.success(),
        "git {args:?}: {}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The report of `db check` for a repository whose two commits hold the schema
/// before and after the change.
fn db_check(
    repo: &Shared,
    home: &Path,
    sides: [&Variant; 2],
    programs: &[(String, String)],
) -> Value {
    let ceiling = repo.host.parent().expect("a parent");
    for (file, program) in programs {
        repo.write(file, program);
    }
    git(&repo.host, ceiling, &["init", "-q"]);
    let project = Project { dir: repo, home };
    for (side, message) in sides.into_iter().zip(["before", "after"]) {
        project.configure(side, &side.databases.iter().collect::<Vec<_>>());
        git(&repo.host, ceiling, &["add", "-A", "."]);
        git(&repo.host, ceiling, &["commit", "-q", "-m", message]);
    }
    let output = isolated(env!("CARGO_BIN_EXE_oxabl"), &repo.host, home)
        .args(["db", "check", "--against", "HEAD~1", "--json"])
        .env("GIT_CEILING_DIRECTORIES", ceiling)
        .env(MULTI_DATABASE, "1")
        .output()
        .expect("oxabl runs");
    serde_json::from_slice(&output.stdout).unwrap_or_else(|error| {
        panic!(
            "db check: {error}\n{}",
            String::from_utf8_lossy(&output.stderr)
        )
    })
}

/// What `report` says of `file`.
fn reported(report: &Value, file: &str) -> Effect {
    let of_file = |place: &Value| {
        let place = place.as_str().unwrap_or_default();
        place.split(':').next() == Some(file)
    };
    let rows = |list: &str| report[list].as_array().cloned().unwrap_or_default();
    let kinds: BTreeSet<String> = rows("conflicts")
        .iter()
        .filter(|row| of_file(&row["place"]))
        .map(|row| row["kind"].as_str().unwrap_or_default().to_string())
        .collect();
    let used = rows("uses")
        .iter()
        .any(|row| row["places"].as_array().into_iter().flatten().any(of_file));
    let new_error = report["diagnostics"]["files"]
        .as_array()
        .into_iter()
        .flatten()
        .filter(|row| of_file(&row["path"]))
        .flat_map(|row| row["added"].as_array().into_iter().flatten())
        .any(|row| row["severity"] == "error");
    if kinds.contains("ambiguous") || kinds.contains("breaks") {
        Effect::Fails
    } else if kinds.contains("rebinds") {
        Effect::Rebinds
    } else if used || new_error {
        Effect::Fails
    } else if kinds.contains("unsure") || rows("notKnown").iter().any(|row| of_file(&row["path"])) {
        Effect::Unsure
    } else {
        Effect::Same
    }
}

/// Why cases of the change `name` are wrong.
fn change_cases(
    avm: &Avm,
    root: &Shared,
    home: &Path,
    changes: &Changes,
    name: &str,
    made: &mut BTreeMap<String, Vec<String>>,
) -> Vec<String> {
    let cases: Vec<&Case> = changes
        .cases
        .iter()
        .filter(|case| case.change == name)
        .collect();
    if cases.is_empty() {
        return Vec::new();
    }
    let (before, after) = &changes.changes[name];
    let sides = [before, after].map(|variant| &changes.suite.variants[variant]);
    let programs: Vec<(String, String)> = cases
        .iter()
        .enumerate()
        .map(|(at, case)| (format!("c{at}.p"), lines_of(&case.program)))
        .collect();
    let dir = root.join(name);
    let results = [before, after].map(|variant_name| {
        let variant = &changes.suite.variants[variant_name];
        let paths = made.entry(variant_name.clone()).or_insert_with(|| {
            let store = root.join("db").join(variant_name);
            variant
                .databases
                .iter()
                .map(|database| avm.make(&store, database))
                .collect()
        });
        let side = dir.join(&format!("c-{variant_name}"));
        compile_side(avm, &side, variant, paths, &programs)
    });
    let report = db_check(&dir.join("repo"), home, sides, &programs);

    let mut wrong = Vec::new();
    for (at, case) in cases.iter().enumerate() {
        let (file, was, is) = (&programs[at].0, &results[0][at], &results[1][at]);
        if !was.numbers.is_empty() {
            let said = numbers(&was.numbers);
            wrong.push(format!("{}: {said} before ({})", case.name, was.message));
            continue;
        }
        let compiler = if !is.numbers.is_empty() {
            Effect::Fails
        } else if was.xref != is.xref || was.output != is.output {
            Effect::Rebinds
        } else {
            Effect::Same
        };
        let oxabl = reported(&report, file);
        eprintln!(
            "EVIDENCE {} compiler {compiler:?} oxabl {oxabl:?} {}",
            case.name, is.message
        );
        if compiler != case.compiler {
            let message = &is.message;
            wrong.push(format!(
                "{}: the compiler says {compiler:?} {message}",
                case.name
            ));
        }
        if oxabl != case.oxabl {
            wrong.push(format!("{}: db check says {oxabl:?}", case.name));
        }
        if compiler != Effect::Same && oxabl == Effect::Same {
            wrong.push(format!(
                "{}: {compiler:?}, and db check is silent",
                case.name
            ));
        }
    }
    wrong
}

/// `db check` says of each program what a change of the schema does to it on the
/// compiler.
#[test]
#[ignore = "needs a real AVM and scratch databases; see the module docs"]
fn each_change_agrees_with_the_compiler() {
    let (avm, target) = avm();
    let path = std::env::var_os("OXABL_OPENEDGE_CHANGE_CASES").map_or_else(
        || Path::new(env!("CARGO_MANIFEST_DIR")).join(CASES),
        PathBuf::from,
    );
    let changes = Changes::read(&path);
    let name = unique_name("oxabl-change");
    let root = Root(Shared {
        host: target.workspace.join(&name),
        worker: format!("{}/{name}", target.worker_root.trim_end_matches('/')),
    });
    fs::create_dir_all(&root.0.host).unwrap();
    let home = root.0.join("home");

    let mut made = BTreeMap::new();
    let wrong: Vec<String> = changes
        .changes
        .keys()
        .flat_map(|change| change_cases(&avm, &root.0, &home.host, &changes, change, &mut made))
        .collect();

    assert!(
        wrong.is_empty(),
        "{} differences:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}
