//! A unit that XCODE encrypts, on a real AVM: the compiler reports no include
//! made inside it, so the key holds every file below the workspace root and
//! every file of the `$DLC` directories on the PROPATH, as the workers see
//! them. A test prints what it learns about the worker and what the tree
//! costs (`--nocapture`).

use std::time::{Duration, Instant};

use serde_json::Value;

use crate::common::built::unit;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::setup;

const INCLUDE_ONE: &str = "DEFINE VARIABLE fromInclude AS CHARACTER NO-UNDO INITIAL \"one\".\n";
const INCLUDE_TWO: &str = "DEFINE VARIABLE fromInclude AS CHARACTER NO-UNDO INITIAL \"two\".\n";
const PROGRAM: &str = "{inc/value.i}\nMESSAGE fromInclude.\n";

/// Encrypts `plain/enc.p` into `src/enc.p` with the XCODE utility of the
/// installation, with its default key, which needs no `XCODE` option to
/// compile. The utility is on the PATH of the worker command or in `$DLC/bin`.
fn encrypt(workspace: &Compile, target: &crate::common::openedge::Target, program: &str) {
    workspace.write("plain/enc.p", program);
    workspace.write("src/.keep", "");
    let command = format!(
        "DEFINE VARIABLE cXcodeExe AS CHARACTER NO-UNDO.\n\
         cXcodeExe = OS-GETENV(\"DLC\") + \"/bin/xcode\".\n\
         IF SEARCH(cXcodeExe) = ? AND OPSYS = \"UNIX\" THEN cXcodeExe = \"xcode\".\n\
         OS-COMMAND SILENT VALUE(\"cd {root}/plain && \" + cXcodeExe + \" -d {root}/src enc.p > {root}/xcode.out 2>&1\").\n\
         PUT UNFORMATTED \"XCODE DONE\" SKIP.\n\
         QUIT.\n",
        root = workspace.worker
    );
    let printed = workspace.run_program(target, &command);
    let said = match workspace.exists("xcode.out") {
        true => workspace.read("xcode.out"),
        false => "(xcode wrote no output)".to_string(),
    };
    assert!(printed.contains("XCODE DONE"), "{printed}");
    let bytes = workspace.bytes("src/enc.p");
    assert!(
        bytes
            .iter()
            .take(512)
            .any(|byte| *byte < 0x20 && !b"\t\n\r\x0c".contains(byte)),
        "src/enc.p is not encrypted: xcode wrote {} bytes; xcode said: {said}; {printed}",
        bytes.len()
    );
}

fn key_of(plan: &Value) -> String {
    unit(plan, "src/enc.p")["key"]
        .as_str()
        .unwrap_or_else(|| panic!("src/enc.p has no key: {plan}"))
        .to_string()
}

/// The time that `action` takes.
fn timed(action: impl FnOnce()) -> Duration {
    let started = Instant::now();
    action();
    started.elapsed()
}

/// An encrypted program that includes a plain include: the key is a tree key,
/// a build compiles it and stores it in a local cache (the read checks pass
/// on a real worker), and a change of the include compiles it again and the
/// r-code differs. The test prints what the tree costs: a plan with no
/// encrypted unit, the first plan with the tree (which hashes the `$DLC`
/// directories), a second plan, and a build with nothing to do.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_encrypted_program_is_compiled_again_when_its_include_changes() {
    let target = setup();
    let workspace = compile_workspace_with(
        &target,
        Options {
            sources: "directories = [\"src\"]\ninclude_paths = [\"src\"]".into(),
            outputs: String::new(),
            extra: String::new(),
            workers: 1,
        },
    );
    workspace.write("src/inc/value.i", INCLUDE_ONE);
    workspace.write("src/plain.p", "{inc/value.i}\nMESSAGE fromInclude.\n");
    eprintln!(
        "plan with no encrypted unit: {:?}",
        timed(|| {
            workspace.plan();
        })
    );
    encrypt(&workspace, &target, PROGRAM);

    let started = Instant::now();
    let plan = workspace.plan();
    eprintln!(
        "first plan with the tree: {:?}; PROPATHs: {}",
        started.elapsed(),
        plan["propaths"]
    );
    eprintln!(
        "second plan with the tree: {:?}",
        timed(|| {
            workspace.plan();
        })
    );
    eprintln!("{}", startup_propath(&workspace, &target));
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "propath-tree",
        "{plan}"
    );
    let first = key_of(&plan);
    let cache = tempfile::TempDir::new().unwrap();
    let output = workspace.build_with_cache(&["--json"], 0, "developer", Some(cache.path()));
    let report: Value = serde_json::from_slice(&output.stdout).expect("one JSON document");
    assert_eq!(
        report["cache"]["stored"], report["summary"]["compiled"],
        "every compiled unit passes the read checks and is stored, the encrypted one too: {report}"
    );
    assert!(
        !report["notes"].to_string().contains("not in the closure"),
        "the compiler opened a file that the key does not hold: {}",
        report["notes"]
    );
    let before = workspace.rcode();
    let rcode = before.get("enc.r").expect("enc.r").clone();
    assert_eq!(
        unit(&workspace.plan(), "src/enc.p")["action"],
        "up-to-date",
        "a second build has nothing to compile"
    );
    eprintln!(
        "build with nothing to do: {:?}",
        timed(|| {
            workspace.build_with_cache(&["--json"], 0, "developer", Some(cache.path()));
        })
    );

    workspace.write("src/inc/value.i", INCLUDE_TWO);
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
    assert_ne!(key_of(&plan), first);
    workspace.build(&[], 0);
    let after = workspace.rcode();
    assert_ne!(
        after.get("enc.r").expect("enc.r"),
        &rcode,
        "the r-code holds the initial value that the include gives, so it changes with it"
    );
    assert_eq!(unit(&workspace.plan(), "src/enc.p")["action"], "up-to-date");
}

/// The PROPATH that a worker session starts with.
fn startup_propath(workspace: &Compile, target: &crate::common::openedge::Target) -> String {
    let program = "PUT UNFORMATTED \"STARTUP PROPATH=\" + PROPATH SKIP.\nQUIT.\n";
    workspace.run_program(target, program)
}

/// An include that only the working directory of the worker holds, in an
/// encrypted program. On OpenEdge 12.8 the working directory is not a read
/// path: the compiler does not find the file and fails with error 293, so the
/// key needs nothing for it. The test fails when a compiler finds the file,
/// because the key would then have to cover the directory.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn an_include_that_only_the_worker_directory_holds_is_in_the_key() {
    let target = setup();
    let workspace = compile_workspace_with(
        &target,
        Options {
            sources: "directories = [\"src\"]\ninclude_paths = [\"src\"]".into(),
            outputs: String::new(),
            extra: String::new(),
            workers: 1,
        },
    );
    workspace.write("cwdonly.i", INCLUDE_ONE);
    encrypt(&workspace, &target, "{cwdonly.i}\nMESSAGE fromInclude.\n");
    eprintln!("{}", startup_propath(&workspace, &target));

    let output = workspace.oxabl(&[]).output().expect("oxabl runs");
    let said = format!(
        "{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    eprintln!(
        "the compiler, with an include only in the working directory: exit {:?}\n{said}",
        output.status.code()
    );
    assert!(
        !output.status.success() && said.contains("(293)"),
        "the compiler must not find an include that only the working directory holds (error 293): {said}"
    );
}
