//! `[build.workers].startup` on a real AVM: a program that uses a database
//! alias made by the startup program compiles, and the same build without the
//! startup program fails.

use serde_json::Value;

use crate::common::built::unit;
use crate::common::openedge::compile::compile_workspace;
use crate::setup;

const ALIAS: &str = "zzstartupalias";

fn startup_program(database: &str) -> String {
    format!("CREATE ALIAS {ALIAS} FOR DATABASE {database}.\n")
}

/// Uses a table through an alias that exists only at run time. `_File` is in
/// every OpenEdge database.
const USER: &str = "FIND FIRST zzstartupalias._File NO-LOCK NO-ERROR.\n";

fn report(output: &std::process::Output) -> Value {
    serde_json::from_slice(&output.stdout).unwrap_or_else(|e| {
        panic!(
            "{e}: {}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        )
    })
}

/// With the startup program each worker makes the alias before it compiles,
/// so the user compiles; the environment of the probe holds the alias; and
/// without the program the same user fails with the compiler's message.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_alias() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write("src/startup.p", &startup_program(&target.databases[0]));
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&["--json"], 0);
    let with = report(&output);
    eprintln!(
        "EVIDENCE with the startup program: {}",
        unit(&with, "src/usealias.p")
    );
    assert_eq!(unit(&with, "src/usealias.p")["status"], "ok", "{with}");
    assert!(workspace.exists("build/r/usealias.r"));
    let key = workspace.plan()["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| unit["path"] == "src/usealias.p")
        .map(|unit| unit["key"].clone())
        .unwrap();
    assert!(key.is_string(), "the unit has a key: {key}");

    workspace.drop_rcode();
    workspace.set_startup(None);
    let output = workspace.build(&["--json"], 1);
    let without = report(&output);
    let failed = unit(&without, "src/usealias.p");
    eprintln!("EVIDENCE without the startup program: {failed}");
    assert_eq!(failed["status"], "fail", "{without}");
    assert!(
        failed["messages"].to_string().contains(ALIAS),
        "the message names the alias: {failed}"
    );
    assert!(!workspace.exists("build/r/usealias.r"));
}

/// A startup program with an error fails the build before any compile, and its
/// message reaches the person.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_failure() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write(
        "src/startup.p",
        "RETURN ERROR \"the startup program says no\".\n",
    );
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&[], 2);

    let message = String::from_utf8_lossy(&output.stderr);
    eprintln!("EVIDENCE {message}");
    assert!(message.contains("the startup program says no"), "{message}");
    assert!(!workspace.exists("build/r/usealias.r"));
}
