//! `[build.workers].startup` on a real AVM: a program that uses a database
//! alias made by the startup program compiles, and the same build without the
//! startup program fails. The worker runs the source that its key holds (not a
//! stale `.r` beside it), a program that prints an error message fails the
//! build also when the program handles the error, the output of the program
//! cannot join the protocol, the includes of the program resolve on the
//! build PROPATH, and a program that is r-code runs as r-code.

use serde_json::Value;

use crate::common::built::unit;
use crate::common::openedge::compile::{Compile, compile_workspace};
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

/// A `.r` of the startup program beside its source must not run: the key holds
/// the source. The `.r` here is the r-code of an older source that made another
/// alias, planted beside the source as a build with r-code beside the source
/// leaves it. Run with the old code, the alias of the new source would be
/// missing and the user would fail with the compiler's message.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_stale_rcode() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write(
        "src/startup.p",
        &format!(
            "CREATE ALIAS zzoldalias FOR DATABASE {}.\n",
            target.databases[0]
        ),
    );
    workspace.build(&[], 0);
    std::fs::copy(
        workspace.path("build/r/startup.r"),
        workspace.path("src/startup.r"),
    )
    .expect("the build compiled the old startup program");
    workspace.drop_rcode();
    workspace.write("src/startup.p", &startup_program(&target.databases[0]));
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&["--json"], 0);

    let with = report(&output);
    eprintln!("EVIDENCE {}", unit(&with, "src/usealias.p"));
    assert_eq!(unit(&with, "src/usealias.p")["status"], "ok", "{with}");
    assert!(workspace.exists("build/r/usealias.r"));
}

/// A startup program that is r-code runs from a private copy that keeps the
/// extension `.r`, so the AVM loads the copy as r-code and does not compile it.
/// The source of the program is gone, so only the r-code can make the alias.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_rcode() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write("src/startup.p", &startup_program(&target.databases[0]));
    workspace.build(&[], 0);
    std::fs::copy(
        workspace.path("build/r/startup.r"),
        workspace.path("src/startup.r"),
    )
    .expect("the build compiled the startup program");
    workspace.remove("src/startup.p");
    workspace.drop_rcode();
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.r"));

    let output = workspace.build(&["--json"], 0);

    let with = report(&output);
    eprintln!("EVIDENCE {}", unit(&with, "src/usealias.p"));
    assert_eq!(unit(&with, "src/usealias.p")["status"], "ok", "{with}");
    assert!(workspace.exists("build/r/usealias.r"));
    let key = unit(&workspace.plan(), "src/usealias.p")["key"].clone();
    assert!(
        key.is_string(),
        "an r-code startup program gives a key: {key}"
    );
}

/// A `FIND` that fails in the main block of the startup program prints an error
/// message and goes on: `RUN ... NO-ERROR` does not see it. The worker reads
/// the output of the program and fails the build.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_find_error() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write(
        "src/startup.p",
        &format!(
            "{}FIND FIRST _File WHERE _File._File-Name = \"zznosuchtable\" NO-LOCK.\n",
            startup_program(&target.databases[0])
        ),
    );
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&[], 2);

    let message = String::from_utf8_lossy(&output.stderr);
    eprintln!("EVIDENCE {message}");
    assert!(message.contains("src/startup.p"), "{message}");
    assert!(message.contains("(565)"), "{message}");
    assert!(!workspace.exists("build/r/usealias.r"));
}

/// An alias for a database that is not connected prints error 1660 and the
/// program goes on.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_alias_for_a_database_that_is_not_connected() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write(
        "src/startup.p",
        "CREATE ALIAS zzbadalias FOR DATABASE zznotconnected.\n",
    );
    workspace.write("src/other.p", "MESSAGE \"x\".\n");
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&[], 2);

    let message = String::from_utf8_lossy(&output.stderr);
    eprintln!("EVIDENCE {message}");
    assert!(message.contains("(1660)"), "{message}");
}

/// Output with no line feed does not join a protocol line, and an error that
/// the program handles with `NO-ERROR` prints nothing and does not fail.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_output_without_a_line_feed() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write(
        "src/startup.p",
        &format!(
            "{}FIND FIRST _File WHERE _File._File-Name = \"zznosuchtable\" NO-LOCK NO-ERROR.\nPUT \"x\".\n",
            startup_program(&target.databases[0])
        ),
    );
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));

    let output = workspace.build(&["--json"], 0);

    let with = report(&output);
    eprintln!("EVIDENCE {}", unit(&with, "src/usealias.p"));
    assert_eq!(unit(&with, "src/usealias.p")["status"], "ok", "{with}");
}

/// An include of the startup program resolves on the build PROPATH, and the
/// key moves when the include changes.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn startup_include() {
    let target = setup();
    let mut workspace = compile_workspace(&target);
    workspace.write("src/alias.i", &startup_program(&target.databases[0]));
    workspace.write("src/startup.p", "{alias.i}\n");
    workspace.write("src/usealias.p", USER);
    workspace.set_startup(Some("src/startup.p"));
    let key = |workspace: &Compile| {
        workspace.plan()["units"]
            .as_array()
            .unwrap()
            .iter()
            .find(|unit| unit["path"] == "src/usealias.p")
            .map(|unit| unit["key"].clone())
            .unwrap()
    };

    let output = workspace.build(&["--json"], 0);
    let with = report(&output);
    assert_eq!(unit(&with, "src/usealias.p")["status"], "ok", "{with}");
    let before = key(&workspace);
    workspace.write(
        "src/alias.i",
        &format!("{}/* changed */\n", startup_program(&target.databases[0])),
    );

    assert!(before.is_string(), "{before}");
    assert_ne!(before, key(&workspace));
}
