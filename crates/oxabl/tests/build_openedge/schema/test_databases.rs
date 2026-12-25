//! `oxabl db up` and `down` on a real AVM: a program reads a table of the
//! databases through the `connect.pf` that `up` writes.
//!
//! The test needs `OXABL_OPENEDGE_SCRATCH_CREATE` and
//! `OXABL_OPENEDGE_SCRATCH_COMMAND` (see `schema/mod.rs`). The second one must
//! have `-db` followed by `{db}`, which the test replaces with `-pf` and the
//! path of `connect.pf`; its `-1` stays.

use std::process::{Command, Output, Stdio};

use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::schema::workers::json_list;
use crate::setup;

const CUSTOMER_DF: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"customer\"\n\nADD FIELD \"CustName\" OF \"customer\" AS character\n  FORMAT \"x(30)\"\n  INITIAL \"\"\n  POSITION 2\n  ORDER 10\n\n";

/// Writes a row, reads it back and leaves what it read in `read.txt`. It
/// compiles only against a database that has the table.
const PROGRAM: &str = "DO TRANSACTION:\n  CREATE customer.\n  customer.CustName = \"first\".\nEND.\nFIND FIRST customer NO-LOCK.\nOUTPUT TO VALUE(\"read.txt\").\nPUT UNFORMATTED customer.CustName SKIP.\nOUTPUT CLOSE.\nQUIT.\n";

fn workspace(command: &[String]) -> Compile {
    let quote = |items: &[String]| {
        items
            .iter()
            .map(|item| format!("{item:?}"))
            .collect::<Vec<_>>()
            .join(", ")
    };
    let extra = format!(
        "[workspace.schema]\nfiles = [\"schema/customer.df\"]\n\n[build.scratch]\ncreate = [{}]\ncommand = [{}]\n",
        quote(&json_list("OXABL_OPENEDGE_SCRATCH_CREATE")),
        quote(command),
    );
    // The scratch worker connects its one database as `db`.
    let mut target = setup();
    target.databases = vec!["db".to_string()];
    let workspace = compile_workspace_with(
        &target,
        Options {
            extra,
            workers: 1,
            ..Options::default()
        },
    );
    workspace.write("schema/customer.df", CUSTOMER_DF);
    workspace.write("check/read.p", PROGRAM);
    workspace
}

fn db(workspace: &Compile, args: &[&str]) -> Output {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(&workspace.host)
        .env_remove("CI")
        .env("OXABL_DLC_CACHE_DIR", workspace.path(".oxabl/dlc-cache"))
        .arg("db")
        .args(args)
        .output()
        .expect("oxabl runs");
    assert_eq!(
        output.status.code(),
        Some(0),
        "{args:?}\nstdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    output
}

/// The scratch command with `-pf <connect.pf>` in place of `-db {db}`.
fn run_command(command: &[String], connect: &str, workspace: &Compile) -> Vec<String> {
    let at = command
        .windows(2)
        .position(|pair| pair[0] == "-db" && pair[1] == "{db}")
        .expect("OXABL_OPENEDGE_SCRATCH_COMMAND has `-db` followed by `{db}`");
    let mut argv = command.to_vec();
    argv[at] = "-pf".to_string();
    argv[at + 1] = connect.to_string();
    let program = format!("{}/check/read.p", workspace.worker);
    argv.iter()
        .map(|arg| {
            arg.replace("{root}", &workspace.worker)
                .replace("{program}", &program)
        })
        .collect()
}

/// `up` makes a database that a program reads through `connect.pf`, a second
/// `up` keeps it with its row, and `down` removes it.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_program_reads_a_table_through_connect_pf() {
    let command = json_list("OXABL_OPENEDGE_SCRATCH_COMMAND");
    let workspace = workspace(&command);
    let dir = workspace.path(".oxabl/build/db/default");

    db(&workspace, &["up"]);
    let connect = dir.join("connect.pf");
    let connect = connect.to_str().expect("a UTF-8 path");
    let argv = run_command(&command, connect, &workspace);
    let ran = Command::new(&argv[0])
        .args(&argv[1..])
        .current_dir(&workspace.host)
        .stdin(Stdio::null())
        .output()
        .expect("the AVM runs");
    let printed = String::from_utf8_lossy(&ran.stdout).into_owned();
    eprintln!(
        "EVIDENCE connect.pf: {}",
        workspace.read(".oxabl/build/db/default/connect.pf")
    );
    eprintln!("EVIDENCE the AVM printed: {printed}");
    assert_eq!(workspace.read("read.txt").trim(), "first", "{printed}");

    let again = db(&workspace, &["up"]);
    let again = String::from_utf8_lossy(&again.stdout);
    assert!(again.contains("already up"), "{again}");

    db(&workspace, &["down"]);
    assert!(!dir.exists(), "{}", dir.display());
}
