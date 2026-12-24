//! A workspace pass of the daemon reads each include once.
//!
//! A test build of the daemon writes the reads of each path after a pass when
//! `OXABL_TEST_FS_TALLY` is set.
//!
//! All fixtures are synthetic ABL written for this file.

use crate::session;

use std::fs;

use serde_json::json;
use session::{Launch, Session, file_uri};

const ROOTS: usize = 40;

#[test]
fn a_workspace_pass_reads_an_include_of_many_programs_once() {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    fs::write(
        root.join("oxabl.toml"),
        "[workspace]\nname = \"reads\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    fs::write(root.join("shared.i"), "PROCEDURE shared:\nEND PROCEDURE.\n").unwrap();
    for n in 0..ROOTS {
        let text = format!("{{shared.i}}\nPROCEDURE own{n}:\nEND PROCEDURE.\n");
        fs::write(root.join(format!("root{n}.p")), text).unwrap();
    }
    let launch = Launch {
        env: &[("OXABL_TEST_TALLY", "1"), ("OXABL_TEST_FS_TALLY", "1")],
        ..Launch::default()
    };
    let params = json!({"capabilities": {}, "rootUri": file_uri(&root)});
    let (mut session, _) = Session::launch_with(&root, params, launch, |_| {}).await_initialize();

    let answer = session.request("workspace/symbol", json!({"query": "own17"}));
    assert_eq!(
        answer["result"].as_array().map(Vec::len),
        Some(1),
        "the pass must answer: {answer}"
    );
    let reads: usize = session
        .stderr()
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally fs.read "))
        .filter_map(|line| line.split_once(' '))
        .filter(|(_, path)| path.ends_with("shared.i"))
        .map(|(count, _)| count.parse::<usize>().unwrap())
        .sum();
    assert_eq!(reads, 1, "reads of the include");
}
