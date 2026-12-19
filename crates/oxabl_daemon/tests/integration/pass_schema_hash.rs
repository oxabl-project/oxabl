//! A workspace pass after an edit does not hash the schema again. The hash is
//! the identity of the schema for the kept pass, and a pass that reuses its
//! configuration needs no new one: with a schema of a thousand tables, the
//! hash costs more than the analysis of the edited file.
//!
//! A test build counts the hashes (`daemon.schema-hash`) for the label of the
//! enclosing `oxabl_common::test_tally::within`. All fixtures are synthetic.

use std::fs;
use std::path::PathBuf;

use oxabl_daemon::SessionHost;
use oxabl_daemon::methods::reference_graph;
use oxabl_daemon::session::canonical_root;

const EVENT: &str = "daemon.schema-hash";

const SCHEMA: &str = "ADD TABLE \"Item\"\n  AREA \"Schema Area\"\n\n\
                      ADD FIELD \"Num\" OF \"Item\" AS integer\n  FORMAT \"->,>>>,>>9\"\n  INITIAL \"0\"\n  POSITION 2\n  ORDER 10\n";

fn hashes(label: &str) -> usize {
    oxabl_common::test_tally::counts()
        .expect("the test build counts events")
        .into_iter()
        .filter(|(name, event, _)| name == label && *event == EVENT)
        .map(|(.., count)| count)
        .sum()
}

#[test]
fn an_edit_pass_hashes_no_schema_and_the_first_pass_does() {
    let dir = tempfile::tempdir().unwrap();
    let root = canonical_root(dir.path()).unwrap();
    fs::write(
        root.join("oxabl.toml"),
        "[workspace]\nname = \"hash\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"db.df\"]\n",
    )
    .unwrap();
    fs::write(root.join("db.df"), SCHEMA).unwrap();
    fs::write(root.join("a.p"), "RUN b.p.\n").unwrap();
    fs::write(root.join("b.p"), "MESSAGE \"b\".\n").unwrap();
    let path: PathBuf = root.join("a.p");
    let key = path.to_string_lossy().into_owned();

    let host = SessionHost::new();
    let set = |text: &str| {
        host.with(|sessions| {
            sessions
                .for_root(&root)
                .set_buffer(&key, text.to_string(), Some(path.clone()));
        });
    };
    let pass = |label: &str| {
        oxabl_common::test_tally::within(
            || label.to_string(),
            || {
                reference_graph(&host, &root)
                    .expect("the pass runs")
                    .expect("the workspace has include paths")
            },
        )
    };

    set("RUN b.p.\n");
    pass("first");
    assert!(hashes("first") >= 1, "the first pass hashes the schema");

    set("RUN b.p.\nMESSAGE \"edit\".\n");
    pass("edit");
    assert_eq!(hashes("edit"), 0, "an edit pass reuses the schema hash");
}
