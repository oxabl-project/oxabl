//! The work of one references search over many units: a file that they all
//! name is outlined once for the search, not once for each unit.

use std::path::PathBuf;
use std::sync::atomic::AtomicBool;

use oxabl_common::test_tally;
use oxabl_daemon::references::{ReferenceQuery, answer_references};

use crate::df_references::{Daemon, workspace};

const TOML: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n";

const HUB: &str = "CLASS big.Hub:\n  {big/hubdefs.i}\n  \
    METHOD PUBLIC VOID Work(INPUT piArg AS INTEGER):\n  END METHOD.\nEND CLASS.\n";
const DEFS: &str = "DEFINE PUBLIC VARIABLE cLast AS CHARACTER NO-UNDO.\n";
const USER: &str = "DEFINE VARIABLE h AS big.Hub NO-UNDO.\nh = NEW big.Hub().\nh:Work(1).\n";

/// The places that call `Work` in a workspace with `users` programs that do,
/// and the lex and parse runs of the units of the programs.
fn search(users: usize) -> (usize, usize) {
    let programs: Vec<String> = (0..users).map(|at| format!("src/app/p{at}.p")).collect();
    let mut files = vec![
        ("oxabl.toml", TOML),
        ("src/big/Hub.cls", HUB),
        ("src/big/hubdefs.i", DEFS),
        ("src/a.p", "MESSAGE \"a\".\n"),
    ];
    files.extend(programs.iter().map(|name| (name.as_str(), USER)));
    let dir = workspace(&files);
    let daemon = Daemon::start(dir.path());
    let hub: PathBuf = daemon.root.join("src/big/Hub.cls");
    let query = ReferenceQuery::References {
        file: hub.clone(),
        offset: u32::try_from(HUB.find("Work(").unwrap()).unwrap(),
        include_declaration: false,
    };
    let answer = answer_references(
        &daemon.host,
        &daemon.root,
        &hub,
        &query,
        &AtomicBool::new(false),
    )
    .expect("the search answers");
    let app = format!("references {}", daemon.root.join("src/app").display());
    let parses = test_tally::counts()
        .expect("the test build counts events")
        .into_iter()
        .filter(|(label, event, _)| {
            label.starts_with(&app) && *event == test_tally::NAVIGATION_PARSE
        })
        .map(|(.., count)| count)
        .sum();
    (answer.locations.len(), parses)
}

#[test]
fn a_file_that_every_unit_names_is_outlined_once_for_the_search() {
    let (few_places, few) = search(3);
    let (many_places, many) = search(9);
    assert_eq!((few_places, many_places), (3, 9));
    assert!(few > 3, "the units outline the class: {few}");
    assert_eq!(
        many,
        few + 6,
        "one more parse for each more unit, and no more outlines"
    );
}
