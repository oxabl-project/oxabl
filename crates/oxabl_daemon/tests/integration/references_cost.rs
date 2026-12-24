//! The work that a batch of reference lenses must not repeat: a file that all
//! the units of a search name is outlined once, and the override check of many
//! members indexes an open class once.

use std::path::PathBuf;
use std::sync::atomic::AtomicBool;

use oxabl_common::test_tally;
use oxabl_daemon::hierarchy::may_override_each;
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
    let app = daemon.root.join("src").join("app");
    let app = format!("references {}", app.display());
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

#[test]
fn the_override_check_of_many_members_indexes_an_open_class_once() {
    const METHODS: usize = 12;
    let mut class = String::from("CLASS big.Child INHERITS big.Base:\n");
    for at in 0..METHODS {
        class.push_str(&format!(
            "  METHOD PUBLIC VOID Work{at}():\n  END METHOD.\n"
        ));
    }
    class.push_str("END CLASS.\n");
    // The base declares every other method, so those override one.
    let mut base = String::from("CLASS big.Base:\n");
    for at in (0..METHODS).step_by(2) {
        base.push_str(&format!(
            "  METHOD PUBLIC VOID Work{at}():\n  END METHOD.\n"
        ));
    }
    base.push_str("END CLASS.\n");
    let dir = workspace(&[
        ("oxabl.toml", TOML),
        ("src/big/Child.cls", class.as_str()),
        ("src/big/Base.cls", base.as_str()),
        ("src/a.p", "MESSAGE \"a\".\n"),
    ]);
    let daemon = Daemon::start(dir.path());
    let child = daemon.root.join("src/big/Child.cls");
    daemon.host.with(|sessions| {
        sessions
            .for_root(&daemon.root)
            .set_buffer("child", class.clone(), Some(child.clone()));
    });
    let offsets: Vec<u32> = (0..METHODS)
        .map(|at| u32::try_from(class.find(&format!("Work{at}(")).unwrap()).unwrap())
        .collect();

    let label = format!("override check {}", child.display());
    let each = test_tally::within(
        || label.clone(),
        || may_override_each(&daemon.host, &daemon.root, &child, &child, &offsets),
    )
    .expect("the check answers");

    let overrides: Vec<bool> = each.into_iter().map(Result::unwrap).collect();
    let expected: Vec<bool> = (0..METHODS).map(|at| at % 2 == 0).collect();
    assert_eq!(overrides, expected);
    let indexed: usize = test_tally::counts()
        .expect("the test build counts events")
        .into_iter()
        .filter(|(held, event, _)| *held == label && *event == test_tally::OPEN_FACTS)
        .map(|(.., count)| count)
        .sum();
    assert_eq!(indexed, 1, "the open class is indexed once");
}
