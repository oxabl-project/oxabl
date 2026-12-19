//! Early cutoff: an edit that keeps the token hash of a file (a comment, white
//! space) analyses none of the nodes that read it, and every case where the
//! tokens do not tell the whole text analyses them again. The tests count the
//! analyses of a test build (`OXABL_TEST_TALLY`) through `oxabl build --plan
//! --probe`; the compile key of each includer still changes.

use crate::common;

use common::keyed::{Keyed, Plan};
use common::{run, stderr, stdout};

/// The keyed plan and the canonical path of each node that its refresh
/// analysed, sorted.
fn plan_counting(workspace: &Keyed) -> (Plan, Vec<String>) {
    let mut command = workspace.command(&[]);
    command.env("OXABL_TEST_TALLY", "1");
    let output = run(command);
    let err = stderr(&output);
    assert_eq!(output.status.code(), Some(0), "{err}");
    let mut analysed: Vec<String> = err
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally build.analysis "))
        .map(|rest| {
            let (count, label) = rest.split_once(' ').expect("a count and a label");
            assert_eq!(count, "1", "{label} analysed {count} times");
            label.to_string()
        })
        .collect();
    analysed.sort();
    let plan = Plan {
        document: serde_json::from_str(&stdout(&output)).expect("one JSON document"),
        stderr: err,
    };
    (plan, analysed)
}

/// Two programs include `inc/a.i`, a third includes nothing. The first plan
/// analyses all three, the second none.
fn settled(include: &str) -> Keyed {
    let workspace = Keyed::simple();
    workspace.write("src/inc/a.i", include);
    workspace.write("src/one.p", "{inc/a.i}\nMESSAGE \"one\".\n");
    workspace.write("src/two.p", "{inc/a.i}\nMESSAGE \"two\".\n");
    workspace.write("src/three.p", "MESSAGE \"three\".\n");
    let (_, first) = plan_counting(&workspace);
    assert_eq!(first, ["src/one.p", "src/three.p", "src/two.p"]);
    let (_, second) = plan_counting(&workspace);
    assert_eq!(second, Vec::<String>::new());
    workspace
}

const INCLUDE: &str = "/* The counter. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1.\n";

#[test]
fn a_comment_in_an_include_analyses_no_includer() {
    let workspace = settled(INCLUDE);
    let (before, _) = plan_counting(&workspace);

    workspace.write(
        "src/inc/a.i",
        "/* The counter, which\n   counts. */ DEFINE   VARIABLE n AS INTEGER NO-UNDO. // here\nn = 1.\n",
    );
    let (after, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, Vec::<String>::new(), "{}", after.stderr);
    assert_ne!(after.key_of("src/one.p"), before.key_of("src/one.p"));
    assert_ne!(after.key_of("src/two.p"), before.key_of("src/two.p"));
    assert_eq!(after.key_of("src/three.p"), before.key_of("src/three.p"));
}

#[test]
fn a_comment_line_added_after_the_last_statement_analyses_no_includer() {
    let workspace = settled(INCLUDE);

    workspace.write("src/inc/a.i", &format!("{INCLUDE}/* One more line. */\n\n"));
    let (after, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, Vec::<String>::new(), "{}", after.stderr);
}

#[test]
fn an_edit_of_one_token_in_an_include_analyses_every_includer() {
    let workspace = settled(INCLUDE);

    workspace.write(
        "src/inc/a.i",
        "/* The counter. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 2.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p", "src/two.p"]);
}

#[test]
fn a_line_end_added_in_a_comment_analyses_every_includer() {
    let workspace = settled(INCLUDE);

    workspace.write(
        "src/inc/a.i",
        "/* The counter.\n */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p", "src/two.p"]);
}

#[test]
fn an_include_that_reads_its_line_numbers_is_analysed_again() {
    let workspace = settled(
        "/* The counter. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO INITIAL {&LINE-NUMBER}.\n",
    );

    workspace.write(
        "src/inc/a.i",
        "/* The counter, by line. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO INITIAL {&LINE-NUMBER}.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p", "src/two.p"]);
}

#[test]
fn an_include_that_may_be_encrypted_is_analysed_again() {
    let workspace = settled("/* \u{1} */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\n");

    workspace.write(
        "src/inc/a.i",
        "/* \u{1} words */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p", "src/two.p"]);
}

#[test]
fn an_include_read_first_by_an_analysis_keeps_its_control_byte_rule() {
    // The first plan reads `a.i` through the analysis, not the stat sweep,
    // and an old modification time keeps that row for the later plans.
    let workspace = Keyed::simple();
    workspace.write(
        "src/inc/a.i",
        "/* \u{1} */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
    );
    let an_hour_ago = std::time::SystemTime::now() - std::time::Duration::from_secs(3600);
    std::fs::File::options()
        .write(true)
        .open(workspace.path("src/inc/a.i"))
        .unwrap()
        .set_modified(an_hour_ago)
        .unwrap();
    workspace.write("src/one.p", "{inc/a.i}\nMESSAGE \"one\".\n");
    plan_counting(&workspace);
    let (_, settled) = plan_counting(&workspace);
    assert_eq!(settled, Vec::<String>::new());

    workspace.write(
        "src/inc/a.i",
        "/* */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p"]);
}

#[test]
fn an_includer_that_reads_a_file_with_no_token_hash_is_analysed_again() {
    let workspace = Keyed::simple();
    workspace.write("src/inc/a.i", INCLUDE);
    // A define value with both kinds of quote could close a string where it
    // lands, so `odd.i` has no token hash.
    workspace.write("src/inc/odd.i", "&SCOPED-DEFINE said \"it's\"\n");
    workspace.write("src/one.p", "{inc/odd.i}\n{inc/a.i}\nMESSAGE {&said}.\n");
    workspace.write("src/two.p", "{inc/a.i}\nMESSAGE \"two\".\n");
    plan_counting(&workspace);
    let (_, settled) = plan_counting(&workspace);
    assert_eq!(settled, Vec::<String>::new());

    workspace.write(
        "src/inc/a.i",
        "/* Another word. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p"]);
}

#[test]
fn a_program_with_no_token_hash_is_analysed_again_when_an_include_changes() {
    let workspace = Keyed::simple();
    // The open quote of the define gives `one.p` no token hash: the comment of
    // `a.i` after `{&q}` can close it or not, so the quote in it matters.
    workspace.write("src/one.p", "&SCOPED-DEFINE q '\n{inc/a.i}\n");
    workspace.write("src/inc/a.i", "x = {&q} /* d */ RUN two.p. 'z'.\n");
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    plan_counting(&workspace);
    let (_, settled) = plan_counting(&workspace);
    assert_eq!(settled, Vec::<String>::new());

    workspace.write("src/inc/a.i", "x = {&q} /* ' */ RUN two.p. 'z'.\n");
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p"]);
}

#[test]
fn a_program_with_a_quote_in_its_path_is_analysed_again_when_an_include_changes() {
    // `{&FILE-NAME}` of the program could open a string where it lands.
    let workspace = Keyed::simple();
    workspace.write("src/inc/a.i", INCLUDE);
    workspace.write("src/it's.p", "{inc/a.i}\nMESSAGE \"one\".\n");
    workspace.write("src/two.p", "{inc/a.i}\nMESSAGE \"two\".\n");
    plan_counting(&workspace);
    let (_, settled) = plan_counting(&workspace);
    assert_eq!(settled, Vec::<String>::new());

    workspace.write(
        "src/inc/a.i",
        "/* Another word. */\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1.\n",
    );
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/it's.p"]);
}

#[test]
fn a_place_held_in_the_edited_include_is_found_again() {
    let workspace = Keyed::simple();
    // A line end moves the lines below it and changes the token hash; a
    // longer comment before a statement on its line moves only its column.
    workspace.write("src/inc/bad.i", "/* a */ UNDERLINE orders.nothere:two().\n");
    workspace.write(
        "src/inc/ok.i",
        "/* m */ DEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
    );
    workspace.write("src/a.p", "{inc/bad.i}\n");
    workspace.write("src/b.p", "{inc/ok.i}\n{inc/bad.i}\n");
    workspace.write("src/c.p", "{inc/ok.i}\n");
    let (first, _) = plan_counting(&workspace);
    let reason = "degraded: src/a.p: unmodelled-statement (src/inc/bad.i:1:19)";
    assert!(
        first.unkeyable("src/a.p").iter().any(|r| r == reason),
        "{:?}",
        first.unkeyable("src/a.p")
    );

    workspace.write(
        "src/inc/bad.i",
        "/* abc */ UNDERLINE orders.nothere:two().\n",
    );
    let (moved, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/a.p", "src/b.p"]);
    let reason = "degraded: src/a.p: unmodelled-statement (src/inc/bad.i:1:21)";
    assert!(
        moved.unkeyable("src/a.p").iter().any(|r| r == reason),
        "{:?}",
        moved.unkeyable("src/a.p")
    );

    // An includer with no place in the edited file is kept.
    workspace.write(
        "src/inc/ok.i",
        "/* more */ DEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
    );
    let (_, analysed) = plan_counting(&workspace);
    assert_eq!(analysed, Vec::<String>::new());
}

/// `root` reads `src/inc/a.i`, which holds `before`; the plan settles, `after`
/// replaces it, and the plan must analyse `src/one.p` again: the comment or the
/// white space that the token hash drops lands in text that the root reads.
#[track_caller]
fn assert_root_analysed_again(root: &str, before: &str, after: &str) {
    let workspace = Keyed::simple();
    workspace.write("src/inc/a.i", before);
    workspace.write("src/one.p", root);
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    plan_counting(&workspace);
    let (_, settled) = plan_counting(&workspace);
    assert_eq!(settled, Vec::<String>::new());

    workspace.write("src/inc/a.i", after);
    let (_, analysed) = plan_counting(&workspace);

    assert_eq!(analysed, ["src/one.p"]);
}

const STRING_OF_DEFINE: &str = "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n\
    &SCOPED-DEFINE v {inc/a.i}\nx = \"{&v}\".\nRUN two.p.\nMESSAGE x.\n";

#[test]
fn a_comment_in_an_include_that_a_define_puts_in_a_string_analyses_the_reader() {
    assert_root_analysed_again(STRING_OF_DEFINE, "a /* x */ b\n", "a /* \" */ b\n");
}

#[test]
fn white_space_in_an_include_that_a_define_puts_in_a_string_analyses_the_reader() {
    assert_root_analysed_again(STRING_OF_DEFINE, "a b\n", "a  b\n");
}
