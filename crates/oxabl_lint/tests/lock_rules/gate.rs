//! The files that the TX, LK and DB rules do not judge: a file where an
//! include did not arrive, and a class whose base class is not read. The
//! text that is missing can hold a block, a buffer, a transaction or a
//! temp-table of the same name as a table, so the rules stay silent, and the
//! inlay hints of the same facts stay silent with them.
//!
//! Each test has a control: the same statements in a file that the rules
//! judge, where the rule reports. A test that only shows silence proves
//! nothing, because a rule that never reports passes it.

use oxabl_common::{Diagnostic, FileId};
use oxabl_lexer::tokenize;
use oxabl_lint::hints::{DatabaseHint, HintKinds, database_hints};
use oxabl_parser::Parser;
use oxabl_semantic::{AnalysisContext, SourceContext};

use super::{ACCESS_SCHEMA, RuleFn, check_indexed, check_lost_include, check_with, elide};

/// A class file that holds `body` in a method, with or without a base class
/// that no index can read.
fn class(body: &str, base: bool) -> String {
    let inherits = if base { " INHERITS Base" } else { "" };
    let body: String = body.lines().map(|l| format!("        {l}\n")).collect();
    format!("CLASS C{inherits}:\n    METHOD PUBLIC VOID m():\n{body}    END METHOD.\nEND CLASS.\n")
}

/// `body` with an include that did not arrive in front of it.
fn lost(body: &str) -> String {
    format!("@\n{body}")
}

/// The rule reports `body` in a file that is judged, and nothing when an
/// include did not arrive.
fn silent_after_a_lost_include(rule: RuleFn, body: &str) {
    let control = check_with(rule, ACCESS_SCHEMA, body);
    assert!(!control.is_empty(), "the control reports nothing:\n{body}");
    let lost = check_lost_include(rule, ACCESS_SCHEMA, &lost(body));
    assert!(lost.is_empty(), "{}", messages(&lost));
}

/// The rule reports `body` in a method of a class whose base class is read
/// (here: there is none), and nothing when the base class is not read.
fn silent_with_an_unread_base_class(rule: RuleFn, body: &str) {
    let control = check_indexed(rule, ACCESS_SCHEMA, &class(body, false));
    assert!(!control.is_empty(), "the control reports nothing:\n{body}");
    let unread = check_indexed(rule, ACCESS_SCHEMA, &class(body, true));
    assert!(unread.is_empty(), "{}", messages(&unread));
}

fn messages(diags: &[Diagnostic]) -> String {
    diags
        .iter()
        .map(|d| d.message.as_str())
        .collect::<Vec<_>>()
        .join("\n")
}

const TX001: &str = "FOR EACH Customer EXCLUSIVE-LOCK:\n    Customer.Name = \"x\".\nEND.\n";
const TX002: &str = "FIND FIRST Customer EXCLUSIVE-LOCK.\nCustomer.Name = \"x\".\n";
const TX003: &str =
    "FOR EACH Customer EXCLUSIVE-LOCK:\n    Customer.Name = \"x\".\n    PAUSE.\nEND.\n";
const TX004: &str =
    "FOR EACH Customer EXCLUSIVE-LOCK:\n    Customer.Name = \"x\".\n    RUN other.p.\nEND.\n";
const TX005: &str = "FOR EACH Customer NO-LOCK:\n    DISPLAY Customer.Name.\nEND.\n\
                     FIND FIRST Customer NO-LOCK.\n";
const LK001: &str = "FIND FIRST Customer.\n";
const LK002: &str = "DO TRANSACTION:\n    FIND FIRST Customer EXCLUSIVE-LOCK.\n    \
                     Customer.Name = \"x\".\nEND.\nMESSAGE \"done\".\n";
const LK003: &str = "FOR EACH Customer NO-LOCK:\n    FIND CURRENT Customer EXCLUSIVE-LOCK.\n    \
     Customer.Name = \"x\".\nEND.\n";
const DB007: &str = "FOR EACH Order NO-LOCK BREAK BY Order.CustNum:\n    \
                     IF Order.OrderNum = 0 THEN NEXT.\n    IF FIRST-OF(Order.CustNum) THEN.\nEND.\n";
const LK004: &str = "FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.\nIF LOCKED Customer THEN.\n";
const DB001: &str = "FOR EACH Order NO-LOCK:\n    FIND Customer WHERE Customer.CustNum = \
                     Order.CustNum NO-LOCK NO-ERROR.\nEND.\n";
const DB002: &str = "FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:\nEND.\n";
const DB005: &str = "FIND Customer NO-LOCK NO-ERROR.\n";
const DB006: &str = "FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.\n";

#[test]
fn tx001_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::implicit_transaction::run, TX001);
}

#[test]
fn tx001_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::implicit_transaction::run, TX001);
}

#[test]
fn tx002_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::procedure_wide_transaction::run, TX002);
}

#[test]
fn tx003_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::transaction_spans_ui::run, TX003);
}

#[test]
fn tx003_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::transaction_spans_ui::run, TX003);
}

#[test]
fn tx004_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::transaction_spans_call::run, TX004);
}

#[test]
fn tx004_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::transaction_spans_call::run, TX004);
}

#[test]
fn tx005_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::scope_widened::run, TX005);
}

#[test]
fn lk001_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::default_lock::run, LK001);
}

#[test]
fn lk001_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::default_lock::run, LK001);
}

#[test]
fn lk002_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::lock_outlives_transaction::run, LK002);
}

#[test]
fn lk003_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::lock_upgrade_in_loop::run, LK003);
}

#[test]
fn lk003_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::lock_upgrade_in_loop::run, LK003);
}

#[test]
fn lk004_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::locked_never_true::run, LK004);
}

#[test]
fn lk004_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::locked_never_true::run, LK004);
}

#[test]
fn db007_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::break_group_skipped::run, DB007);
}

#[test]
fn db007_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::break_group_skipped::run, DB007);
}

#[test]
fn db001_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::find_in_loop::run, DB001);
}

#[test]
fn db001_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::find_in_loop::run, DB001);
}

#[test]
fn db002_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::whole_index_scan::run, DB002);
}

#[test]
fn db002_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::whole_index_scan::run, DB002);
}

#[test]
fn db005_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::find_not_unique::run, DB005);
}

#[test]
fn db005_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::find_not_unique::run, DB005);
}

const DB010: &str = "RELEASE Customer.\nIF AVAILABLE Customer THEN MESSAGE 1.\n";

#[test]
fn db010_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::condition_false::run, DB010);
}

#[test]
fn db010_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::condition_false::run, DB010);
}

const DB011: &str = "FOR FIRST Customer NO-LOCK BY Customer.Name:\nEND.\n";

#[test]
fn db011_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::first_with_by::run, DB011);
}

#[test]
fn db011_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::first_with_by::run, DB011);
}

const DB012: &str = "FOR EACH Customer USE-INDEX Region EXCLUSIVE-LOCK:\n    Customer.Region = Customer.Region + \"x\".\nEND.\n";

#[test]
fn db012_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::walked_index_changed::run, DB012);
}

#[test]
fn db012_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::walked_index_changed::run, DB012);
}

const DB016: &str = "FOR Customer WHERE Customer.Region = \"East\" NO-LOCK:\nEND.\n";

#[test]
fn db016_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::for_without_each::run, DB016);
}

#[test]
fn db016_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::for_without_each::run, DB016);
}

const DB017: &str = "FOR EACH Account WHERE NOT Account.Active NO-LOCK:\nEND.\n";

#[test]
fn db017_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::not_on_indexed_logical::run, DB017);
}

#[test]
fn db017_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::not_on_indexed_logical::run, DB017);
}

#[test]
fn db006_after_a_lost_include() {
    silent_after_a_lost_include(oxabl_lint::unknown_use_index::run, DB006);
}

#[test]
fn db006_with_an_unread_base_class() {
    silent_with_an_unread_base_class(oxabl_lint::unknown_use_index::run, DB006);
}

/// A search through a `CAN-FIND`, which reads with a buffer of its own: the
/// unread mark is on the read and not on a buffer.
#[test]
fn a_can_find_in_a_class_with_an_unread_base_class_is_not_reported() {
    let body = "FOR EACH Order NO-LOCK:\n    IF CAN-FIND(FIRST Customer WHERE \
                Customer.CustNum = Order.CustNum) THEN.\nEND.\n";
    silent_with_an_unread_base_class(oxabl_lint::find_in_loop::run, body);
    let whole = "IF CAN-FIND(FIRST Customer WHERE Customer.Name = \"x\") THEN.\n";
    silent_with_an_unread_base_class(oxabl_lint::whole_index_scan::run, whole);
}

// The hints. They are made from the same selections as the rules, so they
// stay silent where the rules are.

fn hints(source: &str, elided: &[u32], indexed: bool, kinds: HintKinds) -> Vec<DatabaseHint> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = oxabl_schema::test_support::schema_from_df(ACCESS_SCHEMA);
    // An index that holds no class: the base class of the file is not read.
    let fs = oxabl_workspace::InMemoryFileSystem::new();
    let dirs = vec![std::path::PathBuf::from("/src")];
    let index = oxabl_index::BatchIndex::new(&fs, &dirs);
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_source_context(SourceContext::CompilationUnit);
    ctx.schema_loaded = true;
    ctx.elided_includes = elided;
    if indexed {
        ctx = ctx.with_index(&index);
    }
    let shared = oxabl_lint::RunShared::default();
    database_hints(program.statements, &ctx, &shared, kinds)
}

fn lost_hints(body: &str, kinds: HintKinds) -> Vec<DatabaseHint> {
    let (text, at) = elide(&lost(body));
    hints(&text, &at, false, kinds)
}

fn class_hints(body: &str, base: bool, kinds: HintKinds) -> Vec<DatabaseHint> {
    hints(&class(body, base), &[], true, kinds)
}

const LOCKS: HintKinds = HintKinds {
    locks: true,
    index: false,
    scope: false,
    transactions: false,
};
const SCOPE: HintKinds = HintKinds {
    locks: false,
    index: false,
    scope: true,
    transactions: false,
};
const TRANSACTIONS: HintKinds = HintKinds {
    locks: false,
    index: false,
    scope: false,
    transactions: true,
};
const INDEX: HintKinds = HintKinds {
    locks: false,
    index: true,
    scope: false,
    transactions: false,
};

#[test]
fn the_lock_hint_follows_lk001() {
    assert_eq!(hints(LK001, &[], false, LOCKS).len(), 1);
    assert!(lost_hints(LK001, LOCKS).is_empty());
    assert_eq!(class_hints(LK001, false, LOCKS).len(), 1);
    assert!(class_hints(LK001, true, LOCKS).is_empty());
}

#[test]
fn the_scope_hint_follows_tx005() {
    assert_eq!(hints(TX005, &[], false, SCOPE).len(), 1);
    assert!(lost_hints(TX005, SCOPE).is_empty());
}

#[test]
fn the_transaction_hints_follow_tx001_and_tx002() {
    for body in [TX001, TX002] {
        assert_eq!(hints(body, &[], false, TRANSACTIONS).len(), 1, "{body}");
        assert!(lost_hints(body, TRANSACTIONS).is_empty(), "{body}");
    }
    assert_eq!(class_hints(TX001, false, TRANSACTIONS).len(), 1);
    assert!(class_hints(TX001, true, TRANSACTIONS).is_empty());
}

/// The `scan_reported` flag of an index hint says that DB002 reports the
/// search.
fn scan_flags(hints: &[DatabaseHint]) -> Vec<bool> {
    hints
        .iter()
        .filter_map(|h| match h {
            DatabaseHint::Index { scan_reported, .. } => Some(*scan_reported),
            _ => None,
        })
        .collect()
}

#[test]
fn the_index_hint_says_db002_only_where_db002_reports() {
    assert_eq!(scan_flags(&hints(DB002, &[], false, INDEX)), [true]);
    // The include comes before the read: the hint stays, since the table of
    // the read is known, but DB002 is silent in the file, so the flag goes.
    let after = format!("{DB002}@\n");
    let (text, at) = elide(&after);
    let flags = scan_flags(&hints(&text, &at, false, INDEX));
    assert!(!flags.contains(&true), "{flags:?}");
    // A class whose base class is not read: the name may be a temp-table.
    assert_eq!(scan_flags(&class_hints(DB002, false, INDEX)), [true]);
    assert!(!scan_flags(&class_hints(DB002, true, INDEX)).contains(&true));
}

#[test]
fn no_index_hint_names_an_index_of_a_table_that_an_unread_base_class_may_shadow() {
    assert_eq!(class_hints(DB002, false, INDEX).len(), 1);
    assert!(class_hints(DB002, true, INDEX).is_empty());
}

/// The `negation_reported` flag of an index hint says that DB017 reports a
/// negation in the search.
fn negation_flags(hints: &[DatabaseHint]) -> Vec<bool> {
    hints
        .iter()
        .filter_map(|h| match h {
            DatabaseHint::Index {
                negation_reported, ..
            } => Some(*negation_reported),
            _ => None,
        })
        .collect()
}

#[test]
fn the_index_hint_says_db017_only_where_db017_reports() {
    // DB002 is silent for this search, which DB017 reports: the hint names
    // DB017, not "no rule".
    let found = hints(DB017, &[], false, INDEX);
    assert_eq!(negation_flags(&found), [true]);
    assert_eq!(scan_flags(&found), [false]);
    // The control: a search with no negation names neither.
    assert_eq!(
        negation_flags(&hints(DB002, &[], false, INDEX)),
        [false],
        "DB002 search"
    );
    // The file is not judged after an include that did not arrive, and in a
    // class whose base class is not read: the flag follows the rule.
    let after = format!("{DB017}@\n");
    let (text, at) = elide(&after);
    assert!(!negation_flags(&hints(&text, &at, false, INDEX)).contains(&true));
    assert_eq!(negation_flags(&class_hints(DB017, false, INDEX)), [true]);
    assert!(!negation_flags(&class_hints(DB017, true, INDEX)).contains(&true));
}
