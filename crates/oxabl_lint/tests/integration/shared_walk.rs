//! The rules that look at one kind of expression share one walk of the tree.

use std::fmt::Write as _;

use oxabl_common::{FileId, LintSeverityMap, test_tally};
use oxabl_lexer::tokenize;
use oxabl_lint::Registry;
use oxabl_parser::Parser;
use oxabl_schema::test_support::schema_from_df;
use oxabl_semantic::{AnalysisContext, analyze_file};

/// Expression nodes in each repeated line of the source.
const NODES_PER_LINE: usize = 6;

/// The walks of the expressions of a file: one for the index that the rules of
/// one expression kind read, and one for `dynamic-invoke`, which also reads
/// the statements between them. The rules over unresolved names
/// (`undefined-symbol`, `unknown-table-or-field`) walk only a file that the
/// resolve pass left a name of unresolved.
const WALKS: usize = 2;

#[test]
fn a_strict_run_walks_the_expressions_of_a_file_twice() {
    let lines = 50;
    let mut source = String::from("DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
    for n in 0..lines {
        // An assignment of `a` and `STRING(a, "9") + "x"`: target, `+`, call,
        // two arguments and a literal.
        writeln!(source, "a = STRING(a, \"{n}\") + \"x\".").expect("a String takes all text");
    }
    let tokens = tokenize(&source);
    let program = Parser::new(&tokens, &source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    // A loaded schema, so that `unknown-table-or-field` takes part.
    let schema = schema_from_df("ADD TABLE \"acct\"\n\nADD FIELD \"k\" OF \"acct\" AS integer\n\n");
    let mut severities = LintSeverityMap::new();
    severities.base_mut().enable_group("strict");
    let ctx = AnalysisContext::new(FileId::UNKNOWN, &source, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_lint_severities(severities);
    let sem = analyze_file(program.statements, &ctx);
    let label = "one strict run";

    test_tally::within(
        || label.to_string(),
        || Registry::builtin_shared().run(program.statements, &sem, &ctx),
    );

    let walked: usize = test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(of, event, _)| of == label && *event == "lint.expression_walked")
        .map(|(_, _, n)| n)
        .sum();
    assert_eq!(walked, WALKS * NODES_PER_LINE * lines);
}
