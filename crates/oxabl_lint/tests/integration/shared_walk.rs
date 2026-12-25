//! The rules that look at one kind of expression or statement share one walk of
//! the tree for each.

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
    assert_eq!(
        walked("the expressions", &source, "lint.expression_walked"),
        WALKS * NODES_PER_LINE * lines
    );
}

/// The count of `event` in one strict run over `source`. Each test names its run,
/// for the tally is one for the whole test binary.
fn walked(label: &str, source: &str, event: &str) -> usize {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    // A loaded schema, so that `unknown-table-or-field` takes part.
    let schema = schema_from_df("ADD TABLE \"acct\"\n\nADD FIELD \"k\" OF \"acct\" AS integer\n\n");
    let mut severities = LintSeverityMap::new();
    severities.base_mut().enable_group("strict");
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_lint_severities(severities);
    let sem = analyze_file(program.statements, &ctx);
    test_tally::within(
        || label.to_string(),
        || Registry::builtin_shared().run(program.statements, &sem, &ctx),
    );

    test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(of, counted, _)| of == label && *counted == event)
        .map(|(_, _, n)| n)
        .sum()
}

/// The walks of the statements of a file: the statement index, the expression
/// index, `dynamic-invoke` and `missing-no-undo` (which skips an interface). A
/// rule that looks at statements reads the statement index and adds none.
const STATEMENT_WALKS: usize = 4;

#[test]
fn a_strict_run_walks_the_statements_of_a_file_for_no_rule_of_one_statement() {
    let lines = 50;
    // Statements that the statement rules look at, so that none of them is
    // silent for want of one.
    let mut source = String::from("DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
    for n in 0..lines {
        writeln!(
            source,
            "IF a = {n} THEN RUN one.p (a). ELSE ASSIGN a = {n}."
        )
        .expect("a String takes all text");
    }
    // The declaration, and on each line the `IF`, the `RUN` and the `ASSIGN`.
    let statements = 1 + 3 * lines;
    assert_eq!(
        walked("the statements", &source, "lint.statement_walked"),
        STATEMENT_WALKS * statements
    );
}
