//! `try_parse_expression` reads one ABL expression, as a `.df` validation
//! expression is read: a root, its pools, and the errors of the parse.

use oxabl_ast::Span;
use oxabl_common::FileId;
use oxabl_parser::{ParseError, try_parse_expression};

fn parse(source: &str) -> oxabl_parser::ExpressionUnit {
    match try_parse_expression(source) {
        Ok(unit) => unit,
        Err(panic) => panic!("the parser must not panic on {source:?}: {panic}"),
    }
}

fn only_error(unit: &oxabl_parser::ExpressionUnit) -> &ParseError {
    assert_eq!(unit.errors.len(), 1, "{:?}", unit.errors);
    &unit.errors[0]
}

#[test]
fn a_valid_expression_has_a_root_and_no_error() {
    let unit = parse("custnum > 0");
    assert!(unit.errors.is_empty(), "{:?}", unit.errors);
    let root = unit.root.expect("a root");
    assert_ne!(unit.pools.expr(root).span, Span::DUMMY);
}

#[test]
fn a_token_after_the_expression_is_an_error_at_that_token() {
    let source = "a = 1 b";
    let unit = parse(source);
    let error = only_error(&unit);
    assert_eq!(error.message, "expected the end of the expression");
    assert_eq!(
        &source[error.span.start as usize..error.span.end as usize],
        "b"
    );
    assert!(
        unit.root.is_some(),
        "the expression before the token is kept"
    );
}

#[test]
fn a_nest_past_the_limit_is_parse001_and_not_a_panic() {
    let source = format!("{}value{}", "(".repeat(300), ")".repeat(300));
    let unit = parse(&source);
    let error = only_error(&unit);
    assert!(
        error.message.starts_with("Nesting is deeper than "),
        "{}",
        error.message
    );
    let diagnostic = error.clone().into_diagnostic(FileId::new(1));
    assert_eq!(diagnostic.code.0, "PARSE001");
}

#[test]
fn every_expression_of_a_validation_expression_has_a_span() {
    let forms = [
        "custnum > 0",
        "CreditLimit >= 0 AND CreditLimit <= 9999999",
        "NOT (CAN-FIND(FIRST Customer WHERE Customer.Country = LocalDefault.Country))",
        "CAN-FIND(employee WHERE employee.empnum = vacation.empnum)",
        "supplier.SupplierIDnum > 0",
        "(warehousenum = 0) or can-find(warehouse of order)",
        "IF custnum > 0 THEN 1 ELSE 2",
        "TRIM(Name) BEGINS \"A\"",
    ];
    for form in forms {
        let unit = parse(form);
        assert!(unit.errors.is_empty(), "{form}: {:?}", unit.errors);
        for expression in unit.pools.exprs.iter() {
            assert_ne!(
                expression.span,
                Span::DUMMY,
                "{form}: an expression has no span: {:?}",
                expression.kind
            );
        }
    }
}
