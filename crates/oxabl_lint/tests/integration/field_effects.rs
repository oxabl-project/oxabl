//! A registry run keeps the field facts of the database effects only when an
//! enabled rule reads them.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, FileId, FileSpan, LintSeverityMap};
use oxabl_effects::FileEffects;
use oxabl_lexer::tokenize;
use oxabl_lint::{FnRule, Registry, RuleGroup, RuleMeta, Stability};
use oxabl_parser::Parser;
use oxabl_schema::test_support::customer_schema;
use oxabl_scope::FileScopes;
use oxabl_semantic::{AnalysisContext, analyze_file};

const SOURCE: &str = "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK.\n\
                      Customer.CustName = \"x\".\n";

fn finding(ctx: &AnalysisContext, code: &'static str, message: String) -> Vec<Diagnostic> {
    vec![Diagnostic::error(
        code,
        message,
        FileSpan::from((ctx.file_id, Span { start: 0, end: 1 })),
    )]
}

/// Says what the effects it was given hold.
fn table_rule(
    effects: &FileEffects,
    _: &FileScopes,
    _: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    finding(
        ctx,
        "X001",
        format!("tables_only={}", effects.tables_only()),
    )
}

/// Reads the field uses, as a rule of the integrity group does.
fn field_rule(
    effects: &FileEffects,
    _: &FileScopes,
    _: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    finding(
        ctx,
        "X002",
        format!("has_field_uses={}", !effects.field_uses().is_empty()),
    )
}

fn registry() -> Registry {
    let mut registry = Registry::builtin();
    registry
        .register_group(RuleGroup::opt_in("acme", "Local rules."))
        .unwrap();
    let meta =
        |code, name| RuleMeta::new(code, name, "acme", "Test.").with_stability(Stability::Preview);
    registry
        .register(FnRule::over_effects(meta("X001", "table-rule"), table_rule))
        .unwrap();
    registry
        .register(FnRule::over_field_effects(
            meta("X002", "field-rule"),
            field_rule,
        ))
        .unwrap();
    registry
}

/// The messages of the enabled rules `codes`.
fn run(codes: &[&str]) -> Vec<String> {
    let tokens = tokenize(SOURCE);
    let program = Parser::new(&tokens, SOURCE).parse_program();
    let schema = customer_schema();
    let mut severities = LintSeverityMap::new();
    for code in codes {
        severities
            .base_mut()
            .set_rule(code, Some(oxabl_common::Severity::Warning));
    }
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, SOURCE, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_lint_severities(severities);
    ctx.schema_loaded = true;
    let sem = analyze_file(program.statements, &ctx);
    registry()
        .run(program.statements, &sem, &ctx)
        .into_iter()
        .filter(|d| d.code.0.starts_with('X'))
        .map(|d| format!("{} {}", d.code.0, d.message))
        .collect()
}

#[test]
fn a_run_with_no_rule_that_reads_fields_keeps_the_table_level_only() {
    assert_eq!(run(&["X001"]), ["X001 tables_only=true"]);
}

#[test]
fn a_rule_that_reads_fields_gets_them() {
    assert_eq!(run(&["X002"]), ["X002 has_field_uses=true"]);
}

#[test]
fn rules_that_share_a_file_share_one_analysis_with_the_fields() {
    assert_eq!(
        run(&["X001", "X002"]),
        ["X001 tables_only=false", "X002 has_field_uses=true"]
    );
}
