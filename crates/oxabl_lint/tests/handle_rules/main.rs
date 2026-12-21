//! End-to-end coverage for the `strict.handles` rules: `handle-not-deleted`
//! (HD001), `delete-not-in-finally` (HD002), `persistent-procedure-leak`
//! (HD003), `memptr-not-freed` (HD004) and `missing-widget-pool` (HD005).
//!
//! Synthetic ABL runs through the real lexer, parser and semantic pass, then
//! through the rule itself.

mod doc_examples;
mod hd001_handle_not_deleted;
mod hd002_delete_not_in_finally;
mod hd003_persistent_procedure_leak;
mod hd004_memptr_not_freed;
mod hd005_missing_widget_pool;
mod recovered_parse;
mod registry_run;

use oxabl_common::{Diagnostic, FileId};
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::{AnalysisContext, SourceContext, analyze_file};

type RuleFn =
    fn(oxabl_ast::StmtList, &oxabl_semantic::Semantic, &AnalysisContext) -> Vec<Diagnostic>;

/// Run one rule over `source`, requiring a clean parse.
pub fn check(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    check_in(rule, source, SourceContext::CompilationUnit)
}

/// [`check`] for a file opened as an include fragment.
pub fn check_fragment(rule: RuleFn, source: &str) -> Vec<Diagnostic> {
    check_in(rule, source, SourceContext::IncludeFragment)
}

/// [`check`] for a root whose first `include_len` bytes an include wrote.
pub fn check_with_include(rule: RuleFn, source: &str, include_len: u32) -> Vec<Diagnostic> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = Schema::empty();
    let regions = [oxabl_ast::Span {
        start: 0,
        end: include_len,
    }];
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_include_regions(&regions);
    let sem = analyze_file(program.statements, &ctx);
    rule(program.statements, &sem, &ctx)
}

/// [`check`] for a file with an include at byte `at` that did not arrive.
pub fn check_without_include(rule: RuleFn, source: &str, at: u32) -> Vec<Diagnostic> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = Schema::empty();
    let includes = [at];
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_elided_includes(&includes);
    let sem = analyze_file(program.statements, &ctx);
    rule(program.statements, &sem, &ctx)
}

fn check_in(rule: RuleFn, source: &str, context: SourceContext) -> Vec<Diagnostic> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(
        program.errors.is_empty(),
        "fixture must parse cleanly: {:?}\n{source}",
        program.errors
    );
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_source_context(context);
    let sem = analyze_file(program.statements, &ctx);
    rule(program.statements, &sem, &ctx)
}

/// Run one rule over `source`, which the parser must recover from. The
/// context says so when `flagged`, and is an include fragment when `fragment`.
pub fn check_recovered(
    rule: RuleFn,
    source: &str,
    flagged: bool,
    fragment: bool,
) -> Vec<Diagnostic> {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(
        !program.errors.is_empty(),
        "fixture must need parse recovery\n{source}"
    );
    let schema = Schema::empty();
    let context = if fragment {
        SourceContext::IncludeFragment
    } else {
        SourceContext::CompilationUnit
    };
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
        .with_source_context(context)
        .with_parse_recovered(flagged);
    let sem = analyze_file(program.statements, &ctx);
    rule(program.statements, &sem, &ctx)
}

/// The 1-based line each diagnostic is anchored on.
pub fn lines(source: &str, diags: &[Diagnostic]) -> Vec<usize> {
    diags
        .iter()
        .map(|d| {
            source[..d.span.span.start as usize]
                .bytes()
                .filter(|&b| b == b'\n')
                .count()
                + 1
        })
        .collect()
}

/// The 1-based line and the message of each label of `d`.
pub fn labels(source: &str, d: &Diagnostic) -> Vec<(usize, String)> {
    d.labels
        .iter()
        .map(|l| {
            let line = source[..l.span.span.start as usize]
                .bytes()
                .filter(|&b| b == b'\n')
                .count()
                + 1;
            (line, l.message.clone())
        })
        .collect()
}

pub fn help(d: &Diagnostic) -> &str {
    d.help.as_deref().unwrap_or("")
}
