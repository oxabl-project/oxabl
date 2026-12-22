//! `class-name-mismatch` (LINT0009) and `class-missing-package` (LINT0010):
//! the name of a `CLASS`, `INTERFACE` or `ENUM` statement against the path of
//! its file on the include paths.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, FileSpan};
use oxabl_index::declared::{Header, declared_header};
use oxabl_lexer::Kind;
use oxabl_semantic::{AnalysisContext, NameFit, Semantic};

use super::syntactic::file_span;
use super::{LINT0009, LINT0010};

pub fn mismatch(_: StmtList, _: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let Some((header, NameFit::Differs { expected })) = judged(ctx) else {
        return Vec::new();
    };
    let (statement, number) = statement_of(header.keyword);
    let message = format!(
        "`{statement} {}` does not match its file: the path below the include path gives \
         `{expected}` (compiler error {number})",
        header.name
    );
    vec![Diagnostic::warning(
        LINT0009,
        message,
        name_span(ctx, &header),
    )]
}

pub fn missing_package(_: StmtList, _: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let Some((header, NameFit::NoPackage { expected })) = judged(ctx) else {
        return Vec::new();
    };
    let (statement, number) = statement_of(header.keyword);
    let message = format!(
        "`{statement} {}` has no package, and its path gives `{expected}`: the compiler refuses \
         it (error {number}) unless the file's own directory is on the PROPATH",
        header.name
    );
    let help = format!(
        "Write `{statement} {expected}`, add the directory of the file to \
         `[workspace.sources].include_paths`, or list the file in `[build].entry_classes` when \
         no code names it."
    );
    vec![Diagnostic::warning(LINT0010, message, name_span(ctx, &header)).with_help(help)]
}

/// The header of the file and how its name fits, or `None` when the name the
/// compiler sees is not known.
fn judged(ctx: &AnalysisContext) -> Option<(Header, NameFit)> {
    let class_file = ctx.class_file?;
    let header = declared_header(ctx.source)?;
    // Where a reference gave no text, the compiler may read more of the name.
    let elided = ctx.elided.partition_point(|&at| at < header.span.start);
    if ctx
        .elided
        .get(elided)
        .is_some_and(|&at| at <= header.span.end)
    {
        return None;
    }
    let fit = class_file.fit(&header.name);
    Some((header, fit))
}

/// The statement's keyword and the message the compiler gives for its name.
fn statement_of(keyword: Kind) -> (&'static str, u16) {
    match keyword {
        Kind::Interface => ("INTERFACE", 12855),
        Kind::KwEnum => ("ENUM", 17951),
        _ => ("CLASS", 12629),
    }
}

fn name_span(ctx: &AnalysisContext, header: &Header) -> FileSpan {
    let span = Span {
        start: header.span.start,
        end: header.span.end,
    };
    file_span(ctx, span)
}
