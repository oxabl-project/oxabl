//! Plumbing shared by the `strict.pitfalls` rules: statements that compile and
//! do not do what they show. The rules read the typed tree; a form that the
//! parser keeps in no node (the condition of a `WHEN`, the text after a `RUN`
//! argument list) is read from the tokens of the statement.

use oxabl_ast::Span;
use oxabl_lexer::{Token, tokenize};
use oxabl_semantic::{AnalysisContext, ResolvedType, Semantic, builtin::Catalog};

use super::syntactic::source_of;

/// The tokens of the text at `span`, in the coordinates of the whole source.
/// Empty when the span is not text of the source.
pub(super) fn tokens_in(ctx: &AnalysisContext, span: Span) -> Vec<Token> {
    let Some(text) = source_of(ctx.source, span) else {
        return Vec::new();
    };
    let mut tokens = tokenize(text);
    tokens.retain(|t| t.kind != oxabl_lexer::Kind::Eof);
    for token in &mut tokens {
        token.start += span.start;
        token.end += span.start;
    }
    tokens
}

/// Whether the text at `span` may not be all that the compiler reads: a
/// reference that gave no text (an include that did not arrive, a `{&name}` with
/// no value) stands in it, or an `&IF` chain starts or ends in or around it.
pub(super) fn may_differ(ctx: &AnalysisContext, span: Span) -> bool {
    if ctx
        .build_choices
        .is_some_and(|c| c.chain_between(span.start.saturating_sub(1), span.end.saturating_add(1)))
    {
        return true;
    }
    [ctx.elided, ctx.elided_includes].iter().any(|offsets| {
        let at = offsets.partition_point(|&o| o < span.start);
        offsets.get(at).is_some_and(|&o| o <= span.end)
    })
}

/// The name in the catalog of the built-in class that `expr` is a value of, for
/// sure: its static type. A class of the workspace that inherits a built-in
/// class is not one.
pub(super) fn builtin_class_of(sem: &Semantic, expr: oxabl_ast::NodeId) -> Option<&'static str> {
    let Some(ResolvedType::Class(class)) = sem.types.get(expr) else {
        return None;
    };
    let ty = sem.symbols.builtin_class(*class)?;
    Some(Catalog::shipped().ty(ty).name())
}
