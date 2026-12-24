//! Plumbing shared by the `strict.pitfalls` rules: statements that compile and
//! do not do what they show. The rules read the typed tree; a form that the
//! parser keeps in no node (the condition of a `WHEN`, the text after a `RUN`
//! argument list) is read from the tokens of the statement.

use oxabl_ast::Span;
use oxabl_lexer::{Token, tokenize};
use oxabl_semantic::{AnalysisContext, ResolvedType, Semantic, builtin::Catalog};

use super::syntactic::source_of;

/// The tokens of the text at `span`, in the coordinates of the whole source, with
/// no comment and no end marker: a rule that reads the token after one meets the
/// word that the compiler meets. Empty when the span is not text of the source.
pub(super) fn tokens_in(ctx: &AnalysisContext, span: Span) -> Vec<Token> {
    let Some(text) = source_of(ctx.source, span) else {
        return Vec::new();
    };
    let mut tokens = tokenize(text);
    tokens.retain(|t| !matches!(t.kind, oxabl_lexer::Kind::Eof | oxabl_lexer::Kind::Comment));
    for token in &mut tokens {
        token.start += span.start;
        token.end += span.start;
    }
    tokens
}

/// The tokens of the source from `start` to `end`, the end cut back to a
/// character boundary of the source.
pub(super) fn tokens_to(ctx: &AnalysisContext, start: u32, end: u32) -> Vec<Token> {
    let end = ctx.source.floor_char_boundary(end as usize);
    let end = u32::try_from(end).unwrap_or(u32::MAX);
    tokens_in(ctx, Span { start, end })
}

/// `span` without the period that ends the statement it covers.
pub(super) fn without_period(ctx: &AnalysisContext, span: Span) -> Span {
    let last = span.end.checked_sub(1).map(|at| at as usize);
    let period = last.is_some_and(|at| ctx.source.as_bytes().get(at) == Some(&b'.'));
    Span {
        end: span.end - u32::from(period),
        ..span
    }
}

/// Where `needle`, in lower case, starts in `text` in any letter case.
pub(super) fn occurrences<'a>(
    text: &'a [u8],
    needle: &'a [u8],
) -> impl Iterator<Item = usize> + 'a {
    let first = needle[0];
    memchr::memchr2_iter(first, first.to_ascii_uppercase(), text).filter(move |&at| {
        text.get(at..at + needle.len())
            .is_some_and(|found| found.eq_ignore_ascii_case(needle))
    })
}

/// Whether `text` holds `word` as a whole word, in any letter case. `word` is
/// in lower case.
pub(super) fn holds_word(text: &str, word: &str) -> bool {
    let bytes = text.as_bytes();
    let is_word = |b: u8| b.is_ascii_alphanumeric() || b == b'-' || b == b'_';
    occurrences(bytes, word.as_bytes()).any(|at| {
        (at == 0 || !is_word(bytes[at - 1]))
            && !bytes.get(at + word.len()).copied().is_some_and(is_word)
    })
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

#[cfg(test)]
mod tests {
    use super::holds_word;

    #[test]
    fn a_word_is_found_whole_in_any_case() {
        for text in ["find", "FIND x.", "x = Find.", "(fInD)", "\u{e9} find"] {
            assert!(holds_word(text, "find"), "{text:?}");
        }
        for text in ["", "fin", "finds", "refind", "x-find", "find_x", "f ind"] {
            assert!(!holds_word(text, "find"), "{text:?}");
        }
        assert!(holds_word("finds find", "find"));
        assert!(holds_word("a return-value.", "return-value"));
    }
}
