//! Semantic-preservation guard (U7 / R6.3 / KTD4).
//!
//! Re-lex the candidate output and compare its **non-trivia** token stream
//! (comments and — since the lexer never emits them — whitespace excluded)
//! against the input's. The comparison is **kind-aware** so that every legal v1
//! transform is invisible while genuine drift trips:
//!
//! - **keywords / operators / punctuation** → compare `Kind` only. Recasing
//!   (`define`→`DEFINE`) and abbreviation expansion (`def`→`DEFINE`) keep the
//!   same `Kind` and carry no value, so they never trip.
//! - **literals** → compare `(Kind, TokenValue)`, with the text of a string or
//!   date literal read from each source, so a changed literal value trips.
//! - **identifiers, preprocessor/include refs and invalid tokens** (no value to
//!   compare) → compare **source text byte-for-byte**. Without this,
//!   identifier corruption (`cust-num`→`custnum`, or one identifier swapped for
//!   another) would be invisible because both sides are `(Identifier, None)`
//!   (Fable finding 1).
//! - **`{&name}` references** (`Kind::Preprop`, no value) → compare the text
//!   ignoring ASCII case when only a name is inside the braces, because the
//!   keyword case style recases it and a preprocessor name has no case.
//!   Another name trips. A `Preprop` token with anything else inside (a blank,
//!   a quote, a line break, no closing brace) is compared byte-for-byte.
//!
//! The tokens that can hold a line break are comments, string literals,
//! include references, `Preprop` references, invalid tokens (an unterminated
//! comment or string runs to the end of the file) and the one-byte `PreprocEnd`.
//! Each is compared by value or by text, so a lost or changed `\r` in one of
//! them trips the guard.
//! - **`END` ⇔ `END <type>`** → a type keyword inserted immediately after
//!   `Kind::End` (the legal `end_with_type` transform) is not a mismatch (Fable
//!   finding 2), so a bare-`END` file under a strict preset does not bail.
//!
//! - **TAB columns in string literals** → the compiler expands a TAB inside a
//!   quoted literal to the next 8-column stop measured from the source line
//!   start, so the compiled value depends on the TAB's column. Each such TAB's
//!   column modulo 8 must be unchanged, or the guard trips.
//!
//! **Known blind spot (documented):** comment loss/corruption is invisible here
//! because comments are trivia. U2's no-loss/no-duplication invariant carries
//! that guarantee instead. An unterminated comment is the exception: the lexer
//! makes it an invalid token to the end of the file, which is compared by text.

use oxabl_lexer::{Kind, Token, tokenize};

/// Compare two text payloads read from their sources; unreadable `None` equals
/// nothing so the guard fails closed.
fn texts_equal(a: Option<&str>, b: Option<&str>) -> bool {
    matches!((a, b), (Some(a), Some(b)) if a == b)
}

fn is_literal(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::IntegerLiteral
            | Kind::BigIntLiteral
            | Kind::DecimalLiteral
            | Kind::DateLiteral
            | Kind::StringLiteral
    )
}

/// Value-less kinds whose *spelling* is semantic and therefore compared by
/// source text: identifiers, preprocessor/include references and invalid
/// tokens (an unterminated comment or string runs to the end of the file, and
/// its bytes, line endings included, must stay as they are).
fn is_text_compared(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Identifier
            | Kind::Invalid
            | Kind::IncludeReference
            | Kind::IncludeArgReference
            | Kind::PreprocElse
            | Kind::PreprocElseif
            | Kind::PreprocEndif
            | Kind::PreprocGlobalDefine
            | Kind::PreprocIf
            | Kind::PreprocMessage
            | Kind::PreprocScopedDefine
            | Kind::PreprocThen
            | Kind::PreprocUndefine
            | Kind::PreprocWebstream
            | Kind::Preprocess
    )
}

/// Whether `text` is `{&name}` with nothing but a name inside: a preprocessor
/// name has no case, and the keyword case style recases the whole token. Any
/// other text inside the braces (a blank, a quote, a line break, no closing
/// brace) is not a name, so it is compared as it is written.
fn is_plain_reference(text: &str) -> bool {
    text.strip_prefix("{&")
        .and_then(|rest| rest.strip_suffix('}'))
        .is_some_and(|name| {
            name.bytes().all(|b| {
                b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.' | b'#' | b'$' | b'%')
            })
        })
}

/// The block-type keywords `end_with_type` may insert after `END`.
fn is_end_type_keyword(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Procedure
            | Kind::Function
            | Kind::Class
            | Kind::Method
            | Kind::Constructor
            | Kind::Destructor
            | Kind::Interface
            | Kind::Case
    )
}

/// Column of every TAB byte inside a string literal, modulo 8 (the compiler's
/// tab stop), in source order. Two layouts expand every such literal to the same
/// value iff these sequences are equal.
pub fn literal_tab_columns(src: &str, toks: &[Token]) -> Vec<u8> {
    let bytes = src.as_bytes();
    let mut out = Vec::new();
    for t in toks.iter().filter(|t| t.kind == Kind::StringLiteral) {
        let start = t.start as usize;
        for (i, _) in bytes[t.range()]
            .iter()
            .enumerate()
            .filter(|(_, b)| **b == b'\t')
        {
            let at = start + i;
            let line_start = bytes[..at]
                .iter()
                .rposition(|b| *b == b'\n')
                .map_or(0, |p| p + 1);
            out.push(((at - line_start) % 8) as u8);
        }
    }
    out
}

/// One non-trivia token of a comparison stream with the text it indexes.
#[derive(Debug, Clone, Copy)]
pub struct Tok<'a> {
    pub src: &'a str,
    pub token: Token,
}

/// The non-trivia tokens of `toks`, each with its source text `src`.
pub fn token_stream<'a>(src: &'a str, toks: &[Token]) -> Vec<Tok<'a>> {
    toks.iter()
        .copied()
        .filter(|t| t.kind != Kind::Comment && t.kind != Kind::Eof)
        .map(|token| Tok { src, token })
        .collect()
}

/// Whether two stream tokens are the same: keywords and punctuation by kind,
/// literals by value, identifiers and references by text.
pub fn stream_tokens_equal(a: &Tok, b: &Tok) -> bool {
    tokens_equal(a.src, a.token, b.src, b.token)
}

/// Filter trivia from a pre-computed token slice.
fn stream_from(toks: &[Token]) -> Vec<Token> {
    toks.iter()
        .copied()
        .filter(|t| t.kind != Kind::Comment && t.kind != Kind::Eof)
        .collect()
}

fn tokens_equal(src_a: &str, a: Token, src_b: &str, b: Token) -> bool {
    if a.kind != b.kind {
        return false;
    }
    if is_literal(a.kind) {
        match a.kind {
            Kind::StringLiteral | Kind::DateLiteral => texts_equal(a.text(src_a), b.text(src_b)),
            Kind::IntegerLiteral | Kind::BigIntLiteral => {
                a.slice(src_a) == b.slice(src_b) || a.integer_value(src_a) == b.integer_value(src_b)
            }
            Kind::DecimalLiteral => {
                a.slice(src_a) == b.slice(src_b) || a.decimal_value(src_a) == b.decimal_value(src_b)
            }
            _ => true,
        }
    } else if a.kind == Kind::Preprop && is_plain_reference(a.slice(src_a)) {
        // The same name in another case is the same reference: the keyword
        // case style recases it as it does a keyword. Another name is not.
        a.slice(src_a).eq_ignore_ascii_case(b.slice(src_b))
    } else if a.kind == Kind::Preprop || is_text_compared(a.kind) {
        a.slice(src_a) == b.slice(src_b)
    } else {
        // Keyword / operator / punctuation: same kind is enough.
        true
    }
}

/// Return `true` iff `candidate`'s non-trivia token stream is semantically
/// identical to `input`'s under the KTD4 rules, lexing both sides.
///
/// `format()` uses [`preserves_with_input_tokens`] instead (it already holds the
/// input tokens); this two-sided variant backs the guard's own unit tests.
#[cfg(test)]
pub(crate) fn preserves(input: &str, candidate: &str) -> bool {
    preserves_with_input_tokens(input, &tokenize(input), candidate)
}

/// Like [`preserves`], but the input side reuses a token slice already computed
/// by the caller (the printer tokenizes `input` for its protected-line scan and
/// keyword transform, so re-lexing it here would be redundant). Only the
/// candidate is lexed fresh.
pub(crate) fn preserves_with_input_tokens(
    input: &str,
    input_tokens: &[Token],
    candidate: &str,
) -> bool {
    // The same text lexes to the same tokens, so it preserves itself: a file
    // that is already formatted is not lexed again.
    if candidate == input {
        return true;
    }
    let candidate_tokens = tokenize(candidate);
    compare(
        input,
        &stream_from(input_tokens),
        candidate,
        &stream_from(&candidate_tokens),
    ) && literal_tab_columns(input, input_tokens)
        == literal_tab_columns(candidate, &candidate_tokens)
}

/// Kind-aware comparison of two non-trivia token streams under the KTD4 rules.
fn compare(src_a: &str, a: &[Token], src_b: &str, b: &[Token]) -> bool {
    let (mut i, mut j) = (0, 0);
    let mut prev_end = false;
    while i < a.len() && j < b.len() {
        if tokens_equal(src_a, a[i], src_b, b[j]) {
            prev_end = a[i].kind == Kind::End;
            i += 1;
            j += 1;
            continue;
        }
        // `END` ⇔ `END <type>`: skip a type keyword the other side lacks, but
        // only immediately after a matched `END`.
        if prev_end && is_end_type_keyword(b[j].kind) {
            j += 1;
            continue;
        }
        if prev_end && is_end_type_keyword(a[i].kind) {
            i += 1;
            continue;
        }
        return false;
    }
    // Allow a trailing inserted/removed type keyword right after a final END.
    while j < b.len() && prev_end && is_end_type_keyword(b[j].kind) {
        j += 1;
    }
    while i < a.len() && prev_end && is_end_type_keyword(a[i].kind) {
        i += 1;
    }
    i == a.len() && j == b.len()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_unreadable_text_equals_nothing() {
        assert!(!texts_equal(None, None));
        assert!(texts_equal(Some("a"), Some("a")));
        assert!(!texts_equal(Some("a"), Some("b")));
        assert!(!texts_equal(Some("a"), None));
    }

    #[test]
    fn identical_streams_pass() {
        let s = "DEFINE VARIABLE x AS INTEGER.";
        assert!(preserves(s, s));
    }

    #[test]
    fn whitespace_and_comments_ignored() {
        let a = "DEFINE VARIABLE x AS INTEGER.";
        let b = "DEFINE   VARIABLE x AS INTEGER. /* added */";
        assert!(preserves(a, b), "whitespace + comments are trivia");
    }

    #[test]
    fn keyword_recasing_passes() {
        assert!(preserves(
            "define variable x as integer.",
            "DEFINE VARIABLE x AS INTEGER."
        ));
    }

    #[test]
    fn abbreviation_expansion_passes() {
        assert!(preserves(
            "def var x as int.",
            "DEFINE VARIABLE x AS INTEGER."
        ));
    }

    #[test]
    fn identifier_corruption_trips() {
        // Same kinds/values on both sides, only the identifier text differs.
        assert!(!preserves("MESSAGE cust-num.", "MESSAGE custnum."));
    }

    #[test]
    fn a_changed_reference_trips() {
        // `{&name}` has the kind `Preprop` and no value: only its text tells
        // one reference from another.
        assert!(!preserves("x = {&a}.", "x = {&b}."));
        assert!(preserves("x = {&a}.", "x   =   {&a}."));
        // The keyword case style recases a reference.
        assert!(preserves("x = {&a}.", "x = {&A}."));
    }

    #[test]
    fn a_reference_with_more_than_a_name_is_compared_as_written() {
        // The lexer ends the token at the first `}`, so it can hold text.
        assert!(!preserves("m {&a \"Hi there\"}.", "m {&A \"HI THERE\"}."));
        assert!(preserves("m {&a \"Hi\"}.", "m   {&a \"Hi\"}."));
        // A reference with no closing brace, or one that spans lines.
        assert!(!preserves("x = {&a\n}.", "x = {&A\n}."));
        assert!(!preserves("{&a", "{&A"));
    }

    #[test]
    fn a_lost_carriage_return_inside_a_token_trips() {
        // A reference that runs to the end of the file, and one that does not.
        assert!(!preserves("{&a\r\r\n\n", "{&a\r\n\n"));
        assert!(!preserves("x = {&a\r\r\n}.", "x = {&a\r\n}."));
        assert!(preserves("x = {&a\r\r\n}.", "x   = {&a\r\r\n}."));
        // An include reference and a string.
        assert!(!preserves("{i.i\r\r\n a}", "{i.i\r\n a}"));
        assert!(!preserves("x = \"a\r\r\nb\".", "x = \"a\r\nb\"."));
    }

    #[test]
    fn dropped_token_trips() {
        assert!(!preserves("x = 1 + 2.", "x = 1."));
    }

    #[test]
    fn literal_value_change_trips() {
        assert!(!preserves("x = 1.", "x = 2."));
    }

    #[test]
    fn string_literal_change_trips() {
        assert!(!preserves("MESSAGE \"abc\".", "MESSAGE \"abd\"."));
        assert!(!preserves("d = 1/2/2026.", "d = 1/3/2026."));
    }

    #[test]
    fn a_moved_string_literal_passes() {
        assert!(preserves("MESSAGE \"abc\".", "MESSAGE   \"abc\"."));
    }

    #[test]
    fn end_with_type_insertion_passes() {
        assert!(preserves(
            "PROCEDURE foo:\n  MESSAGE \"x\".\nEND.",
            "PROCEDURE foo:\n  MESSAGE \"x\".\nEND PROCEDURE."
        ));
    }

    #[test]
    fn shifting_a_tab_literal_off_its_tab_stop_trips() {
        assert!(!preserves("c = \"a\tb\".", "   c = \"a\tb\"."));
        assert!(!preserves("c = 'a\tb'.", "   c = 'a\tb'."));
    }

    #[test]
    fn shifting_a_tab_literal_by_a_tab_stop_passes() {
        assert!(preserves("c = \"a\tb\".", "        c = \"a\tb\"."));
    }

    #[test]
    fn spurious_token_insertion_trips() {
        assert!(!preserves("MESSAGE x.", "MESSAGE x y."));
    }
}
