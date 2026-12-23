//! Keyword fixes: the edits that write keywords in the style's letter case and
//! expand abbreviated keywords, and nothing else.
//!
//! The formatter recases and expands keywords as part of a whole-file format.
//! This module gives the same spelling as a list of byte edits, for a client that
//! applies only that change: a source action of the language server, or
//! `oxabl fix`. It reads the raw text and never the expansion of an include or a
//! macro, so every edit is a real byte range of the file.
//!
//! # What a fix touches
//!
//! A word the lexer classed as a keyword, that the formatter's own name rules
//! (`keywords::name_uses`, with the token rules of `name_rules`) do not take for
//! a name. Never an identifier, a literal, a comment, an include reference or a
//! macro reference, and never a token of a preprocessor directive line: the name
//! and the text of a `&SCOPED-DEFINE`, and the condition of an `&IF`, are text
//! that the preprocessor reads. Never a word of a file name or a class name,
//! which the compiler finds by their spelling, never a member after `:`, and never
//! a word spelled like a name that the file declares (`declared`). A word written together with a `{&name}` reference
//! (`DEF{&x}`) is part of a longer word after expansion, so it is left alone.
//!
//! # Why a word that only abbreviates a keyword needs proof
//!
//! A letter case does not change what a name means (a file or class name, which
//! is read by its spelling, is left alone above), but a name is not a keyword,
//! and an expansion changes what a name means: `term` is an abbreviation of
//! `TERMINAL`, and it is also a legal variable name, and `LOG(x)` is a function
//! whose name is also the abbreviation of `LOGICAL`. So a word that is only an
//! abbreviation, which is spelled differently from the full keyword, is expanded
//! only when all of these hold, and each one fails closed. The same proof lets a
//! letter case change it, except that a word before `(` is a function and is
//! recased without it:
//!
//! - the file parses without error;
//! - the parser did not take the same word for a name anywhere in the file,
//!   unless the word is the data type after `AS` or `RETURNS`. The parser takes
//!   a field, attribute or member name for a name, so a word after `.`, `:` or
//!   `::` (`customer.term`, `h:persist`) is left alone by this rule, and no
//!   code looks at the token before it;
//! - the word is not inside a statement, or the tail of a statement, that the
//!   parser skipped without modelling it.
//!
//! # The guard
//!
//! The candidate text is lexed again, and each token must have the kind of the
//! token it replaces, and a token that no edit touched must keep its text. An
//! edit must also give the word it replaces in another letter case or in full.
//! When any of these fails, no fix is offered.

use std::fmt;
use std::ops::Range;

use oxabl_ast::FoldedNames;
use oxabl_common::{InternalPanic, catch_panic, panic_if_injected, panic_sites};
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_parser::Program;
use oxabl_style::{KeywordCase, StyleGuide};

use crate::keyword_spelling::canonical_keyword;
use crate::keywords::{self, case_like};
use crate::range::RangeEdit;
use crate::tree::block_children;

/// Which fixes to compute. Both set gives one edit for each word that either
/// one changes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KeywordFixes {
    /// Write each keyword in the letter case of the style's `keyword_case`.
    pub case: bool,
    /// Write each abbreviated keyword in full, in the letter case of the style's
    /// `keyword_case`, or of the word it replaces under `Preserve`.
    pub abbreviations: bool,
}

impl KeywordFixes {
    /// Whether the style gives these fixes something to do. A case fix has
    /// nothing to apply under `keyword_case = "Preserve"`.
    pub fn configured(self, style: &StyleGuide) -> bool {
        self.abbreviations || (self.case && style.keyword_case != KeywordCase::Preserve)
    }
}

/// What to fix, and where.
#[derive(Debug, Clone, Copy)]
pub struct KeywordFixRequest<'a> {
    pub fixes: KeywordFixes,
    /// Limits the edits to the keywords that overlap one of these byte ranges;
    /// `None` is the whole file.
    pub selection: Option<&'a [Range<usize>]>,
}

/// Why no fix was computed. On any of these the source stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeywordFixBail {
    /// The file has parse errors, so the tree is not trustworthy.
    ParseErrors,
    /// The edits would have changed more than the spelling of keywords.
    SemanticGuardTripped,
}

impl fmt::Display for KeywordFixBail {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            KeywordFixBail::ParseErrors => {
                "file has parse errors; left unchanged (no partial fixes)"
            }
            KeywordFixBail::SemanticGuardTripped => {
                "the fix would have altered the token stream; left unchanged"
            }
        })
    }
}

impl std::error::Error for KeywordFixBail {}

/// The failure channel of [`try_keyword_fix`]: a deliberate [`KeywordFixBail`] or
/// an [`InternalPanic`] that the guard contained.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum KeywordFixFailure {
    Bail(KeywordFixBail),
    Panic(InternalPanic),
}

impl fmt::Display for KeywordFixFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            KeywordFixFailure::Bail(bail) => bail.fmt(f),
            KeywordFixFailure::Panic(panic) => panic.fmt(f),
        }
    }
}

impl std::error::Error for KeywordFixFailure {}

impl KeywordFixFailure {
    /// Whether the refusal points to a defect in oxabl rather than to the state
    /// of the buffer.
    pub fn is_defect(&self) -> bool {
        !matches!(self, KeywordFixFailure::Bail(KeywordFixBail::ParseErrors))
    }
}

/// Parse `source` (raw, preprocessing off) and compute the [`keyword_fix_edits`],
/// containing any internal panic.
pub fn try_keyword_fix(
    source: &str,
    style: &StyleGuide,
    request: KeywordFixRequest<'_>,
) -> Result<Vec<RangeEdit>, KeywordFixFailure> {
    match catch_panic(|| {
        panic_if_injected(panic_sites::FORMAT, source);
        let tokens = tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        keyword_fix_edits(source, &tokens, &program, style, request)
    }) {
        Ok(Ok(edits)) => Ok(edits),
        Ok(Err(bail)) => Err(KeywordFixFailure::Bail(bail)),
        Err(panic) => Err(KeywordFixFailure::Panic(panic)),
    }
}

/// The edits that apply `fixes` to `source`, in source order and without
/// overlap. An empty list means nothing needs to change.
///
/// `tokens` is `tokenize(source)` and `program` its parse.
pub fn keyword_fix_edits(
    source: &str,
    tokens: &[Token],
    program: &Program,
    style: &StyleGuide,
    request: KeywordFixRequest<'_>,
) -> Result<Vec<RangeEdit>, KeywordFixBail> {
    let KeywordFixRequest { fixes, selection } = request;
    if !program.errors.is_empty() {
        return Err(KeywordFixBail::ParseErrors);
    }
    if !fixes.configured(style) {
        return Ok(Vec::new());
    }
    let scan = Scan::new(source, tokens, program);
    let edits: Vec<RangeEdit> = (0..tokens.len())
        .filter(|&i| selected(&tokens[i], selection))
        .filter_map(|i| scan.edit(i, style, fixes))
        .collect();
    if guard_holds(source, tokens, &edits) {
        Ok(edits)
    } else {
        Err(KeywordFixBail::SemanticGuardTripped)
    }
}

/// `source` with `edits` (in source order, not overlapping) applied.
pub fn apply_edits(source: &str, edits: &[RangeEdit]) -> String {
    let mut out = String::with_capacity(source.len());
    let mut at = 0;
    for edit in edits {
        out.push_str(&source[at..edit.start]);
        out.push_str(&edit.new_text);
        at = edit.end;
    }
    out.push_str(&source[at..]);
    out
}

fn selected(token: &Token, selection: Option<&[Range<usize>]>) -> bool {
    let (start, end) = (token.start as usize, token.end as usize);
    selection.is_none_or(|ranges| ranges.iter().any(|r| start < r.end && r.start < end))
}

/// What the scan of one file knows about each token.
struct Scan<'a> {
    source: &'a str,
    toks: &'a [Token],
    /// By token: the formatter's verdict that the word is a name.
    is_name: Vec<bool>,
    /// By token: the `VAR` statement, which no expansion may reach.
    var_heads: Vec<bool>,
    /// By token: inside a preprocessor directive line, or next to a macro
    /// reference.
    shielded: Vec<bool>,
    /// By token: the previous token that is not a comment.
    prev: Vec<Option<usize>>,
    /// Sorted byte ranges of statements and statement tails the parser skipped.
    unmodelled: Vec<(usize, usize)>,
    /// Every name the parser interned, in ASCII lower case.
    names: FoldedNames,
}

impl<'a> Scan<'a> {
    fn new(source: &'a str, toks: &'a [Token], program: &Program) -> Self {
        let mut prev = Vec::with_capacity(toks.len());
        let mut last = None;
        for (i, t) in toks.iter().enumerate() {
            prev.push(last);
            if t.kind != Kind::Comment {
                last = Some(i);
            }
        }
        Scan {
            source,
            toks,
            is_name: keywords::name_uses(source, toks, program),
            var_heads: keywords::var_statements(source, toks),
            shielded: shielded_tokens(toks),
            prev,
            unmodelled: unmodelled_spans(program),
            names: FoldedNames::from_pool(&program.pools.names),
        }
    }

    /// The edit for token `i`, if a fix changes it.
    fn edit(&self, i: usize, style: &StyleGuide, fixes: KeywordFixes) -> Option<RangeEdit> {
        let tok = &self.toks[i];
        if !self.is_keyword(i) {
            return None;
        }
        let raw = tok.slice(self.source);
        // A word that only abbreviates a keyword may be a name, so it needs proof.
        let abbreviation = canonical_keyword(tok.kind)
            .filter(|full| !raw.eq_ignore_ascii_case(full) && !self.var_heads[i]);
        let proven = abbreviation.is_none() || self.may_expand(i, raw);
        let mut text = raw.to_string();
        let mut expanded = false;
        if fixes.abbreviations
            && proven
            && let Some(full) = abbreviation
        {
            text = case_like(full, raw);
            expanded = true;
        }
        if (fixes.case && (proven || self.is_called(i))) || expanded {
            text = match style.keyword_case {
                KeywordCase::Uppercase => text.to_ascii_uppercase(),
                KeywordCase::Lowercase => text.to_ascii_lowercase(),
                KeywordCase::Preserve => text,
            };
        }
        (text != raw).then_some(RangeEdit {
            start: tok.start as usize,
            end: tok.end as usize,
            new_text: text,
        })
    }

    /// Whether the next token that is not a comment is `(`: a word before it is
    /// a function, never a variable.
    fn is_called(&self, i: usize) -> bool {
        self.toks[i + 1..]
            .iter()
            .find(|t| t.kind != Kind::Comment)
            .is_some_and(|t| t.kind == Kind::LeftParen)
    }

    /// Whether token `i` is a keyword that a fix may respell: a word the lexer
    /// classed as a keyword, outside the text that the preprocessor reads.
    fn is_keyword(&self, i: usize) -> bool {
        let tok = &self.toks[i];
        keywords::is_transformable(tok.kind)
            && tok.kind != Kind::Preprop
            && !self.is_name[i]
            && !self.shielded[i]
            && tok
                .slice(self.source)
                .chars()
                .next()
                .is_some_and(char::is_alphabetic)
    }

    /// Whether the abbreviation at token `i` is a keyword and nothing else.
    fn may_expand(&self, i: usize, raw: &str) -> bool {
        let tok = &self.toks[i];
        let start = tok.start as usize;
        let prev = self.prev[i].map(|p| &self.toks[p]);
        let at = self.unmodelled.partition_point(|&(s, _)| s <= start);
        let skipped = at > 0 && start < self.unmodelled[at - 1].1;
        // After `AS` a data type name is a keyword, whatever else the word is
        // elsewhere in the file (`INT(x)` calls a function, `LOG(x)` another).
        let type_name = matches!(
            tok.kind,
            Kind::Integer | Kind::Decimal | Kind::Character | Kind::Logical
        ) && prev.is_some_and(|p| matches!(p.kind, Kind::KwAs | Kind::Returns));
        !skipped && (type_name || self.names.lookup(raw).is_none())
    }
}

/// By token: whether it belongs to the text of a preprocessor directive, or is
/// written together with a macro reference.
///
/// A directive line runs from `&SCOPED-DEFINE`, `&GLOBAL-DEFINE`, `&UNDEFINE` or
/// `&MESSAGE` to its `PreprocEnd`, and an `&IF` or `&ELSEIF` condition to its
/// `&THEN`.
fn shielded_tokens(toks: &[Token]) -> Vec<bool> {
    let mut shielded = vec![false; toks.len()];
    let mut until: Option<Kind> = None;
    for (i, t) in toks.iter().enumerate() {
        until = match (until, t.kind) {
            (None, Kind::PreprocIf | Kind::PreprocElseif) => Some(Kind::PreprocThen),
            (
                None,
                Kind::PreprocScopedDefine
                | Kind::PreprocGlobalDefine
                | Kind::PreprocUndefine
                | Kind::PreprocMessage,
            ) => Some(Kind::PreprocEnd),
            (Some(end), kind) if kind == end => None,
            (open, _) => open,
        };
        shielded[i] |= until.is_some() || t.kind == Kind::PreprocEnd;
        if i > 0 && touches_reference(&toks[i - 1], t) {
            shielded[i - 1] = true;
            shielded[i] = true;
        }
    }
    shielded
}

/// Whether two neighbouring tokens touch and one of them is a macro or include
/// reference.
fn touches_reference(a: &Token, b: &Token) -> bool {
    let reference = |k: Kind| {
        matches!(
            k,
            Kind::Preprop | Kind::IncludeReference | Kind::IncludeArgReference
        )
    };
    (reference(a.kind) || reference(b.kind)) && a.end == b.start
}

/// The sorted byte ranges of the statements, and the statement tails, that the
/// parser read without modelling them. The option words of an `Operands` or an
/// `OPEN QUERY` statement are not modelled either.
fn unmodelled_spans(program: &Program) -> Vec<(usize, usize)> {
    use oxabl_ast::{Span, StatementKind};
    let mut spans = Vec::new();
    let mut work: Vec<_> = program.top_level().collect();
    while let Some(stmt) = work.pop() {
        if matches!(
            stmt.kind,
            StatementKind::Skipped { .. }
                | StatementKind::Operands { .. }
                | StatementKind::OpenQuery { .. }
        ) && stmt.span != Span::DUMMY
        {
            spans.push((stmt.span.start as usize, stmt.span.end as usize));
        }
        if let Some(tail) = &stmt.skipped_tail {
            spans.push((tail.span.start as usize, tail.span.end as usize));
        }
        if let Some(children) = block_children(&program.pools, &stmt.kind) {
            work.extend(children);
        }
    }
    spans.sort_unstable();
    spans
}

/// Whether the text after `edits` has the tokens of `source`, with the spelling
/// of the edited keywords changed and nothing else.
fn guard_holds(source: &str, toks: &[Token], edits: &[RangeEdit]) -> bool {
    if edits.is_empty() {
        return true;
    }
    let candidate = apply_edits(source, edits);
    let after = tokenize(&candidate);
    if after.len() != toks.len() {
        return false;
    }
    let mut edit = edits.iter().peekable();
    toks.iter().zip(&after).all(|(before, now)| {
        let old = before.slice(source);
        let new = now.slice(&candidate);
        let edited = edit.next_if(|e| e.start == before.start as usize).is_some();
        before.kind == now.kind
            && if edited {
                respelling(old, new)
            } else {
                old == new
            }
    })
}

/// Whether `new` is `old` in another letter case, or `old` as the start of the
/// word `new` writes in full.
fn respelling(old: &str, new: &str) -> bool {
    new.len() >= old.len()
        && new.is_char_boundary(old.len())
        && new[..old.len()].eq_ignore_ascii_case(old)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn edit(source: &str, word: &str, new_text: &str) -> RangeEdit {
        let start = source.find(word).expect("the word is in the source");
        RangeEdit {
            start,
            end: start + word.len(),
            new_text: new_text.to_string(),
        }
    }

    fn holds(source: &str, edits: &[RangeEdit]) -> bool {
        guard_holds(source, &tokenize(source), edits)
    }

    #[test]
    fn the_guard_accepts_a_recase_and_an_expansion() {
        let source = "def var abc as int.\n";
        let edits = [
            edit(source, "def", "DEFINE"),
            edit(source, "var", "VARIABLE"),
            edit(source, "int", "INTEGER"),
        ];
        assert!(holds(source, &edits));
    }

    #[test]
    fn the_guard_refuses_a_changed_identifier() {
        let source = "def var abc as int.\n";
        assert!(!holds(source, &[edit(source, "abc", "ABD")]));
    }

    #[test]
    fn the_guard_refuses_a_word_that_lexes_as_another_kind() {
        let source = "def var abc as int.\n";
        assert!(!holds(source, &[edit(source, "def", "defx")]));
        assert!(!holds(source, &[edit(source, "int", "in t")]));
    }

    #[test]
    fn the_guard_refuses_an_edit_that_is_not_a_respelling() {
        let source = "def var abc as int.\n";
        // Same kind of word (a keyword with no value) but another word.
        assert!(!holds(source, &[edit(source, "int", "DECIMAL")]));
    }

    /// Whether the abbreviation spelled `word` in `source` may be expanded.
    fn may_expand(source: &str, word: &str) -> bool {
        let tokens = tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let scan = Scan::new(source, &tokens, &program);
        let at = source.find(word).expect("the word is in the source");
        let i = tokens
            .iter()
            .position(|t| t.start as usize == at)
            .expect("a token at the word");
        scan.may_expand(i, word)
    }

    #[test]
    fn a_member_name_is_not_expanded() {
        // After a period that ends a statement the word is a keyword.
        assert!(may_expand("def var n as int.\ndisp n.\n", "disp"));
        assert!(!may_expand(
            "find first customer.\nn = customer.term.\n",
            "term"
        ));
        assert!(!may_expand(
            "def var h as handle.\nh:persist = true.\n",
            "persist"
        ));
        assert!(!may_expand(
            "def var h as handle.\nmessage h:param.\n",
            "param"
        ));
    }

    #[test]
    fn a_respelling_is_a_letter_case_or_a_longer_form() {
        assert!(respelling("def", "DEFINE"));
        assert!(respelling("Def", "Def"));
        assert!(!respelling("term", "TER"));
        assert!(!respelling("def", "var"));
    }
}
