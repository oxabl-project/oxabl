//! A lossless syntax tree of a `.df` text (`docs/design/schema-tree.md`).
//!
//! The tree indexes every token of the text, trivia included, so that
//! [`DfTree::print`] gives the text back byte for byte. It adds the structure
//! that the model drops: the directives with their verb, object and names, the
//! attributes with their values, the triggers, the annotations and the footer.
//! It is built only for a caller that asks, through [`parse_df_tree`]: the fast
//! path [`crate::parse_df`] does not build it.

mod build;
mod inventory;

use std::borrow::Cow;
use std::ops::Range;

use oxabl_ast::Span;
use oxabl_common::FileId;

pub use self::inventory::{Inventory, inventory};
pub use crate::grammar::ObjectKind;
use crate::parser::{ParseOutcome, parse_df};
pub use crate::token::TreeTokenKind;
use crate::token::{Token, Tokenizer, quoted_contents, quoted_inner, to_u32};

/// The tree of one `.df` text.
#[derive(Debug)]
pub struct DfTree {
    text: String,
    tokens: Vec<TreeToken>,
    directives: Vec<Directive>,
    trailer: Option<Trailer>,
    outcome: ParseOutcome,
}

/// A token of the text: its kind and its place. Tokens cover the text with no
/// gap and no overlap.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TreeToken {
    pub kind: TreeTokenKind,
    pub span: Span,
}

/// The first word of a directive.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Verb {
    Add,
    Update,
    Drop,
    Rename,
    Change,
    /// `@name(…)`.
    Annotation,
    /// A directive that starts with no directive keyword, such as text before
    /// the first directive.
    Unknown,
}

impl Verb {
    /// The keyword in upper case, or `@` for an annotation.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            Verb::Add => "ADD",
            Verb::Update => "UPDATE",
            Verb::Drop => "DROP",
            Verb::Rename => "RENAME",
            Verb::Change => "CHANGE",
            Verb::Annotation => "@",
            Verb::Unknown => "UNKNOWN",
        }
    }
}

/// One directive: its tokens from the first to the last that is not trivia.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Directive {
    pub verb: Verb,
    pub object: ObjectKind,
    /// From the start of its first token to the end of its last token.
    pub span: Span,
    /// The indexes of its tokens in [`DfTree::tokens`], trivia inside included.
    pub tokens: Range<u32>,
    /// The indexes of the quoted names of its header, in file order:
    /// `ADD FIELD "f" OF "t"` has `f` and `t`, `RENAME FIELD "a" OF "t" TO "b"`
    /// has `a`, `t` and `b`.
    pub names: Vec<u32>,
    /// In file order, with no overlap. Tokens of the directive before its first
    /// attribute belong to the header.
    pub attributes: Vec<Attribute>,
}

/// The footer, from the first `.` at the start of a line to the end of the
/// text, as the model reads it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Trailer {
    pub tokens: Range<u32>,
    pub span: Span,
}

/// An attribute of a directive: its keyword and the tokens of its value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Attribute {
    /// The index of the keyword token.
    pub name: u32,
    /// The indexes of its tokens: the keyword and its value.
    pub tokens: Range<u32>,
    pub span: Span,
    pub value: AttributeValue,
}

/// What follows the keyword of an attribute.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AttributeValue {
    /// Nothing: `MANDATORY`.
    Flag,
    /// One quoted string and nothing else: the index of its token.
    Quoted(u32),
    /// One word and nothing else: the index of its token.
    Word(u32),
    /// `TABLE-TRIGGER` and `FIELD-TRIGGER`.
    Trigger(TriggerTokens),
    /// `INDEX-FIELD`.
    IndexField(IndexFieldTokens),
    /// Any other value: read its tokens.
    Other,
}

/// The token indexes of `"event" NO-OVERRIDE PROCEDURE "name" CRC "x"` or of
/// `"event" DELETE`. A part that the text lacks is `None`.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TriggerTokens {
    pub event: Option<u32>,
    pub override_word: Option<u32>,
    pub procedure: Option<u32>,
    pub crc: Option<u32>,
    pub delete: bool,
}

/// The token indexes of `"field" ASCENDING ABBREVIATED UNSORTED`.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct IndexFieldTokens {
    pub field: Option<u32>,
    pub direction: Option<u32>,
    pub abbreviated: Option<u32>,
    pub unsorted: Option<u32>,
}

/// Reads `source` into a tree, and into the model, which is the outcome of
/// [`crate::parse_df`] on the same text. The text is tokenized twice, once for
/// each: only a caller that needs the tree pays for it.
///
/// # Panics
///
/// When the text is longer than `u32::MAX` bytes, which spans cannot hold, and
/// when the tree breaks one of its invariants (a defect of this crate).
#[must_use]
pub fn parse_df_tree(source: &str, file_id: FileId) -> DfTree {
    assert!(
        u32::try_from(source.len()).is_ok(),
        "a .df text of 4 GiB or more has no spans"
    );
    let outcome = parse_df(source, file_id);
    let (tokens, _) = Tokenizer::<true>::run(source, file_id);
    let built = build::build(source, &tokens);
    let tree = DfTree {
        text: source.to_string(),
        tokens: tokens.iter().map(tree_token).collect(),
        directives: built.directives,
        trailer: built.trailer,
        outcome,
    };
    tree.assert_invariants();
    tree
}

fn tree_token(token: &Token) -> TreeToken {
    TreeToken {
        kind: token.kind,
        span: Span {
            start: token.start,
            end: token.end,
        },
    }
}

impl DfTree {
    /// The text that the tree was read from.
    #[must_use]
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The text, built from the tokens alone: the concatenation of the text of
    /// every token. It equals [`DfTree::text`] unless the tree is wrong.
    #[must_use]
    pub fn print(&self) -> String {
        let mut out = String::with_capacity(self.text.len());
        for index in 0..self.tokens.len() {
            out.push_str(self.token_text(to_u32(index)));
        }
        out
    }

    #[must_use]
    pub fn tokens(&self) -> &[TreeToken] {
        &self.tokens
    }

    /// The directives in file order. The footer is not one of them.
    #[must_use]
    pub fn directives(&self) -> &[Directive] {
        &self.directives
    }

    /// The footer: the `.` and everything after it.
    #[must_use]
    pub fn trailer(&self) -> Option<&Trailer> {
        self.trailer.as_ref()
    }

    /// The directive that holds the byte at `offset`. A model node links to its
    /// directive through its `source` span: pass `source.span.start`.
    #[must_use]
    pub fn directive_at(&self, offset: u32) -> Option<&Directive> {
        let at = self.directives.partition_point(|d| d.span.end <= offset);
        self.directives
            .get(at)
            .filter(|directive| directive.span.start <= offset)
    }

    /// The model: the same value that [`crate::parse_df`] gives for the text.
    #[must_use]
    pub fn outcome(&self) -> &ParseOutcome {
        &self.outcome
    }

    /// The text of the token at `index` of [`DfTree::tokens`].
    ///
    /// # Panics
    ///
    /// When `index` is not the index of a token of this tree.
    #[must_use]
    pub fn token_text(&self, index: u32) -> &str {
        let span = self.tokens[index as usize].span;
        &self.text[span.start as usize..span.end as usize]
    }

    /// The text of an attribute: from its keyword to its last token.
    #[must_use]
    pub fn attribute_text(&self, attribute: &Attribute) -> &str {
        &self.text[attribute.span.start as usize..attribute.span.end as usize]
    }

    /// The postconditions of the build. The tokens cover the text with no gap;
    /// every token that is not trivia is in one directive or in the footer; the
    /// directives are ordered and disjoint, and each attribute is inside its
    /// directive.
    fn assert_invariants(&self) {
        let mut at = 0u32;
        for token in &self.tokens {
            assert_eq!(token.span.start, at, "the tokens leave a gap or overlap");
            assert!(token.span.start < token.span.end, "an empty token");
            at = token.span.end;
        }
        assert_eq!(
            at,
            to_u32(self.text.len()),
            "the tokens do not cover the text"
        );
        let mut next = 0u32;
        let mut covered = 0usize;
        let trailer = self.trailer.iter().map(|t| &t.tokens);
        for tokens in self.directives.iter().map(|d| &d.tokens).chain(trailer) {
            assert!(next <= tokens.start, "regions out of order or overlapping");
            assert!(tokens.start < tokens.end, "an empty region");
            covered += self.count_solid(tokens);
            next = tokens.end;
        }
        let solid = self.count_solid(&(0..to_u32(self.tokens.len())));
        assert_eq!(covered, solid, "a token is in no directive");
        for directive in &self.directives {
            let mut inside = directive.tokens.start;
            for attribute in &directive.attributes {
                assert!(inside <= attribute.tokens.start, "attributes overlap");
                assert!(attribute.tokens.end <= directive.tokens.end);
                inside = attribute.tokens.end;
            }
        }
    }

    fn count_solid(&self, tokens: &Range<u32>) -> usize {
        self.tokens[tokens.start as usize..tokens.end as usize]
            .iter()
            .filter(|token| !token.kind.is_trivia())
            .count()
    }
}

impl Attribute {
    /// The keyword as written.
    #[must_use]
    pub fn name<'t>(&self, tree: &'t DfTree) -> &'t str {
        tree.token_text(self.name)
    }

    /// The value, for a quoted string with its quotes removed and each `""`
    /// read as `"`, and for a word as written. `None` for every other value.
    #[must_use]
    pub fn decoded<'t>(&self, tree: &'t DfTree) -> Option<Cow<'t, str>> {
        match self.value {
            AttributeValue::Quoted(index) => Some(quoted_contents(tree.token_text(index))),
            AttributeValue::Word(index) => Some(Cow::Borrowed(tree.token_text(index))),
            _ => None,
        }
    }

    /// The byte of the file that holds the byte at `decoded_offset` of
    /// [`Attribute::decoded`]. An offset at the end of the value gives the byte
    /// after it. `None` when the value has no decoded text or the offset is past
    /// its end. An offset in the middle of a `""` gives the first quote.
    #[must_use]
    pub fn source_offset(&self, tree: &DfTree, decoded_offset: u32) -> Option<u32> {
        let (index, quoted) = match self.value {
            AttributeValue::Quoted(index) => (index, true),
            AttributeValue::Word(index) => (index, false),
            _ => return None,
        };
        let token = tree.tokens[index as usize];
        let raw = tree.token_text(index);
        let (open, inner) = if quoted { quoted_inner(raw) } else { (0, raw) };
        let bytes = inner.as_bytes();
        let (mut raw_at, mut decoded_at) = (0usize, 0u32);
        // A round takes at least one byte, so a round for each byte and one
        // more reaches the offset or the end.
        for _ in 0..=bytes.len() {
            if decoded_at == decoded_offset {
                return Some(token.span.start + to_u32(open + raw_at));
            }
            if raw_at >= bytes.len() {
                return None;
            }
            let doubled = quoted && bytes[raw_at..].starts_with(b"\"\"");
            raw_at += if doubled { 2 } else { 1 };
            decoded_at += 1;
        }
        unreachable!("every round of the walk takes a byte")
    }
}

impl Directive {
    /// The text of the first token of the directive.
    #[must_use]
    pub fn keyword<'t>(&self, tree: &'t DfTree) -> &'t str {
        tree.token_text(self.tokens.start)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tree() -> DfTree {
        crate::parse_df_tree("ADD TABLE \"t\"\n", oxabl_common::FileId::new(1))
    }

    #[test]
    #[should_panic(expected = "a token is in no directive")]
    fn a_tree_that_leaves_a_token_out_is_refused() {
        let mut tree = tree();
        tree.directives.clear();
        tree.assert_invariants();
    }

    #[test]
    #[should_panic(expected = "the tokens leave a gap or overlap")]
    fn a_tree_whose_tokens_leave_a_gap_is_refused() {
        let mut tree = tree();
        tree.tokens.remove(0);
        tree.assert_invariants();
    }
}
