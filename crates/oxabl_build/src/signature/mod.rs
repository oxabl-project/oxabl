//! The signature of a class: the text that a compile of a user of the class
//! reads (`docs/design/build-tool/compile-key.md`, "The signature extractor").
//!
//! The signature is the expanded text of the class, token by token, without the
//! statements of its method, constructor, destructor and accessor bodies.
//! Comments and the amount of white space are not in it. Every declaration
//! stays, also a private one: a dependent compiles to other r-code when a
//! private member comes or goes.
//!
//! The compile key of a user of the class holds it in place of the bytes of the
//! class. It errs towards keeping text: where the extractor cannot be sure of
//! the text, there is no signature, and the user of the class is keyed by the
//! full bytes.

use std::ops::Range;

use oxabl_lexer::{Kind, Token};
use oxabl_pipeline::ExpandedUnit;
use oxabl_pipeline::tokens::is_not_text;

mod members;
#[cfg(test)]
mod tests;

/// The context of the digest of a signature.
const CONTEXT: &str = "oxabl 2026-12 class signature v1";

/// The signature of one class, interface or enum.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Signature {
    text: String,
}

impl Signature {
    /// The kept tokens. One space separates two tokens that the class does not
    /// write together.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The hash that a compile key holds for the class.
    pub fn digest(&self) -> [u8; 32] {
        blake3::derive_key(CONTEXT, self.text.as_bytes())
    }
}

/// What the store holds of a class source: the digest of its signature, or why
/// it has none.
pub type ClassSignature = Result<[u8; 32], NoSignature>;

/// Why a class has no signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NoSignature {
    /// Text of the class did not arrive: an include that did not expand, or a
    /// loss or a diagnostic of the preprocessor.
    LostText,
    /// The class or an include of it has an `&IF`: the AVM can take another
    /// branch than the preprocessor of oxabl.
    Conditional,
    /// A preprocessor name or an include argument writes text that the
    /// signature keeps.
    Substitution,
    /// The text is encrypted, or bytes of it did not decode.
    NotText,
    /// The parser did not structure the whole class.
    Unparsed,
    /// The text is not one class, interface or enum.
    NotAClass,
    /// A body holds a word that declares a member, so its end is in doubt.
    Body,
}

impl NoSignature {
    const ALL: [NoSignature; 7] = [
        NoSignature::LostText,
        NoSignature::Conditional,
        NoSignature::Substitution,
        NoSignature::NotText,
        NoSignature::Unparsed,
        NoSignature::NotAClass,
        NoSignature::Body,
    ];

    /// The code that the store holds; 0 stands for a signature.
    pub fn code(self) -> u8 {
        self as u8 + 1
    }

    pub fn from_code(code: u8) -> Option<Self> {
        NoSignature::ALL
            .get(usize::from(code.checked_sub(1)?))
            .copied()
    }
}

/// The signature of the class that `unit` holds. The expansion of `unit` must
/// track its branches (`PreprocessMode::TrackBranches`).
pub fn signature(unit: &ExpandedUnit) -> Result<Signature, NoSignature> {
    check_text(unit)?;
    let bodies = members::bodies(unit)?;
    let tokens: Vec<Token> = unit
        .tokens()
        .iter()
        .filter(|token| token.kind != Kind::Comment && token.start < token.end)
        .copied()
        .collect();
    check_bodies(&unit.expanded().text, &tokens, &bodies)?;
    let text = write(unit, &tokens, &bodies)?;
    Ok(Signature { text })
}

fn check_text(unit: &ExpandedUnit) -> Result<(), NoSignature> {
    let expanded = unit.expanded();
    if expanded.lost_include_text()
        || expanded.missed_expansion()
        || !expanded.preprocessor_diagnostics().is_empty()
        || !expanded.nested_preprocessor_diagnostics().is_empty()
    {
        return Err(NoSignature::LostText);
    }
    if expanded.may_have_conditionals() {
        return Err(NoSignature::Conditional);
    }
    if expanded.text.contains(is_not_text) {
        return Err(NoSignature::NotText);
    }
    let program = unit.program();
    if !program.errors.is_empty() || !program.unclosed_blocks.is_empty() {
        return Err(NoSignature::Unparsed);
    }
    Ok(())
}

/// A body ends where the parser found its `END`. The parser may have read past
/// that `END` when the body holds a word that declares a member, or when the
/// tokens after it do not close a member.
fn check_bodies(text: &str, tokens: &[Token], bodies: &[Range<u32>]) -> Result<(), NoSignature> {
    let mut previous = None;
    for (at, token) in tokens.iter().enumerate() {
        // `property` and `event` are also names of fields and variables, so a
        // body can hold them outside a definition.
        let defines = matches!(token.kind, Kind::Property | Kind::Event)
            && matches!(previous, Some(Kind::Define | Kind::Serializable));
        let declares = is_member_word(token.kind) && !is_name_behind(text, &tokens[..at], token);
        if (declares || defines) && covers(bodies, token) {
            return Err(NoSignature::Body);
        }
        previous = Some(token.kind);
    }
    for body in bodies {
        let after = tokens.partition_point(|token| token.start < body.end);
        let closes = matches!(
            tokens.get(after..),
            Some([end, next, ..]) if end.kind == Kind::End && matches!(
                next.kind,
                Kind::Method
                    | Kind::Constructor
                    | Kind::Destructor
                    | Kind::Get
                    | Kind::Set
                    | Kind::Period
            )
        );
        if !closes {
            return Err(NoSignature::Body);
        }
    }
    Ok(())
}

/// Whether a member of this kind of word can be declared by it.
fn is_member_word(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Method
            | Kind::Constructor
            | Kind::Destructor
            | Kind::Public
            | Kind::Private
            | Kind::Protected
            | Kind::PackagePrivate
            | Kind::PackageProtected
            | Kind::KwStatic
            | Kind::Abstract
            | Kind::Override
    )
}

/// Whether `word` is the second part of a name such as `ttRow.method` or
/// `buffer:private`. A period or a colon with no white space behind it ends no
/// statement and no block header, so the word cannot start a declaration. What
/// stands before it must be a name too: `END.METHOD` stays in doubt.
fn is_name_behind(text: &str, before: &[Token], word: &Token) -> bool {
    let [.., name, separator] = before else {
        return false;
    };
    let is_name = match name.kind {
        Kind::RightParen | Kind::RightBracket => true,
        Kind::End | Kind::Get | Kind::Set => false,
        kind => {
            !is_member_word(kind)
                && text[name.start as usize..].starts_with(|c: char| c.is_alphabetic() || c == '_')
        }
    };
    matches!(separator.kind, Kind::Period | Kind::Colon)
        && name.end == separator.start
        && separator.end == word.start
        && is_name
}

/// Whether `token` starts in one of `ranges`, which are sorted and apart.
fn covers(ranges: &[Range<u32>], token: &Token) -> bool {
    let after = ranges.partition_point(|range| range.end <= token.start);
    ranges
        .get(after)
        .is_some_and(|range| range.start <= token.start)
}

/// The kept tokens as text.
fn write(
    unit: &ExpandedUnit,
    tokens: &[Token],
    bodies: &[Range<u32>],
) -> Result<String, NoSignature> {
    let expanded = unit.expanded();

    let mut out = String::new();
    let mut end = 0;
    for token in tokens.iter().filter(|token| !covers(bodies, token)) {
        let span = oxabl_pipeline::Span {
            start: token.start,
            end: token.end,
        };
        if expanded.is_substituted(span) {
            return Err(NoSignature::Substitution);
        }
        if !out.is_empty() && token.start != end {
            out.push(' ');
        }
        out.push_str(&expanded.text[token.start as usize..token.end as usize]);
        end = token.end;
    }
    // A reference that wrote no text leaves no token to ask.
    let in_a_body = |at: u32| bodies.iter().any(|body| body.start < at && at < body.end);
    if expanded.elided_offsets().iter().any(|&at| !in_a_body(at)) {
        return Err(NoSignature::Substitution);
    }
    Ok(out)
}
