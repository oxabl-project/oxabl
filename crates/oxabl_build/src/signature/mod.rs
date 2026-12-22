//! The signature of a class: the text that a compile of a user of the class
//! reads (`docs/design/build-tool/compile-key.md`, "The signature extractor").
//!
//! The signature is the expanded text of the class, token by token, without the
//! statements of its method, constructor, destructor and accessor bodies and
//! without its private variables, methods and properties. Comments and the
//! amount of white space are not in it.
//!
//! No compile key reads it yet. It errs towards keeping text: where the
//! extractor cannot be sure of the text, there is no signature, and the user of
//! the class is keyed by the full bytes.

use std::ops::Range;

use oxabl_lexer::{Kind, Token};
use oxabl_pipeline::ExpandedUnit;

mod members;
#[cfg(test)]
mod tests;

use members::{Members, Private};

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
}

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

/// The signature of the class that `unit` holds. The expansion of `unit` must
/// track its branches (`PreprocessMode::TrackBranches`).
pub fn signature(unit: &ExpandedUnit) -> Result<Signature, NoSignature> {
    check_text(unit)?;
    let members = Members::of(unit)?;
    let tokens: Vec<Token> = unit
        .tokens()
        .iter()
        .filter(|token| token.kind != Kind::Comment && token.start < token.end)
        .copied()
        .collect();
    check_bodies(&tokens, &members.bodies)?;
    let private = members::referenced(unit.expanded().text.as_str(), &tokens, &members);
    let text = write(unit, &tokens, &members.bodies, &private)?;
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
    let not_text = |byte: char| {
        byte == char::REPLACEMENT_CHARACTER
            || (byte.is_ascii_control() && !matches!(byte, '\t' | '\n' | '\r' | '\x0c'))
    };
    if expanded.text.contains(not_text) {
        return Err(NoSignature::NotText);
    }
    let program = unit.program();
    if !program.errors.is_empty() || !program.unclosed_blocks.is_empty() {
        return Err(NoSignature::Unparsed);
    }
    Ok(())
}

/// A body ends where the parser found its `END`. A word that starts a member
/// inside it means that the parser may have read past that `END`.
fn check_bodies(tokens: &[Token], bodies: &[Range<u32>]) -> Result<(), NoSignature> {
    let declares = |kind: Kind| {
        matches!(
            kind,
            Kind::Method
                | Kind::Constructor
                | Kind::Destructor
                | Kind::Public
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
        )
    };
    if tokens
        .iter()
        .any(|token| declares(token.kind) && covers(bodies, token))
    {
        return Err(NoSignature::Body);
    }
    Ok(())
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
    private: &[Private],
) -> Result<String, NoSignature> {
    let expanded = unit.expanded();
    let removed: Vec<Range<u32>> = private
        .iter()
        .filter(|member| !member.kept)
        .map(|member| member.span.clone())
        .collect();
    let dropped = |token: &Token| covers(bodies, token) || covers(&removed, token);

    let mut out = String::new();
    let mut end = 0;
    for token in tokens.iter().filter(|token| !dropped(token)) {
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
    let inside = |ranges: &[Range<u32>], at: u32| {
        ranges
            .iter()
            .any(|range| range.start < at && at < range.end)
    };
    if expanded
        .elided_offsets()
        .iter()
        .any(|&at| !inside(bodies, at) && !inside(&removed, at))
    {
        return Err(NoSignature::Substitution);
    }
    Ok(out)
}
