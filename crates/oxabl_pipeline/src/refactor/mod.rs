//! Extract variable and inline variable. See `docs/design/refactorings.md`.
//!
//! Each rule is an allow-list: a form that is not named is refused.

mod extract;
mod inline;
mod place;
mod types;
mod unit;

use std::ops::Range;

use oxabl_common::{InternalPanic, catch_panic};
use oxabl_workspace::is_include_fragment;

use crate::{LintPipeline, RangeEdit};
use unit::{Analysed, Unit};

/// One refactoring of oxabl.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Refactoring {
    ExtractVariable,
    InlineVariable,
}

impl Refactoring {
    pub const ALL: [Refactoring; 2] = [Refactoring::ExtractVariable, Refactoring::InlineVariable];

    /// The LSP code action kind.
    pub fn kind(self) -> &'static str {
        match self {
            Refactoring::ExtractVariable => "refactor.extract.variable.oxabl",
            Refactoring::InlineVariable => "refactor.inline.variable.oxabl",
        }
    }

    pub fn title(self) -> &'static str {
        match self {
            Refactoring::ExtractVariable => "Extract to variable",
            Refactoring::InlineVariable => "Inline variable",
        }
    }
}

/// What one refactoring says about one selection.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Outcome {
    /// The selection is not a place for this refactoring.
    NotHere,
    /// It is a place, but oxabl cannot show that the edit keeps what the
    /// program does. The text says why.
    Refused(String),
    /// Edits in byte offsets of the source, in order and apart.
    Edits(Vec<RangeEdit>),
}

/// Why a refactoring gives no edit.
pub(crate) enum Stop {
    NotHere,
    Refused(String),
}

pub(crate) fn refused(reason: impl Into<String>) -> Stop {
    Stop::Refused(reason.into())
}

/// What each refactoring of `what` does for the `selection` of `source`, the
/// text of the file of `run`. The file is analysed once.
pub fn refactor(
    run: &LintPipeline<'_>,
    source: &str,
    selection: Range<usize>,
    what: &[Refactoring],
) -> Result<Vec<(Refactoring, Outcome)>, InternalPanic> {
    catch_panic(|| outcomes(run, source, selection, what))
}

fn outcomes(
    run: &LintPipeline<'_>,
    source: &str,
    selection: Range<usize>,
    what: &[Refactoring],
) -> Vec<(Refactoring, Outcome)> {
    let outcome = |refactoring, result: Result<Vec<RangeEdit>, Stop>| {
        let outcome = match result {
            Ok(edits) => Outcome::Edits(edits),
            Err(Stop::NotHere) => Outcome::NotHere,
            Err(Stop::Refused(reason)) => Outcome::Refused(reason),
        };
        (refactoring, outcome)
    };
    let fragment = run.file().is_some_and(is_include_fragment);
    let in_range = selection.start <= selection.end
        && source.is_char_boundary(selection.start)
        && source.is_char_boundary(selection.end);
    if fragment || !in_range || !run.preprocess() {
        return what.iter().map(|&r| (r, Outcome::NotHere)).collect();
    }
    let expansion = run.expand(source);
    let Some(expanded) = expansion.expanded() else {
        return what.iter().map(|&r| (r, Outcome::NotHere)).collect();
    };
    let result = run.collect(&expansion);
    let tokens = expanded.tokenize();
    let program = expanded.parser(&tokens).parse_program();
    let Some(semantic) = result.semantic() else {
        return what.iter().map(|&r| (r, Outcome::NotHere)).collect();
    };
    let analysed = Analysed {
        expanded,
        tokens: &tokens,
        program: &program,
        semantic,
        result: &result,
    };
    let unit = Unit::new(run, source, analysed);
    what.iter()
        .map(|&refactoring| {
            let edits = match refactoring {
                Refactoring::ExtractVariable => extract::extract(&unit, selection.clone()),
                Refactoring::InlineVariable => inline::inline(&unit, selection.start),
            };
            outcome(refactoring, edits.and_then(|edits| unit.checked(edits)))
        })
        .collect()
}
