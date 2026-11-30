//! Source actions: edits that rewrite a whole file, or a selection of it, to the
//! project's style. Each is a [`SourceAction`] with a code action kind of the form
//! `source.<name>.oxabl`.
//!
//! The edits are computed here, below every client, from the raw text of one file
//! and the resolved style. The language server turns them into code actions, and
//! `oxabl fix` applies them to files. See `docs/design/code-actions.md`.
//!
//! A source action has nothing to do with a diagnostic. A quick fix, which
//! answers one finding, is a different kind of action with its own provider.

use std::ops::Range;

use oxabl_common::{catch_panic, panic_if_injected, panic_sites};
pub use oxabl_formatter::{KeywordFixBail, KeywordFixFailure, KeywordFixRequest, KeywordFixes};
use oxabl_formatter::{apply_edits, keyword_fix_edits, try_keyword_fix};

use crate::{FormatPipeline, RangeEdit, RawUnit};

/// A source action.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceAction {
    /// Write every keyword in the letter case of the style's `keyword_case`.
    FixKeywordCase,
    /// Write every abbreviated keyword in full.
    ExpandAbbreviations,
}

impl SourceAction {
    /// Every source action, in the order a client lists them.
    pub const ALL: [SourceAction; 2] = [
        SourceAction::FixKeywordCase,
        SourceAction::ExpandAbbreviations,
    ];

    /// The code action kind, a child of `source`.
    pub fn kind(self) -> &'static str {
        match self {
            SourceAction::FixKeywordCase => "source.fixKeywordCase.oxabl",
            SourceAction::ExpandAbbreviations => "source.expandAbbreviations.oxabl",
        }
    }

    /// The title of the action for the whole file, or for a selection.
    pub fn title(self, selection: bool) -> &'static str {
        match (self, selection) {
            (SourceAction::FixKeywordCase, false) => "Fix keyword case",
            (SourceAction::FixKeywordCase, true) => "Fix keyword case in selection",
            (SourceAction::ExpandAbbreviations, false) => "Expand keyword abbreviations",
            (SourceAction::ExpandAbbreviations, true) => {
                "Expand keyword abbreviations in selection"
            }
        }
    }

    /// The keyword fixes that make this action.
    pub fn fixes(self) -> KeywordFixes {
        KeywordFixes {
            case: self == SourceAction::FixKeywordCase,
            abbreviations: self == SourceAction::ExpandAbbreviations,
        }
    }
}

impl FormatPipeline {
    /// Whether the style gives `action` something to do. The case action has
    /// nothing to apply under `keyword_case = "Preserve"`.
    pub fn source_action_configured(&self, action: SourceAction) -> bool {
        action.fixes().configured(self.style())
    }

    /// The edits of `action` for the text of `unit` (**raw** text), limited to
    /// the byte `selection` when given. An empty list means the text has nothing
    /// to change. A refusal leaves the text as it is. The text is not lexed or
    /// parsed again.
    pub fn source_action_edits(
        &self,
        action: SourceAction,
        unit: &RawUnit,
        selection: Option<&[Range<usize>]>,
    ) -> Result<Vec<RangeEdit>, KeywordFixFailure> {
        let source = unit.text();
        match catch_panic(|| {
            panic_if_injected(panic_sites::FORMAT, source);
            keyword_fix_edits(
                source,
                unit.tokens(),
                unit.program(),
                self.style(),
                KeywordFixRequest {
                    fixes: action.fixes(),
                    selection,
                },
            )
        }) {
            Ok(Ok(edits)) => Ok(edits),
            Ok(Err(bail)) => Err(KeywordFixFailure::Bail(bail)),
            Err(panic) => Err(KeywordFixFailure::Panic(panic)),
        }
    }

    /// `source` with the keyword `fixes` applied, or `None` when it has nothing
    /// to change. A refusal leaves the text as it is.
    pub fn keyword_fix(
        &self,
        source: &str,
        fixes: KeywordFixes,
    ) -> Result<Option<String>, KeywordFixFailure> {
        let edits = try_keyword_fix(
            source,
            self.style(),
            KeywordFixRequest {
                fixes,
                selection: None,
            },
        )?;
        Ok((!edits.is_empty()).then(|| apply_edits(source, &edits)))
    }
}

/// Why a source action that is not a keyword fix gave no edit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refused {
    pub message: String,
    /// Whether the cause is a defect in oxabl (a tripped guard, a panic) and not
    /// the state of the file.
    pub defect: bool,
}

impl Refused {
    /// The file is in a state that the action does not handle.
    pub fn state(message: impl Into<String>) -> Self {
        Refused {
            message: message.into(),
            defect: false,
        }
    }

    /// A defect of oxabl.
    pub fn defect(message: impl Into<String>) -> Self {
        Refused {
            message: message.into(),
            defect: true,
        }
    }
}

impl std::fmt::Display for Refused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}
