//! `deprecated-use` lint (DP001), group `deprecation`.
//!
//! Fires on a use of a declaration whose doc comment has `@deprecated`, or that
//! has the annotation `@Deprecated`.
//!
//! # Why
//!
//! The author says that the declaration goes away, and often what to use.
//!
//! ```abl
//! /** @deprecated Use saveOrder. */
//! PROCEDURE storeOrder:
//! END PROCEDURE.
//! RUN storeOrder.
//! ```
//!
//! # What is and is not reported
//!
//! The comments are read by the client of the run
//! ([`DeprecatedUses`](crate::DeprecatedUses)); a run with none reports
//! nothing. Not reported: a use of a member inside the class that declares it,
//! and a use inside a declaration or a program that is itself deprecated.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::AnalysisContext;

use super::DP001;
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "deprecated-use";
/// Rule group.
pub const GROUP: &str = "deprecation";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A use of a declaration that its doc comment marks as deprecated";

/// The characters of `since` and of the message that a finding shows.
const SHOWN_CHARS_MAX: usize = 200;

/// Entry point.
pub fn check(_: StmtList, ctx: &AnalysisContext, shared: &RunShared) -> Vec<Diagnostic> {
    shared
        .deprecated_uses()
        .into_iter()
        .map(|found| {
            let mut message = format!("`{}` is deprecated", found.name);
            if let Some(since) = &found.since {
                message.push_str(" since ");
                push_line(&mut message, since);
            }
            if let Some(text) = &found.message {
                message.push_str(": ");
                push_line(&mut message, text);
            }
            Diagnostic::warning(DP001, message, file_span(ctx, found.span))
        })
        .collect()
}

/// Add `text` to `message` as one line, cut with `…` when it is long.
fn push_line(message: &mut String, text: &str) {
    let mut chars = 0;
    for (index, word) in text.split_whitespace().enumerate() {
        let space = (index > 0).then_some(' ');
        for next in space.into_iter().chain(word.chars()) {
            if chars == SHOWN_CHARS_MAX {
                message.push('…');
                return;
            }
            message.push(next);
            chars += 1;
        }
    }
}
