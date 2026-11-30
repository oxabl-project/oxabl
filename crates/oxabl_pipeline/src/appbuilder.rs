//! Strip AppBuilder markup: remove the lines that the AppBuilder writes to find
//! its own sections, and keep every line of code and every other comment
//! (`docs/design/code-actions.md`, "Strip AppBuilder markup").
//!
//! The AppBuilder wraps each section of a `.w` or `.p` file in an
//! `&ANALYZE-SUSPEND` and an `&ANALYZE-RESUME` line, and closes some sections
//! with a one-line comment (`/* _UIB-CODE-BLOCK-END */`). The compiler reads
//! none of them as code. The lexer takes an `&ANALYZE-...` line as a comment,
//! so the markers are comment tokens, and only a comment token that is alone on
//! its line is removed, with its line. A file that has none of them gets no edit.

use std::ops::Range;

use oxabl_lexer::{Kind, Token, tokenize};

use crate::fix::{TextEdit, apply_edits, edits_keep_tokens};
use crate::{RangeEdit, RawUnit, Refused};

/// The kind of the code action.
pub const KIND: &str = "source.stripAppBuilder.oxabl";

/// The title of the action. It says what the person loses: a file with no
/// markers does not open in the AppBuilder's design view.
pub fn title(selection: bool) -> &'static str {
    if selection {
        "Strip AppBuilder markup in selection (the file no longer opens in the AppBuilder)"
    } else {
        "Strip AppBuilder markup (the file no longer opens in the AppBuilder)"
    }
}

/// The comments that close or name a section, written alone on a line. The
/// text is what stands between `/*` and `*/`.
fn is_marker_comment(inner: &str) -> bool {
    let inner = inner.trim();
    matches!(
        inner,
        "_UIB-CODE-BLOCK"
            | "_UIB-CODE-BLOCK-END"
            | "_UIB-PREPROCESSOR-BLOCK"
            | "_UIB-PREPROCESSOR-BLOCK-END"
    ) || inner == "_XFTR"
        || inner.starts_with("_XFTR ")
}

/// Whether the text of a comment token is an AppBuilder marker.
fn is_marker(comment: &str) -> bool {
    let word_end = |rest: &str| rest.bytes().next().is_none_or(|b| b.is_ascii_whitespace());
    if comment.starts_with('&') {
        return ["&ANALYZE-SUSPEND", "&ANALYZE-RESUME"]
            .iter()
            .any(|marker| {
                comment.len() >= marker.len()
                    && comment[..marker.len()].eq_ignore_ascii_case(marker)
                    && word_end(&comment[marker.len()..])
            });
    }
    comment
        .strip_prefix("/*")
        .and_then(|rest| rest.strip_suffix("*/"))
        .is_some_and(|inner| !inner.contains('\n') && is_marker_comment(inner))
}

/// The line of `token` when nothing else is on it: from the start of the line
/// to the byte after its line break. `None` when code or a comment shares the
/// line, or a `~` continues it or the line before continues into it.
fn alone_on_line(text: &str, token: &Token) -> Option<Range<usize>> {
    let (start, end) = (token.start as usize, token.end as usize);
    let from = text[..start].rfind('\n').map_or(0, |at| at + 1);
    let to = text[end..].find('\n').map_or(text.len(), |at| end + at + 1);
    let blank = |part: &str| {
        part.bytes()
            .all(|b| matches!(b, b' ' | b'\t' | b'\r' | b'\n'))
    };
    let continued = text[..end].ends_with('~');
    // A `~` at the end of the line above joins this line to it, so the marker
    // is the end of another statement's text. Blanks after the `~` are read as
    // a continuation too, which keeps more.
    let joined = text[..from].trim_end().ends_with('~');
    (blank(&text[from..start]) && blank(&text[end..to]) && !continued && !joined)
        .then_some(from..to)
}

/// The lines to remove from `unit`'s text, limited to the lines that overlap
/// `selection` when given.
fn marker_lines(
    text: &str,
    tokens: &[Token],
    selection: Option<&[Range<usize>]>,
) -> Vec<Range<usize>> {
    tokens
        .iter()
        .filter(|token| token.kind == Kind::Comment)
        .filter(|token| is_marker(token.slice(text)))
        .filter_map(|token| alone_on_line(text, token))
        .filter(|line| {
            selection.is_none_or(|ranges| {
                ranges
                    .iter()
                    .any(|r| line.start < r.end.max(r.start + 1) && r.start < line.end)
            })
        })
        .collect()
}

/// The edits that remove the AppBuilder markers of `unit`. An empty list means
/// the text has none. The raw text is the only text read: no include or macro is
/// expanded.
pub fn strip_edits(
    unit: &RawUnit,
    selection: Option<&[Range<usize>]>,
) -> Result<Vec<RangeEdit>, Refused> {
    let text = unit.text();
    let lines = marker_lines(text, unit.tokens(), selection);
    let edits: Vec<TextEdit<'_>> = lines
        .iter()
        .map(|line| TextEdit {
            start: line.start,
            end: line.end,
            new_text: "",
        })
        .collect();
    if edits.is_empty() {
        return Ok(Vec::new());
    }
    guard(text, &lines, &edits)?;
    Ok(lines
        .into_iter()
        .map(|line| RangeEdit {
            start: line.start,
            end: line.end,
            new_text: String::new(),
        })
        .collect())
}

/// Each removed line holds comments and blanks only, and the other tokens of the
/// text are the same after the edits.
fn guard(text: &str, lines: &[Range<usize>], edits: &[TextEdit<'_>]) -> Result<(), Refused> {
    let only_comments = lines.iter().all(|line| {
        tokenize(&text[line.clone()])
            .iter()
            .all(|t| matches!(t.kind, Kind::Comment | Kind::Eof))
    });
    if only_comments && apply_edits(text, edits).is_some() && edits_keep_tokens(text, edits) {
        Ok(())
    } else {
        Err(Refused::defect(
            "the AppBuilder markers could not be removed without changing the code",
        ))
    }
}

/// `text` without its AppBuilder markers, or `None` when it has none.
pub fn strip_text(text: &str) -> Result<Option<String>, Refused> {
    let unit = RawUnit::try_parse(text)
        .map_err(|panic| Refused::defect(format!("the file could not be read: {panic}")))?;
    let edits = strip_edits(&unit, None)?;
    if edits.is_empty() {
        return Ok(None);
    }
    let tes: Vec<TextEdit<'_>> = edits
        .iter()
        .map(|e| TextEdit {
            start: e.start,
            end: e.end,
            new_text: &e.new_text,
        })
        .collect();
    Ok(apply_edits(text, &tes))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_markers_are_the_directives_and_the_one_line_comments() {
        for marker in [
            "&ANALYZE-SUSPEND _CREATE-WINDOW",
            "&analyze-resume",
            "&ANALYZE-RESUME _END-PROCEDURE-SETTINGS",
            "/* _UIB-CODE-BLOCK-END */",
            "/*_UIB-PREPROCESSOR-BLOCK-END*/",
            "/* _XFTR \"Advanced Query Options\" */",
        ] {
            assert!(is_marker(marker), "{marker}");
        }
        for text in [
            "&ANALYZE-SUSPENDED",
            "&SCOPED-DEFINE x 1",
            "/* _UIB-CODE-BLOCK-END and more */",
            "/* Settings for THIS-PROCEDURE */",
            "/* _XFTRX */",
            "// _UIB-CODE-BLOCK-END",
        ] {
            assert!(!is_marker(text), "{text}");
        }
    }

    #[test]
    fn a_line_with_code_on_it_cannot_be_removed() {
        let text = "DISPLAY 1.\n";
        let line = 0..text.len();
        let edits = [TextEdit {
            start: 0,
            end: text.len(),
            new_text: "",
        }];
        let refused = guard(text, std::slice::from_ref(&line), &edits).unwrap_err();
        assert!(refused.defect, "{refused}");
    }

    #[test]
    fn a_line_of_comments_can_be_removed() {
        let text = "&ANALYZE-RESUME\nDISPLAY 1.\n";
        let line = 0..16;
        let edits = [TextEdit {
            start: 0,
            end: 16,
            new_text: "",
        }];
        assert!(guard(text, std::slice::from_ref(&line), &edits).is_ok());
    }
}
