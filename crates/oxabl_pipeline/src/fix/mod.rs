//! Quick fixes: the parts every client shares (`docs/design/quick-fixes.md`).
//!
//! The collector of `oxabl_analyze` maps the edits of each fix from the
//! expanded text to the root's own bytes. [`place_fixes`] then writes the
//! keywords of each edit in the project's keyword case and the line breaks of
//! the file, and keeps a fix only when it passes the token guard
//! ([`edits_keep_tokens`]) on the root's own text.

mod apply;
mod guard;
mod using;

use oxabl_ast::Span;
use oxabl_common::{Deferred, Diagnostic, Edit, FileId, FileSpan, Fix};
use oxabl_lexer::{Kind, Lexer, Token, tokenize};
use oxabl_style::KeywordCase;

use crate::completion::case::{Case, is_keyword};
use crate::completion::tokens::TokenStream;

pub use apply::{Applied, FixRequest, Refusal, Replacement, apply_fixes};
pub use guard::{TextEdit, apply_edits, edits_keep_tokens, text_keeps_tokens};
pub use using::{UsingEdit, UsingLookup, using_for};

/// The line break of `text`: `\r\n` when its first line break is `\r\n`,
/// else `\n`.
pub fn line_break(text: &str) -> &'static str {
    match text.find('\n') {
        Some(at) if at > 0 && text.as_bytes()[at - 1] == b'\r' => "\r\n",
        _ => "\n",
    }
}

/// Whether the word `start..end` of `text` is a part of a dotted name, such as
/// `Progress` in `Progress.Json.JsonObject`.
fn in_dotted_name(text: &str, start: usize, end: usize) -> bool {
    let bytes = text.as_bytes();
    let name_byte = |byte: u8| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'-');
    let before = start > 0 && bytes[start - 1] == b'.' && start > 1 && name_byte(bytes[start - 2]);
    let after = end + 1 < bytes.len() && bytes[end] == b'.' && name_byte(bytes[end + 1]);
    before || after
}

/// `new_text` with its keywords in `case` and each `\n` as `line_break`.
/// Names, literals and comments keep their spelling, and so does a word of a
/// dotted name, because a package can be named like a keyword. A rule writes
/// keywords in upper case, so a word with a lower-case letter is a name.
fn render(new_text: &str, case: Case, line_break: &str) -> String {
    let mut out = String::with_capacity(new_text.len());
    let mut at = 0;
    for token in tokenize(new_text) {
        if !is_keyword(token.kind) || token.start >= token.end {
            continue;
        }
        let (start, end) = (token.start as usize, token.end as usize);
        let name = new_text[start..end].bytes().any(|b| b.is_ascii_lowercase());
        if name || in_dotted_name(new_text, start, end) {
            continue;
        }
        out.push_str(&new_text[at..start]);
        out.push_str(&case.apply(&new_text[start..end]));
        at = end;
    }
    out.push_str(&new_text[at..]);
    if line_break == "\n" {
        out
    } else {
        out.replace('\n', line_break)
    }
}

/// The root's own text, lexed once for every fix of the file.
struct Root<'a> {
    text: &'a str,
    tokens: Option<Vec<Token>>,
}

impl Root<'_> {
    /// The keyword case of an edit of the statement `start..end`. `Preserve`
    /// follows the first keyword of the statement, then the nearest keyword
    /// before it, and else upper case.
    fn case(&mut self, keyword_case: KeywordCase, start: usize, end: usize) -> Case {
        if keyword_case != KeywordCase::Preserve {
            return Case::of(keyword_case, "", "", &TokenStream::from_slice(&[]), 0);
        }
        let text = self.text;
        // The statement's own keyword decides, so its text is lexed alone. The
        // whole file is lexed only for a statement with no keyword.
        let own = Lexer::new(&text[start..end])
            .take_while(|t| t.kind != Kind::Eof)
            .find(|t| is_keyword(t.kind) && t.start < t.end);
        if let Some(t) = own {
            return Case::of(
                keyword_case,
                &text[start + t.start as usize..start + t.end as usize],
                "",
                &TokenStream::from_slice(&[]),
                0,
            );
        }
        let tokens = self.tokens.get_or_insert_with(|| tokenize(text));
        let first = tokens.partition_point(|t| (t.start as usize) < start);
        let word = tokens[first..]
            .iter()
            .take_while(|t| (t.start as usize) < end)
            .find(|t| is_keyword(t.kind) && t.start < t.end)
            .map_or("", |t| &text[t.start as usize..t.end as usize]);
        Case::of(
            keyword_case,
            word,
            text,
            &TokenStream::from_slice(tokens),
            first,
        )
    }
}

/// The lines of `text` that hold `start..end`: from the start of the line of
/// `start` to the end of the line of `end`, with its line break.
fn lines_around(text: &str, start: usize, end: usize) -> (usize, usize) {
    let from = text[..start].rfind('\n').map_or(0, |at| at + 1);
    let to = text[end..].find('\n').map_or(text.len(), |at| end + at + 1);
    (from, to)
}

/// Whether the edits of `fix`, already in the root's own bytes, pass the token
/// guard on the lines they and their statements touch.
fn guard_passes(text: &str, fix: &Fix) -> bool {
    let in_range = |start: u32, end: u32| {
        start <= end
            && (end as usize) <= text.len()
            && text.is_char_boundary(start as usize)
            && text.is_char_boundary(end as usize)
    };
    let spans = fix
        .edits
        .iter()
        .flat_map(|edit| [edit.span.span, edit.statement.span]);
    let (mut start, mut end) = (usize::MAX, 0);
    for span in spans {
        if !in_range(span.start, span.end) {
            return false;
        }
        start = start.min(span.start as usize);
        end = end.max(span.end as usize);
    }
    if start > end {
        return false;
    }
    let (from, to) = lines_around(text, start, end);
    let edits: Vec<TextEdit> = fix
        .edits
        .iter()
        .map(|edit| TextEdit {
            start: edit.span.span.start as usize - from,
            end: edit.span.span.end as usize - from,
            new_text: &edit.new_text,
        })
        .collect();
    edits_keep_tokens(&text[from..to], &edits)
}

/// `new_text` with its keywords in the project's case, for an edit of the
/// statement `statement` of `text`.
pub(crate) fn cased(
    text: &str,
    keyword_case: KeywordCase,
    statement: std::ops::Range<usize>,
    new_text: &str,
) -> String {
    let mut root = Root { text, tokens: None };
    let case = root.case(keyword_case, statement.start, statement.end);
    render(new_text, case, "\n")
}

/// Places fixes in one file: writes the keywords of each edit in the project's
/// case and the line breaks of the file, fills a deferred `USING` fix, and
/// keeps a fix only when it passes the token guard. The text of the file is
/// lexed at most once for all the fixes that it places.
pub struct Placer<'a> {
    text: &'a str,
    root: Root<'a>,
    keyword_case: KeywordCase,
    line_break: &'static str,
    using: Option<UsingLookup<'a>>,
}

impl<'a> Placer<'a> {
    /// A placer for the fixes of the file with the own text `text`. With no
    /// `using` listing, a deferred `USING` fix is left as it is, for a client
    /// that fills it later.
    pub fn new(text: &'a str, keyword_case: KeywordCase, using: Option<UsingLookup<'a>>) -> Self {
        Placer {
            text,
            root: Root { text, tokens: None },
            keyword_case,
            line_break: line_break(text),
            using,
        }
    }

    /// `fix`, placed, or `None` when it cannot be: its edits are not in the
    /// text, the listing cannot tell which class a deferred fix means, or the
    /// token guard refuses it. `file` is the file of the finding.
    pub fn place(&mut self, file: FileId, mut fix: Fix) -> Option<Fix> {
        if let Some(Deferred::AddUsing { name }) = fix.deferred.clone() {
            let Some(lookup) = self.using else {
                return Some(fix);
            };
            fix = filled_using(fix, self.text, &name, lookup, file)?;
        }
        if fix.edits.is_empty() {
            return None;
        }
        for edit in &mut fix.edits {
            let statement = edit.statement.span;
            let (start, end) = (statement.start as usize, statement.end as usize);
            if start > end || !self.text.is_char_boundary(start) || !self.text.is_char_boundary(end)
            {
                return None;
            }
            let case = self.root.case(self.keyword_case, start, end);
            edit.new_text = render(&edit.new_text, case, self.line_break);
        }
        guard_passes(self.text, &fix).then_some(fix)
    }
}

/// Place the fixes of `diagnostics`, whose edits the collector mapped to the
/// bytes of `root_text` (see [`Placer`]).
pub fn place_fixes<'a>(
    diagnostics: impl Iterator<Item = &'a mut Diagnostic>,
    root_text: &str,
    keyword_case: KeywordCase,
    using: Option<UsingLookup<'_>>,
) {
    let mut placer = Placer::new(root_text, keyword_case, using);
    for diagnostic in diagnostics {
        if diagnostic.fixes.is_empty() {
            continue;
        }
        let file = diagnostic.span.file;
        let fixes = std::mem::take(&mut diagnostic.fixes);
        diagnostic.fixes = fixes
            .into_iter()
            .filter_map(|fix| placer.place(file, fix))
            .collect();
    }
}

/// The deferred `USING` fix `fix` with its edit, for the one class named
/// `name`; `None` when the listing cannot tell. The statement of the edit is
/// the line that the new `USING` follows or comes before, which tells the
/// keyword case.
fn filled_using(
    mut fix: Fix,
    text: &str,
    name: &str,
    lookup: UsingLookup<'_>,
    file: FileId,
) -> Option<Fix> {
    let edit = using_for(text, name, lookup)?;
    let at = edit.at as usize;
    let probe = if edit.text.starts_with(['\n', '\r']) {
        at.checked_sub(1)?
    } else {
        at
    };
    let (from, to) = lines_around(text, probe.min(text.len()), probe.min(text.len()));
    let statement = Span {
        start: u32::try_from(from).ok()?,
        end: u32::try_from(to).ok()?,
    };
    let point = Span {
        start: edit.at,
        end: edit.at,
    };
    fix.title = format!("Add `USING {}.`", edit.qualified);
    fix.edits = vec![Edit {
        span: FileSpan { file, span: point },
        new_text: edit.text,
        statement: FileSpan {
            file,
            span: statement,
        },
    }];
    fix.deferred = None;
    Some(fix)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_line_break_is_the_first_of_the_file() {
        assert_eq!(line_break("a.\r\nb.\n"), "\r\n");
        assert_eq!(line_break("a.\nb.\r\n"), "\n");
        assert_eq!(line_break("a."), "\n");
        assert_eq!(line_break("\r\n"), "\r\n");
    }

    #[test]
    fn keywords_are_recased_and_names_kept() {
        assert_eq!(render(" NO-UNDO", Case::Lower, "\n"), " no-undo");
        assert_eq!(
            render("USING Pkg.Name.\n", Case::Lower, "\r\n"),
            "using Pkg.Name.\r\n"
        );
    }

    #[test]
    fn a_keyword_in_a_dotted_name_keeps_its_spelling() {
        assert_eq!(
            render("USING Progress.Json.JsonObject.\n", Case::Upper, "\n"),
            "USING Progress.Json.JsonObject.\n"
        );
        assert_eq!(
            render("USING Progress.Json.JsonObject.\n", Case::Lower, "\n"),
            "using Progress.Json.JsonObject.\n"
        );
        assert_eq!(
            render("USING a.Progress.String.\n", Case::Lower, "\n"),
            "using a.Progress.String.\n"
        );
    }

    #[test]
    fn preserve_follows_the_first_keyword_of_the_statement() {
        let text = "DISPLAY 1.\ndefine variable x as integer.\nx = 1.\nDISPLAY x.\n";
        let mut root = Root { text, tokens: None };
        assert_eq!(root.case(KeywordCase::Preserve, 11, 40), Case::Lower);
        assert_eq!(root.case(KeywordCase::Preserve, 0, 10), Case::Upper);
        // No keyword in `x = 1.`: the nearest one before it.
        assert_eq!(root.case(KeywordCase::Preserve, 41, 47), Case::Lower);
        assert_eq!(root.case(KeywordCase::Uppercase, 11, 40), Case::Upper);
        assert_eq!(root.case(KeywordCase::Lowercase, 0, 10), Case::Lower);
    }
}
