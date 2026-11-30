//! Text helpers of the tools: the bounded report, and positions of a text.

use std::sync::Arc;

use oxabl_daemon_protocol::ToolResult;

/// The most bytes of text one tool answer holds.
pub(crate) const MAX_TEXT_BYTES: usize = 32 * 1024;

/// The most characters of one line of an answer. A longer line, such as a line of
/// source, is cut and ends with `…`, and the answer says it was cut.
const MAX_LINE_CHARS: usize = 300;

/// The bytes of the bound that [`Report::finish`] keeps for its closing line, so
/// the whole answer, that line included, holds at most [`MAX_TEXT_BYTES`].
const TRAILER_RESERVE: usize = 256;

/// The longest `hint` that [`Report::finish`] takes, so its line fits the reserve.
const MAX_HINT_BYTES: usize = 120;

/// The lines of an answer, up to [`MAX_TEXT_BYTES`]. A line that does not fit, and
/// every line after it, is counted and left out; the answer then says so.
#[derive(Default)]
pub(crate) struct Report {
    text: String,
    omitted: usize,
    /// Something was left out or cut: the tool left items out before it reached
    /// this report ([`mark_limited`](Self::mark_limited)), or a line was cut.
    limited: bool,
}

impl Report {
    pub(crate) fn new() -> Self {
        Report::default()
    }

    /// Add `line`, or each line of it when it holds line breaks. Returns `false`
    /// once the report is full.
    pub(crate) fn push(&mut self, line: &str) -> bool {
        let mut fits = true;
        for part in line.lines() {
            fits &= self.push_one(part);
        }
        fits
    }

    fn push_one(&mut self, line: &str) -> bool {
        if self.omitted > 0 {
            self.omitted += 1;
            return false;
        }
        let (line, cut) = clip(line);
        if self.text.len() + line.len() + 1 + TRAILER_RESERVE > MAX_TEXT_BYTES {
            self.omitted = 1;
            return false;
        }
        self.limited |= cut;
        self.text.push_str(&line);
        self.text.push('\n');
        true
    }

    /// Whether a line has been left out.
    pub(crate) fn is_full(&self) -> bool {
        self.omitted > 0
    }

    /// The tool left some items out by its own limit (a count of matches, a number
    /// of files), and has said so in a line.
    pub(crate) fn mark_limited(&mut self) {
        self.limited = true;
    }

    /// The answer. `hint` says how to ask for less when lines were left out; it
    /// is at most [`MAX_HINT_BYTES`] long.
    pub(crate) fn finish(mut self, hint: &str) -> ToolResult {
        debug_assert!(hint.len() <= MAX_HINT_BYTES, "a hint is one short sentence");
        let omitted = self.omitted;
        if omitted > 0 {
            self.text.push_str(&format!(
                "[output truncated: {omitted} more line{} not shown, the limit is {} KiB. {hint}]\n",
                if omitted == 1 { "" } else { "s" },
                MAX_TEXT_BYTES / 1024
            ));
        }
        ToolResult {
            text: self.text,
            truncated: omitted > 0 || self.limited,
            is_error: false,
        }
    }
}

/// `line`, cut at [`MAX_LINE_CHARS`] characters, and whether it was cut.
fn clip(line: &str) -> (String, bool) {
    match line.char_indices().nth(MAX_LINE_CHARS) {
        Some((end, _)) => (format!("{} …", &line[..end]), true),
        None => (line.to_string(), false),
    }
}

/// `count` as a `u32`, or the largest `u32` for a text that is too long to number.
fn saturating(count: usize) -> u32 {
    u32::try_from(count).unwrap_or(u32::MAX)
}

/// The lines of a text, for positions: 1-based lines, and 1-based columns that
/// count characters (Unicode scalar values), as an agent counts them.
pub(crate) struct Lines {
    text: Arc<str>,
    /// The byte offset where each line starts.
    starts: Vec<usize>,
}

impl Lines {
    pub(crate) fn new(text: impl Into<Arc<str>>) -> Self {
        let text = text.into();
        let mut starts = vec![0];
        starts.extend(text.match_indices('\n').map(|(at, _)| at + 1));
        Lines { text, starts }
    }

    /// The byte offset of `line` and `column`, or the reason they name no place.
    pub(crate) fn offset(&self, line: u32, column: u32) -> Result<u32, String> {
        if line == 0 || column == 0 {
            return Err("line and column count from 1".to_string());
        }
        let Some(&start) = self.starts.get(line as usize - 1) else {
            return Err(format!(
                "line {line} is outside the file, which has {} lines",
                self.starts.len()
            ));
        };
        let text = self.line(line);
        let columns = text.chars().count();
        let before = column as usize - 1;
        if before > columns {
            return Err(format!(
                "column {column} is outside line {line}, which has {columns} characters"
            ));
        }
        let within = text
            .char_indices()
            .nth(before)
            .map_or(text.len(), |(at, _)| at);
        u32::try_from(start + within).map_err(|_| "the file is too large".to_string())
    }

    /// The 1-based line and column of byte `offset`.
    pub(crate) fn position(&self, offset: u32) -> (u32, u32) {
        let offset = (offset as usize).min(self.text.len());
        let index = self.starts.partition_point(|&start| start <= offset) - 1;
        let start = self.starts[index];
        let column = self
            .text
            .get(start..offset)
            .map_or(offset - start, |before| before.chars().count());
        (saturating(index) + 1, saturating(column) + 1)
    }

    /// The text of `line`, with no line break.
    pub(crate) fn line(&self, line: u32) -> &str {
        let Some(&start) = (line as usize)
            .checked_sub(1)
            .and_then(|at| self.starts.get(at))
        else {
            return "";
        };
        let end = self
            .starts
            .get(line as usize)
            .map_or(self.text.len(), |&next| next);
        self.text[start..end].trim_end_matches(['\n', '\r'])
    }

    pub(crate) fn count(&self) -> usize {
        self.starts.len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn columns_count_characters_and_round_trip() {
        let lines = Lines::new("ab\r\nx😀y = 1.\n");
        let offset = lines.offset(2, 3).expect("a place");
        assert_eq!(&"ab\r\nx😀y = 1.\n"[offset as usize..][..1], "y");
        assert_eq!(lines.position(offset), (2, 3));
        assert_eq!(lines.line(1), "ab");
        assert_eq!(lines.line(2), "x😀y = 1.");
    }

    #[test]
    fn a_place_outside_the_text_is_refused() {
        let lines = Lines::new("ab\ncd");
        assert!(lines.offset(0, 1).is_err());
        assert!(lines.offset(1, 0).is_err());
        assert!(lines.offset(3, 1).unwrap_err().contains("outside the file"));
        assert!(lines.offset(1, 4).unwrap_err().contains("outside line 1"));
        assert_eq!(lines.offset(1, 3), Ok(2), "the end of a line is a place");
    }

    #[test]
    fn a_full_report_counts_what_it_leaves_out() {
        let mut report = Report::new();
        let line = "x".repeat(200);
        let mut pushed = 0;
        while report.push(&line) {
            pushed += 1;
        }
        for _ in 0..4 {
            report.push(&line);
        }
        assert!(report.is_full());
        let result = report.finish("Ask for less.");
        assert!(result.truncated);
        assert!(
            result.text.len() <= MAX_TEXT_BYTES,
            "{} bytes, the trailer included",
            result.text.len()
        );
        assert!(
            result
                .text
                .contains("[output truncated: 5 more lines not shown"),
            "got the tail {:?}",
            &result.text[result.text.len() - 120..]
        );
        assert_eq!(result.text.matches(&line).count(), pushed);
    }

    #[test]
    fn a_long_line_is_cut() {
        let mut report = Report::new();
        report.push(&"é".repeat(1000));
        let result = report.finish("");
        assert!(result.text.ends_with("…\n"));
        assert!(result.truncated, "a cut line is text that was lost");
    }

    #[test]
    fn a_line_that_fits_leaves_the_answer_whole() {
        let mut report = Report::new();
        report.push(&"é".repeat(MAX_LINE_CHARS));
        let result = report.finish("");
        assert!(!result.truncated);
        assert!(!result.text.contains('…'));
    }

    /// The longest trailer, with a long hint and a count of digits, still fits the
    /// bound: it was added after the check once.
    #[test]
    fn the_trailer_is_inside_the_bound() {
        let mut report = Report::new();
        let line = "y".repeat(MAX_LINE_CHARS);
        for _ in 0..90 {
            report.push(&line);
        }
        // Short lines take the text to the last byte the bound allows.
        while report.push("z") {}
        for _ in 0..1_000_000 {
            report.push("z");
        }
        let result = report.finish(&"h".repeat(MAX_HINT_BYTES));
        assert!(result.text.contains("[output truncated: 1"), "no trailer");
        assert!(
            result.text.len() <= MAX_TEXT_BYTES,
            "{} bytes",
            result.text.len()
        );
    }
}
