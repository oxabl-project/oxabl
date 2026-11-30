//! The `USING` statements at the top of a file, with the comments that belong
//! to each, in groups that stay where they are.
//!
//! A *chunk* is one `USING` statement with its attached comments, whole lines
//! from the start of the first one to the end of the last. A comment is
//! attached when it is alone on the line right above the statement, or when it
//! follows the statement on its line. A comment at the very start of the file
//! never is: it is a header. A *group* is chunks on adjacent lines. A blank
//! line or any other text starts a new group, so a person's grouping survives.

use oxabl_lexer::{Kind, Token};

use crate::completion::types::{UsingFrom, line_start, read_using, skip_statement};

/// One `USING` statement and its attached comments.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Chunk {
    /// The start of the line of the first byte of the chunk.
    pub start: usize,
    /// The end of the last line of the chunk, before its line break.
    pub end: usize,
    /// The start of the next line: after the line break, or the end of the text.
    pub next: usize,
    /// The bytes of the statement itself, `USING ... .`.
    pub stmt: (usize, usize),
    /// The name as written: `pkg.Name` or `pkg.*`.
    pub name: String,
    pub from: UsingFrom,
}

impl Chunk {
    pub fn wildcard(&self) -> bool {
        self.name.ends_with('*')
    }

    /// What makes two statements the same import.
    pub fn key(&self) -> (String, u8) {
        let from = match self.from {
            UsingFrom::Unspecified => 0,
            UsingFrom::Propath => 1,
            UsingFrom::Assembly => 2,
        };
        (self.name.to_lowercase(), from)
    }

    /// The simple name of a class import, or the package of a wildcard with its
    /// last `.`.
    pub fn simple(&self) -> &str {
        match self.name.rsplit_once('.') {
            Some((package, "*")) => &self.name[..=package.len()],
            Some((_, simple)) => simple,
            None => &self.name,
        }
    }
}

/// What was read: the groups, and why a `USING` was left where it is.
#[derive(Debug, Default)]
pub(super) struct Block {
    pub groups: Vec<Vec<Chunk>>,
    /// Set when reading stopped at a `USING` that shares its line with other
    /// code, so the statements after it are not seen.
    pub stopped: Option<&'static str>,
}

/// Whether a comment is a marker that an AppBuilder or a directive owns, not
/// text that belongs to a `USING`.
fn is_barrier(text: &str, comment: &Token) -> bool {
    comment.slice(text).starts_with('&')
}

/// The end of a comment without the line break that a `//` comment holds.
fn comment_end(text: &str, comment: &Token) -> usize {
    text[..comment.end as usize]
        .trim_end_matches(['\n', '\r'])
        .len()
}

/// Whether only blanks are between `from` and `to`.
fn blank(text: &str, from: usize, to: usize) -> bool {
    text[from..to].bytes().all(|b| b.is_ascii_whitespace())
}

/// The start of the first of the comments in `pending` that belong to the
/// statement at `at`: alone on their lines and each on the line right above the
/// next.
fn attached_from(text: &str, tokens: &[Token], pending: &[usize], at: usize) -> usize {
    let mut boundary = at;
    for &index in pending.iter().rev() {
        let comment = tokens[index];
        let (start, end) = (comment.start as usize, comment_end(text, &comment));
        let gap = &text[end..boundary];
        let above = blank(text, end, boundary) && gap.matches('\n').count() == 1;
        let own_line = blank(
            text,
            line_start(text, comment.start).unwrap_or(0) as usize,
            start,
        );
        if start == 0 || !above || !own_line {
            break;
        }
        boundary = start;
    }
    boundary
}

/// The end of the trailing comment on the line of the statement that ends at
/// `end`, with the index of the token after it.
fn trailing(text: &str, tokens: &[Token], next: usize, end: usize) -> (usize, usize) {
    match tokens.get(next) {
        Some(comment)
            if comment.kind == Kind::Comment
                && !is_barrier(text, comment)
                && !text[end..comment.start as usize].contains('\n') =>
        {
            (comment_end(text, comment), next + 1)
        }
        _ => (end, next),
    }
}

/// The index of the first token that starts at or after `byte`.
fn first_at(tokens: &[Token], from: usize, byte: u32) -> usize {
    from + tokens[from..].partition_point(|t| t.start < byte)
}

/// Read the `USING` statements at the top of `text` from `tokens` (with their
/// comments and the final `Eof`).
pub(super) fn read(text: &str, tokens: &[Token]) -> Block {
    let mut chunks: Vec<Chunk> = Vec::new();
    let mut pending: Vec<usize> = Vec::new();
    let mut stopped = None;
    let mut i = 0;
    while let Some(token) = tokens.get(i).copied() {
        match token.kind {
            Kind::Comment if is_barrier(text, &token) => pending.clear(),
            Kind::Comment => pending.push(i),
            Kind::Using => {
                match chunk_at(text, tokens, i, &pending) {
                    Ok((chunk, next)) => {
                        chunks.push(chunk);
                        i = next;
                        pending.clear();
                        continue;
                    }
                    Err(why) => stopped = why,
                }
                break;
            }
            Kind::BlockLevel | Kind::RoutineLevel => {
                let mut rest = tokens[i + 1..].iter().copied();
                if !skip_statement(text, &mut rest) {
                    break;
                }
                i = tokens.len() - rest.len();
                pending.clear();
                continue;
            }
            _ => break,
        }
        i += 1;
    }
    Block {
        groups: group(chunks),
        stopped,
    }
}

/// The chunk of the `USING` at token `i` and the index of the token after it.
/// `Err` holds why it was left alone, or `None` for a statement that does not
/// end.
fn chunk_at(
    text: &str,
    tokens: &[Token],
    i: usize,
    pending: &[usize],
) -> Result<(Chunk, usize), Option<&'static str>> {
    let using = tokens[i];
    let mut rest = tokens[i + 1..].iter().copied();
    let read = read_using(text, &mut rest).ok_or(None)?;
    let stmt = (using.start as usize, read.end as usize);
    let next = first_at(tokens, i + 1, read.end);
    let (end, next) = trailing(text, tokens, next, stmt.1);
    let from = attached_from(text, tokens, pending, stmt.0);
    let start = line_start(text, u32::try_from(from).map_err(|_| None)?).ok_or(None)? as usize;
    let line_end = text[end..].find('\n').map_or(text.len(), |at| end + at);
    if !blank(text, start, from.min(stmt.0)) || !blank(text, end, line_end) {
        return Err(Some("a USING shares its line with other code"));
    }
    let name = text[read.name.0 as usize..read.name.1 as usize].to_string();
    let chunk = Chunk {
        start,
        end,
        next: line_end.saturating_add(1).min(text.len()),
        stmt,
        name,
        from: read.from,
    };
    Ok((chunk, next))
}

/// Chunks on adjacent lines make one group.
fn group(chunks: Vec<Chunk>) -> Vec<Vec<Chunk>> {
    let mut groups: Vec<Vec<Chunk>> = Vec::new();
    for chunk in chunks {
        let adjacent = groups
            .last()
            .and_then(|group| group.last())
            .is_some_and(|last| last.next == chunk.start);
        match groups.last_mut() {
            Some(group) if adjacent => group.push(chunk),
            _ => groups.push(vec![chunk]),
        }
    }
    groups
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read_text(text: &str) -> Block {
        read(text, &oxabl_lexer::tokenize(text))
    }

    fn names(block: &Block) -> Vec<Vec<&str>> {
        block
            .groups
            .iter()
            .map(|g| g.iter().map(|c| c.name.as_str()).collect())
            .collect()
    }

    #[test]
    fn blank_lines_split_groups() {
        let block = read_text("USING a.B.\nUSING a.C.\n\nUSING d.E.\nDISPLAY 1.\n");
        assert_eq!(names(&block), vec![vec!["a.B", "a.C"], vec!["d.E"]]);
    }

    #[test]
    fn a_comment_above_or_after_moves_with_its_statement() {
        let text = "/* head */\n\n/* about B */\nUSING a.B. // trailing\nUSING a.C.\n";
        let block = read_text(text);
        let chunks = &block.groups[0];
        assert_eq!(
            &text[chunks[0].start..chunks[0].end],
            "/* about B */\nUSING a.B. // trailing"
        );
        assert_eq!(&text[chunks[1].start..chunks[1].end], "USING a.C.");
    }

    #[test]
    fn a_header_comment_at_the_start_is_never_attached() {
        let text = "/* header */\nUSING a.B.\n";
        let block = read_text(text);
        assert_eq!(&text[block.groups[0][0].start..], "USING a.B.\n");
    }

    #[test]
    fn a_using_that_shares_its_line_is_left_alone() {
        let block = read_text("USING a.B. DEFINE VARIABLE x AS INTEGER.\n");
        assert!(block.groups.is_empty());
        assert!(block.stopped.is_some());
    }

    #[test]
    fn the_from_clause_is_read() {
        let block = read_text("USING a.B FROM PROPATH.\nUSING System.* FROM ASSEMBLY.\n");
        let froms: Vec<_> = block.groups[0].iter().map(|c| c.from).collect();
        assert_eq!(froms, vec![UsingFrom::Propath, UsingFrom::Assembly]);
        assert_eq!(block.groups[0][0].simple(), "B");
        assert_eq!(block.groups[0][1].simple(), "System.");
    }
}
