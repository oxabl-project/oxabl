//! The `EXCEPT` list of a statement that names a record: where it ends and
//! which tokens are its names. The scope analysis and the effects read the
//! list with this one function, so they never disagree on its end.

use std::ops::Range;

use oxabl_lexer::Kind;

/// The most names one list may hold. A longer list ends unknown.
pub const MAX_EXCEPT_NAMES: usize = 4096;

/// A token as the reader sees it: its kind and its byte range.
pub type ListToken = (Kind, usize, usize);

/// What [`except_list`] read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExceptList {
    /// Each name as a range of token indexes: a name, `.name` segments, and a
    /// subscript.
    pub names: Vec<Range<usize>>,
    /// The list ended at a token that the reader knows as an end (the end of
    /// the statement, `NO-ERROR`, a frame phrase). When it is false the
    /// statement is not read: which fields it leaves out is not known.
    pub complete: bool,
    /// The names qualified by the `ignored` record of
    /// [`except_list_ignoring`], in the order they appear. They are no part of
    /// `names`.
    pub ignored: Vec<Range<usize>>,
}

/// A token that ends the list of a statement.
fn ends_list(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Period
            | Kind::Colon
            | Kind::NoError
            | Kind::With
            | Kind::Frame
            | Kind::KwIn
            | Kind::When
            | Kind::Editing
            | Kind::GoOn
            | Kind::NoLobs
    )
}

/// Read the names of an `EXCEPT` list that starts at token `first` (the one
/// after `EXCEPT`). `tok` gives the token at an index, `None` past the end,
/// and `source` is the text. A name is any word, as a field reference is: an
/// unreserved keyword (`date`) is a field name too. `record` is the record
/// the list belongs to, as written (its last segment): a name qualified by
/// another buffer, and a second `EXCEPT`, are no part of a list that the
/// reader understands, so the list is not complete.
pub fn except_list(
    source: &str,
    first: usize,
    record: &str,
    tok: impl Fn(usize) -> Option<ListToken>,
) -> ExceptList {
    except_list_ignoring(source, first, record, None, tok)
}

/// [`except_list`] for a statement with a second record that OpenEdge ignores
/// in the list: the `EXCEPT` phrase of a `BUFFER-COPY` honors the fields of
/// the source only, and a name qualified by the target is skipped with a
/// warning (5378). Such a name goes to `ignored` and leaves `names`; a name
/// qualified by any other record still ends the list incomplete.
pub fn except_list_ignoring(
    source: &str,
    first: usize,
    record: &str,
    ignored: Option<&str>,
    tok: impl Fn(usize) -> Option<ListToken>,
) -> ExceptList {
    let word = |i: usize| {
        tok(i).is_some_and(|(k, s, e)| {
            !ends_list(k)
                && source
                    .get(s..e)
                    .and_then(|t| t.bytes().next())
                    .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
        })
    };
    let touches = |i: usize| match (tok(i), tok(i + 1)) {
        (Some((_, _, end)), Some((_, start, _))) => end == start,
        _ => false,
    };
    let mut names = Vec::new();
    let mut skipped = Vec::new();
    let mut i = first;
    loop {
        let Some((kind, _, _)) = tok(i) else {
            return finish(names, skipped, true);
        };
        if ends_list(kind)
            || kind == Kind::Except
            || !word(i)
            || names.len() + skipped.len() >= MAX_EXCEPT_NAMES
        {
            return finish(names, skipped, ends_list(kind));
        }
        let start = i;
        i += 1;
        // `db.table.field`: a `.` between two names with no space.
        while tok(i).is_some_and(|(k, _, _)| k == Kind::Period)
            && touches(i - 1)
            && touches(i)
            && word(i + 1)
        {
            i += 2;
        }
        // The segment before the last one is the buffer that the field is of.
        let skip = match qualifier(source, &tok, (start, i), record, ignored) {
            Some(skip) => skip,
            None => return finish(names, skipped, false),
        };
        // `field[3]`.
        if tok(i).is_some_and(|(k, _, _)| k == Kind::LeftBracket) && touches(i - 1) {
            let Some(after) = after_subscript(&tok, i) else {
                return finish(names, skipped, false);
            };
            i = after;
        }
        if skip {
            skipped.push(start..i);
        } else {
            names.push(start..i);
        }
    }
}

fn finish(names: Vec<Range<usize>>, ignored: Vec<Range<usize>>, complete: bool) -> ExceptList {
    ExceptList {
        names,
        complete,
        ignored,
    }
}

/// Whether the name at tokens `start..end` is skipped: `Some(true)` when the
/// `ignored` record qualifies it, `Some(false)` for an unqualified name or one
/// of `record`, `None` when another record qualifies it.
fn qualifier(
    source: &str,
    tok: &impl Fn(usize) -> Option<ListToken>,
    (start, end): (usize, usize),
    record: &str,
    ignored: Option<&str>,
) -> Option<bool> {
    if end - start < 3 {
        return Some(false);
    }
    let qualified = tok(end - 3).and_then(|(_, s, e)| source.get(s..e));
    let is = |name: &str| qualified.is_some_and(|q| q.eq_ignore_ascii_case(name));
    if is(record) {
        return Some(false);
    }
    ignored.is_some_and(is).then_some(true)
}

/// The index after the subscript whose `[` is at token `at`, `None` when its
/// `]` is missing.
fn after_subscript(tok: &impl Fn(usize) -> Option<ListToken>, mut at: usize) -> Option<usize> {
    let mut depth = 0i32;
    while let Some((k, _, _)) = tok(at) {
        at += 1;
        match k {
            Kind::LeftBracket => depth += 1,
            Kind::RightBracket => {
                depth -= 1;
                if depth == 0 {
                    return Some(at);
                }
            }
            _ => {}
        }
    }
    None
}
