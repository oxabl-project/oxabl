//! What the text before the cursor asks for: the word that completion
//! replaces, the statement window, and the context.
//!
//! The finder reads the tokens of the current text, never the base: the
//! statement at the cursor is not complete, and the parser drops it. Keywords
//! are compared by [`Kind`], so every legal abbreviation and case matches.

use oxabl_lexer::{Kind, Token};

use super::keywords::{Phrase, PhraseHead, is_define_modifier};
use super::tokens::TokenStream;

/// Where the record names of a [`Context::Records`] come from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RecordsAfter {
    /// `DEFINE BUFFER b FOR`: tables and temp-tables.
    BufferFor,
    /// `DEFINE BUFFER b FOR TEMP-TABLE`: temp-tables.
    BufferForTempTable,
    /// `LIKE`: tables, temp-tables and buffers.
    Like,
    /// Every other record position: buffers, temp-tables and tables.
    Record,
}

/// Where a type name stands, which decides the types and data types offered.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TypeSlot {
    /// `AS` of a declaration or a parameter, and `RETURNS`: data types and
    /// all types. `field` is true in a temp-table `FIELD`, where `BLOB` and
    /// `CLOB` are valid.
    Declared { field: bool },
    /// The return type of a `METHOD` header: data types, `VOID` and all types.
    MethodReturn,
    /// `AS CLASS`, `CAST(x,` and `TYPE-OF(x,`: all types.
    Any,
    /// `CATCH e AS`: the classes and interfaces (`Progress.Lang.Error` is an
    /// interface), not the enums.
    Catch,
    /// `NEW`: the classes that are not abstract.
    New,
    /// `INHERITS`: the classes of a class header, the interfaces of an
    /// interface header.
    Inherits { interface: bool },
    /// `IMPLEMENTS`: the interfaces.
    Implements,
    /// `USING`: packages and types, written qualified.
    Using,
}

/// What the cursor needs: one row of the context table of
/// `docs/design/completion.md`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Context {
    /// `{&`: the preprocessor names.
    PreprocessorNames,
    /// `{` and digits in an include: its arguments.
    IncludeArguments,
    /// An unclosed `{`: include files.
    IncludeFiles,
    /// A receiver joined to `:`.
    Members,
    Records(RecordsAfter),
    /// A name joined to `.`: the fields of a record or the tables of a
    /// database. `qualifier` is the bytes of the name before the `.` (which
    /// can hold dots itself, as `shop.Customer`); `after_record` is true right
    /// after a record keyword (`FIND FIRST shop.`), where only a database
    /// name qualifies.
    Qualified {
        qualifier: (u32, u32),
        after_record: bool,
    },
    /// An expression in the `WHERE` of a record phrase.
    Where,
    /// After a complete `WHERE` condition: the options of the record phrase.
    PhraseOptions(Phrase),
    /// Right after the record name of a record phrase, before any option: the
    /// `OF` phrases that join it with another record.
    RecordOptions,
    /// The target of `RUN`.
    Run,
    /// A type name, and where it stands.
    Types(TypeSlot),
    /// After `DEFINE` and the modifiers it holds.
    DefineKeywords {
        modifiers: Vec<Kind>,
    },
    StatementStart,
    /// An expression. `target` is the token of the name an assignment writes,
    /// when the window is `name =`.
    Values {
        target: Option<usize>,
    },
}

impl Context {
    /// The cursor is inside a `{...}` reference, which the expansion replaced.
    pub(crate) fn in_reference(&self) -> bool {
        matches!(
            self,
            Context::PreprocessorNames | Context::IncludeArguments | Context::IncludeFiles
        )
    }

    /// Whether a client that asks because the person typed `trigger` gets a
    /// list here: each trigger character asks for the contexts it starts.
    pub(crate) fn takes_trigger(&self, trigger: char) -> bool {
        match trigger {
            ':' => *self == Context::Members,
            '.' => matches!(self, Context::Qualified { .. } | Context::Types(_)),
            '{' => matches!(self, Context::IncludeFiles | Context::IncludeArguments),
            '&' => *self == Context::PreprocessorNames,
            '/' => matches!(self, Context::Run | Context::IncludeFiles),
            _ => true,
        }
    }
}

/// The text around the cursor and what it asks for.
#[derive(Debug)]
pub(crate) struct Found {
    /// The word completion replaces: from its start up to the cursor.
    pub word_start: u32,
    /// The end of the word after the cursor.
    pub word_end: u32,
    /// The first byte of the statement window (the word start when the window
    /// is empty).
    pub window_start: u32,
    /// The window holds tokens and reaches the start of the text.
    pub reaches_start: bool,
    /// The window starts after an include reference. The reference is a
    /// boundary only when its expanded text ends a statement, which the
    /// engine checks.
    pub after_include: bool,
    /// The window starts after `THEN`, `ELSE` or `OTHERWISE`: the statement is
    /// the branch of another one.
    pub after_branch: bool,
    /// The context is a `WHERE` expression and the word is the first thing
    /// after the keyword: the place of the join conditions.
    pub after_where: bool,
    /// The index of the first token at or after the word.
    pub before: usize,
    pub context: Context,
}

impl Found {
    /// Whether the items of the context read the relations between tables.
    pub(crate) fn reads_relations(&self) -> bool {
        self.after_where || self.context == Context::RecordOptions
    }
}

/// A character of a word.
pub(crate) fn is_word_byte(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'#' | b'$' | b'%')
}

/// A character of a path: a word, `/`, `\` and `.`.
pub(super) fn is_path_byte(byte: u8) -> bool {
    is_word_byte(byte) || matches!(byte, b'/' | b'\\' | b'.')
}

/// What the text asks for at byte `cursor`. `None` when oxabl does not know:
/// a comment, a string, right after a statement end, a window that holds an
/// include or macro reference, or a position no row of the table names.
pub(crate) fn find(text: &str, tokens: &TokenStream<'_>, cursor: u32) -> Option<Found> {
    let bytes = text.as_bytes();
    let cursor_at = (cursor as usize).min(bytes.len());
    let mut start = cursor_at;
    while start > 0 && is_word_byte(bytes[start - 1]) {
        start -= 1;
    }
    // A name starts with neither `-` nor a digit.
    while start < cursor_at && (bytes[start] == b'-' || bytes[start].is_ascii_digit()) {
        start += 1;
    }
    let mut end = cursor_at;
    while end < bytes.len() && is_word_byte(bytes[end]) {
        end += 1;
    }
    let before =
        tokens.partition_point(|token| token.end as usize <= start && token.kind != Kind::Eof);
    let found = |context, window_start: u32, reaches_start| Found {
        word_start: start as u32,
        word_end: end as u32,
        window_start,
        reaches_start,
        after_include: false,
        after_branch: false,
        after_where: false,
        before,
        context,
    };

    // An include reference is not a statement, and the preprocessor reads it
    // in a string too.
    if let Some(open) = unclosed_brace(bytes, cursor_at)
        && !in_kind(tokens, open as u32, Kind::Comment)
    {
        let inside = &bytes[open + 1..cursor_at];
        let mut word_start = open + 1;
        let context = if inside.first() == Some(&b'&') {
            if !inside[1..].iter().all(|b| is_word_byte(*b)) {
                return None;
            }
            word_start += 1;
            Context::PreprocessorNames
        } else if !inside.is_empty() && inside.iter().all(u8::is_ascii_digit) {
            Context::IncludeArguments
        } else if inside.iter().all(|b| is_path_byte(*b)) {
            Context::IncludeFiles
        } else {
            // The arguments of an include reference.
            return None;
        };
        let mut end = cursor_at;
        while end < bytes.len() && is_path_byte(bytes[end]) {
            end += 1;
        }
        return Some(Found {
            word_start: word_start as u32,
            word_end: end as u32,
            ..found(context, open as u32, false)
        });
    }
    if inside_text(tokens, bytes, cursor) {
        return None;
    }

    // The character before the word.
    if start > 0 {
        match bytes[start - 1] {
            b':' => {
                let mut previous = tokens
                    .iter_to(before)
                    .rev()
                    .filter(|t| t.kind != Kind::Comment);
                let joined = previous
                    .next()
                    .filter(|t| t.kind == Kind::Colon && t.end as usize == start)
                    .and_then(|_| previous.next().map(|t| (t, previous.next())))
                    .filter(|(t, _)| t.end as usize + 1 == start);
                return match joined {
                    Some((t, before_it))
                        if matches!(
                            t.kind,
                            Kind::Identifier | Kind::RightParen | Kind::ThisObject
                        ) || ends_a_path(bytes, t, before_it)
                            || super::handles::system_handle(t.slice(text), t.kind).is_some() =>
                    {
                        Some(found(Context::Members, start as u32, false))
                    }
                    // `DO:` and its kind, or a colon on its own.
                    _ => None,
                };
            }
            b'.' => {
                let (context, window_start, reaches, after_include, word_from) =
                    qualified(text, tokens, start)?;
                let found = found(context, window_start, reaches);
                return Some(Found {
                    word_start: word_from.unwrap_or(found.word_start),
                    after_include,
                    ..found
                });
            }
            _ => {}
        }
    }

    let window = statement_window(text, tokens, before)?;
    let window_start = window
        .tokens
        .first()
        .map_or(start as u32, |at| tokens[*at].start);
    let reaches_start = !window.boundary && !window.tokens.is_empty();
    let context = classify(text, tokens, &window.tokens, start)?;
    if context == Context::Run {
        // The word of `RUN` is the whole path.
        let path_from = path_start(bytes, start);
        let mut end = cursor_at;
        while end < bytes.len()
            && (is_path_byte(bytes[end]) && bytes[end] != b'.'
                || bytes[end] == b'.' && bytes.get(end + 1).is_some_and(|b| is_word_byte(*b)))
        {
            end += 1;
        }
        return Some(Found {
            word_start: path_from as u32,
            word_end: end as u32,
            after_include: window.after_include,
            ..found(context, window_start, reaches_start)
        });
    }
    let after_where = context == Context::Where
        && window
            .tokens
            .last()
            .is_some_and(|at| tokens[*at].kind == Kind::KwWhere);
    Some(Found {
        after_branch: window.after_branch && window.tokens.is_empty(),
        after_include: window.after_include,
        after_where,
        ..found(context, window_start, reaches_start)
    })
}

/// Whether `token`, which a keyword spells (`Color`, `Message`), is the last
/// part of a dotted name or the name of a member: it touches a `.` or a `:`
/// on its left. `DO:` and `ELSE:` have neither.
fn ends_a_path(bytes: &[u8], token: &Token, before_it: Option<&Token>) -> bool {
    let word = &bytes[token.range()];
    !word.is_empty()
        && word.iter().all(|b| is_word_byte(*b))
        && word[0].is_ascii_alphabetic()
        && before_it
            .is_some_and(|t| matches!(t.kind, Kind::Period | Kind::Colon) && t.end == token.start)
}

/// The tokens of a statement window, from the statement start up to (not
/// with) token `before`.
struct Window {
    tokens: Vec<usize>,
    /// A statement end closes the window on the left; without one it reaches
    /// the start of the text.
    boundary: bool,
    /// The window starts after `THEN`, `ELSE` or `OTHERWISE`.
    after_branch: bool,
    /// An include reference closes the window on the left. The engine reads
    /// the expanded text to decide whether it is a statement end.
    after_include: bool,
}

/// Whether the token `at` is a `FRAME`, `BROWSE` or `STREAM` keyword that
/// ends the header of a `DO`, `REPEAT` or `FOR` block: it follows `WITH`,
/// `IN` or `DOWN`, so a `:` after its name closes the header (`DO WITH FRAME
/// f:`). Any other static-object keyword in a header (`DO WHILE QUERY q:`) is
/// part of an expression and takes members. An include or a macro in the
/// statement also gives true: oxabl cannot read it, so it takes no list.
pub(super) fn in_block_header(text: &str, tokens: &TokenStream<'_>, at: usize) -> bool {
    match statement_window(text, tokens, at) {
        None => true,
        // An include in the header makes the header unreadable, as before.
        Some(window) => {
            window.after_include
                || (window.tokens.first().is_some_and(|first| {
                    matches!(tokens[*first].kind, Kind::Do | Kind::Repeat | Kind::KwFor)
                }) && matches!(tokens[at].kind, Kind::Frame | Kind::Browse | Kind::Stream)
                    && window.tokens.last().is_some_and(|last| {
                        matches!(tokens[*last].kind, Kind::With | Kind::KwIn | Kind::Down)
                    }))
        }
    }
}

/// The statement window that ends before token `before`. `None` when it
/// holds a macro or argument reference: oxabl cannot read the statement as
/// the compiler sees it. An include reference ends the window on the left and
/// sets `after_include`: the engine reads the expanded text to decide whether
/// it is a statement boundary.
fn statement_window(text: &str, tokens: &TokenStream<'_>, before: usize) -> Option<Window> {
    let bytes = text.as_bytes();
    let mut window: Vec<usize> = Vec::new();
    let mut boundary = false;
    let mut after_branch = false;
    let mut after_include = false;
    let mut i = before;
    while i > 0 {
        i -= 1;
        let token = &tokens[i];
        match token.kind {
            Kind::Comment => continue,
            Kind::Period if !joined_both(bytes, token) => {
                boundary = true;
                break;
            }
            Kind::Colon if followed_by_space(bytes, token.end as usize) => {
                boundary = true;
                break;
            }
            Kind::Then | Kind::KwElse | Kind::Otherwise if !in_expression(tokens, i) => {
                boundary = true;
                after_branch = true;
                break;
            }
            Kind::IncludeReference => {
                boundary = true;
                after_include = true;
                break;
            }
            kind if is_directive(kind) => {
                // The window starts on the line after the directive. The end of
                // a `&SCOPED-DEFINE` line is a token of its own, which ends it.
                let line_end = if kind == Kind::PreprocEnd {
                    token.end as usize
                } else {
                    text[token.end as usize..]
                        .find('\n')
                        .map_or(text.len(), |at| token.end as usize + at + 1)
                };
                window.retain(|at| tokens[*at].start as usize >= line_end);
                boundary = true;
                break;
            }
            _ => window.push(i),
        }
    }
    window.reverse();
    if window.iter().any(|at| {
        matches!(
            tokens[*at].kind,
            Kind::IncludeReference | Kind::IncludeArgReference | Kind::Preprop
        )
    }) {
        return None;
    }
    Some(Window {
        tokens: window,
        boundary,
        after_branch,
        after_include,
    })
}

/// The context of a word after `name.`, whose word starts at `start`, the
/// start of its statement window, whether the window reaches the start of
/// the text, whether it starts after an include reference, and where the word
/// starts when it is not after the `.`: a type name is the whole dotted name,
/// a qualified name only what follows its last `.`. `None` when the text
/// before the `.` is not a name.
fn qualified(
    text: &str,
    tokens: &TokenStream<'_>,
    start: usize,
) -> Option<(Context, u32, bool, bool, Option<u32>)> {
    let bytes = text.as_bytes();
    let dot = start - 1;
    let mut from = dot;
    while from > 0 && (is_word_byte(bytes[from - 1]) || bytes[from - 1] == b'.') {
        from -= 1;
    }
    // A name starts with a letter or `_`, and has no empty part.
    let name = &text[from..dot];
    if !name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        || name.split('.').any(str::is_empty)
    {
        return None;
    }
    let before =
        tokens.partition_point(|token| token.end as usize <= from && token.kind != Kind::Eof);
    let window = statement_window(text, tokens, before)?;
    let window_start = window
        .tokens
        .first()
        .map_or(from as u32, |at| tokens[*at].start);
    let reaches_start = !window.boundary && !window.tokens.is_empty();
    let after_include = window.after_include;
    let classified = classify(text, tokens, &window.tokens, from);
    let from = from as u32;
    if let Some(Context::Types(slot)) = classified {
        return Some((
            Context::Types(slot),
            window_start,
            reaches_start,
            after_include,
            Some(from),
        ));
    }
    let after_record = matches!(
        classified,
        Some(Context::Records(after)) if after != RecordsAfter::Like
    );
    Some((
        Context::Qualified {
            qualifier: (from, dot as u32),
            after_record,
        },
        window_start,
        reaches_start,
        after_include,
        None,
    ))
}

/// The row of the context table that the window ends with.
fn classify(
    text: &str,
    tokens: &TokenStream<'_>,
    window: &[usize],
    word_start: usize,
) -> Option<Context> {
    let kinds: Vec<Kind> = window.iter().map(|at| tokens[*at].kind).collect();
    let n = kinds.len();
    let Some(&last) = kinds.last() else {
        return Some(Context::StatementStart);
    };
    let prev = n.checked_sub(2).map(|at| kinds[at]);
    let prev2 = n.checked_sub(3).map(|at| kinds[at]);
    let first = kinds[0];

    // `RUN` and its target, while the target is written.
    if first == Kind::Run {
        let path_start = path_start(text.as_bytes(), word_start);
        let target_from = window
            .get(1)
            .map_or(word_start, |at| tokens[*at].start as usize);
        return (path_start <= target_from && path_start > tokens[window[0]].end as usize)
            .then_some(Context::Run);
    }

    // `DEFINE` and its modifiers.
    if first == Kind::Define && kinds[1..].iter().all(|kind| is_define_modifier(*kind)) {
        return Some(Context::DefineKeywords {
            modifiers: kinds[1..].to_vec(),
        });
    }

    // Records.
    let records = match (prev2, prev, last) {
        (_, _, Kind::Find) => true,
        (
            _,
            Some(Kind::Find),
            Kind::First | Kind::Last | Kind::Next | Kind::Prev | Kind::Current,
        ) => true,
        (_, Some(Kind::KwFor), Kind::Each | Kind::First | Kind::Last) => true,
        (_, Some(Kind::Comma), Kind::Each | Kind::First | Kind::Last) => {
            matches!(first, Kind::KwFor | Kind::Open | Kind::Do | Kind::Repeat)
        }
        (_, Some(Kind::Preselect), Kind::Each | Kind::First | Kind::Last) => true,
        (_, Some(Kind::CanFind), Kind::LeftParen) => true,
        (Some(Kind::CanFind), Some(Kind::LeftParen), Kind::First | Kind::Last) => true,
        (_, _, Kind::Available | Kind::Of) => true,
        (_, None, Kind::Create | Kind::Delete | Kind::Release | Kind::Validate) => true,
        (_, None, Kind::BufferCopy | Kind::BufferCompare) => true,
        (_, _, Kind::To) => matches!(first, Kind::BufferCopy | Kind::BufferCompare),
        _ => false,
    };
    if last == Kind::KwFor && n == 1 {
        return Some(Context::Records(RecordsAfter::Record));
    }
    if last == Kind::KwFor {
        if first == Kind::Define && kinds.contains(&Kind::Buffer) {
            return Some(Context::Records(RecordsAfter::BufferFor));
        }
        if matches!(prev, Some(Kind::Do | Kind::Repeat)) {
            return Some(Context::Records(RecordsAfter::Record));
        }
    }
    if last == Kind::TempTable && prev == Some(Kind::KwFor) && first == Kind::Define {
        return Some(Context::Records(RecordsAfter::BufferForTempTable));
    }
    if last == Kind::Like {
        return Some(Context::Records(RecordsAfter::Like));
    }
    if records {
        return Some(Context::Records(RecordsAfter::Record));
    }

    // An expression in a WHERE.
    if let Some(at) = kinds.iter().rposition(|kind| *kind == Kind::KwWhere) {
        let record_phrase = matches!(
            first,
            Kind::Find | Kind::KwFor | Kind::Open | Kind::Preselect | Kind::Do | Kind::Repeat
        ) || kinds[..at].contains(&Kind::CanFind);
        if record_phrase && (at == n - 1 || opens_operand(last)) {
            return Some(Context::Where);
        }
        if let Some(phrase) = phrase_after_where(text, tokens, window, &kinds, at) {
            return Some(Context::PhraseOptions(phrase));
        }
    }

    // The record name of a record phrase, before any option.
    if record_phrase_name(&kinds) {
        return Some(Context::RecordOptions);
    }

    // Types.
    let is_word = |at: usize| {
        let part = tokens[window[at]].slice(text);
        !part.is_empty() && part.bytes().all(is_word_byte)
    };
    if let Some(slot) = type_slot(&kinds, is_word) {
        return Some(Context::Types(slot));
    }

    // An operator that needs a left operand and has none: the start of a
    // comment (`/*`, `//`) or of no statement.
    if n == 1 && opens_operand(last) && !is_prefix(last) {
        return None;
    }

    // An expression.
    let values = opens_operand(last)
        || matches!(last, Kind::KwIf | Kind::KwReturn | Kind::When | Kind::Then)
        || last == Kind::Comma && open_call(&kinds).is_some();
    if values {
        let target = (n == 2 && last == Kind::Equals && first == Kind::Identifier)
            .then(|| window[0])
            .or_else(|| {
                (n == 3
                    && first == Kind::Assign
                    && last == Kind::Equals
                    && kinds[1] == Kind::Identifier)
                    .then(|| window[1])
            });
        return Some(Context::Values { target });
    }

    at_item(&kinds).then_some(Context::Values { target: None })
}

/// Whether the window ends with the name of the record of a record phrase:
/// `FIND FIRST name`, `EACH name`, `FIRST name` of a query or `CAN-FIND(name`,
/// with a database qualifier when it has one.
fn record_phrase_name(kinds: &[Kind]) -> bool {
    let n = kinds.len();
    if kinds.last() != Some(&Kind::Identifier) {
        return false;
    }
    let qualified = n >= 3 && kinds[n - 2] == Kind::Period && kinds[n - 3] == Kind::Identifier;
    let opener = &kinds[..if qualified { n - 3 } else { n - 1 }];
    let Some(&last) = opener.last() else {
        return false;
    };
    let before = |back: usize| opener.len().checked_sub(back + 1).map(|at| opener[at]);
    match last {
        Kind::Find => true,
        Kind::First | Kind::Last | Kind::Next | Kind::Prev | Kind::Current => {
            matches!(before(1), Some(Kind::Find | Kind::KwFor | Kind::Preselect))
                || before(1) == Some(Kind::Comma)
                    && matches!(
                        opener[0],
                        Kind::KwFor | Kind::Open | Kind::Do | Kind::Repeat
                    )
                || before(1) == Some(Kind::LeftParen) && before(2) == Some(Kind::CanFind)
        }
        Kind::Each => {
            matches!(before(1), Some(Kind::KwFor | Kind::Preselect))
                || before(1) == Some(Kind::Comma)
                    && matches!(
                        opener[0],
                        Kind::KwFor | Kind::Open | Kind::Do | Kind::Repeat
                    )
        }
        Kind::LeftParen => before(1) == Some(Kind::CanFind),
        _ => false,
    }
}

/// Whether the word starts an item of a statement whose items are
/// expressions with no separator (`MESSAGE a b`, `DISPLAY x`,
/// `PUT UNFORMATTED x`). A word of a phrase (`VIEW-AS`, `WITH`, `FORMAT`) in
/// the window ends the list, so the tails of these statements stay as they are.
fn at_item(kinds: &[Kind]) -> bool {
    if !matches!(
        kinds[0],
        Kind::Message
            | Kind::Display
            | Kind::Put
            | Kind::Export
            | Kind::Update
            | Kind::Set
            | Kind::Enable
            | Kind::Assign
            | Kind::Form
    ) {
        return false;
    }
    let mut items = &kinds[1..];
    if let [Kind::Stream, Kind::Identifier, tail @ ..] = items {
        items = tail;
    }
    if let [Kind::Unformatted, tail @ ..] = items {
        items = tail;
    }
    let Some(last) = items.last() else {
        return true;
    };
    let mut depth = 0u32;
    for (at, kind) in items.iter().enumerate() {
        match kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => {
                let Some(open) = depth.checked_sub(1) else {
                    return false;
                };
                depth = open;
            }
            Kind::Comma if depth > 0 => {}
            kind if ends_operand(*kind) || opens_operand(*kind) => {}
            // A built-in function that a keyword spells (`STRING(x)`).
            _ if items.get(at + 1) == Some(&Kind::LeftParen) => {}
            _ => return false,
        }
    }
    depth == 0 && ends_operand(*last)
}

/// A token that ends an operand.
fn ends_operand(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Identifier
            | Kind::IntegerLiteral
            | Kind::BigIntLiteral
            | Kind::DecimalLiteral
            | Kind::DateLiteral
            | Kind::StringLiteral
            | Kind::KwTrue
            | Kind::KwFalse
            | Kind::Unknown
            | Kind::RightParen
    )
}

/// An option a record phrase or its statement takes once.
fn is_phrase_option(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::NoLock
            | Kind::ShareLock
            | Kind::ExclusiveLock
            | Kind::NoWait
            | Kind::NoError
            | Kind::NoPrefetch
    )
}

/// The statement that holds the `WHERE` at `at`, and the index where its
/// record phrases start (after `CAN-FIND(` for that one).
fn phrase_head(kinds: &[Kind], at: usize) -> Option<(PhraseHead, usize)> {
    match open_call(kinds) {
        Some(open) if open > 0 && kinds[open - 1] == Kind::CanFind => {
            Some((PhraseHead::CanFind, (open < at).then_some(open + 1)?))
        }
        Some(_) => None,
        None => {
            let head = match kinds[0] {
                _ if kinds.contains(&Kind::Preselect) => PhraseHead::Preselect,
                Kind::Find => PhraseHead::Find,
                Kind::KwFor => PhraseHead::For,
                Kind::Open => PhraseHead::OpenQuery,
                _ => return None,
            };
            Some((head, 0))
        }
    }
}

/// The record phrase of the `WHERE` at `at` when its condition is complete
/// at the end of the window: the last token ends an operand or is an option
/// the phrase already holds.
fn phrase_after_where(
    text: &str,
    tokens: &TokenStream<'_>,
    window: &[usize],
    kinds: &[Kind],
    at: usize,
) -> Option<Phrase> {
    let last = kinds[kinds.len() - 1];
    if !(ends_operand(last) || is_phrase_option(last)) || open_call(&kinds[at..]).is_some() {
        return None;
    }
    let (head, from) = phrase_head(kinds, at)?;
    // The phrase starts after the last comma before its `WHERE`.
    let mut depth = 0i32;
    let mut start = from;
    for index in (from..at).rev() {
        match kinds[index] {
            Kind::RightParen => depth += 1,
            Kind::LeftParen => depth -= 1,
            Kind::Comma if depth == 0 => {
                start = index + 1;
                break;
            }
            _ => {}
        }
    }
    let phrase_kinds = &kinds[start..];
    let tail = &phrase_kinds[at - start..];
    if tail.contains(&Kind::By) {
        return None;
    }
    let has = |kind: Kind| phrase_kinds.contains(&kind);
    let spelled = |word: &str| {
        window[start..].iter().any(|index| {
            let token = &tokens[*index];
            token.kind == Kind::Identifier && text[token.range()].eq_ignore_ascii_case(word)
        })
    };
    Some(Phrase {
        head,
        condition_open: !tail
            .iter()
            .any(|kind| is_phrase_option(*kind) || *kind == Kind::UseIndex),
        first_record: start == from,
        lock: has(Kind::NoLock) || has(Kind::ShareLock) || has(Kind::ExclusiveLock),
        no_wait: has(Kind::NoWait),
        no_error: has(Kind::NoError),
        no_prefetch: has(Kind::NoPrefetch),
        use_index: has(Kind::UseIndex),
        of: has(Kind::Of),
        outer_join: spelled("OUTER-JOIN"),
        indexed_reposition: spelled("INDEXED-REPOSITION"),
        max_rows: spelled("MAX-ROWS"),
    })
}

/// The type position that the window ends with, if it does. `is_word` says
/// whether the token at an index of `kinds` is spelled as a word, whatever its
/// kind: a package or class name can lex as a keyword.
fn type_slot(kinds: &[Kind], is_word: impl Fn(usize) -> bool) -> Option<TypeSlot> {
    let last = *kinds.last()?;
    let prev = kinds.len().checked_sub(2).map(|at| kinds[at]);
    let first = kinds[0];
    let interface = first == Kind::Interface;
    Some(match last {
        // `NEW` after `IF`, `NOT`, `AND`, `OR`, `WHEN` or `WHERE` is the record
        // function (`IF NEW customer`).
        Kind::New
            if !matches!(
                prev,
                Some(Kind::KwIf | Kind::Not | Kind::And | Kind::Or | Kind::When | Kind::KwWhere)
            ) =>
        {
            TypeSlot::New
        }
        // The `USING` phrase of `FIND` and `BUFFER-COPY` is not a type slot.
        Kind::Using if kinds.len() == 1 => TypeSlot::Using,
        Kind::Inherits => TypeSlot::Inherits { interface },
        Kind::Implements => TypeSlot::Implements,
        Kind::Returns => TypeSlot::Declared { field: false },
        Kind::KwAs => match first {
            Kind::Catch => TypeSlot::Catch,
            Kind::Define | Kind::Function | Kind::Procedure | Kind::Method | Kind::Constructor => {
                TypeSlot::Declared {
                    field: kinds.contains(&Kind::Field),
                }
            }
            _ => TypeSlot::Any,
        },
        Kind::Class if matches!(prev, Some(Kind::KwAs | Kind::Returns)) => TypeSlot::Any,
        Kind::Comma => return comma_slot(kinds, interface, is_word),
        _ if first == Kind::Method && kinds[1..].iter().all(|kind| is_method_modifier(*kind)) => {
            TypeSlot::MethodReturn
        }
        _ => return None,
    })
}

/// A `,` in a list of types: after `IMPLEMENTS` or, in an interface header,
/// after `INHERITS`; or in `CAST(x,` and `TYPE-OF(x,`.
fn comma_slot(
    kinds: &[Kind],
    interface: bool,
    is_word: impl Fn(usize) -> bool,
) -> Option<TypeSlot> {
    let head = kinds
        .iter()
        .rposition(|k| matches!(k, Kind::Implements | Kind::Inherits));
    if let Some(at) = head {
        let list = kinds[at];
        let only_names = (at..kinds.len())
            .all(|i| matches!(kinds[i], Kind::Comma | Kind::Period) || i == at || is_word(i));
        if only_names && (list == Kind::Implements || interface) {
            return Some(if list == Kind::Implements {
                TypeSlot::Implements
            } else {
                TypeSlot::Inherits { interface: true }
            });
        }
    }
    let open = open_call(kinds)?;
    (open > 0 && matches!(kinds[open - 1], Kind::Cast | Kind::TypeOf)).then_some(TypeSlot::Any)
}

/// The index of the innermost `(` of the window that is not closed.
fn open_call(kinds: &[Kind]) -> Option<usize> {
    let mut depth = 0i32;
    for (at, kind) in kinds.iter().enumerate().rev() {
        match kind {
            Kind::RightParen => depth += 1,
            Kind::LeftParen if depth == 0 => return Some(at),
            Kind::LeftParen => depth -= 1,
            _ => {}
        }
    }
    None
}

/// A token after which an operand comes.
fn opens_operand(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Equals
            | Kind::Plus
            | Kind::Add
            | Kind::Minus
            | Kind::Star
            | Kind::Slash
            | Kind::LessThan
            | Kind::GreaterThan
            | Kind::GreaterThanOrEqual
            | Kind::LessThanOrEqual
            | Kind::NotEqual
            | Kind::PlusEquals
            | Kind::MinusEquals
            | Kind::StarEquals
            | Kind::SlashEquals
            | Kind::Eq
            | Kind::Ne
            | Kind::Lt
            | Kind::Le
            | Kind::Gt
            | Kind::Ge
            | Kind::Begins
            | Kind::Matches
            | Kind::Contains
            | Kind::Modulo
            | Kind::And
            | Kind::Or
            | Kind::Not
            | Kind::LeftParen
            | Kind::KwWhere
    )
}

/// An operator that can stand before its only operand.
fn is_prefix(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Minus | Kind::Plus | Kind::Add | Kind::Not | Kind::LeftParen
    )
}

fn is_method_modifier(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Private
            | Kind::Protected
            | Kind::Public
            | Kind::PackagePrivate
            | Kind::PackageProtected
            | Kind::KwStatic
            | Kind::Abstract
            | Kind::Override
            | Kind::Final
    )
}

pub(super) fn is_directive(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::PreprocIf
            | Kind::PreprocThen
            | Kind::PreprocElse
            | Kind::PreprocElseif
            | Kind::PreprocEndif
            | Kind::PreprocGlobalDefine
            | Kind::PreprocScopedDefine
            | Kind::PreprocUndefine
            | Kind::PreprocMessage
            | Kind::PreprocWebstream
            | Kind::PreprocEnd
    )
}

/// The start of the path that ends at `word_start`: the word with the `/`,
/// `\` and `.` parts before it.
fn path_start(bytes: &[u8], word_start: usize) -> usize {
    let mut start = word_start;
    while start > 0
        && (is_word_byte(bytes[start - 1]) || matches!(bytes[start - 1], b'/' | b'\\' | b'.'))
    {
        start -= 1;
    }
    start
}

/// A period inside a name, as in `Customer.Name` or `pkg.Class`.
fn joined_both(bytes: &[u8], token: &Token) -> bool {
    token.start > 0
        && is_word_byte(bytes[token.start as usize - 1])
        && bytes
            .get(token.end as usize)
            .is_some_and(|b| is_word_byte(*b))
}

/// Whether whitespace, a comment or the end of the text comes at `at`.
fn followed_by_space(bytes: &[u8], at: usize) -> bool {
    match bytes.get(at) {
        None => true,
        Some(b) if b.is_ascii_whitespace() => true,
        Some(b'/') => matches!(bytes.get(at + 1), Some(b'*' | b'/')),
        _ => false,
    }
}

/// Whether the `THEN` or `ELSE` at `at` belongs to an `IF` that is an
/// expression (`x = IF a THEN b ELSE c`), not a statement.
fn in_expression(tokens: &TokenStream<'_>, at: usize) -> bool {
    let mut depth = 0usize;
    let mut i = at;
    while i > 0 {
        i -= 1;
        match tokens[i].kind {
            Kind::Comment => continue,
            Kind::Then | Kind::KwElse => depth += 1,
            Kind::KwIf if depth > 0 => depth -= 1,
            Kind::KwIf => {
                let before = tokens.iter_to(i).rev().find(|t| t.kind != Kind::Comment);
                return before.is_some_and(|t| {
                    opens_operand(t.kind) || matches!(t.kind, Kind::Comma | Kind::KwReturn)
                });
            }
            Kind::Period | Kind::Colon => return false,
            _ => {}
        }
    }
    false
}

/// The `{` before the cursor on its line that no `}` closes.
fn unclosed_brace(bytes: &[u8], cursor: usize) -> Option<usize> {
    let mut at = cursor;
    while at > 0 {
        at -= 1;
        match bytes[at] {
            b'}' | b'\n' => return None,
            b'{' => return Some(at),
            _ => {}
        }
    }
    None
}

/// Whether byte `at` is inside a token of `kind`.
fn in_kind(tokens: &TokenStream<'_>, at: u32, kind: Kind) -> bool {
    let index = tokens.partition_point(|token| token.start <= at);
    index > 0 && {
        let token = &tokens[index - 1];
        token.kind == kind && at < token.end
    }
}

/// Whether the cursor is inside a comment or a string: after its first byte,
/// and before its end or at the end of one that is not closed.
fn inside_text(tokens: &TokenStream<'_>, bytes: &[u8], cursor: u32) -> bool {
    let index = tokens.partition_point(|token| token.start < cursor);
    if index == 0 {
        return false;
    }
    let token = &tokens[index - 1];
    let body = &bytes[token.range()];
    // A comment that is not closed lexes as one invalid token.
    let open_comment = token.kind == Kind::Invalid && body.starts_with(b"/*");
    if !(matches!(token.kind, Kind::Comment | Kind::StringLiteral) || open_comment)
        || cursor > token.end
    {
        return false;
    }
    if cursor < token.end || open_comment {
        return true;
    }
    match token.kind {
        Kind::Comment => body.starts_with(b"//") || !(body.len() >= 4 && body.ends_with(b"*/")),
        _ => {
            let quote = body[0];
            body.len() < 2 || body.last() != Some(&quote)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn context(source: &str) -> Option<Context> {
        let at = source.find('|').expect("a cursor");
        let text = source.replacen('|', "", 1);
        let tokens = oxabl_lexer::tokenize(&text);
        find(&text, &TokenStream::from_slice(&tokens), at as u32).map(|found| found.context)
    }

    fn phrase(source: &str) -> Phrase {
        match context(source) {
            Some(Context::PhraseOptions(phrase)) => phrase,
            other => panic!("{source}: {other:?}"),
        }
    }

    fn found(source: &str) -> Option<Found> {
        let at = source.find('|').expect("a cursor");
        let text = source.replacen('|', "", 1);
        let tokens = oxabl_lexer::tokenize(&text);
        find(&text, &TokenStream::from_slice(&tokens), at as u32)
    }

    #[test]
    fn the_record_name_of_a_phrase_is_followed_by_its_options() {
        for source in [
            "FIND FIRST c |",
            "FIND c |",
            "FIND LAST shop.c |",
            "FOR EACH c |",
            "FOR EACH a NO-LOCK, EACH c |",
            "FOR EACH a NO-LOCK, FIRST c |",
            "OPEN QUERY q FOR EACH a NO-LOCK, EACH c |",
            "DO PRESELECT EACH c |",
            "IF CAN-FIND(FIRST c |",
            "IF CAN-FIND(c |",
        ] {
            assert_eq!(context(source), Some(Context::RecordOptions), "{source}");
        }
    }

    #[test]
    fn no_option_follows_a_name_that_is_not_the_record_of_a_phrase() {
        for source in [
            "FOR EACH c|",
            "FOR EACH c NO-LOCK |",
            "FOR EACH c WHERE c.x = 1 |",
            "DEFINE BUFFER b FOR c |",
            "BUFFER-COPY c |",
            "DISPLAY c |",
            "FIND FIRST |",
        ] {
            assert_ne!(context(source), Some(Context::RecordOptions), "{source}");
        }
    }

    #[test]
    fn the_place_of_the_join_conditions_is_the_word_right_after_where() {
        assert!(found("FOR EACH a, EACH b WHERE |").unwrap().after_where);
        assert!(found("FIND FIRST b WHERE x|").unwrap().after_where);
        assert!(!found("FIND FIRST b WHERE b.x = |").unwrap().after_where);
        assert!(
            !found("FIND FIRST b WHERE b.x = 1 AND |")
                .unwrap()
                .after_where
        );
        assert!(!found("FOR EACH a |").unwrap().after_where);
    }

    #[test]
    fn the_relations_are_read_at_both_places_and_nowhere_else() {
        for (source, reads) in [
            ("FOR EACH a, EACH b WHERE |", true),
            ("FOR EACH a, EACH b |", true),
            ("FOR EACH a, EACH b WHERE b.x = |", false),
            ("DISPLAY |", false),
        ] {
            let found = found(source).expect(source);
            assert_eq!(found.reads_relations(), reads, "{source}");
        }
    }

    #[test]
    fn the_start_of_an_item_is_a_value() {
        let values = Some(Context::Values { target: None });
        for source in [
            "MESSAGE dRu|",
            "MESSAGE iCount dRu|",
            "MESSAGE \"a\" dRu|",
            "MESSAGE STRING(x, 1) dRu|",
            "DISPLAY dRu|",
            "DISPLAY STREAM s x dRu|",
            "DISPLAY x\n  dRu|",
            "PUT dRu|",
            "PUT UNFORMATTED x dRu|",
            "PUT STREAM s dRu|",
            "EXPORT x dRu|",
            "UPDATE x dRu|",
            "SET x dRu|",
            "ENABLE x dRu|",
            "FORM x dRu|",
            "ASSIGN dRu|",
            "ASSIGN x = 1 dRu|",
            "IF a THEN MESSAGE dRu|",
        ] {
            assert_eq!(context(source), values, "{source}");
        }
    }

    #[test]
    fn a_phrase_of_an_item_statement_ends_the_list_of_items() {
        for source in [
            "MESSAGE x VIEW-AS ALERT-BOX dRu|",
            "MESSAGE x VIEW-AS ALERT-BOX BUTTONS dRu|",
            "MESSAGE x SKIP dRu|",
            "DISPLAY x WITH FRAME f dRu|",
            "DISPLAY x WITH dRu|",
            "DISPLAY x FORMAT dRu|",
            "DISPLAY x, dRu|",
            "DISPLAY STREAM dRu|",
            "PUBLISH dRu|",
        ] {
            assert_eq!(context(source), None, "{source}");
        }
    }

    #[test]
    fn a_complete_where_condition_asks_for_the_phrase_options() {
        let find = phrase("FIND FIRST c WHERE c.x = 1 |");
        assert_eq!(find.head, PhraseHead::Find);
        assert!(find.condition_open && find.first_record && !find.lock);
        assert_eq!(
            phrase("FOR EACH c WHERE c.x = \"a\" |").head,
            PhraseHead::For
        );
        assert_eq!(
            phrase("FOR EACH c WHERE c.n > f(1, 2) |").head,
            PhraseHead::For
        );
        assert_eq!(
            phrase("OPEN QUERY q FOR EACH c WHERE c.x = y |").head,
            PhraseHead::OpenQuery
        );
        assert_eq!(
            phrase("IF CAN-FIND(FIRST c WHERE c.x = 1 |").head,
            PhraseHead::CanFind
        );
        let second = phrase("FOR EACH a WHERE a.x = 1 NO-LOCK, EACH b WHERE b.y = 2 |");
        assert!(!second.first_record && !second.lock);
        let locked = phrase("FIND c WHERE c.x = 1 NO-LOCK |");
        assert!(locked.lock && !locked.condition_open);
        let kept = phrase("FIND c WHERE c.x = 1 NO-ERROR |");
        assert!(kept.no_error);
        assert!(phrase("FIND c EXCLUSIVE-LOCK WHERE c.x = 1 |").lock);
    }

    #[test]
    fn do_for_and_repeat_for_take_no_where() {
        assert_eq!(context("DO FOR c WHERE c.x = 1 |"), None);
        assert_eq!(context("REPEAT FOR c WHERE c.x = 1 |"), None);
    }

    #[test]
    fn an_open_where_condition_stays_in_where() {
        assert_eq!(context("FIND FIRST c WHERE c.x = |"), Some(Context::Where));
        assert_eq!(
            context("FIND FIRST c WHERE c.x = 1 AND |"),
            Some(Context::Where)
        );
        assert_eq!(context("FIND FIRST c WHERE (c.x = 1 |"), None);
        assert_eq!(context("FIND FIRST c WHERE f(c.x |"), None);
        assert_eq!(context("FIND FIRST c WHERE c.x = 1 USE-INDEX |"), None);
        assert_eq!(context("FOR EACH c WHERE c.x = 1 BY c.y |"), None);
        assert_eq!(context("IF CAN-FIND(c WHERE c.x = 1) |"), None);
    }

    #[test]
    fn the_rows_of_the_table() {
        use Context::*;
        assert_eq!(context("|"), Some(StatementStart));
        assert_eq!(context("x = 1.\nfi|"), Some(StatementStart));
        assert_eq!(context("DO:\n  fi|"), Some(StatementStart));
        assert_eq!(context("IF x THEN fi|"), Some(StatementStart));
        assert_eq!(context("DEF |"), Some(DefineKeywords { modifiers: vec![] }));
        assert_eq!(
            context("DEFINE NEW SHARED va|"),
            Some(DefineKeywords {
                modifiers: vec![Kind::New, Kind::Shared]
            })
        );
        assert_eq!(context("FIND FIRST |"), Some(Records(RecordsAfter::Record)));
        assert_eq!(context("for each Cu|"), Some(Records(RecordsAfter::Record)));
        assert_eq!(
            context("DEFINE BUFFER b FOR |"),
            Some(Records(RecordsAfter::BufferFor))
        );
        assert_eq!(
            context("DEFINE BUFFER b FOR TEMP-TABLE |"),
            Some(Records(RecordsAfter::BufferForTempTable))
        );
        assert_eq!(
            context("x = Customer.|"),
            Some(Qualified {
                qualifier: (4, 12),
                after_record: false
            })
        );
        assert_eq!(
            context("FIND FIRST shop.|"),
            Some(Qualified {
                qualifier: (11, 15),
                after_record: true
            })
        );
        assert_eq!(
            context("DISPLAY shop.Customer.Na|"),
            Some(Qualified {
                qualifier: (8, 21),
                after_record: false
            })
        );
        assert_eq!(context("obj:|"), Some(Members));
        assert_eq!(context("FIND FIRST c WHERE |"), Some(Where));
        assert_eq!(context("FIND FIRST c WHERE c.x = |"), Some(Where));
        assert_eq!(context("RUN |"), Some(Run));
        assert_eq!(context("RUN util/he|"), Some(Run));
        assert_eq!(context("RUN x IN |"), None);
        assert_eq!(
            context("DEFINE VARIABLE x AS |"),
            Some(Types(TypeSlot::Declared { field: false }))
        );
        assert_eq!(context("x = NEW |"), Some(Types(TypeSlot::New)));
        assert_eq!(
            context("METHOD PUBLIC |"),
            Some(Types(TypeSlot::MethodReturn))
        );
        assert_eq!(context("x = |"), Some(Values { target: Some(0) }));
        assert_eq!(context("x = y + |"), Some(Values { target: None }));
        assert_eq!(context("x = IF a THEN |"), Some(Values { target: None }));
        assert_eq!(context("RETURN |"), Some(Values { target: None }));
        assert_eq!(context("{&na|"), Some(PreprocessorNames));
        assert_eq!(context("{1|"), Some(IncludeArguments));
        assert_eq!(context("{inc/|"), Some(IncludeFiles));
        assert_eq!(context("MESSAGE \"{&na|"), Some(PreprocessorNames));
    }

    fn slot(source: &str) -> Option<TypeSlot> {
        match context(source) {
            Some(Context::Types(slot)) => Some(slot),
            _ => None,
        }
    }

    #[test]
    fn each_type_position_has_its_slot() {
        use TypeSlot::*;
        let declared = Declared { field: false };
        assert_eq!(slot("DEFINE VARIABLE x AS |"), Some(declared));
        assert_eq!(slot("DEFINE VARIABLE x AS CLASS |"), Some(Any));
        assert_eq!(
            slot("DEFINE TEMP-TABLE t FIELD f AS |"),
            Some(Declared { field: true })
        );
        assert_eq!(
            slot("PROCEDURE p:\n  DEFINE INPUT PARAMETER n AS |"),
            Some(declared)
        );
        assert_eq!(slot("FUNCTION f RETURNS |"), Some(declared));
        assert_eq!(slot("FUNCTION f RETURNS CLASS |"), Some(Any));
        assert_eq!(slot("FUNCTION f (INPUT n AS |"), Some(declared));
        assert_eq!(slot("METHOD PUBLIC VOID m(INPUT n AS |"), Some(declared));
        assert_eq!(slot("METHOD PUBLIC STATIC |"), Some(MethodReturn));
        assert_eq!(slot("METHOD PUBLIC VOID |"), None, "the name of the method");
        assert_eq!(slot("CATCH e AS |"), Some(Catch));
        assert_eq!(slot("x = CAST(y, |"), Some(Any));
        assert_eq!(slot("IF TYPE-OF(y, |"), Some(Any));
        assert_eq!(slot("x = NEW |"), Some(New));
        assert_eq!(
            slot("CLASS a.B INHERITS |"),
            Some(Inherits { interface: false })
        );
        assert_eq!(
            slot("INTERFACE a.B INHERITS |"),
            Some(Inherits { interface: true })
        );
        assert_eq!(
            slot("INTERFACE a.B INHERITS c.D, |"),
            Some(Inherits { interface: true })
        );
        assert_eq!(slot("CLASS a.B INHERITS c.D, |"), None, "one parent class");
        assert_eq!(slot("CLASS a.B IMPLEMENTS |"), Some(Implements));
        assert_eq!(slot("CLASS a.B IMPLEMENTS c.D, |"), Some(Implements));
        assert_eq!(
            slot("CLASS a.B IMPLEMENTS app.query.D, |"),
            Some(Implements),
            "a package that lexes as a keyword"
        );
        assert_eq!(
            slot("INTERFACE a.B INHERITS app.table.D, |"),
            Some(Inherits { interface: true })
        );
        assert_eq!(slot("USING |"), Some(Using));
        assert_eq!(slot("MESSAGE foo, |"), None);
    }

    #[test]
    fn a_using_phrase_and_the_new_record_function_are_no_type_slots() {
        // The `USING` phrase of `FIND` and `BUFFER-COPY` is followed by fields.
        assert_eq!(slot("FIND FIRST customer USING |"), None);
        assert_eq!(slot("BUFFER-COPY customer USING |"), None);
        // `NEW` after a condition keyword is the record function.
        for source in [
            "IF NEW |",
            "IF NOT NEW |",
            "IF a AND NEW |",
            "IF a OR NEW |",
            "FIND FIRST c WHERE NEW |",
        ] {
            assert_eq!(slot(source), None, "{source}");
        }
        assert_eq!(slot("x = IF a THEN NEW |"), Some(TypeSlot::New));
        assert_eq!(slot("RETURN NEW |"), Some(TypeSlot::New));
        assert_eq!(slot("foo(NEW |"), Some(TypeSlot::New));
    }

    #[test]
    fn a_qualified_field_after_the_using_phrase_is_a_qualified_name() {
        let found = |source: &str| {
            let at = source.find('|').expect("a cursor");
            let text = source.replacen('|', "", 1);
            let tokens = oxabl_lexer::tokenize(&text);
            find(&text, &TokenStream::from_slice(&tokens), at as u32).map(|f| f.context)
        };
        for source in [
            "FIND FIRST customer USING customer.|",
            "BUFFER-COPY customer USING customer.| TO b.",
        ] {
            assert!(
                matches!(found(source), Some(Context::Qualified { .. })),
                "{source}: {:?}",
                found(source)
            );
        }
        assert_eq!(
            found("USING app.|"),
            Some(Context::Types(TypeSlot::Using)),
            "a `USING` statement is a type slot"
        );
    }

    #[test]
    fn the_word_of_a_type_is_its_whole_dotted_name() {
        let start = |source: &str| {
            let at = source.find('|').expect("a cursor");
            let text = source.replacen('|', "", 1);
            let tokens = oxabl_lexer::tokenize(&text);
            find(&text, &TokenStream::from_slice(&tokens), at as u32)
                .map(|found| (found.context, found.word_start))
        };
        use Context::Types;
        assert_eq!(start("x = NEW app.Ut|"), Some((Types(TypeSlot::New), 8)));
        assert_eq!(start("x = NEW app.|"), Some((Types(TypeSlot::New), 8)));
        assert_eq!(
            start("USING app.shapes.|"),
            Some((Types(TypeSlot::Using), 6))
        );
        // A qualified name is only what follows its last `.`.
        assert_eq!(start("x = Customer.Na|").map(|(_, at)| at), Some(13));
        assert_eq!(
            start("DEFINE VARIABLE x AS CHARACTER.|").map(|(context, _)| context),
            Some(Types(TypeSlot::Declared { field: false })),
            "the collector gives null for a dotted word that holds no type"
        );
    }

    #[test]
    fn the_window_after_a_define_line_starts_on_the_next_line() {
        assert_eq!(
            slot("&SCOPED-DEFINE k 1\nDEFINE VARIABLE o AS |"),
            Some(TypeSlot::Declared { field: false })
        );
        assert_eq!(
            slot("&GLOBAL-DEFINE k 1\n&SCOPED-DEFINE j 2\nx = NEW |"),
            Some(TypeSlot::New)
        );
        assert_eq!(
            context("&SCOPED-DEFINE k 1\n|"),
            Some(Context::StatementStart)
        );
    }

    #[test]
    fn an_include_reference_is_a_possible_statement_boundary() {
        let f = found("{inc.i}\nfo|").expect("a context");
        assert_eq!(f.context, Context::StatementStart);
        assert!(f.after_include);
        assert!(!f.reaches_start);
        assert_eq!(f.window_start, 8);

        let f = found("{inc.i}\nDEFINE |").expect("a context");
        assert_eq!(f.context, Context::DefineKeywords { modifiers: vec![] });
        assert!(f.after_include);

        let f = found("{inc.i}\nFIND FIRST |").expect("a context");
        assert_eq!(f.context, Context::Records(RecordsAfter::Record));
        assert!(f.after_include);

        let f = found("{inc.i}\nFIND FIRST shop.|").expect("a context");
        assert_eq!(
            f.context,
            Context::Qualified {
                qualifier: (19, 23),
                after_record: true
            }
        );
        assert!(f.after_include);
    }

    #[test]
    fn an_include_in_a_block_header_keeps_it_unreadable() {
        let text = "DO {inc.i} WITH FRAME f:";
        let tokens = oxabl_lexer::tokenize(text);
        let at = tokens
            .iter()
            .position(|token| token.kind == Kind::Identifier && token.slice(text) == "f")
            .expect("the frame name");
        assert!(in_block_header(text, &TokenStream::from_slice(&tokens), at));
    }

    #[test]
    fn a_branch_of_then_else_or_otherwise_is_marked() {
        let after = |source: &str| {
            let at = source.find('|').expect("a cursor");
            let text = source.replacen('|', "", 1);
            let tokens = oxabl_lexer::tokenize(&text);
            find(&text, &TokenStream::from_slice(&tokens), at as u32)
                .map(|found| found.after_branch)
        };
        assert_eq!(after("IF x THEN |"), Some(true));
        assert_eq!(after("IF x THEN y = 1. ELSE |"), Some(true));
        assert_eq!(after("x = 1.\n|"), Some(false));
        assert_eq!(after("IF x THEN DO:\n|"), Some(false));
    }

    #[test]
    fn a_trigger_character_asks_for_the_contexts_it_starts() {
        assert!(Context::Members.takes_trigger(':'));
        assert!(!Context::StatementStart.takes_trigger('/'));
        assert!(!(Context::Values { target: None }).takes_trigger('/'));
        assert!(Context::Run.takes_trigger('/'));
        assert!(!Context::StatementStart.takes_trigger('.'));
        assert!(Context::StatementStart.takes_trigger('a'));
        assert!(Context::Types(TypeSlot::New).takes_trigger('.'));
        assert!(!Context::Types(TypeSlot::New).takes_trigger(':'));
        assert!(!Context::Types(TypeSlot::New).takes_trigger('/'));
    }

    #[test]
    fn no_context_where_oxabl_does_not_know() {
        assert_eq!(context("/* fi| */"), None);
        assert_eq!(context("// fi|"), None);
        assert_eq!(context("/* fi|"), None);
        assert_eq!(context("MESSAGE \"fi|\"."), None);
        assert_eq!(context("FIND FIRST x NO-LOCK |"), None);
        assert_eq!(context("x = x |"), None);
        assert_eq!(context("MESSAGE \"a\".|"), None);
        assert_eq!(context("DO:|\nEND."), None);
        assert_eq!(context("x = {&y} + |"), None);
        assert_eq!(context("x = 1.\n/|"), None, "the start of a comment");
        assert_eq!(context("x = 1.|"), None, "a number is no qualifier");
        assert_eq!(
            context("{inc/x.i arg|"),
            None,
            "the arguments of an include"
        );
        assert_eq!(context("x = 1.\n*|"), None);
        assert_eq!(context("x = -|"), Some(Context::Values { target: None }));
    }
}
