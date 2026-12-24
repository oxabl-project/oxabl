//! The token hash of a file: what its text says to the analysis, without its
//! comments and without the amount of its white space.
//!
//! Two texts with one token hash give one analysis, so an edit that keeps the
//! token hash of a file does not analyse again what read it: the nodes of
//! `oxabl build` (`docs/design/build-tool/store.md`, "Token hashes") and the
//! kept parts of the daemon's workspace pass (`docs/design/workspace-pass.md`,
//! "Token-equal edits"). The hash covers the kind and the bytes of each token,
//! the number of line ends between two tokens and whether they touch, and
//! whether the text holds a character that [`is_not_text`]. It drops
//! a comment only where the preprocessor and the lexer cannot read its text,
//! and it keeps every byte of a directive line. A text that the preprocessor
//! could read differently from its tokens has no token hash: [`token_hash`]
//! gives `None`, and every edit of such a file analyses again what read it.

use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_workspace::PreprocessorConfig;

/// The context of the key that a token hash is made with.
const CONTEXT: &str = "oxabl 2026-12 token hash v1";

/// What each piece of the hash starts with.
const TAG_TOKEN: u8 = 1;
const TAG_GAP: u8 = 2;
const TAG_RAW_GAP: u8 = 3;
const TAG_DIRECTIVE: u8 = 4;
const TAG_END: u8 = 5;

/// The key of the token hashes of one analysis identity. A token hash made
/// under another identity (another binary, another encoding) never equals one
/// made under this identity, so a stored hash is compared only with a hash
/// that the same lexer made from the same decoding.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TokenKey([u8; 32]);

impl TokenKey {
    pub fn new(identity: &[u8; 32]) -> Self {
        TokenKey(blake3::derive_key(CONTEXT, identity))
    }
}

/// Whether `raw` holds a byte that may mark encrypted source: a control byte
/// other than tab, line feed and carriage return, anywhere in the file. A text
/// with one has no token hash, because the analysis may read it as encrypted.
pub fn may_hide_text(raw: &[u8]) -> bool {
    raw.iter()
        .any(|&byte| byte < 0x20 && !matches!(byte, b'\t' | b'\n' | b'\r'))
}

/// Whether `c` in a decoded text is not source text: a byte that did not
/// decode, or a control character that no layout uses. The class signature of
/// `oxabl build` refuses a text that holds one, also in a comment.
pub fn is_not_text(c: char) -> bool {
    c == char::REPLACEMENT_CHARACTER
        || (c.is_ascii_control() && !matches!(c, '\t' | '\n' | '\r' | '\x0c'))
}

/// The token hash of `text`, the decoded text of a file, or `None` when its
/// analysis may depend on more than its tokens.
pub fn token_hash(key: &TokenKey, text: &str) -> Option<[u8; 32]> {
    if u32::try_from(text.len()).is_err() {
        return None;
    }
    if contains_ignoring_case(text.as_bytes(), b"line-number") {
        return None;
    }
    let tokens = tokenize(text);
    assert!(tokens.last().is_some_and(|t| t.kind == Kind::Eof));
    for token in &tokens {
        if !token_is_clean(text, *token) {
            return None;
        }
    }
    if !references_stand_apart(text, &tokens) {
        return None;
    }
    hash_tokens(key, text, &tokens)
}

/// A token without the `~`, `\` and white space that the lexer skips before
/// it and leaves in its range.
fn core(slice: &str) -> &str {
    slice.trim_start_matches(['~', '\\', ' ', '\t', '\r'])
}

/// Whether one token, alone, says all that the preprocessor reads of it.
fn token_is_clean(text: &str, token: Token) -> bool {
    let slice = core(token.slice(text));
    match token.kind {
        Kind::Invalid | Kind::LeftBrace => false,
        Kind::StringLiteral => string_ends_as_preprocessed(slice),
        Kind::IncludeReference => include_reference_is_neutral(slice),
        Kind::Comment if slice.starts_with("//") => slice.ends_with('\n'),
        Kind::Comment if slice.starts_with('&') => {
            // An `&` word the lexer does not know runs to the end of its line,
            // but the preprocessor reads that line as text: a quote, a brace or
            // a comment marker there could change what it reads after it.
            !contains_any(slice, &["\"", "'", "{", "/*", "*/"])
        }
        _ => {
            // A reference whose name holds a reference (`{&a-{1}}`) can read a
            // computed name that the text does not spell.
            !(slice.starts_with("{&") && slice[2..].contains('{'))
        }
    }
}

/// Whether `text` holds a `{` that can open a reference to an include file: one
/// that is not followed by `&` (a preprocessor name or `{&*}`), a digit or `*`
/// (an argument of the include that holds the text). A define value that holds
/// one expands the include where the define is used, perhaps inside a string,
/// and the comments and the white space of the file land in the text there.
fn holds_file_include(text: &str) -> bool {
    let bytes = text.as_bytes();
    memchr::memchr_iter(b'{', bytes).any(|at| {
        !bytes
            .get(at + 1)
            .is_some_and(|b| *b == b'&' || *b == b'*' || b.is_ascii_digit())
    })
}

/// Whether the preprocessor ends the string that starts `slice` where the lexer
/// ends it. The preprocessor knows only the tilde escape; the lexer also reads
/// some backslash escapes. A string followed by its translation suffix
/// (`"a":U`) ends before the suffix.
fn string_ends_as_preprocessed(slice: &str) -> bool {
    let bytes = slice.as_bytes();
    let Some(&quote) = bytes.first() else {
        return false;
    };
    assert!(quote == b'"' || quote == b'\'');
    let mut at = 0;
    // A doubled quote closes the string and opens the next one at once.
    while bytes.get(at) == Some(&quote) {
        at += 1;
        loop {
            match bytes.get(at) {
                None => return false,
                Some(b'~') => at += 2,
                Some(&byte) if byte == quote => {
                    at += 1;
                    break;
                }
                Some(_) => at += 1,
            }
        }
    }
    let suffix = &bytes[at.min(bytes.len())..];
    suffix.is_empty() || (suffix[0] == b':' && suffix[1..].iter().all(u8::is_ascii_alphanumeric))
}

/// Whether the arguments of an include reference expand to text that cannot
/// open a comment or a string, or escape the byte after it, where the include
/// puts them.
fn include_reference_is_neutral(slice: &str) -> bool {
    if contains_any(slice, &["/*", "*/", "//", "~"]) {
        return false;
    }
    // A backslash inside a name (`{inc\a.i}`) stays; one that could end an
    // argument or escape a quote could join what follows where it lands.
    let bytes = slice.as_bytes();
    let escapes = bytes.windows(2).any(|pair| {
        pair[0] == b'\\' && matches!(pair[1], b'"' | b'\'' | b'}' | b' ' | b'\t' | b'\r' | b'\n')
    });
    if escapes {
        return false;
    }
    if slice.contains('"') && slice.contains('\'') {
        return false;
    }
    assert!(slice.starts_with('{'));
    assert!(slice.ends_with('}'));
    let inner = &slice[1..slice.len() - 1];
    tokenize(inner).iter().all(|token| match token.kind {
        Kind::Invalid | Kind::LeftBrace => false,
        Kind::StringLiteral => unquoted_holds_no_quote(token.slice(inner)),
        _ => true,
    })
}

/// Whether a quoted argument, without its quotes, holds no quote: the
/// preprocessor takes the quotes off, and a quote left inside would be
/// unbalanced where the argument lands.
fn unquoted_holds_no_quote(string: &str) -> bool {
    let bytes = string.as_bytes();
    assert!(bytes.len() >= 2);
    let quote = bytes[0];
    let close = bytes.iter().rposition(|&b| b == quote).unwrap_or(0);
    !bytes[1..close.max(1)]
        .iter()
        .any(|&b| b == b'"' || b == b'\'')
}

/// Whether each reference (a token that starts with `{`) is apart from the
/// tokens beside it, or touches only a token whose edge byte cannot join its
/// value into a comment, a string or an escape (`{&a}/*`, `"x"{&a}`).
fn references_stand_apart(text: &str, tokens: &[Token]) -> bool {
    for (index, token) in tokens.iter().enumerate() {
        if !core(token.slice(text)).starts_with('{') {
            continue;
        }
        if let Some(before) = index.checked_sub(1).map(|i| tokens[i]) {
            let edge = before.slice(text).as_bytes().last().copied();
            if before.end == token.start && edge.is_some_and(|b| b"/*~\\\"'}".contains(&b)) {
                return false;
            }
        }
        if let Some(after) = tokens.get(index + 1) {
            let edge = after.slice(text).as_bytes().first().copied();
            if token.end == after.start && edge.is_some_and(|b| b"/*\"'{~\\".contains(&b)) {
                return false;
            }
        }
    }
    true
}

/// A comment that no reader of the text sees: a block or line comment outside
/// a directive line, with no `&` or `{` that a preprocessor scan could take
/// for a directive or a reference, and a line comment with no block comment
/// marker that could close a comment the preprocessor holds open.
fn is_droppable(slice: &str) -> bool {
    if contains_any(slice, &["&", "{"]) {
        return false;
    }
    if slice.starts_with("/*") {
        return true;
    }
    slice.starts_with("//") && !contains_any(&slice[2..], &["/*", "*/"])
}

/// How many bytes a [`Feed`] gathers before it gives them to the hasher. A
/// file has a token every six bytes or so, and BLAKE3 costs much more for each
/// call than for each byte, so the pieces of the hash go to it in batches.
const FEED_BYTES: usize = 16 * 1024;

/// The hasher of a token hash, fed in batches of [`FEED_BYTES`]. The hash is
/// the one of the same bytes fed one piece at a time.
struct Feed {
    hasher: blake3::Hasher,
    batch: Vec<u8>,
}

impl Feed {
    fn new(key: &TokenKey) -> Self {
        Feed {
            hasher: blake3::Hasher::new_keyed(&key.0),
            batch: Vec::with_capacity(FEED_BYTES),
        }
    }

    fn push(&mut self, bytes: &[u8]) {
        if self.batch.len() + bytes.len() > FEED_BYTES {
            self.hasher.update(&self.batch);
            self.batch.clear();
        }
        if bytes.len() < FEED_BYTES {
            self.batch.extend_from_slice(bytes);
        } else {
            self.hasher.update(bytes);
        }
        assert!(self.batch.len() <= FEED_BYTES);
    }

    /// A length, as unsigned LEB128.
    fn push_len(&mut self, len: usize) {
        let mut rest = len as u64;
        loop {
            let low = (rest & 0x7f) as u8;
            rest >>= 7;
            if rest == 0 {
                self.push(&[low]);
                return;
            }
            self.push(&[low | 0x80]);
        }
    }

    fn push_bytes(&mut self, bytes: &[u8]) {
        self.push_len(bytes.len());
        self.push(bytes);
    }

    fn finish(mut self) -> [u8; 32] {
        self.hasher.update(&self.batch);
        self.batch.clear();
        *self.hasher.finalize().as_bytes()
    }
}

/// The running state of a token hash: the hasher, where the gap that the next
/// hashed piece follows starts, and whether that gap holds a byte other than
/// white space and dropped comments.
struct Gaps<'t> {
    feed: Feed,
    text: &'t str,
    gap_start: usize,
    gap_raw: bool,
}

impl Gaps<'_> {
    /// Hash the gap before `start`: its line ends and whether it is empty, or
    /// all its bytes when it holds a `~` or `\` escape. The line ends of the
    /// gap at the end of the text move no token, so only its emptiness counts:
    /// a comment line added after the last statement keeps the hash.
    fn close_gap(&mut self, start: usize, at_end: bool) {
        assert!(self.gap_start <= start);
        let gap = &self.text.as_bytes()[self.gap_start..start];
        if self.gap_raw {
            self.feed.push(&[TAG_RAW_GAP]);
            self.feed.push_bytes(gap);
        } else {
            let line_ends = if at_end {
                0
            } else {
                gap.iter().filter(|&&b| b == b'\n').count()
            };
            self.feed.push(&[TAG_GAP, u8::from(!gap.is_empty())]);
            self.feed.push_len(line_ends);
        }
        self.gap_raw = false;
    }

    /// Note the white space between two tokens; a byte other than white space
    /// (a `~` or `\` line continuation) makes the gap hashed whole.
    fn note_space(&mut self, from: usize, to: usize) {
        let space = &self.text.as_bytes()[from..to];
        if space
            .iter()
            .any(|b| !matches!(b, b' ' | b'\t' | b'\r' | b'\n'))
        {
            self.gap_raw = true;
        }
    }
}

fn hash_tokens(key: &TokenKey, text: &str, tokens: &[Token]) -> Option<[u8; 32]> {
    let mut gaps = Gaps {
        feed: Feed::new(key),
        text,
        gap_start: 0,
        gap_raw: false,
    };
    let mut previous_end = 0;
    let mut index = 0;
    while index < tokens.len() {
        let token = tokens[index];
        gaps.note_space(previous_end, token.start as usize);
        let slice = core(token.slice(text));
        if token.kind == Kind::Eof {
            gaps.close_gap(token.start as usize, true);
            // A dropped comment can hold one, so its presence is hashed apart.
            gaps.feed
                .push(&[TAG_END, u8::from(text.contains(is_not_text))]);
            return Some(gaps.feed.finish());
        }
        if slice.starts_with('&') {
            let (end, next) = directive_end(text, tokens, index);
            if !directive_is_neutral(&text[token.start as usize..end]) {
                return None;
            }
            gaps.close_gap(token.start as usize, false);
            gaps.feed.push(&[TAG_DIRECTIVE]);
            gaps.feed
                .push_bytes(&text.as_bytes()[token.start as usize..end]);
            gaps.gap_start = end;
            previous_end = end;
            index = next;
            continue;
        }
        previous_end = token.end as usize;
        index += 1;
        if token.kind == Kind::PreprocEnd || (token.kind == Kind::Comment && is_droppable(slice)) {
            continue;
        }
        gaps.close_gap(token.start as usize, false);
        gaps.feed.push(&[TAG_TOKEN]);
        gaps.feed.push(&(token.kind as u16).to_le_bytes());
        gaps.feed.push_bytes(token.slice(text).as_bytes());
        gaps.gap_start = token.end as usize;
    }
    unreachable!("tokenize ends with Eof")
}

/// Where the directive line that token `start` opens ends, and the index of
/// the first token after it. It ends at the first line end between two tokens
/// that no `~` or `\` continues, or at the `PreprocEnd` of a define. A comment
/// that holds a line end does not end it: the preprocessor reads a define on
/// to the close of a comment open at the end of its line.
fn directive_end(text: &str, tokens: &[Token], start: usize) -> (usize, usize) {
    assert!(start < tokens.len());
    let bytes = text.as_bytes();
    let mut index = start + 1;
    while index < tokens.len() {
        let before = tokens[index - 1];
        let token = tokens[index];
        if token.kind == Kind::PreprocEnd || token.kind == Kind::Eof {
            return (token.start as usize, index);
        }
        if let Some(line_end) = line_end_in(bytes, before.end as usize, token.start as usize) {
            return (line_end, index);
        }
        index += 1;
    }
    unreachable!("tokenize ends with Eof")
}

/// The first line end in `bytes[from..to]` that no `~` or `\` continues.
fn line_end_in(bytes: &[u8], from: usize, to: usize) -> Option<usize> {
    let mut at = from;
    while at < to {
        if bytes[at] == b'\n' {
            let mut back = at;
            while back > from && matches!(bytes[back - 1], b' ' | b'\t' | b'\r') {
                back -= 1;
            }
            let continued = back > from && matches!(bytes[back - 1], b'~' | b'\\');
            if !continued {
                return Some(at);
            }
        }
        at += 1;
    }
    None
}

/// Whether the text of a directive line, which the hash keeps whole, also says
/// what the preprocessor reads of it: it lexes alone, it names no include file
/// (a define value that holds one expands it where the define is used), its
/// quotes are of one kind (a value with both could close a string where it
/// lands), no string in
/// it runs over a line end (the preprocessor ends a define at the line), and no
/// `~` or `\` outside a string escapes anything but a line end.
fn directive_is_neutral(line: &str) -> bool {
    if line.contains('"') && line.contains('\'') {
        return false;
    }
    if holds_file_include(line) {
        return false;
    }
    let tokens = tokenize(line);
    let mut strings = Vec::new();
    for token in &tokens {
        if token.kind == Kind::Invalid {
            return false;
        }
        if token.kind == Kind::StringLiteral {
            let slice = token.slice(line);
            if slice.contains('\n') {
                return false;
            }
            let quote = slice.find(['"', '\'']).unwrap_or(0);
            strings.push(token.start as usize + quote..token.end as usize);
        }
    }
    !escapes_other_than_line_ends(line.as_bytes(), &strings)
}

/// Whether `line` holds, outside the ranges of `strings`, a `~` or `\\` that
/// is not followed, past spaces and tabs, by a line end.
fn escapes_other_than_line_ends(line: &[u8], strings: &[std::ops::Range<usize>]) -> bool {
    line.iter().enumerate().any(|(at, &byte)| {
        if !matches!(byte, b'~' | b'\\') || strings.iter().any(|s| s.contains(&at)) {
            return false;
        }
        let rest = &line[at + 1..];
        let skipped = rest
            .iter()
            .take_while(|b| matches!(b, b' ' | b'\t' | b'\r'))
            .count();
        rest.get(skipped) != Some(&b'\n')
    })
}

/// Whether each predefined name that `preprocessor` gives a value expands to
/// text that cannot open a comment or a string or escape a byte. When one does
/// not, a dropped comment could land inside its value, so no analysis may be
/// kept on a token hash.
pub fn environment_is_neutral(preprocessor: &PreprocessorConfig) -> bool {
    let neutral = |value: &str| {
        value
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, ' ' | '.' | '-' | '_'))
    };
    neutral(&preprocessor.opsys)
        && neutral(&preprocessor.window_system)
        && preprocessor.proversion.as_deref().is_none_or(neutral)
}

/// Whether `{&FILE-NAME}` of a file with the path `name` expands to neutral
/// text: a quote or a `~` in the path could open a string or escape a byte
/// where the name lands.
pub fn path_is_neutral(name: &str) -> bool {
    !name.contains(['"', '\'', '~'])
}

fn contains_any(haystack: &str, needles: &[&str]) -> bool {
    needles.iter().any(|needle| haystack.contains(needle))
}

/// Whether `haystack` holds `needle` (lower-case ASCII), ignoring ASCII case.
fn contains_ignoring_case(haystack: &[u8], needle: &[u8]) -> bool {
    assert!(!needle.is_empty());
    assert!(needle.iter().all(|b| !b.is_ascii_uppercase()));
    let first = needle[0];
    memchr::memchr2_iter(first, first.to_ascii_uppercase(), haystack).any(|at| {
        haystack
            .get(at..at + needle.len())
            .is_some_and(|window| window.eq_ignore_ascii_case(needle))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key() -> TokenKey {
        TokenKey::new(&[3; 32])
    }

    fn hash(text: &str) -> Option<[u8; 32]> {
        token_hash(&key(), text)
    }

    fn same(a: &str, b: &str) -> bool {
        let (a, b) = (hash(a), hash(b));
        assert!(a.is_some(), "the first text has no token hash");
        assert!(b.is_some(), "the second text has no token hash");
        a == b
    }

    const BASE: &str = "/* head */\nDEFINE VARIABLE x AS INTEGER NO-UNDO. /* why */\nx = 1.\n";

    #[test]
    fn a_comment_or_the_amount_of_space_keeps_the_hash() {
        assert!(same(
            BASE,
            "/* other words */\nDEFINE VARIABLE x AS INTEGER NO-UNDO. /* why not */\nx = 1.\n"
        ));
        assert!(same(
            BASE,
            "/* head */\nDEFINE   VARIABLE x\tAS INTEGER NO-UNDO.\nx  =  1.\n"
        ));
        assert!(same(
            BASE,
            "/* head */\r\nDEFINE VARIABLE x AS INTEGER NO-UNDO. // why\r\nx = 1.\r\n"
        ));
        assert!(same(
            BASE,
            "/* head */\nDEFINE VARIABLE x AS INTEGER NO-UNDO. /* a\n*/x = 1.\n"
        ));
    }

    #[test]
    fn a_token_a_line_end_or_a_join_changes_the_hash() {
        assert!(!same(
            BASE,
            "/* head */\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\nx = 1.\n"
        ));
        assert!(!same(
            BASE,
            "/* head */\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\n\nx = 1.\n"
        ));
        assert!(!same(
            BASE,
            "/* head */\nDEFINE VARIABLE x AS INTEGER NO-UNDO. /* 1\n2\n3 */ x = 1.\n"
        ));
        assert!(!same("a:b.\n", "a :b.\n"));
        assert!(!same("a/* c */:b.\n", "a:b.\n"));
        assert!(!same("x = \"a b\".\n", "x = \"a  b\".\n"));
        assert!(!same("a ~\nb.\n", "a\nb.\n"));
    }

    #[test]
    fn a_directive_line_is_kept_whole() {
        let define = "&SCOPED-DEFINE v a b\nMESSAGE \"{&v}\".\n";
        assert!(!same(define, "&SCOPED-DEFINE v a  b\nMESSAGE \"{&v}\".\n"));
        assert!(!same(
            define,
            "&SCOPED-DEFINE v a b /* c */\nMESSAGE \"{&v}\".\n"
        ));
        let condition = "&IF DEFINED(v) &THEN /* c */\nx = 1.\n&ENDIF\n";
        assert!(!same(
            condition,
            "&IF DEFINED(v) &THEN /* d */\nx = 1.\n&ENDIF\n"
        ));
        assert!(!same(
            "&ANALYZE-SUSPEND _A\nx = 1.\n",
            "&ANALYZE-SUSPEND _B\nx = 1.\n"
        ));
        // The line after a directive is read as any other line.
        assert!(same(
            condition,
            "&IF DEFINED(v) &THEN /* c */\nx = 1. /* d */\n&ENDIF\n"
        ));
    }

    #[test]
    fn a_comment_that_a_scan_could_read_is_kept() {
        assert!(!same("x = 1. /* a & b */\n", "x = 1. /* a & c */\n"));
        assert!(!same("x = 1. /* {a.i} */\n", "x = 1. /* {b.i} */\n"));
        assert!(!same("x = 1. // a */\n", "x = 1. // b */\n"));
        assert!(same("x = 1. // a\n", "x = 1. // b\n"));
    }

    #[test]
    fn a_comment_that_gains_no_text_changes_the_hash() {
        for mark in ['\u{fffd}', '\u{7f}'] {
            assert!(!same("x = 1. /* a */\n", &format!("x = 1. /* {mark} */\n")));
            assert!(same(
                &format!("x = 1. /* a {mark} */\n"),
                &format!("x = 1. /* b {mark} */\n")
            ));
        }
    }

    #[test]
    fn a_text_whose_lines_can_be_read_has_no_hash() {
        assert_eq!(hash("x = {&LINE-NUMBER}.\n"), None);
        assert_eq!(hash("/* line-NUMBER */ x = 1.\n"), None);
        assert_eq!(hash("x = {&a-{1}}.\n"), None);
    }

    #[test]
    fn a_text_that_could_open_a_comment_or_a_string_has_no_hash() {
        let none = [
            "x = \"open.\n",
            "x = 1. /* open\n",
            "x = {+}.\n",
            "x = 1. // no line end",
            "x = 1. ~ // no line end",
            "&ANALYZE-SUSPEND \"a\nx = 1.\n",
            "&SCOPED-DEFINE q \"a'b\"\nx = 1.\n",
            "&SCOPED-DEFINE q \"a\nb\"\nx = 1.\n",
            "&SCOPED-DEFINE q a~ /* c */\nx = 1.\n",
            "&SCOPED-DEFINE q a ~ b\nx = 1.\n",
            "{a.i /*}\n",
            "{a.i \"x'\"}\n",
            "{a.i ~}}\n",
            "{a.i x\\ y}\n",
            "x = {&a}/* c */ 1.\n",
            "x = 1 /{&a}.\n",
            "x = \"a\"{&b}.\n",
            "x = {&a}{&b}.\n",
            "x = \"a\\\" b\".\n",
        ];
        for text in none {
            assert_eq!(hash(text), None, "{text:?}");
        }
        assert!(hash("&SCOPED-DEFINE q a, ~\n  b\nx = 1.\n").is_some());
        assert!(hash("x = \"{&a}\" + {&b} + \"q\":U. {a.i &n=\"v\"}\n").is_some());
        assert!(hash("x = \"a\"\"b\" + 'c~'d'.\n").is_some());
        assert!(hash("{inc\\a.i}\n").is_some());
    }

    #[test]
    fn a_define_that_holds_an_include_has_no_hash() {
        let none = [
            "&SCOPED-DEFINE v {inc/q.i}\nx = \"{&v}\".\n",
            "&GLOBAL-DEFINE v a {inc/q.i &n=1} b\nx = \"{&v}\".\n",
            "&SCOPED-DEFINE v {{&w}.i}\n",
        ];
        for text in none {
            assert_eq!(hash(text), None, "{text:?}");
        }
        // A name, an argument of the include that holds the text, and an
        // include outside a define stay hashed.
        assert!(hash("&SCOPED-DEFINE v {&w}\nx = \"{&v} {1} {*} {&*}\".\n").is_some());
        assert!(hash("{inc/q.i}\nx = 1.\n").is_some());
    }

    #[test]
    fn a_control_byte_may_hide_text() {
        assert!(may_hide_text(b"x\x01y"));
        assert!(may_hide_text(b"\x0c"));
        assert!(!may_hide_text(b"a\tb\r\nc"));
    }

    #[test]
    fn a_feed_hashes_what_one_call_would() {
        let pieces: Vec<Vec<u8>> = (0..20_000_u32)
            .map(|i| vec![(i % 251) as u8; (i % 7) as usize])
            .chain([vec![9; FEED_BYTES + 3]])
            .collect();
        let mut feed = Feed::new(&key());
        for piece in &pieces {
            feed.push(piece);
        }
        let whole: Vec<u8> = pieces.concat();
        assert!(whole.len() > 2 * FEED_BYTES);
        assert_eq!(
            feed.finish(),
            *blake3::keyed_hash(&key().0, &whole).as_bytes()
        );
    }

    #[test]
    fn another_identity_gives_another_hash() {
        let other = TokenKey::new(&[4; 32]);
        assert_ne!(token_hash(&key(), BASE), token_hash(&other, BASE));
    }
}
