//! Byte scanners for the body scan of the preprocessor: they jump to the next
//! byte that the scan acts on with `memchr` and give the position the byte by
//! byte scan gave.

use std::iter::Peekable;

use memchr::Memchr2;

use crate::preprocessor::include_ref_start;

/// The ASCII bytes that may continue an ABL word: `a-z`, `A-Z`, `0-9`, `_`,
/// `-`, `#`, `$`, `%` and `&`. A `&` that follows one is part of the name, not a
/// directive (`x&IF`), as the compiler reads it. `oxabl_lexer` keeps the same
/// set for its words and cannot be a dependency of this crate; a test in each
/// pins the set.
pub(crate) const WORD_BYTES: [bool; 256] = {
    let mut table = [false; 256];
    let mut b: u8 = 0;
    loop {
        table[b as usize] =
            b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'#' | b'$' | b'%' | b'&');
        if b == u8::MAX {
            break;
        }
        b += 1;
    }
    table
};

/// The position of the first byte at or after `from` that fails `keep`, or
/// `bytes.len()`. A scan with no counter to get wrong.
pub(crate) fn skip_while(bytes: &[u8], from: usize, keep: impl Fn(u8) -> bool) -> usize {
    from + bytes
        .get(from..)
        .map_or(0, |rest| rest.iter().take_while(|&&b| keep(b)).count())
}

/// Checks that a scan loop moves forward in every round. Each such loop ends
/// because it does, so a round that stands still is a defect that would
/// otherwise hang, and hold more memory with every round.
pub(crate) struct Progress(Option<usize>);

impl Progress {
    pub(crate) fn new() -> Self {
        Progress(None)
    }

    /// Call at the start of each round, with the position of the scan.
    #[track_caller]
    pub(crate) fn at(&mut self, position: usize) {
        assert!(
            self.0.is_none_or(|last| position > last),
            "the scan made no progress at byte {position}"
        );
        self.0 = Some(position);
    }
}

/// The stops of the body scan of `process_source` outside a comment. It walks
/// the quotes of the text once, in order, so the other three bytes are searched
/// for only up to the next quote and a text with few quotes is not searched
/// again from each trigger byte.
pub(crate) struct PlainStops<'t> {
    bytes: &'t [u8],
    quotes: Peekable<Memchr2<'t>>,
}

impl<'t> PlainStops<'t> {
    pub(crate) fn new(bytes: &'t [u8]) -> Self {
        PlainStops {
            bytes,
            quotes: memchr::memchr2_iter(b'\'', b'"', bytes).peekable(),
        }
    }

    /// The position of the first byte at or after `from` that the scan acts on
    /// (`&`, `{`, `/`, `'` or `"`), or the length of the text. Every byte before
    /// it is plain text. `from` never goes back between calls.
    pub(crate) fn next(&mut self, from: usize) -> usize {
        while self.quotes.next_if(|&at| at < from).is_some() {}
        let quote = self.quotes.peek().copied().unwrap_or(self.bytes.len());
        memchr::memchr3(b'&', b'{', b'/', &self.bytes[from..quote])
            .map_or(quote, |offset| from + offset)
    }
}

/// The position of the first byte at or after `from` that a quoted string scan
/// acts on: a `~` escape, the closing `quote`, and, in text that is emitted, a
/// `{` that may start a reference. `bytes.len()` when there is none.
pub(crate) fn next_string_trigger(bytes: &[u8], from: usize, quote: u8, emitting: bool) -> usize {
    let found = if emitting {
        memchr::memchr3(b'~', quote, b'{', bytes.get(from..).unwrap_or_default())
    } else {
        memchr::memchr2(b'~', quote, bytes.get(from..).unwrap_or_default())
    };
    found.map_or(bytes.len(), |offset| from + offset)
}

/// The offsets of the `{` in `string`, a quoted string with its quotes, that
/// the body scan may read as the start of a reference: `{&name}`, `{N}`,
/// `{*}` and `{file}`. A `~` escapes the byte after it, so `~{` is text and `~~{` is a
/// reference. The body scan expands a `{file}` only when it names a file, which
/// the text alone does not say, so each one that could is listed.
pub fn string_references(string: &str) -> impl Iterator<Item = usize> + '_ {
    let bytes = string.as_bytes();
    let quote = bytes.first().copied().unwrap_or(b'"');
    let mut from = 1;
    let mut progress = Progress::new();
    std::iter::from_fn(move || {
        while from < bytes.len() {
            progress.at(from);
            let at = next_string_trigger(bytes, from, quote, true);
            match bytes.get(at) {
                Some(b'~') => from = at + 2,
                Some(b'{') => {
                    from = at + 1;
                    if bytes
                        .get(at + 1)
                        .is_some_and(|b| *b == b'&' || *b == b'*' || b.is_ascii_digit())
                        || include_ref_start(bytes, at)
                    {
                        return Some(at);
                    }
                }
                _ => return None,
            }
        }
        None
    })
}

/// The position of the next `\n` at or after `from`, or `bytes.len()`.
pub(crate) fn skip_line(bytes: &[u8], from: usize) -> usize {
    memchr::memchr(b'\n', &bytes[from..]).map_or(bytes.len(), |offset| from + offset)
}

/// Skip the body of a block comment that is `depth` levels deep, from `from`.
/// ABL block comments nest. It stops after the `*/` that closes the outermost
/// level, or at the end of `bytes`. It gives the position and the depth.
pub(crate) fn skip_comment_body(bytes: &[u8], from: usize, mut depth: u32) -> (usize, u32) {
    let mut i = from;
    let mut progress = Progress::new();
    while depth > 0 {
        progress.at(i);
        let Some(offset) = memchr::memchr2(b'*', b'/', &bytes[i..]) else {
            return (bytes.len(), depth);
        };
        let at = i + offset;
        i = match (bytes[at], bytes.get(at + 1)) {
            (b'*', Some(b'/')) => {
                depth -= 1;
                at + 2
            }
            (b'/', Some(b'*')) => {
                depth += 1;
                at + 2
            }
            _ => at + 1,
        };
    }
    (i, depth)
}

#[cfg(test)]
mod tests {
    use super::WORD_BYTES;

    /// `oxabl_lexer` pins the same string for its own table.
    #[test]
    fn the_word_bytes_are_the_pinned_set() {
        let set: String = (0..=u8::MAX)
            .filter(|&b| WORD_BYTES[usize::from(b)])
            .map(char::from)
            .collect();
        assert_eq!(
            set,
            "#$%&-0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ_abcdefghijklmnopqrstuvwxyz"
        );
    }

    use super::*;

    // The byte by byte scans these functions replaced.
    fn plain_stop(bytes: &[u8], mut i: usize) -> usize {
        while i < bytes.len() && !matches!(bytes[i], b'&' | b'{' | b'/' | b'\'' | b'"') {
            i += 1;
        }
        i
    }

    fn string_trigger(bytes: &[u8], mut i: usize, quote: u8, emitting: bool) -> usize {
        while i < bytes.len() {
            let b = bytes[i];
            if b == b'~' || b == quote || (emitting && b == b'{') {
                break;
            }
            i += 1;
        }
        i
    }

    fn line_end(bytes: &[u8], mut i: usize) -> usize {
        while i < bytes.len() && bytes[i] != b'\n' {
            i += 1;
        }
        i
    }

    fn comment_body(bytes: &[u8], mut i: usize, mut depth: u32) -> (usize, u32) {
        while i < bytes.len() && depth > 0 {
            if i + 1 < bytes.len() && bytes[i] == b'*' && bytes[i + 1] == b'/' {
                depth -= 1;
                i += 2;
            } else if i + 1 < bytes.len() && bytes[i] == b'/' && bytes[i + 1] == b'*' {
                depth += 1;
                i += 2;
            } else {
                i += 1;
            }
        }
        (i, depth)
    }

    /// Every text of up to `max_len` symbols over `alphabet`.
    fn for_each_text(alphabet: &[&str], max_len: usize, check: &mut dyn FnMut(&str)) {
        let mut texts = vec![String::new()];
        for _ in 0..=max_len {
            let mut longer = Vec::new();
            for text in &texts {
                check(text);
                for symbol in alphabet {
                    longer.push(format!("{text}{symbol}"));
                }
            }
            texts = longer;
        }
    }

    // The trigger bytes, a multi-byte character, a continuation byte pattern
    // next to them, CR and a plain letter.
    const ALPHABET: [&str; 11] = ["/", "*", "\n", "&", "{", "~", "'", "\"", "a", "é", "\r"];

    // Only what a comment scan reads, so that long texts stay cheap.
    const COMMENT_ALPHABET: [&str; 4] = ["/", "*", "a", "é"];

    #[test]
    fn plain_stop_matches_the_byte_scan() {
        for_each_text(&ALPHABET, 5, &mut |text| {
            let bytes = text.as_bytes();
            for from in 0..=bytes.len() {
                assert_eq!(
                    PlainStops::new(bytes).next(from),
                    plain_stop(bytes, from),
                    "{text:?} from {from}"
                );
            }
        });
    }

    #[test]
    fn plain_stop_keeps_its_quote_between_calls() {
        // The quote walk must hold across calls that move forward in one text.
        for_each_text(&ALPHABET, 5, &mut |text| {
            let bytes = text.as_bytes();
            let mut stops = PlainStops::new(bytes);
            for from in 0..=bytes.len() {
                assert_eq!(
                    stops.next(from),
                    plain_stop(bytes, from),
                    "{text:?} from {from}"
                );
            }
        });
    }

    #[test]
    fn string_trigger_matches_the_byte_scan() {
        for_each_text(&ALPHABET, 4, &mut |text| {
            let bytes = text.as_bytes();
            for from in 0..=bytes.len() {
                for quote in *b"'\"" {
                    for emitting in [false, true] {
                        assert_eq!(
                            next_string_trigger(bytes, from, quote, emitting),
                            string_trigger(bytes, from, quote, emitting),
                            "{text:?} from {from} quote {quote} emitting {emitting}"
                        );
                    }
                }
            }
        });
    }

    #[test]
    fn line_end_matches_the_byte_scan() {
        for_each_text(&ALPHABET, 4, &mut |text| {
            let bytes = text.as_bytes();
            for from in 0..=bytes.len() {
                assert_eq!(
                    skip_line(bytes, from),
                    line_end(bytes, from),
                    "{text:?} from {from}"
                );
            }
        });
    }

    #[test]
    fn comment_body_matches_the_byte_scan() {
        for_each_text(&COMMENT_ALPHABET, 8, &mut |text| {
            let bytes = text.as_bytes();
            for from in 0..=bytes.len() {
                for depth in 1..=2 {
                    assert_eq!(
                        skip_comment_body(bytes, from, depth),
                        comment_body(bytes, from, depth),
                        "{text:?} from {from} depth {depth}"
                    );
                }
            }
        });
    }

    fn references(string: &str) -> Vec<usize> {
        string_references(string).collect()
    }

    #[test]
    fn a_string_reference_is_one_that_no_tilde_escapes() {
        assert_eq!(references("\"a{&x}b{1}c\""), [2, 7]);
        assert_eq!(references("'{&x}'"), [1]);
        // An escaped brace is text; an escaped tilde leaves the brace real.
        assert!(references("\"~{~{REPEAT_periods~}~}\"").is_empty());
        assert_eq!(references("\"~~{&x}\""), [3]);
        assert!(references("\"~~~{&x}\"").is_empty());
        assert_eq!(references("\"{file.i} { x}\""), [1, 10]);
        // An escaped include, a lone brace and a brace at the end are text.
        assert!(references("\"~{file.i} {} { =\"").is_empty());
        assert!(references("\"{").is_empty());
        assert!(references("").is_empty());
    }

    #[test]
    fn a_string_reference_is_never_missed_by_the_body_scan() {
        // Whatever the body scan replaces in a string, the scan above reports.
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert("/inc/a".into(), "A");
        fs.insert("/inc/x".into(), "X");
        let include_paths = ["/inc".into()];
        let alphabet = ["{", "&", "~", "1", "a", "}", "x", "*"];
        for_each_text(&alphabet, 5, &mut |text| {
            let source = format!("&SCOPED-DEFINE x Q\nMESSAGE \"{text}\".\n");
            let string = format!("\"{text}\"");
            let processed = crate::Preprocessor::new(&fs, &include_paths)
                .process(oxabl_common::FileId::UNKNOWN, &source)
                .expect("process");
            let expanded = processed.to_text().to_string();
            let written = source.split_once('\n').unwrap().1;
            let changed = !expanded.ends_with(written);
            assert!(
                !changed || string_references(&string).next().is_some(),
                "{text:?} changed the string and was not reported"
            );
        });
    }

    #[test]
    fn a_comment_that_never_closes_ends_at_the_end_of_the_text() {
        let text = b"/* a /* b */ c";
        assert_eq!(skip_comment_body(text, 2, 1), (text.len(), 1));
    }

    #[test]
    fn nested_comments_close_level_by_level() {
        // From just after the first `/*`: the inner `/*` makes depth 2, the
        // first `*/` gives depth 1 and the second closes the outer level.
        let text = b"/* a /* b */ c */ d";
        assert_eq!(skip_comment_body(text, 2, 1), (17, 0));
    }
}
