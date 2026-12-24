#![no_main]

use std::ops::Range;

use libfuzzer_sys::fuzz_target;
use oxabl_lexer::{CacheLimits, Kind, TokenCache, tokenize};

// Lexing never panics, ends with one Eof, and its spans walk the source in order.
// A cache gives the same tokens whatever region of a text it is told of.
fuzz_target!(|data: &[u8]| {
    let source = String::from_utf8_lossy(data);
    let tokens = tokenize(&source);
    let last = tokens.last().expect("tokenize returns at least Eof");
    assert_eq!(last.kind, Kind::Eof);
    let mut at = 0usize;
    for token in &tokens {
        let start = token.start as usize;
        let end = token.end as usize;
        assert!(start <= end && end <= source.len());
        assert!(start >= at, "token starts before the previous one ends");
        assert!(source.is_char_boundary(start) && source.is_char_boundary(end));
        at = end;
    }
    if let [from, to, ..] = data {
        copied_tokens_are_the_tokens(&source, *from, *to);
    }
});

/// Lex a region of `source` in its place, at the start of a text and between
/// two others, each three times so that it is met, kept and found.
fn copied_tokens_are_the_tokens(source: &str, from: u8, to: u8) {
    let cut = |part: u8| {
        let at = usize::from(part) * (source.len() + 1) / 256;
        (0..=at)
            .rev()
            .find(|&at| source.is_char_boundary(at))
            .unwrap_or_default()
    };
    let (start, end) = (cut(from.min(to)), cut(from.max(to)));
    let (before, rest) = source.split_at(start);
    let (region, after) = rest.split_at(end - start);
    let cache = TokenCache::new(CacheLimits {
        held_bytes_max: 1 << 16,
        region_bytes_min: 0,
    });
    for (head, tail) in [(before, after), ("", before), (after, before)] {
        let text = format!("{head}{region}{tail}");
        let expected = tokenize(&text);
        let whole = span(0, text.len());
        let inner = span(head.len(), head.len() + region.len());
        for _ in 0..3 {
            assert_eq!(cache.tokenize(&text, [inner.clone()]), expected);
        }
        assert_eq!(cache.tokenize(&text, [whole, inner]), expected);
    }
}

fn span(start: usize, end: usize) -> Range<u32> {
    let offset = |at: usize| u32::try_from(at).expect("a fuzz input is short");
    offset(start)..offset(end)
}
