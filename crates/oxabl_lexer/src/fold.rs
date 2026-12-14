//! The words of the keyword matcher: the first 16 bytes of a word as two
//! little-endian `u64`s with zeros past the word's end, and the case rule that
//! compares them with a lower-case spelling.
//!
//! A word matches a spelling `s` with no regard to ASCII case when
//! `word | letters(s) == s`, byte by byte: where `s` has a letter, `0x20` is
//! set in both its upper and its lower case form and in no other byte, and
//! where `s` has no letter, the byte must be the same. So the keyword matcher
//! (`keywords.rs`) needs no folded copy of the word: a keyword of 16 bytes or
//! less costs two `or`s and two integer compares, and no `memcmp` call.

/// The case bit of an ASCII letter in each byte.
pub(crate) const CASE_BITS: u64 = 0x2020_2020_2020_2020;

/// The masks of the low 0 to 16 bytes of two words, by length.
const KEEP: [(u64, u64); 17] = {
    let mut keep = [(0u64, 0u64); 17];
    let mut len = 1;
    while len <= 16 {
        let low_bytes = if len < 8 { len } else { 8 };
        let low = u64::MAX >> (64 - 8 * low_bytes);
        let high = if len > 8 {
            u64::MAX >> (64 - 8 * (len - 8))
        } else {
            0
        };
        keep[len] = (low, high);
        len += 1;
    }
    keep
};

/// The first 16 bytes of the word `window[..len]` with zeros past `len`. The
/// bytes of `window` after `len` are read when there are 16, so that the load
/// is two plain reads, and never change the answer.
#[inline]
pub(crate) fn words(window: &[u8], len: usize) -> (u64, u64) {
    debug_assert!(len <= window.len());
    // Two plain loads when 16 bytes are there. The short window has its own
    // function, so the compiler cannot merge both into one `memcpy` call of a
    // variable length.
    let (low, high) = match window.split_first_chunk::<8>() {
        Some((low, rest)) => match rest.first_chunk::<8>() {
            Some(high) => (u64::from_le_bytes(*low), u64::from_le_bytes(*high)),
            None => short_window(window, len),
        },
        None => short_window(window, len),
    };
    let (keep_low, keep_high) = KEEP[len.min(16)];
    (low & keep_low, high & keep_high)
}

/// The first 16 bytes of `window[..len]` as two words, for a window of fewer
/// than 16 bytes: the end of a source, or a word on its own.
#[cold]
#[inline(never)]
fn short_window(window: &[u8], len: usize) -> (u64, u64) {
    let mut head = [0u8; 16];
    for (slot, &b) in head.iter_mut().zip(&window[..len.min(16)]) {
        *slot = b;
    }
    let mut low = [0u8; 8];
    let mut high = [0u8; 8];
    low.copy_from_slice(&head[..8]);
    high.copy_from_slice(&head[8..]);
    (u64::from_le_bytes(low), u64::from_le_bytes(high))
}

/// [`words`] of a spelling of the keyword table, at compile time.
pub(crate) const fn spelling_words(text: &[u8]) -> (u64, u64) {
    let mut low = 0u64;
    let mut high = 0u64;
    let mut i = 0;
    while i < text.len() && i < 16 {
        let byte = text[i] as u64;
        if i < 8 {
            low |= byte << (8 * i);
        } else {
            high |= byte << (8 * (i - 8));
        }
        i += 1;
    }
    (low, high)
}

/// `0x20` in each byte of `word` that is a lower-case ASCII letter, and 0 in
/// every other byte.
pub(crate) const fn letters(word: u64) -> u64 {
    let mut out = 0u64;
    let mut i = 0;
    while i < 8 {
        let byte = (word >> (8 * i)) & 0xff;
        if byte >= b'a' as u64 && byte <= b'z' as u64 {
            out |= 0x20 << (8 * i);
        }
        i += 1;
    }
    out
}

/// Whether the bytes of the word `window[..len]` after its first 16 are
/// `rest` with no regard to ASCII case. `rest` is in lower case.
#[inline]
pub(crate) fn tail_is(window: &[u8], len: usize, rest: &[u8]) -> bool {
    window
        .get(16..len)
        .is_some_and(|tail| tail.eq_ignore_ascii_case(rest))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The words as a byte by byte copy makes them.
    fn reference(word: &[u8]) -> (u64, u64) {
        let mut head = [0u8; 16];
        for (slot, &b) in head.iter_mut().zip(word) {
            *slot = b;
        }
        let mut low = [0u8; 8];
        let mut high = [0u8; 8];
        low.copy_from_slice(&head[..8]);
        high.copy_from_slice(&head[8..]);
        (u64::from_le_bytes(low), u64::from_le_bytes(high))
    }

    #[test]
    fn words_match_the_byte_copy_for_every_length_and_trailing_text() {
        let text = b"Define-VARIABLE_x#$ AbCdEfGhIjKlMnOpQrStUvWxYz\xc3\xa9~{&}";
        for start in 0..text.len() {
            for len in 0..=text.len() - start {
                let word = &text[start..start + len];
                // The window holds the text after the word, or ends with it.
                assert_eq!(words(&text[start..], len), reference(word), "{start} {len}");
                assert_eq!(words(word, len), reference(word), "{start} {len} alone");
            }
        }
    }

    #[test]
    fn spelling_words_are_the_words_of_the_spelling() {
        for text in [
            &b""[..],
            b"a",
            b"define",
            b"define-variable",
            b"available-formats-list",
        ] {
            assert_eq!(spelling_words(text), reference(text), "{text:?}");
        }
    }

    /// The case rule of the module, for every pair of a byte of a lower-case
    /// spelling and a byte of a word, in each place of the word.
    #[test]
    fn the_case_rule_is_to_ascii_lowercase_equality() {
        for spelled in 0..=u8::MAX {
            if spelled.is_ascii_uppercase() {
                continue;
            }
            for written in 0..=u8::MAX {
                for at in 0..8 {
                    let spelling = u64::from(spelled) << (8 * at);
                    let word = u64::from(written) << (8 * at);
                    assert_eq!(
                        word | letters(spelling) == spelling,
                        written.to_ascii_lowercase() == spelled,
                        "{written:#04x} against {spelled:#04x} at {at}"
                    );
                }
            }
        }
    }

    #[test]
    fn tail_is_compares_the_bytes_after_the_first_sixteen() {
        let window = b"available-formats-list and more";
        assert!(tail_is(window, 17, b"s"));
        assert!(tail_is(window, 21, b"s-lis"));
        assert!(!tail_is(window, 22, b"s-lis"));
        assert!(tail_is(b"AVAILABLE-FORMATS", 17, b"s"));
        assert!(!tail_is(window, 15, b""));
    }
}
