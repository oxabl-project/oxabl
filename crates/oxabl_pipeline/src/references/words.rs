//! Where the names of the searches of one unit are written. The first names
//! scan the text. A unit that is asked about more gets a table of its words
//! once, which answers as the scan does.

use rustc_hash::FxHashMap;

use super::{Written, code_outside_strings, holds_name};
use oxabl_common::test_tally;

/// How many names scan a text of a unit before the table that answers for it is
/// built. Each is about what the table costs in scans, so a search of few names
/// builds none and a search of many pays at most about twice the best cost.
const SCANS_BEFORE_PLACES: u32 = 12;
const SCANS_BEFORE_SKIPPED: u32 = 4;

pub(super) fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, '-' | '_' | '#' | '$' | '%' | '&')
}

/// Whether a table of words can answer for `name`: it is one word.
fn is_word(name: &str) -> bool {
    !name.is_empty() && name.chars().all(is_word_char)
}

/// What is kept of the words of one unit.
#[derive(Debug, Default)]
pub(super) struct UnitWords {
    written_scans: u32,
    written: Option<WordPlaces>,
    skipped_scans: u32,
    skipped: Option<SkippedWords>,
}

impl UnitWords {
    /// Where `name` is written in `text`, the expanded text of the unit.
    pub(super) fn written(&mut self, text: &str, name: &str) -> Written {
        if is_word(name) && self.written_scans >= SCANS_BEFORE_PLACES {
            return self
                .written
                .get_or_insert_with(|| WordPlaces::of(text))
                .written(name);
        }
        self.written_scans = self.written_scans.saturating_add(1);
        test_tally::count(test_tally::NAME_SCAN);
        Written::of(text, name)
    }

    /// The index of the first of the skipped `texts` of the unit that holds
    /// `name`, as [`holds_name`] says.
    pub(super) fn first_skipped<'t>(
        &mut self,
        mut texts: impl Iterator<Item = Option<&'t str>>,
        name: &str,
        abbreviated: bool,
    ) -> Option<usize> {
        if is_word(name) && self.skipped_scans >= SCANS_BEFORE_SKIPPED {
            return self
                .skipped
                .get_or_insert_with(|| SkippedWords::of(texts))
                .first(name, abbreviated);
        }
        self.skipped_scans = self.skipped_scans.saturating_add(1);
        test_tally::count(test_tally::NAME_SCAN);
        texts.position(|text| text.is_some_and(|text| holds_name(text, name, abbreviated)))
    }
}

/// The distinct words of a text, in lower case, each with its places.
#[derive(Debug)]
struct WordPlaces {
    /// Each distinct word, followed by a space.
    words: String,
    /// Where each word starts in `words`.
    starts: Vec<u32>,
    /// The places of word `at` are `places[first[at]..first[at + 1]]`.
    first: Vec<u32>,
    places: Vec<u32>,
}

impl WordPlaces {
    fn of(text: &str) -> WordPlaces {
        // The lower case of ASCII keeps each byte offset.
        let lower = text.to_ascii_lowercase();
        let mut ids: FxHashMap<&str, u32> = FxHashMap::default();
        let (mut words, mut starts) = (String::new(), Vec::new());
        let mut found: Vec<(u32, u32)> = Vec::new();
        for word in lower.split(|c: char| !is_word_char(c)) {
            if word.is_empty() {
                continue;
            }
            let place = word.as_ptr() as usize - lower.as_ptr() as usize;
            let id = *ids.entry(word).or_insert_with(|| {
                starts.push(offset(words.len()));
                words.push_str(word);
                words.push(' ');
                offset(starts.len() - 1)
            });
            found.push((id, offset(place)));
        }
        let mut first = vec![0_u32; starts.len() + 1];
        for &(id, _) in &found {
            first[id as usize + 1] += 1;
        }
        for at in 1..first.len() {
            first[at] += first[at - 1];
        }
        let mut next = first.clone();
        let mut places = vec![0; found.len()];
        for (id, place) in found {
            let at = &mut next[id as usize];
            places[*at as usize] = place;
            *at += 1;
        }
        WordPlaces {
            words,
            starts,
            first,
            places,
        }
    }

    /// Where `name`, one word, is written: [`Written::of`] the text.
    fn written(&self, name: &str) -> Written {
        // Every place of a word is inside one word of the text.
        let in_words = Written::of(&self.words, name);
        let mut at = Vec::new();
        for &hit in &in_words.at {
            let word = self.starts.partition_point(|&start| start <= hit) - 1;
            let within = hit - self.starts[word];
            let places = self.first[word] as usize..self.first[word + 1] as usize;
            at.extend(self.places[places].iter().map(|place| place + within));
        }
        at.sort_unstable();
        Written {
            at,
            length: in_words.length,
        }
    }
}

/// An offset into the text of a unit, which spans count in 32 bits.
fn offset(at: usize) -> u32 {
    u32::try_from(at).unwrap_or(u32::MAX)
}

/// Each word of the skipped texts outside string literals, in lower case, with
/// the first text that holds it.
#[derive(Debug)]
struct SkippedWords {
    first: FxHashMap<Vec<u8>, usize>,
}

impl SkippedWords {
    fn of<'t>(texts: impl Iterator<Item = Option<&'t str>>) -> SkippedWords {
        let mut first: FxHashMap<Vec<u8>, usize> = FxHashMap::default();
        let mut lower = Vec::new();
        for (at, text) in texts.enumerate() {
            let parts = text.into_iter().flat_map(code_outside_strings);
            for word in parts.flat_map(|part| part.split(|c: char| !is_word_char(c))) {
                lower.clear();
                lower.extend(word.bytes().map(|byte| byte.to_ascii_lowercase()));
                if !first.contains_key(lower.as_slice()) {
                    first.insert(lower.clone(), at);
                }
            }
        }
        SkippedWords { first }
    }

    fn first(&self, name: &str, abbreviated: bool) -> Option<usize> {
        let lower = name.to_ascii_lowercase().into_bytes();
        // An abbreviation is three bytes or more of the start of the name.
        let shortest = if abbreviated {
            3.min(lower.len())
        } else {
            lower.len()
        };
        (shortest..=lower.len())
            .filter_map(|length| self.first.get(&lower[..length]).copied())
            .min()
    }
}

#[cfg(test)]
mod tests {
    use super::{SkippedWords, WordPlaces, holds_name, is_word};
    use crate::references::Written;

    const NAMES: [&str; 14] = [
        "a", "ab", "abc", "abcd", "ABCDE", "aaa", "tt-name", "x#1", "né", "nÉ", "work", "abc.p",
        "lib/abc", "",
    ];
    const PIECES: [&str; 22] = [
        "a", "ab", "AbC", "abcd", "abcde", "aaaa", "tt-Name", "X#1", "né", "DoWork", " ", ".", ",",
        "\"", "'", "~", "\n", "lib/", ".p", "é", "-", "work",
    ];

    /// Short texts of the pieces, the same ones on every run.
    fn texts() -> Vec<String> {
        let mut state = 0x2545_f491_4f6c_dd1d_u64;
        let mut next = move |bound: usize| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            usize::try_from(state % bound as u64).unwrap()
        };
        (0..4000)
            .map(|_| {
                let pieces = next(12);
                (0..pieces).map(|_| PIECES[next(PIECES.len())]).collect()
            })
            .collect()
    }

    #[test]
    fn the_table_of_words_finds_the_places_that_a_scan_finds() {
        let mut places = 0;
        for text in texts() {
            let table = WordPlaces::of(&text);
            for name in NAMES.iter().filter(|name| is_word(name)) {
                let scan = Written::of(&text, name);
                let found = table.written(name);
                assert_eq!(found.at, scan.at, "{name:?} in {text:?}");
                assert_eq!(found.length, scan.length, "{name:?} in {text:?}");
                places += found.at.len();
            }
        }
        assert!(places > 1000, "the texts hold the names: {places}");
    }

    #[test]
    fn the_table_of_skipped_words_finds_the_text_that_a_scan_finds() {
        let texts = texts();
        let mut hits = 0;
        for some in texts.chunks(5) {
            let table = SkippedWords::of(some.iter().map(|text| Some(text.as_str())));
            for name in NAMES.iter().filter(|name| is_word(name)) {
                for abbreviated in [false, true] {
                    let scan = some
                        .iter()
                        .position(|text| holds_name(text, name, abbreviated));
                    let found = table.first(name, abbreviated);
                    assert_eq!(found, scan, "{name:?} {abbreviated} in {some:?}");
                    hits += usize::from(found.is_some());
                }
            }
        }
        assert!(hits > 1000, "the texts hold the names: {hits}");
    }
}
