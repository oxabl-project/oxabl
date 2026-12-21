//! The keyword matcher: an open-addressing hash table over the spellings of
//! `kind::SPELLINGS`, built at compile time.
//!
//! A word is loaded as two `u64`s (`fold::words`), hashed with the case bit
//! of every byte set, so that each case of a word has one hash, and compared
//! with the spelling of each slot it probes by the case rule of `fold`: two
//! `or`s and two integer compares for a word of 16 bytes or less, and no
//! `memcmp` call. The slots are a `u16` index into the entries, so the 8 KiB
//! of slots that a word that is no keyword reads stay in the L1 cache.

use crate::Kind;
use crate::fold;
use crate::kind::SPELLINGS;

const SLOT_BITS: u32 = 12;
const SLOT_COUNT: usize = 1 << SLOT_BITS;
/// The most slots one lookup reads. `build` fails the compile when a spelling
/// would need more.
const MAX_PROBES: usize = 8;
const SPELLING_COUNT: usize = SPELLINGS.len();

const _: () = assert!(
    SPELLING_COUNT * 3 < SLOT_COUNT,
    "keep the table at most a third full"
);
const _: () = assert!(
    SPELLING_COUNT < u16::MAX as usize,
    "a slot holds a u16 index"
);

/// One spelling: its words, the case bits of its letters, its length and its
/// kind.
#[derive(Clone, Copy)]
struct Entry {
    low: u64,
    high: u64,
    letters_low: u64,
    letters_high: u64,
    len: usize,
    kind: Kind,
}

struct Table {
    /// The index of an entry plus one, or 0 for an empty slot.
    slots: [u16; SLOT_COUNT],
    entries: [Entry; SPELLING_COUNT],
}

static TABLE: Table = build();

/// The longest spelling; a longer word is never a keyword.
const LONGEST: usize = {
    let mut longest = 0;
    let mut i = 0;
    while i < SPELLING_COUNT {
        if SPELLINGS[i].0.len() > longest {
            longest = SPELLINGS[i].0.len();
        }
        i += 1;
    }
    longest
};

/// The first slot of a word, the same for each case of it.
#[inline]
const fn home_slot(low: u64, high: u64, len: usize) -> usize {
    let low = low | fold::CASE_BITS;
    let high = high | fold::CASE_BITS;
    let mixed = (low ^ high.rotate_left(29) ^ len as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    let [a, b, ..] = (mixed >> (64 - SLOT_BITS)).to_le_bytes();
    u16::from_le_bytes([a, b]) as usize
}

const fn build() -> Table {
    let mut slots = [0u16; SLOT_COUNT];
    let mut entries = [Entry {
        low: 0,
        high: 0,
        letters_low: 0,
        letters_high: 0,
        len: 0,
        kind: Kind::Invalid,
    }; SPELLING_COUNT];
    let mut i = 0;
    while i < SPELLING_COUNT {
        let (text, kind) = SPELLINGS[i];
        let (low, high) = fold::spelling_words(text);
        entries[i] = Entry {
            low,
            high,
            letters_low: fold::letters(low),
            letters_high: fold::letters(high),
            len: text.len(),
            kind,
        };
        let mut slot = home_slot(low, high, text.len());
        let mut probes = 1;
        while slots[slot] != 0 {
            slot = (slot + 1) & (SLOT_COUNT - 1);
            probes += 1;
            assert!(
                probes <= MAX_PROBES,
                "a spelling needs more than MAX_PROBES slots"
            );
        }
        let [a, b, ..] = (i + 1).to_le_bytes();
        slots[slot] = u16::from_le_bytes([a, b]);
        i += 1;
    }
    Table { slots, entries }
}

/// Match the word `window[..len]` to a keyword Kind, with no regard to ASCII
/// case. Handles ABL prefix abbreviations: "def", "defi", "defin", "define"
/// all match `Kind::Define`, because each is a spelling of the table.
///
/// The bytes of `window` after the word are read, so that the lexer can pass
/// the rest of its source and the first 16 bytes load as two words; they never
/// change the answer.
#[inline(always)]
pub(crate) fn match_keyword(window: &[u8], len: usize) -> Option<Kind> {
    if len.wrapping_sub(1) >= LONGEST || len > window.len() {
        return None;
    }
    let (low, high) = fold::words(window, len);
    let mut slot = home_slot(low, high, len);
    for _ in 0..MAX_PROBES {
        let index = TABLE.slots[slot];
        if index == 0 {
            return None;
        }
        let entry = &TABLE.entries[usize::from(index) - 1];
        if entry.len == len
            && low | entry.letters_low == entry.low
            && high | entry.letters_high == entry.high
            && (len <= 16 || tail_matches(usize::from(index) - 1, window, len))
        {
            return Some(entry.kind);
        }
        slot = (slot + 1) & (SLOT_COUNT - 1);
    }
    None
}

/// Whether the word's bytes after its first 16 are those of the spelling.
#[cold]
fn tail_matches(index: usize, window: &[u8], len: usize) -> bool {
    let spelling = SPELLINGS[index].0;
    fold::tail_is(window, len, spelling.get(16..).unwrap_or_default())
}
