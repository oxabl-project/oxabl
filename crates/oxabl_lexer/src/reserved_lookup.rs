//! The test of one word against [`RESERVED_KEYWORDS`]. The compiler's checks ask
//! it of every definition, so it hashes the word rather than search the list.

use crate::reserved::RESERVED_KEYWORDS;

const MAX_WORD_LEN: usize = 64;
const SLOT_COUNT: usize = 2048;

/// Open addressing over the list: a slot holds an index plus one, or 0.
static SLOTS: [u16; SLOT_COUNT] = slots();

const fn slot_of(word: &[u8]) -> usize {
    // FNV-1a.
    let mut hash: u32 = 0x811c_9dc5;
    let mut at = 0;
    while at < word.len() {
        hash = (hash ^ word[at] as u32).wrapping_mul(0x0100_0193);
        at += 1;
    }
    hash as usize % SLOT_COUNT
}

const fn slots() -> [u16; SLOT_COUNT] {
    // Half empty at least, so a probe ends soon.
    assert!(RESERVED_KEYWORDS.len() * 2 <= SLOT_COUNT);
    let mut table = [0_u16; SLOT_COUNT];
    let mut index = 0;
    let mut index_plus_one = 1_u16;
    while index < RESERVED_KEYWORDS.len() {
        let mut slot = slot_of(RESERVED_KEYWORDS[index].as_bytes());
        while table[slot] != 0 {
            slot = (slot + 1) % SLOT_COUNT;
        }
        table[slot] = index_plus_one;
        index += 1;
        index_plus_one += 1;
    }
    table
}

/// Returns `true` if `word` is a reserved ABL word or abbreviation, in any
/// ASCII case.
pub fn is_reserved_keyword(word: &str) -> bool {
    let bytes = word.as_bytes();
    if bytes.is_empty() || bytes.len() > MAX_WORD_LEN || !word.is_ascii() {
        return false;
    }
    let mut buffer = [0_u8; MAX_WORD_LEN];
    for (slot, byte) in buffer.iter_mut().zip(bytes) {
        *slot = byte.to_ascii_lowercase();
    }
    let folded = &buffer[..bytes.len()];
    let mut slot = slot_of(folded);
    loop {
        let Some(index) = usize::from(SLOTS[slot]).checked_sub(1) else {
            return false;
        };
        if RESERVED_KEYWORDS[index].as_bytes() == folded {
            return true;
        }
        slot = (slot + 1) % SLOT_COUNT;
    }
}
