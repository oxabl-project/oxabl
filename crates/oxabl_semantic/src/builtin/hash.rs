//! The hash of a member name: FNV-1a (32 bits) over the ASCII-folded bytes. A name has the same
//! hash in any case, so one hash and one or two probes find the name id of a spelling.

use std::cmp::Ordering;

const FNV_OFFSET: u32 = 0x811C_9DC5;
const FNV_PRIME: u32 = 0x0100_0193;

pub fn name_hash(text: &str) -> u32 {
    let mut hash = FNV_OFFSET;
    for byte in text.bytes() {
        hash ^= u32::from(byte.to_ascii_lowercase());
        hash = hash.wrapping_mul(FNV_PRIME);
    }
    hash
}

/// The first slot to probe in a table of `slots` slots (a power of two).
pub fn first_slot(hash: u32, slots: u32) -> u32 {
    assert!(slots.is_power_of_two());
    hash & (slots - 1)
}

/// The slot after `slot`, with a wrap.
pub fn next_slot(slot: u32, slots: u32) -> u32 {
    assert!(slots.is_power_of_two());
    (slot + 1) & (slots - 1)
}

/// The order of two names: the bytes of the ASCII-folded text.
pub fn cmp_folded(a: &str, b: &str) -> Ordering {
    a.bytes()
        .map(|byte| byte.to_ascii_lowercase())
        .cmp(b.bytes().map(|byte| byte.to_ascii_lowercase()))
}
