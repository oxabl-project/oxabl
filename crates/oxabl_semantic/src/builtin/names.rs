//! The order of the names and the buckets that find a member name: the names are sorted by the
//! bytes of their ASCII-folded text, and a bucket is the run of names that start with two
//! letters of the same classes.

use std::cmp::Ordering;

use super::format::NAME_BUCKETS;

/// Each byte in ASCII lower case: one load for each byte of a comparison.
pub(super) const FOLD: [u8; 256] = {
    let mut table = [0u8; 256];
    let mut byte = 0u8;
    loop {
        table[byte as usize] = byte.to_ascii_lowercase();
        if byte == u8::MAX {
            break;
        }
        byte += 1;
    }
    table
};

/// The number of classes of one byte of a bucket: no byte, a byte below `a`, each letter, a byte
/// above `z`.
const CLASSES: u32 = 29;
const _: () = assert!(CLASSES * CLASSES == NAME_BUCKETS);

/// The class of the byte of a folded name: the classes are in the order of the bytes, and no
/// byte comes before any.
fn class(byte: Option<&u8>) -> u32 {
    match byte.map(|byte| FOLD[usize::from(*byte)]) {
        None => 0,
        Some(byte) if byte < b'a' => 1,
        Some(byte) if byte <= b'z' => 2 + u32::from(byte - b'a'),
        Some(_) => CLASSES - 1,
    }
}

/// The bucket of a name: its first two bytes, folded, by class. A sorted list of names has its
/// buckets in order, each bucket a run, so a bucket is two entries of a start column. A name with
/// no second byte, or none, has the class 0 there, as a short text comes before a longer one.
pub fn name_bucket(text: &[u8]) -> u32 {
    class(text.first()) * CLASSES + class(text.get(1))
}

/// The order of two texts as bytes, each byte folded.
pub fn cmp_folded_bytes(a: &[u8], b: &[u8]) -> Ordering {
    for (x, y) in a.iter().zip(b) {
        let (x, y) = (FOLD[usize::from(*x)], FOLD[usize::from(*y)]);
        if x != y {
            return x.cmp(&y);
        }
    }
    a.len().cmp(&b.len())
}
