//! Per-parse string and identifier interner (`NameId` + `NamePool`).
//!
//! Every [`Identifier`](crate::Identifier) and literal string in an AST stores a
//! 4-byte [`NameId`] handle into a contiguous [`NamePool`] owned by `Program`,
//! eliminating per-identifier heap `String` allocations while preserving exact
//! authored casing (`docs/design/ast-invariants.md` §3).

use std::fmt;
use std::num::NonZeroU32;
use std::ops::Index;

/// Compact 4-byte handle into a [`NamePool`].
///
/// Backed by [`NonZeroU32`] so `Option<NameId>` is also 4 bytes.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct NameId(NonZeroU32);

impl NameId {
    /// Reserved sentinel for hand-constructed placeholder nodes.
    pub const DUMMY: NameId = NameId(NonZeroU32::MAX);

    #[inline]
    pub(crate) fn from_index(index: usize) -> Self {
        let raw = u32::try_from(index)
            .ok()
            .and_then(|n| n.checked_add(1))
            .and_then(NonZeroU32::new);
        match raw {
            Some(nz) if nz != NonZeroU32::MAX => NameId(nz),
            _ => panic!("NamePool capacity exceeded (index {index})"),
        }
    }

    /// Zero-based index inside the owning [`NamePool`].
    #[inline]
    pub const fn index(self) -> usize {
        (self.0.get() - 1) as usize
    }

    /// Raw non-zero representation for diagnostics and debugging.
    #[inline]
    pub const fn as_u32(self) -> u32 {
        self.0.get()
    }
}

impl fmt::Debug for NameId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if *self == Self::DUMMY {
            f.write_str("NameId(DUMMY)")
        } else {
            write!(f, "NameId({})", self.index())
        }
    }
}

#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<NameId>() == 4);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Option<NameId>>() == 4);

/// Read-only contiguous string pool owned by a parsed AST.
///
/// Stores every unique identifier/literal string of one parse in a single UTF-8
/// buffer (`bytes`) plus one `u32` offset table (`starts`), with zero hash-map
/// overhead once parsing finishes.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct NamePool {
    bytes: String,
    /// Byte start offsets in `bytes`; empty when no names have been stored,
    /// otherwise `len == count + 1` with `starts[0] == 0` and
    /// `starts[count] == bytes.len() as u32`.
    starts: Vec<u32>,
}

impl NamePool {
    /// Construct an empty pool with zero allocations.
    pub const fn new() -> Self {
        Self {
            bytes: String::new(),
            starts: Vec::new(),
        }
    }

    /// Pre-allocate backing buffers for a parse with roughly `name_count`
    /// distinct names totaling `byte_len` UTF-8 bytes.
    pub fn with_capacity(name_count: usize, byte_len: usize) -> Self {
        let starts = if name_count == 0 {
            Vec::new()
        } else {
            Vec::with_capacity(name_count + 1)
        };
        Self {
            bytes: String::with_capacity(byte_len),
            starts,
        }
    }

    /// Number of stored strings.
    #[inline]
    pub fn len(&self) -> usize {
        self.starts.len().saturating_sub(1)
    }

    /// Whether the pool contains no strings.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Total UTF-8 length of the stored strings, so a pass that copies them
    /// can size its buffer once.
    #[inline]
    pub fn byte_len(&self) -> usize {
        self.bytes.len()
    }

    /// Append `text` without deduplication and return its [`NameId`].
    ///
    /// Prefer [`NameInterner::intern`] during parsing; this method is convenient
    /// for hand-constructed test ASTs.
    pub fn push(&mut self, text: &str) -> NameId {
        if self.starts.is_empty() {
            self.starts.push(0);
        }
        let id = NameId::from_index(self.starts.len() - 1);
        self.bytes.push_str(text);
        let end = u32::try_from(self.bytes.len())
            .unwrap_or_else(|_| panic!("NamePool byte buffer exceeds u32::MAX"));
        self.starts.push(end);
        id
    }

    /// Look up `id`, returning `None` if out of bounds or [`NameId::DUMMY`].
    #[inline]
    pub fn try_get(&self, id: NameId) -> Option<&str> {
        let idx = id.index();
        let start = *self.starts.get(idx)? as usize;
        let end = *self.starts.get(idx + 1)? as usize;
        self.bytes.get(start..end)
    }

    /// Look up `id`. Panics if `id` does not belong to this pool.
    #[inline]
    pub fn get(&self, id: NameId) -> &str {
        match self.try_get(id) {
            Some(s) => s,
            None => panic!(
                "invalid {id:?} for NamePool of length {} \
                 (did you pass the owning Program's AstPools?)",
                self.len()
            ),
        }
    }
}

impl Index<NameId> for NamePool {
    type Output = str;

    #[inline]
    fn index(&self, id: NameId) -> &Self::Output {
        self.get(id)
    }
}

/// Deduplicating builder for [`NamePool`], used while parsing a file and
/// discarded via [`NameInterner::finish`] so the retained AST carries no hash
/// table.
///
/// The table is open addressing with linear probing, at most half full. A
/// slot holds the place of its text in the pool, so a probe compares the text
/// without reading the pool's offset table, and passes over a slot of another
/// length without a compare. A parse interns a name for most of its tokens, so
/// the hit path is a hash of at most two words, one slot read and one compare.
#[derive(Debug, Default)]
pub struct NameInterner {
    pool: NamePool,
    /// A power of two in length, or empty before the first name.
    slots: Vec<Slot>,
    /// Every name asked for while [`start_log`](Self::start_log) is open.
    log: Vec<NameId>,
    logs_open: u32,
}

/// One interned text: its handle and its bytes in [`NamePool::bytes`]. A slot
/// with no handle is empty.
#[derive(Debug, Clone, Copy, Default)]
struct Slot {
    id: Option<NameId>,
    start: u32,
    len: u32,
}

impl NameInterner {
    /// The fewest slots of a table that holds a name.
    const MIN_SLOTS: usize = 16;

    /// Construct an empty interner.
    pub fn new() -> Self {
        Self::default()
    }

    /// Pre-allocate buffers for roughly `name_count` distinct strings.
    ///
    /// The table starts with room for a quarter of `name_count` and grows
    /// when that is passed: the parser's estimate is high (one name for 12
    /// tokens, where a file has one for 25 to 250), and the table is dropped
    /// at the end of the parse, so a large one costs bytes that nothing
    /// keeps.
    pub fn with_capacity(name_count: usize, byte_len: usize) -> Self {
        let slots = if name_count == 0 {
            Vec::new()
        } else {
            vec![Slot::default(); (name_count / 2).next_power_of_two().max(Self::MIN_SLOTS)]
        };
        Self {
            pool: NamePool::with_capacity(name_count, byte_len),
            slots,
            log: Vec::new(),
            logs_open: 0,
        }
    }

    /// Keep every name asked for from now on in [`log`](Self::log), and give
    /// the place in it where this caller's names start. Logs nest; each ends
    /// with [`end_log`](Self::end_log).
    pub fn start_log(&mut self) -> usize {
        self.logs_open += 1;
        self.log.len()
    }

    /// End the innermost log. The end of the outermost one drops the names.
    pub fn end_log(&mut self) {
        debug_assert!(self.logs_open > 0, "no name log is open");
        self.logs_open = self.logs_open.saturating_sub(1);
        if self.logs_open == 0 {
            self.log = Vec::new();
        }
    }

    /// The names asked for since the outermost open log started.
    pub fn log(&self) -> &[NameId] {
        &self.log
    }

    /// Intern `text` case-sensitively, returning an existing [`NameId`] if
    /// already present or storing it once.
    pub fn intern(&mut self, text: &str) -> NameId {
        let wanted = text.as_bytes();
        let hash = hash_bytes(wanted);
        if !self.slots.is_empty() {
            let stored = self.pool.bytes.as_bytes();
            let mask = self.slots.len() - 1;
            let mut at = slot_of(hash, mask);
            // The table is at most half full, so the probe meets an empty slot
            // within one pass over the table.
            let mut left = self.slots.len();
            loop {
                assert!(left > 0, "the name table has no empty slot");
                left -= 1;
                let slot = self.slots[at];
                let Some(id) = slot.id else {
                    break;
                };
                if slot.len as usize == wanted.len()
                    && stored
                        .get(slot.start as usize..)
                        .is_some_and(|rest| same_prefix(rest, wanted))
                {
                    return self.asked(id);
                }
                at = (at + 1) & mask;
            }
        }
        let id = self.insert(text, hash);
        self.asked(id)
    }

    /// Put `id` in the open log. The check is at each return of
    /// [`intern`](Self::intern), not around it, which would change what the
    /// parser inlines.
    #[inline(always)]
    fn asked(&mut self, id: NameId) -> NameId {
        if self.logs_open != 0 {
            self.log_name(id);
        }
        id
    }

    #[cold]
    #[inline(never)]
    fn log_name(&mut self, id: NameId) {
        self.log.push(id);
    }

    /// Store `text`, which the table does not hold, and give its slot.
    #[cold]
    #[inline(never)]
    fn insert(&mut self, text: &str, hash: u64) -> NameId {
        if (self.pool.len() + 1) * 2 > self.slots.len() {
            self.grow();
        }
        let start = self.pool.bytes.len();
        let id = self.pool.push(text);
        // `push` checked that the pool's length fits in a `u32`.
        let (Ok(start), Ok(len)) = (u32::try_from(start), u32::try_from(text.len())) else {
            panic!("NamePool byte buffer exceeds u32::MAX");
        };
        let slot = Slot {
            id: Some(id),
            start,
            len,
        };
        place(&mut self.slots, hash, slot);
        id
    }

    /// Double the table, or make the first one, and put every name back.
    fn grow(&mut self) {
        let size = (self.slots.len() * 2).max(Self::MIN_SLOTS);
        let mut slots = vec![Slot::default(); size];
        let stored = self.pool.bytes.as_bytes();
        for slot in self.slots.iter().filter(|slot| slot.id.is_some()) {
            let start = slot.start as usize;
            let hash = hash_bytes(&stored[start..start + slot.len as usize]);
            place(&mut slots, hash, *slot);
        }
        self.slots = slots;
    }

    /// Read back an already-interned string while parsing.
    #[inline]
    pub fn get(&self, id: NameId) -> &str {
        self.pool.get(id)
    }

    /// Access the underlying pool while parsing.
    #[inline]
    pub fn pool(&self) -> &NamePool {
        &self.pool
    }

    /// Drop the deduplication table and return the compact [`NamePool`].
    pub fn finish(self) -> NamePool {
        self.pool
    }
}

/// The first slot of the probe of `hash`: its low bits.
#[inline(always)]
fn slot_of(hash: u64, mask: usize) -> usize {
    let low = hash & u64::try_from(mask).unwrap_or(u64::MAX);
    usize::try_from(low).unwrap_or(0)
}

/// Put `slot` in the first empty slot of its probe. `slots` is a power of two
/// in length and has an empty slot.
fn place(slots: &mut [Slot], hash: u64, slot: Slot) {
    let mask = slots.len() - 1;
    let mut at = slot_of(hash, mask);
    for _ in 0..slots.len() {
        if slots[at].id.is_none() {
            slots[at] = slot;
            return;
        }
        at = (at + 1) & mask;
    }
    panic!("no empty slot in the name table");
}

/// The eight bytes of `bytes` at `at`, which the caller has checked exist.
#[inline(always)]
fn word(bytes: &[u8], at: usize) -> u64 {
    let mut word = [0u8; 8];
    word.copy_from_slice(&bytes[at..at + 8]);
    u64::from_le_bytes(word)
}

/// The four bytes of `bytes` at `at`, which the caller has checked exist.
#[inline(always)]
fn half_word(bytes: &[u8], at: usize) -> u64 {
    let mut word = [0u8; 4];
    word.copy_from_slice(&bytes[at..at + 4]);
    u64::from(u32::from_le_bytes(word))
}

/// The high and low halves of the 128-bit product of `a` and `b`, folded
/// together: every bit of the inputs reaches the high and the low bits that
/// the table reads.
#[inline(always)]
fn fold(a: u64, b: u64) -> u64 {
    let product = u128::from(a) * u128::from(b);
    let low = u64::try_from(product & u128::from(u64::MAX)).unwrap_or(0);
    let high = u64::try_from(product >> 64).unwrap_or(0);
    low ^ high
}

const SEED_A: u64 = 0x243f_6a88_85a3_08d3;
const SEED_B: u64 = 0x1319_8a2e_0370_7344;

/// A hash of a name. A name is short, so the text is read as at most two
/// words, which together cover every byte of a text of up to 16 bytes, with
/// the length, and a longer text adds a fold for each 16 bytes.
#[inline(always)]
fn hash_bytes(bytes: &[u8]) -> u64 {
    let len = bytes.len();
    let (first, last) = if len >= 8 {
        (word(bytes, 0), word(bytes, len - 8))
    } else if len >= 4 {
        (half_word(bytes, 0), half_word(bytes, len - 4))
    } else if len > 0 {
        let three = u64::from(bytes[0])
            | (u64::from(bytes[len / 2]) << 8)
            | (u64::from(bytes[len - 1]) << 16);
        (three, 0)
    } else {
        (0, 0)
    };
    let mut hash = fold(first ^ SEED_A, last ^ SEED_B ^ len as u64);
    if len > 16 {
        let mut at = 8;
        while at + 16 <= len - 8 {
            hash = fold(word(bytes, at) ^ hash, word(bytes, at + 8) ^ SEED_B);
            at += 16;
        }
        if at < len - 8 {
            let tail = len - 16;
            hash = fold(word(bytes, tail) ^ hash, word(bytes, tail + 8) ^ SEED_A);
        }
    }
    hash
}

/// Whether `stored` starts with `wanted`. A name of 4 to 16 bytes is compared
/// as two words, with no call to `memcmp`.
#[inline(always)]
fn same_prefix(stored: &[u8], wanted: &[u8]) -> bool {
    let len = wanted.len();
    if len > stored.len() {
        return false;
    }
    if (8..=16).contains(&len) {
        word(stored, 0) == word(wanted, 0) && word(stored, len - 8) == word(wanted, len - 8)
    } else if (4..8).contains(&len) {
        half_word(stored, 0) == half_word(wanted, 0)
            && half_word(stored, len - 4) == half_word(wanted, len - 4)
    } else {
        &stored[..len] == wanted
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[should_panic(expected = "no empty slot")]
    fn placing_in_a_full_table_stops() {
        let slot = Slot {
            id: Some(NameId::from_index(0)),
            start: 0,
            len: 1,
        };
        let mut full = vec![slot; 16];
        place(&mut full, 5, slot);
    }

    #[test]
    fn the_end_of_the_outermost_log_drops_the_names() {
        let mut interner = NameInterner::new();
        interner.intern("before");
        assert_eq!(interner.start_log(), 0);
        let first = interner.intern("first");
        assert_eq!(interner.start_log(), 1);
        let second = interner.intern("second");
        interner.end_log();
        assert_eq!(interner.log(), [first, second]);
        interner.end_log();
        assert_eq!(interner.log(), []);
        interner.intern("after");
        assert_eq!(interner.log(), []);
    }

    #[test]
    fn interner_deduplicates_case_sensitively() {
        let mut interner = NameInterner::new();
        let a = interner.intern("Customer");
        let b = interner.intern("Customer");
        let c = interner.intern("customer");
        let empty = interner.intern("");
        assert_eq!(a, b);
        assert_ne!(a, c);
        assert_ne!(a, empty);

        let pool = interner.finish();
        assert_eq!(pool.len(), 3);
        assert_eq!(pool.get(a), "Customer");
        assert_eq!(pool.get(c), "customer");
        assert_eq!(pool.get(empty), "");
        assert_eq!(&pool[a], "Customer");
    }

    #[test]
    fn interner_keeps_every_name_through_table_growth() {
        let mut interner = NameInterner::new();
        let names: Vec<String> = (0..5000).map(|n| format!("name-{n}")).collect();
        let ids: Vec<NameId> = names.iter().map(|n| interner.intern(n)).collect();
        for (name, id) in names.iter().zip(&ids) {
            assert_eq!(interner.intern(name), *id);
            assert_eq!(interner.get(*id), name);
        }
        assert_eq!(interner.finish().len(), names.len());
    }

    #[test]
    fn interner_tells_apart_names_that_differ_in_one_byte() {
        // Every length the hash and the compare read in a different way (no
        // word, one or two half words, one or two words, and the loop of a
        // long name), with one byte changed at each place.
        let mut names = Vec::new();
        for len in 0..=48 {
            let base = "a".repeat(len);
            names.push(base.clone());
            for at in 0..len {
                let mut bytes = base.clone().into_bytes();
                bytes[at] = b'b';
                names.push(String::from_utf8(bytes).unwrap_or_default());
            }
        }
        let mut interner = NameInterner::with_capacity(4, 0);
        let ids: Vec<NameId> = names.iter().map(|n| interner.intern(n)).collect();
        let distinct: std::collections::HashSet<NameId> = ids.iter().copied().collect();
        assert_eq!(distinct.len(), names.len());
        for (name, id) in names.iter().zip(&ids) {
            assert_eq!(interner.intern(name), *id);
            assert_eq!(interner.get(*id), name);
        }
    }

    fn pool_of(names: &[&str]) -> (NamePool, Vec<NameId>) {
        let mut pool = NamePool::new();
        let ids = names.iter().map(|n| pool.push(n)).collect();
        (pool, ids)
    }

    #[test]
    fn try_get_gives_the_text_of_a_valid_handle() {
        let (pool, ids) = pool_of(&["a", "", "bc"]);
        assert_eq!(pool.try_get(ids[0]), Some("a"));
        assert_eq!(pool.try_get(ids[1]), Some(""));
        assert_eq!(pool.try_get(ids[2]), Some("bc"));
    }

    #[test]
    fn try_get_gives_none_for_dummy() {
        let (pool, _) = pool_of(&["a"]);
        assert_eq!(pool.try_get(NameId::DUMMY), None);
        assert_eq!(NamePool::new().try_get(NameId::DUMMY), None);
    }

    #[test]
    fn try_get_gives_none_for_an_out_of_range_handle() {
        let (pool, _) = pool_of(&["a"]);
        let (_, other) = pool_of(&["x", "y", "z"]);
        assert_eq!(pool.try_get(other[1]), None);
        assert_eq!(pool.try_get(other[2]), None);
        assert_eq!(NamePool::new().try_get(other[0]), None);
    }

    #[test]
    #[should_panic(expected = "invalid NameId(DUMMY) for NamePool of length 1")]
    fn get_panics_on_dummy() {
        let (pool, _) = pool_of(&["a"]);
        let _ = pool.get(NameId::DUMMY);
    }

    #[test]
    #[should_panic(expected = "invalid NameId(2) for NamePool of length 1")]
    fn get_panics_on_an_out_of_range_handle() {
        let (pool, _) = pool_of(&["a"]);
        let (_, other) = pool_of(&["x", "y", "z"]);
        let _ = pool.get(other[2]);
    }

    #[test]
    #[should_panic(expected = "invalid NameId(DUMMY)")]
    fn index_panics_on_dummy() {
        let (pool, _) = pool_of(&["a"]);
        let _ = &pool[NameId::DUMMY];
    }
}
