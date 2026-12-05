//! The hash tables that find a type by its qualified name and a member name by its text, in any
//! case, in the shipped catalog. The first call of `Catalog::shipped` makes them, once for the
//! process, from the pools of the blob, so the blob holds no table (a table of hashes does not
//! compress) and `decode` allocates nothing. After that a lookup hashes the key eight bytes at a
//! time and compares about one name. See `docs/design/builtin-data-layout.md`, "Names".

use std::sync::OnceLock;

use super::kinds::BuiltinType;

/// A word of eight bytes with each byte `b'A'..=b'Z'` in lower case, and every other byte as it
/// is: the same folding as `u8::to_ascii_lowercase`, for eight bytes at once.
fn fold_word(word: u64) -> u64 {
    const ONES: u64 = 0x0101_0101_0101_0101;
    const HIGH: u64 = ONES * 0x80;
    // Each byte with its high bit clear is at most 0x7F, so no sum below carries into the next
    // byte, and the high bit of a sum says whether the byte reached the bound.
    let low = word & !HIGH;
    let from_a = low.wrapping_add(ONES * u64::from(0x80 - b'A'));
    let past_z = low.wrapping_add(ONES * u64::from(0x80 - b'Z' - 1));
    let upper = from_a & !past_z & !word & HIGH;
    word | (upper >> 2)
}

/// The last word of a text whose length is not a multiple of eight, with no byte past its end:
/// the eight bytes that end the text when it has them (they overlap the word before), else its
/// bytes with zero bytes after them. Two texts of one length read the same bytes for it.
fn last_word(bytes: &[u8]) -> u64 {
    let len = bytes.len();
    if let Some(tail) = bytes.last_chunk::<8>() {
        return u64::from_le_bytes(*tail);
    }
    if len >= 4 {
        // Two words of four bytes that overlap: the first four bytes and the last four.
        let low = bytes
            .first_chunk::<4>()
            .map_or(0, |w| u32::from_le_bytes(*w));
        let high = bytes
            .last_chunk::<4>()
            .map_or(0, |w| u32::from_le_bytes(*w));
        return u64::from(low) | u64::from(high) << 32;
    }
    let mut word = 0u64;
    for (at, &byte) in bytes.iter().enumerate() {
        word |= u64::from(byte) << (8 * at);
    }
    word
}

const MIX: u64 = 0x9E37_79B9_7F4A_7C15;

/// Bit 5 of every byte. A text and the same text in another case have the same bytes with it
/// set (and so do some texts that differ in other bytes, such as `@` and a back quote): the hash
/// reads each word with it set, which costs one operation in place of a fold, and the compare of
/// the names tells such texts apart.
const CASE_BITS: u64 = 0x2020_2020_2020_2020;

fn mix(hash: u64, word: u64) -> u64 {
    (hash.rotate_left(26) ^ (word | CASE_BITS)).wrapping_mul(MIX)
}

/// The hash of the text of `bytes`, the same in any case.
pub(super) fn fold_hash(bytes: &[u8]) -> u64 {
    let (words, tail) = bytes.as_chunks::<8>();
    let mut hash = bytes.len() as u64;
    for word in words {
        hash = mix(hash, u64::from_le_bytes(*word));
    }
    if !tail.is_empty() {
        hash = mix(hash, last_word(bytes));
    }
    hash ^ (hash >> 29)
}

/// Whether `a` and `b` are the same text, each byte folded.
#[inline(never)]
pub(super) fn eq_folded(a: &[u8], b: &[u8]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let (a_words, a_tail) = a.as_chunks::<8>();
    let (b_words, _) = b.as_chunks::<8>();
    // Most keys are spelled as the catalog spells them: two equal words need no folding.
    let same = |x: u64, y: u64| x == y || fold_word(x) == fold_word(y);
    for (x, y) in a_words.iter().zip(b_words) {
        if !same(u64::from_le_bytes(*x), u64::from_le_bytes(*y)) {
            return false;
        }
    }
    a_tail.is_empty() || same(last_word(a), last_word(b))
}

/// [`eq_folded`] with the test of the lengths inline: most other names of a probe have another
/// length.
#[inline(always)]
fn same_text(a: &[u8], b: &[u8]) -> bool {
    a.len() == b.len() && eq_folded(a, b)
}

/// The first slot of a hash in a table of `mask + 1` slots.
fn slot_of(hash: u64, mask: usize) -> usize {
    // The mask is below the length of a table in memory, so the masked hash fits.
    usize::try_from(hash & mask as u64).unwrap_or(0)
}

/// One open-addressed table of the ids `0..count` of a pool: a slot holds the id plus one, or 0
/// when it is empty. At least a third of the slots stay empty, so a probe that misses meets an
/// empty slot soon.
#[derive(Debug, Clone)]
pub(super) struct HashTable {
    slots: Box<[u16]>,
}

/// A pool of names: the start of each name in `bytes`, and one start more for the end of the
/// last. The type names and the member names of a blob are two such pools, so one table code
/// serves both.
#[derive(Debug, Clone, Copy)]
pub(super) struct Pool<'a> {
    pub(super) starts: super::view::Starts<'a>,
    pub(super) bytes: &'a [u8],
}

impl<'a> Pool<'a> {
    /// The text of the name with the id `id`.
    #[inline(always)]
    fn text(self, id: u32) -> &'a [u8] {
        let (start, end) = self.starts.span(id as usize);
        &self.bytes[start..end]
    }
}

impl HashTable {
    /// The table of the first `count` names of `pool`, with `slots_per_two` slots or more for
    /// each two names (3 or more). Two names with one folded text keep the first id, as the binary
    /// search of the sorted pool did.
    fn build(count: u32, pool: Pool<'_>, slots_per_two: usize) -> HashTable {
        assert!(count < u32::from(u16::MAX), "an id plus one fits a slot");
        assert!(slots_per_two >= 3, "a third of the slots stay empty");
        let bytes = |id| pool.text(id);
        let len = (count as usize * slots_per_two / 2 + 1)
            .next_power_of_two()
            .max(8);
        let mut slots = vec![0u16; len].into_boxed_slice();
        let mask = len - 1;
        for id in 0..count {
            let text = bytes(id);
            let mut slot = slot_of(fold_hash(text), mask);
            loop {
                match slots[slot] {
                    0 => {
                        slots[slot] = u16::try_from(id + 1).unwrap_or(u16::MAX);
                        break;
                    }
                    taken if same_text(bytes(u32::from(taken) - 1), text) => break,
                    _ => slot = (slot + 1) & mask,
                }
            }
        }
        assert!(slots.iter().filter(|&&slot| slot == 0).count() * 3 >= len);
        HashTable { slots }
    }

    /// The id of the name of `pool` whose text, folded, is `key` folded. Inlined in its two
    /// callers: the call of a lookup costs more than the probe of one slot.
    #[inline(always)]
    pub(super) fn find(&self, key: &[u8], pool: Pool<'_>) -> Option<u32> {
        let bytes = |id| pool.text(id);
        let mask = self.slots.len() - 1;
        let mut slot = slot_of(fold_hash(key), mask);
        // At most every slot: a third of the table is empty, so a probe ends long before.
        for _ in 0..self.slots.len() {
            let id = u32::from(self.slots[slot]).checked_sub(1)?;
            if eq_folded(bytes(id), key) {
                return Some(id);
            }
            slot = (slot + 1) & mask;
        }
        None
    }

    /// The longest run of slots that a lookup can probe: for a test of the hash.
    #[cfg(test)]
    pub(super) fn longest_run(&self) -> usize {
        let mut longest = 0;
        let mut run = 0;
        for &slot in self.slots.iter().chain(self.slots.iter()) {
            run = if slot == 0 { 0 } else { run + 1 };
            longest = longest.max(run);
        }
        longest.min(self.slots.len())
    }
}

/// The slots for each two type names: a type lookup is the most frequent, so its table is sparse
/// (4,096 slots, 8 KB, in the shipped catalog).
const TYPE_SLOTS_PER_TWO: usize = 4;
/// The slots for each two member names (8,192 slots, 16 KB, in the shipped catalog).
const NAME_SLOTS_PER_TWO: usize = 3;

/// The tables of one catalog, made once: the two hash tables of the names (8 KB and 16 KB in the
/// shipped catalog), the type references decoded (570 of them in the shipped catalog, 8 bytes
/// each), so a read of the type of a member or a parameter is one load, and the starts of the two
/// pools of text.
#[derive(Debug)]
pub(super) struct Lookup {
    types: OnceLock<HashTable>,
    names: OnceLock<HashTable>,
    refs: OnceLock<Box<[BuiltinType]>>,
    /// The starts of the strings and of the member names, decoded as `u16` from the planes of the
    /// blob (15 KB in the shipped catalog), so a read of a text is one load of its two starts. A
    /// pool over 64 KB has none, and its texts are read from the planes.
    str_starts: OnceLock<Box<[u16]>>,
    name_starts: OnceLock<Box<[u16]>>,
}

impl Lookup {
    pub(super) const fn new() -> Lookup {
        Lookup {
            types: OnceLock::new(),
            names: OnceLock::new(),
            refs: OnceLock::new(),
            str_starts: OnceLock::new(),
            name_starts: OnceLock::new(),
        }
    }

    /// Make the tables that are not made: of the first `types` names of `type_pool`, of the
    /// first `names` names of `name_pool`, and of the `refs` type references that `decode`
    /// decodes.
    pub(super) fn fill(
        &self,
        (types, type_pool): (u32, Pool<'_>),
        (names, name_pool): (u32, Pool<'_>),
        (refs, decode): (u32, &dyn Fn(u32) -> BuiltinType),
    ) {
        // The starts first: the tables read the text of every name through them.
        let str_starts = self.str_starts.get_or_init(|| type_pool.starts.decode());
        let name_starts = self.name_starts.get_or_init(|| name_pool.starts.decode());
        let type_pool = Pool {
            starts: type_pool.starts.with_decoded(str_starts),
            ..type_pool
        };
        let name_pool = Pool {
            starts: name_pool.starts.with_decoded(name_starts),
            ..name_pool
        };
        self.types
            .get_or_init(|| HashTable::build(types, type_pool, TYPE_SLOTS_PER_TWO));
        self.names
            .get_or_init(|| HashTable::build(names, name_pool, NAME_SLOTS_PER_TWO));
        self.refs.get_or_init(|| (0..refs).map(decode).collect());
    }

    /// The decoded starts of the strings and of the member names, once [`Self::fill`] made them;
    /// empty before.
    pub(super) fn starts(&self) -> (&[u16], &[u16]) {
        fn decoded(cell: &OnceLock<Box<[u16]>>) -> &[u16] {
            cell.get().map_or(&[], |starts| &**starts)
        }
        (decoded(&self.str_starts), decoded(&self.name_starts))
    }

    /// The table of the type names, once [`Self::fill`] made it.
    pub(super) fn types(&self) -> Option<&HashTable> {
        self.types.get()
    }

    /// The table of the member names, once [`Self::fill`] made it.
    pub(super) fn names(&self) -> Option<&HashTable> {
        self.names.get()
    }

    /// The decoded type references, once [`Self::fill`] made them.
    pub(super) fn refs(&self) -> Option<&[BuiltinType]> {
        self.refs.get().map(|refs| &**refs)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_word_is_folded_as_each_of_its_bytes() {
        for byte in 0..=u8::MAX {
            for at in 0..8 {
                let mut bytes = [b'Q'; 8];
                bytes[at] = byte;
                let folded = fold_word(u64::from_le_bytes(bytes)).to_le_bytes();
                let expected = bytes.map(|b| b.to_ascii_lowercase());
                assert_eq!(folded, expected, "byte {byte:#04x} at {at}");
            }
        }
    }

    #[test]
    fn texts_are_equal_and_hash_alike_in_any_case_only() {
        let pairs = [
            ("OpenEdge.Core.String", "openedge.core.STRING", true),
            ("Add", "ADD", true),
            ("Add", "Adds", false),
            ("Add", "Ad", false),
            ("Add", "Ade", false),
            ("GetMessageNum", "GetMessageNul", false),
            ("a@", "A`", false),
            ("Name-Of-Ä", "name-of-ä", false),
            ("Zz[", "zZ[", true),
            ("", "", true),
        ];
        for (a, b, same) in pairs {
            assert_eq!(eq_folded(a.as_bytes(), b.as_bytes()), same, "{a} {b}");
            if same {
                assert_eq!(fold_hash(a.as_bytes()), fold_hash(b.as_bytes()), "{a} {b}");
            }
            // Each byte in every case hashes alike.
            for byte in 0..=u8::MAX {
                let text = [byte; 3];
                assert_eq!(
                    fold_hash(&text),
                    fold_hash(&text.map(|b| b.to_ascii_uppercase())),
                    "{byte:#04x}"
                );
            }
        }
        // A text and the same text with a zero byte after it differ in length, and so in hash.
        assert_ne!(fold_hash(b"ab"), fold_hash(b"ab\0"));
    }

    #[test]
    fn a_table_finds_each_name_and_no_other() {
        let names = [
            "Add",
            "add",
            "GetMessage",
            "ToString",
            "x",
            "a-very-long-member-name-1",
        ];
        let mut ends = vec![0u32];
        let mut bytes = Vec::new();
        for name in names {
            bytes.extend_from_slice(name.as_bytes());
            ends.push(u32::try_from(bytes.len()).expect("a short pool"));
        }
        // The starts as the blob holds them: four planes of bytes.
        let planes: Vec<u8> = (0..4)
            .flat_map(|byte| ends.iter().map(move |end| end.to_le_bytes()[byte]))
            .collect();
        let pool = Pool {
            starts: super::super::view::Starts::of(super::super::view::Planes32::of(&planes)),
            bytes: &bytes,
        };
        let table = HashTable::build(6, pool, 3);
        let find = |key: &str| table.find(key.as_bytes(), pool);
        // The second spelling of one folded text keeps the first id.
        assert_eq!(find("ADD"), Some(0));
        assert_eq!(find("getmessage"), Some(2));
        assert_eq!(find("TOSTRING"), Some(3));
        assert_eq!(find("X"), Some(4));
        assert_eq!(find("A-VERY-LONG-MEMBER-NAME-1"), Some(5));
        for miss in [
            "",
            "ad",
            "Ade",
            "Adds",
            "GetMessag",
            "GetMessagf",
            "a-very-long-member-name-2",
        ] {
            assert_eq!(find(miss), None, "{miss}");
        }
    }

    /// The starts of a pool over 64 KB do not fit a `u16`: none is decoded, and the table and the
    /// texts are read from the planes. A pool of 64 KB or less decodes every start.
    #[test]
    fn a_pool_over_64_kb_is_read_from_its_planes() {
        use super::super::view::{Planes32, Starts};
        for (count, decoded) in [(5_000u32, true), (9_000, false)] {
            // Names of eight bytes: 9,000 of them are 72,000 bytes.
            let names: Vec<String> = (0..count).map(|id| format!("n{id:07}")).collect();
            let mut ends = vec![0u32];
            let mut bytes = Vec::new();
            for name in &names {
                bytes.extend_from_slice(name.as_bytes());
                ends.push(u32::try_from(bytes.len()).expect("a short pool"));
            }
            let planes: Vec<u8> = (0..4)
                .flat_map(|byte| ends.iter().map(move |end| end.to_le_bytes()[byte]))
                .collect();
            let starts = Starts::of(Planes32::of(&planes));
            let starts_u16 = starts.decode();
            assert_eq!(!starts_u16.is_empty(), decoded, "{count} names");
            let pool = Pool {
                starts: starts.with_decoded(&starts_u16),
                bytes: &bytes,
            };
            let table = HashTable::build(count, pool, 3);
            for (id, name) in (0..).zip(&names) {
                assert_eq!(pool.text(id), name.as_bytes());
                assert_eq!(table.find(name.to_uppercase().as_bytes(), pool), Some(id));
            }
            assert_eq!(table.find(b"n9999999", pool), None);
        }
    }

    /// Each type name and member name of the shipped catalog, in three cases and with a near
    /// miss of each, finds the same id through the table as through the binary search of the
    /// sorted pool. And no run of the tables is long.
    #[test]
    fn the_tables_answer_as_the_search_of_the_shipped_catalog() {
        use crate::builtin::{BuiltinNameId, Catalog};
        let catalog = Catalog::shipped();
        let variants = |text: &str| {
            let mut longer = text.to_string();
            longer.push('x');
            // The same length, with the last byte one higher: a near miss in each word.
            let mut other = text.as_bytes().to_vec();
            if let Some(last) = other.last_mut() {
                *last = last.wrapping_add(1);
            }
            vec![
                text.to_string(),
                text.to_ascii_uppercase(),
                text.to_ascii_lowercase(),
                longer,
                text[..text.len() - 1].to_string(),
                String::from_utf8_lossy(&other).into_owned(),
            ]
        };
        for ty in catalog.types() {
            for name in variants(catalog.ty(ty).name()) {
                let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", &name));
                assert_eq!(
                    catalog.type_named(prefix, simple),
                    catalog.type_named_by_search(prefix, simple),
                    "{name}"
                );
                assert_eq!(
                    catalog.type_named("", &name),
                    catalog.type_named_by_search("", &name),
                    "{name}"
                );
            }
        }
        for id in 0..catalog.name_count() {
            for text in variants(catalog.name_text(BuiltinNameId::from_index(id))) {
                assert_eq!(
                    catalog.member_name(&text),
                    catalog.member_name_by_search(&text),
                    "{text}"
                );
            }
        }
        for long in ["x".repeat(65), "x".repeat(200)] {
            assert_eq!(catalog.member_name(&long), None);
            assert_eq!(catalog.type_named("", &long), None);
        }
        let (types, names) = catalog
            .lookup_tables()
            .expect("the shipped catalog has tables");
        assert!(
            Catalog::decode(crate::builtin::shipped_bytes())
                .expect("the shipped bytes decode")
                .lookup_tables()
                .is_none()
        );
        // The table of the types has two slots for each name, the table of the member names
        // three for each two (35 in its longest run in the shipped catalog).
        assert!(types.longest_run() <= 16, "{}", types.longest_run());
        assert!(names.longest_run() <= 40, "{}", names.longest_run());
    }

    /// Each type reference of the shipped catalog reads the same through the decoded table as
    /// through the decode of its packed bits.
    #[test]
    fn the_decoded_references_are_those_of_the_column() {
        use crate::builtin::format::Group;
        use crate::builtin::{BuiltinTypeRef, Catalog, shipped_bytes};
        let shipped = Catalog::shipped();
        let decoded = Catalog::decode(shipped_bytes()).expect("the shipped bytes decode");
        let count = shipped.count(Group::TypeRefs);
        assert!(count > 100);
        for id in 0..count {
            let id = BuiltinTypeRef::from_index(id);
            assert_eq!(shipped.type_ref(id), decoded.type_ref(id), "{id:?}");
        }
    }
}
