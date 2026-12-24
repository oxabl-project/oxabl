//! The r-code oracle. It says whether two r-code files are the same compile
//! result: equal, different, or not comparable.
//!
//! r-code is not byte-deterministic. Two compiles of one source by two AVM
//! processes that compiled the same before (measured on OpenEdge 12.8.9, Linux
//! x86-64) differ in two places only:
//!
//! - the 4 bytes of the compile time at offset 4 of the header, and
//! - 8-byte slots that hold a memory address of the compiler process.
//!
//! The oracle ignores the compile time, and a slot only when the baseline
//! compiles show that it varies and holds an address in each of them. Every
//! other byte must be equal. A baseline that varies in another way is not
//! comparable, and so is a file that does not start as little-endian r-code.
//! So a doubt is never `Equal`.
//!
//! What a process compiled before can add types to the r-code of a unit
//! (`compile-key.md`, "R-code that depends on earlier compiles"). The oracle
//! reports that as different.
//!
//! The baseline compiles must come from separate AVM processes: one process
//! can write the same address twice, and then the slot does not show.

use std::collections::BTreeSet;
use std::ops::Range;

const MAGIC: [u8; 4] = [0x09, 0xd3, 0xce, 0x56];
const COMPILE_TIME: Range<usize> = 4..8;
const SLOT: usize = 8;
/// User-space addresses of a 64-bit process above 1 TiB. The range is narrow
/// enough that the same bytes read one offset off are not in it.
const ADDRESSES: Range<u64> = 1 << 40..1 << 47;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Verdict {
    Equal,
    /// What differs.
    Different(String),
    /// Why no statement is possible.
    NotComparable(String),
}

/// What compiles of one source give: one of them, and the slots that vary.
#[derive(Debug, Clone)]
pub struct Oracle {
    reference: Vec<u8>,
    /// The first offset of each slot.
    slots: BTreeSet<usize>,
}

impl Oracle {
    /// From two or more compiles of one unit; otherwise why they cannot serve
    /// as a baseline.
    pub fn new(samples: &[&[u8]]) -> Result<Oracle, String> {
        let [first, others @ ..] = samples else {
            return Err("no compile".to_string());
        };
        if others.is_empty() {
            return Err("one compile cannot show what varies".to_string());
        }
        if samples.iter().any(|sample| !is_rcode(sample)) {
            return Err("not little-endian r-code".to_string());
        }
        if others.iter().any(|other| other.len() != first.len()) {
            return Err("compiles of one source differ in size".to_string());
        }
        let varying: BTreeSet<usize> = others
            .iter()
            .flat_map(|other| differing(first, other))
            .filter(|offset| !COMPILE_TIME.contains(offset))
            .collect();
        let mut slots = BTreeSet::new();
        let mut covered = COMPILE_TIME.end;
        for offset in varying {
            if offset < covered {
                continue;
            }
            let start = (covered.max(offset.saturating_sub(SLOT - 1))..=offset)
                .rev()
                .find(|&start| samples.iter().all(|sample| holds_address(sample, start)))
                .ok_or_else(|| {
                    format!(
                        "compiles of one source differ at offset {offset}, outside an address slot"
                    )
                })?;
            slots.insert(start);
            covered = start + SLOT;
        }
        Ok(Oracle {
            reference: first.to_vec(),
            slots,
        })
    }

    /// Whether `other` is the compile result of the baseline.
    pub fn verdict(&self, other: &[u8]) -> Verdict {
        if !is_rcode(other) {
            return Verdict::NotComparable("not little-endian r-code".to_string());
        }
        if other.len() != self.reference.len() {
            return Verdict::Different(format!(
                "sizes differ: {} and {}",
                self.reference.len(),
                other.len()
            ));
        }
        if let Some(start) = self
            .slots
            .iter()
            .find(|&&start| !holds_address(other, start))
        {
            return Verdict::Different(format!("the slot at offset {start} holds no address"));
        }
        let outside: Vec<usize> = differing(&self.reference, other)
            .filter(|&offset| !self.ignores(offset))
            .collect();
        match outside.is_empty() {
            true => Verdict::Equal,
            false => Verdict::Different(format!(
                "{} bytes differ, the first at offsets {:?}",
                outside.len(),
                &outside[..outside.len().min(8)]
            )),
        }
    }

    /// Whether the oracle does not compare the byte at `offset`.
    pub fn ignores(&self, offset: usize) -> bool {
        COMPILE_TIME.contains(&offset)
            || self
                .slots
                .range(..=offset)
                .next_back()
                .is_some_and(|&start| offset < start + SLOT)
    }

    /// The first compile of the baseline.
    pub fn reference(&self) -> &[u8] {
        &self.reference
    }

    /// The number of bytes that the oracle ignores.
    pub fn ignored(&self) -> usize {
        COMPILE_TIME.len() + self.slots.len() * SLOT
    }
}

fn is_rcode(bytes: &[u8]) -> bool {
    bytes.len() >= COMPILE_TIME.end && bytes.starts_with(&MAGIC)
}

fn holds_address(bytes: &[u8], start: usize) -> bool {
    bytes
        .get(start..start + SLOT)
        .and_then(|slot| slot.try_into().ok())
        .is_some_and(|slot| ADDRESSES.contains(&u64::from_le_bytes(slot)))
}

fn differing<'a>(a: &'a [u8], b: &'a [u8]) -> impl Iterator<Item = usize> + 'a {
    a.iter()
        .zip(b)
        .enumerate()
        .filter(|(_, (left, right))| left != right)
        .map(|(offset, _)| offset)
}
