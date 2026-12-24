//! The sample check of class signatures, without the compiles: which of the
//! units that a signature keeps to compile, and whether a kept r-code is what
//! the compiler gives now.

use std::collections::BTreeSet;

use super::oracle::{Oracle, Verdict};

/// The `count` of `units` to compile: another choice for every `salt`, so that
/// builds over time cover every unit.
pub fn choose<'a>(units: &[(u32, &'a str)], salt: &str, count: usize) -> Vec<(u32, &'a str)> {
    let mut ranked: Vec<_> = units
        .iter()
        .map(|&(unit, path)| {
            let mut hasher = blake3::Hasher::new();
            hasher.update(salt.as_bytes());
            hasher.update(&[0]);
            hasher.update(path.as_bytes());
            (*hasher.finalize().as_bytes(), unit, path)
        })
        .collect();
    ranked.sort_unstable();
    ranked
        .into_iter()
        .take(count)
        .map(|(_, unit, path)| (unit, path))
        .collect()
}

/// Whether `kept` is what the compiles of its unit, two or more by separate
/// processes, give.
///
/// R-code holds the time stamp of each table it reads, which a schema that was
/// loaded again changes. `stamps` are the ones of the databases now: where a
/// compile holds one, the four bytes are compared in no file, so the older
/// stamp that `kept` holds there does not count.
pub fn compare(compiles: &[&[u8]], kept: &[u8], stamps: &[i32]) -> Verdict {
    let first = compiles.first().copied().unwrap_or_default();
    let places = stamp_places(first, stamps);
    let blank: Vec<Vec<u8>> = compiles
        .iter()
        .map(|bytes| blanked(bytes, &places))
        .collect();
    let samples: Vec<&[u8]> = blank.iter().map(Vec::as_slice).collect();
    match Oracle::new(&samples) {
        Ok(oracle) => oracle.verdict(&blanked(kept, &places)),
        Err(why) => Verdict::NotComparable(why),
    }
}

/// Whether two r-codes name the same built-in generic types. The compiler
/// leaves out the types that one builds on when its process met them before.
pub fn same_generic_types(a: &[u8], b: &[u8]) -> bool {
    generic_types(a) == generic_types(b)
}

/// Each name of a type of `Progress.Collections` in `rcode`, up to the zero
/// byte that ends it.
fn generic_types(rcode: &[u8]) -> BTreeSet<&[u8]> {
    const PACKAGE: &[u8] = b"Progress.Collections.";
    rcode
        .split(|&byte| byte == 0)
        .filter_map(|text| {
            let at = text
                .windows(PACKAGE.len())
                .position(|part| part == PACKAGE)?;
            Some(&text[at..])
        })
        .collect()
}

/// The offsets where `bytes` holds one of `stamps`, in either byte order.
fn stamp_places(bytes: &[u8], stamps: &[i32]) -> Vec<usize> {
    let mut wanted: Vec<[u8; 4]> = stamps
        .iter()
        .flat_map(|stamp| [stamp.to_le_bytes(), stamp.to_be_bytes()])
        .collect();
    wanted.sort_unstable();
    bytes
        .windows(4)
        .enumerate()
        .filter(|(_, window)| {
            wanted
                .binary_search_by(|w| w.as_slice().cmp(window))
                .is_ok()
        })
        .map(|(at, _)| at)
        .collect()
}

fn blanked(bytes: &[u8], places: &[usize]) -> Vec<u8> {
    let mut blank = bytes.to_vec();
    for &at in places {
        if let Some(slot) = blank.get_mut(at..at + 4) {
            slot.fill(0);
        }
    }
    blank
}

#[cfg(test)]
mod tests {
    use super::*;

    const UNITS: [(u32, &str); 4] = [(0, "a.p"), (1, "b.p"), (2, "c.p"), (3, "d.p")];

    fn rcode(time: u32, stamp: i32, body: &str) -> Vec<u8> {
        let mut bytes = vec![0x09, 0xd3, 0xce, 0x56];
        bytes.extend(time.to_le_bytes());
        bytes.extend(b"table ");
        bytes.extend(stamp.to_le_bytes());
        bytes.extend(body.as_bytes());
        bytes
    }

    #[test]
    fn every_unit_is_chosen_by_some_build_and_never_more_than_the_count() {
        let mut seen = std::collections::BTreeSet::new();
        for build in 0..200 {
            let chosen = choose(&UNITS, &build.to_string(), 2);
            assert_eq!(chosen.len(), 2);
            assert_ne!(chosen[0], chosen[1]);
            seen.extend(chosen);
        }
        assert_eq!(seen.len(), UNITS.len());
        assert_eq!(choose(&UNITS, "build", 9).len(), UNITS.len());
        assert!(choose(&UNITS, "build", 0).is_empty());
    }

    #[test]
    fn a_table_stamp_of_another_load_of_the_schema_does_not_count() {
        let compiles = [rcode(1, 1_798_054_260, "x"), rcode(2, 1_798_054_260, "x")];
        let kept = rcode(0, 1_798_054_256, "x");
        let [a, b] = [compiles[0].as_slice(), compiles[1].as_slice()];

        assert_eq!(compare(&[a, b], &kept, &[1_798_054_260]), Verdict::Equal);
        assert!(matches!(
            compare(&[a, b], &kept, &[]),
            Verdict::Different(_)
        ));
        assert!(matches!(
            compare(&[a, b], &rcode(0, 1_798_054_256, "y"), &[1_798_054_260]),
            Verdict::Different(_)
        ));
    }

    #[test]
    fn r_codes_that_name_other_generic_types_are_told_apart() {
        const ITEMS: &str = "\u{1}Progress.Collections.HashMap<pkg.Item,pkg.Item>\0";
        const SUPER: &str = "Progress.Collections.IMap<pkg.Item,pkg.Item>\0";
        let of = |time, names: &str| rcode(time, 7, &format!("\0{names}pkg.Item\0"));

        assert!(same_generic_types(&of(1, ITEMS), &of(2, ITEMS)));
        assert!(same_generic_types(&of(1, ""), &of(2, "pkg.Other\0")));
        let long = format!("{ITEMS}{SUPER}");
        assert!(!same_generic_types(&of(1, ITEMS), &of(1, &long)));
        assert!(!same_generic_types(&of(1, &long), &of(1, ITEMS)));
    }

    #[test]
    fn compiles_that_vary_are_not_comparable() {
        let (a, b) = (rcode(1, 7, "one"), rcode(1, 7, "two"));
        assert!(matches!(
            compare(&[&a, &b], &a, &[]),
            Verdict::NotComparable(_)
        ));
    }
}
