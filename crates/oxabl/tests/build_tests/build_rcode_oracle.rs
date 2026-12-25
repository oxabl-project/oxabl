//! The verdicts of the r-code oracle that the opt-in OpenEdge suites use
//! (`common::openedge::oracle`), on bytes made here.

use crate::common::openedge::oracle::{Oracle, Verdict};

/// Where the address slot of [`compile`] starts.
const SLOT_AT: usize = 24;

/// A file as two processes write it: a header with the compile time, text, an
/// address, and text after it.
fn compile(time: u32, address: u64) -> Vec<u8> {
    let mut bytes = vec![0x09, 0xd3, 0xce, 0x56];
    bytes.extend(time.to_le_bytes());
    bytes.extend(*b"text before the.");
    assert_eq!(bytes.len(), SLOT_AT);
    bytes.extend(address.to_le_bytes());
    bytes.extend(*b"\0Text after it..");
    bytes
}

const FIRST: u64 = 0x55f9_d2dc_0008;
const SECOND: u64 = 0x5571_aeb6_f008;
/// Its low byte is not that of the baseline: the slot must cover it.
const THIRD: u64 = 0x7f42_0ff4_c1d0;

fn baseline() -> Oracle {
    Oracle::new(&[&compile(1, FIRST), &compile(2, SECOND)]).expect("a baseline")
}

fn changed(at: usize) -> Vec<u8> {
    let mut bytes = compile(3, THIRD);
    bytes[at] ^= 0x01;
    bytes
}

fn refusal(samples: &[&[u8]]) -> String {
    Oracle::new(samples).expect_err("no baseline")
}

#[test]
fn another_compile_time_and_address_are_equal() {
    assert_eq!(baseline().verdict(&compile(3, THIRD)), Verdict::Equal);
}

#[test]
fn every_byte_around_a_slot_is_checked() {
    let oracle = baseline();
    let length = compile(3, THIRD).len();
    for at in (8..SLOT_AT).chain(SLOT_AT + 8..length) {
        assert!(
            matches!(oracle.verdict(&changed(at)), Verdict::Different(_)),
            "a change at offset {at} is not reported"
        );
    }
}

#[test]
fn a_slot_without_an_address_is_different() {
    for other in [0, 0x1234, u64::MAX] {
        assert!(
            matches!(
                baseline().verdict(&compile(3, other)),
                Verdict::Different(_)
            ),
            "{other:#x} passes as an address"
        );
    }
}

/// A slot that the baseline does not show to vary is content, also when it
/// looks like an address.
#[test]
fn a_constant_address_is_content() {
    let oracle = Oracle::new(&[&compile(1, FIRST), &compile(2, FIRST)]).expect("a baseline");
    assert!(matches!(
        oracle.verdict(&compile(3, SECOND)),
        Verdict::Different(_)
    ));
}

#[test]
fn another_size_is_different() {
    let mut longer = compile(3, THIRD);
    longer.push(0);
    assert!(matches!(baseline().verdict(&longer), Verdict::Different(_)));
}

#[test]
fn what_the_oracle_cannot_judge_is_not_comparable() {
    let one = compile(1, FIRST);
    assert!(refusal(&[&one]).contains("one compile"));

    let mut longer = compile(2, SECOND);
    longer.push(0);
    assert!(refusal(&[&one, &longer]).contains("size"));

    let mut other_text = compile(2, SECOND);
    other_text[10] ^= 0x01;
    assert!(refusal(&[&one, &other_text]).contains("offset 10"));

    let text = b"MESSAGE 1.\n".to_vec();
    assert!(refusal(&[&text, &text]).contains("r-code"));
    assert!(matches!(
        baseline().verdict(&text),
        Verdict::NotComparable(_)
    ));
}

/// Where the name of the first record of [`with_records`] starts.
const NAME_AT: usize = 26;

/// A file with a name record, then bytes that look like the padding of one but
/// are in none: `stray` stands where `padding` stands in the record.
fn with_records(padding: [u8; 6], stray: u8) -> Vec<u8> {
    let mut bytes = vec![0x09, 0xd3, 0xce, 0x56];
    bytes.extend(7u32.to_le_bytes());
    // The record: its size, two constants, the length of the name, the tag,
    // the size of the slot above 8 and the slot.
    bytes.extend(40u16.to_le_bytes());
    bytes.extend(0x10u32.to_le_bytes());
    bytes.extend(0u32.to_le_bytes());
    bytes.extend(9u16.to_le_bytes());
    bytes.extend([0x04, 0x01]);
    bytes.extend(8u32.to_le_bytes());
    assert_eq!(bytes.len(), NAME_AT);
    bytes.extend(*b"make_rows\0");
    bytes.extend(padding);
    bytes.extend(*b"text\0");
    bytes.push(stray);
    bytes
}

const PADDING: [u8; 6] = [0, 0, 0x55, 0, 0, 0];

fn record_oracle() -> Oracle {
    let file = with_records(PADDING, 0x55);
    Oracle::new(&[&file, &file]).expect("a baseline")
}

#[test]
fn what_the_compiler_leaves_behind_a_name_is_not_compared() {
    for padding in [[0, 0, 0x56, 0, 0, 0], *b"this\0\0", [0; 6]] {
        let other = with_records(padding, 0x55);
        assert_eq!(record_oracle().verdict(&other), Verdict::Equal);
        // Two compiles that differ there are a baseline.
        let oracle = Oracle::new(&[&with_records(PADDING, 0x55), &other]).expect("a baseline");
        assert_eq!(
            oracle.verdict(&with_records(*b"abcdef", 0x55)),
            Verdict::Equal
        );
    }
}

#[test]
fn the_same_byte_at_another_place_is_compared() {
    let stray = with_records(PADDING, 0x56);
    assert!(matches!(
        record_oracle().verdict(&stray),
        Verdict::Different(_)
    ));
    let both = with_records([0, 0, 0x56, 0, 0, 0], 0x56);
    assert!(matches!(
        record_oracle().verdict(&both),
        Verdict::Different(_)
    ));
    let why = refusal(&[&with_records(PADDING, 0x55), &stray]);
    assert!(why.contains("outside an address slot"), "{why}");
}

const PADDING_AT: std::ops::Range<usize> = NAME_AT + 10..NAME_AT + 16;

#[test]
fn every_byte_around_a_padding_is_compared() {
    let oracle = record_oracle();
    let file = with_records(PADDING, 0x55);
    for at in 8..file.len() {
        let mut other = file.clone();
        other[at] ^= 0x01;
        let padding = PADDING_AT.contains(&at);
        assert_eq!(
            oracle.verdict(&other) == Verdict::Equal,
            padding,
            "offset {at}"
        );
        assert_eq!(oracle.ignores(at), padding, "offset {at}");
    }
    assert_eq!(oracle.ignored(), 4 + PADDING_AT.len());
}

/// Padding counts only behind a record whose numbers agree: with one of them
/// wrong, or a name that does not end where its length says, the bytes are
/// content.
#[test]
fn a_record_that_does_not_agree_has_no_padding() {
    let broken = |at: usize, value: u8| {
        let mut file = with_records(PADDING, 0x55);
        file[at] = value;
        let oracle = Oracle::new(&[&file, &file]).expect("a baseline");
        file[PADDING_AT.start + 2] = 0x56;
        matches!(oracle.verdict(&file), Verdict::Different(_))
    };
    let file = with_records(PADDING, 0x55);
    for (at, &byte) in file.iter().enumerate().take(PADDING_AT.start).skip(8) {
        // Another character of the name leaves a whole record.
        let another_name = (NAME_AT..NAME_AT + 9).contains(&at);
        assert_eq!(broken(at, byte ^ 0x01), !another_name, "offset {at}");
    }
    assert!(broken(NAME_AT + 4, 0), "a zero byte inside the name");
}
