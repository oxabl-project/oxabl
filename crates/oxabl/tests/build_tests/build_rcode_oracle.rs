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
