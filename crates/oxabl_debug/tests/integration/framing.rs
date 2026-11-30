//! Frames end at a NUL and TCP cuts them anywhere: a frame cut in two is one frame.

use oxabl_debug::{FrameBuffer, FrameError, Value};

use crate::fake_avm::{Step, expect, frames};
use crate::rig::{Rig, listing, must};

fn drain(buffer: &mut FrameBuffer, into: &mut Vec<Vec<u8>>) {
    while let Some(frame) = must(buffer.next_frame()) {
        into.push(frame);
    }
}

fn transcript() -> Vec<u8> {
    frames(&[
        "MSG_DISPLAY",
        "MSG_ENTER;",
        &listing("dbg1.p", 44151, 36, &[(36, 2), (44, 3)]),
        "MSG_VARIABLES;\ncSemi;CHARACTER;?;V;0;RW;\u{12}11\"a;b~nc~rd\";\n",
        "STACK-IDE;\nY;16;*LOCAL*;Y;Child.cls;Child;Greet;Child.cls;16;\n\n",
        "",
        "MSG_EXIT;",
    ])
}

#[test]
fn frames_come_out_the_same_for_every_cut_of_the_stream() {
    let bytes = transcript();
    let mut whole = FrameBuffer::new();
    whole.push(&bytes);
    let mut expected = Vec::new();
    drain(&mut whole, &mut expected);
    assert_eq!(expected.len(), 7);
    assert_eq!(expected[5], b"", "an empty frame is a frame");

    for cut in 0..=bytes.len() {
        let mut buffer = FrameBuffer::new();
        let mut got = Vec::new();
        buffer.push(&bytes[..cut]);
        drain(&mut buffer, &mut got);
        buffer.push(&bytes[cut..]);
        drain(&mut buffer, &mut got);
        assert_eq!(got, expected, "cut at byte {cut}");
        assert_eq!(buffer.pending_bytes(), 0);
    }
}

#[test]
fn frames_come_out_the_same_one_byte_at_a_time() {
    let bytes = transcript();
    let mut buffer = FrameBuffer::new();
    let mut got = Vec::new();
    for byte in &bytes {
        buffer.push(std::slice::from_ref(byte));
        drain(&mut buffer, &mut got);
    }
    assert_eq!(got.len(), 7);
}

#[test]
fn a_frame_over_the_limit_is_an_error_with_or_without_its_nul() {
    let mut buffer = FrameBuffer::with_limit(8);
    buffer.push(b"123456789");
    assert_eq!(
        buffer.next_frame(),
        Err(FrameError::TooLong { limit_bytes: 8 })
    );

    let mut buffer = FrameBuffer::with_limit(8);
    buffer.push(b"123456789\0");
    assert_eq!(
        buffer.next_frame(),
        Err(FrameError::TooLong { limit_bytes: 8 })
    );

    // A frame of exactly the limit is fine.
    let mut buffer = FrameBuffer::with_limit(8);
    buffer.push(b"12345678\0");
    assert_eq!(must(buffer.next_frame()), Some(b"12345678".to_vec()));
}

#[test]
fn the_start_up_frames_cut_in_pieces_still_start_the_session() {
    let whole = frames(&[
        "MSG_DISPLAY",
        "MSG_ENTER;",
        &listing("dbg1.p", 44151, 0, &[]),
    ]);
    // Cut inside `MSG_ENTER`, inside the listing, and just before the last NUL.
    let enter = whole.windows(5).position(|w| w == b"MSG_E").expect("enter") + 5;
    let in_listing = whole.len() - 20;
    let last = whole.len() - 1;
    let pieces = vec![
        whole[..enter].to_vec(),
        whole[enter..in_listing].to_vec(),
        whole[in_listing..last].to_vec(),
        whole[last..].to_vec(),
    ];
    let mut rig = Rig::new(vec![
        expect("SETPROP IDE 1"),
        expect("SETPROP RELPATH 0 GENLISTING 1"),
        Step::Key,
        Step::Quiet,
        Step::Pieces(pieces),
    ]);
    let key = rig.key();
    let stop = must(rig.client.start(move || key.press()));
    assert_eq!(stop.listing.file, "/work/dbg1.p");
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_value_cut_inside_its_length_prefix_and_inside_its_text_is_one_value() {
    let frame = frames(&["MSG_ARRAY;a;\n1;W;\u{12}8\"a;b~nc\";\n2;W;?;\n"]);
    // Cut after the 0x12 byte, inside the digits-less prefix, inside the text, and at the end.
    let prefix = frame.iter().position(|&b| b == 0x12).expect("prefix");
    let pieces = vec![
        frame[..=prefix].to_vec(),
        frame[prefix + 1..prefix + 6].to_vec(),
        frame[prefix + 6..frame.len() - 1].to_vec(),
        frame[frame.len() - 1..].to_vec(),
    ];
    let (mut rig, _) = Rig::started(vec![expect("GET-ARRAY a"), Step::Pieces(pieces)]);
    let items = must(rig.client.array("a"));
    assert_eq!(items.len(), 2);
    assert_eq!(items[0].value, Value::Text("a;b\nc".to_owned()));
    assert_eq!(items[1].value, Value::Unknown);
    assert_eq!(rig.finish(), Ok(()));
}

#[test]
fn a_frame_over_the_limit_is_dropped_up_to_its_nul_and_the_next_frame_is_read() {
    let stream = b"123456789012\0ok\0";
    for piece in 1..=stream.len() {
        let mut buffer = FrameBuffer::with_limit(8);
        let mut frames = Vec::new();
        let mut errors = 0;
        for bytes in stream.chunks(piece) {
            buffer.push(bytes);
            loop {
                match buffer.next_frame() {
                    Ok(Some(frame)) => frames.push(frame),
                    Ok(None) => break,
                    Err(FrameError::TooLong { .. }) => errors += 1,
                }
            }
        }
        assert_eq!(errors, 1, "pieces of {piece}");
        assert_eq!(frames, [b"ok".to_vec()], "pieces of {piece}");
        assert_eq!(buffer.pending_bytes(), 0);
    }
}
