#![no_main]

use libfuzzer_sys::fuzz_target;
use oxabl_dap::vars::format::VALUE_CHARS_MAX;
use oxabl_dap::vars::{HANDLES_MAX, Handles, items_of_reply};
use oxabl_debug::{Encoding, FrameBuffer, ParseReason, parse_frame};

const LIMIT_BYTES: usize = 64 * 1024;

// The frames of a stream pushed in pieces of `piece` bytes, and how many frames were too long.
fn frames_of(stream: &[u8], piece: usize) -> (Vec<Vec<u8>>, u32) {
    let mut buffer = FrameBuffer::with_limit(LIMIT_BYTES);
    let mut frames = Vec::new();
    let mut too_long = 0;
    for bytes in stream.chunks(piece) {
        buffer.push(bytes);
        loop {
            match buffer.next_frame() {
                Ok(Some(frame)) => frames.push(frame),
                Ok(None) => break,
                Err(_) => too_long += 1,
            }
        }
    }
    (frames, too_long)
}

// The first byte picks the code page and the size of the pieces; the rest is the stream. The
// framing, also past a frame over the limit, never depends on where the stream is cut, and a frame
// the parser cannot read is an error that holds the frame, never a panic. A frame that parses is
// shown as the variables view of the debug adapter shows it: no panic, a value within
// `VALUE_CHARS_MAX` characters, and no more references than `HANDLES_MAX`.
fuzz_target!(|data: &[u8]| {
    let Some((&control, stream)) = data.split_first() else {
        return;
    };
    let encoding = if control & 1 == 0 {
        Encoding::Latin1
    } else {
        Encoding::Utf8
    };
    let piece = usize::from(control >> 1) + 1;
    let whole = frames_of(stream, stream.len().max(1));
    let pieces = frames_of(stream, piece);
    assert_eq!(whole, pieces, "the frames depend on the cut");

    for frame in &whole.0 {
        assert!(!frame.contains(&0), "a frame holds a NUL");
        let first = parse_frame(frame, encoding);
        let again = parse_frame(frame, encoding);
        assert_eq!(first, again, "parsing is not deterministic");
        if let Ok(reply) = &first {
            let mut handles = Handles::default();
            for item in items_of_reply(reply) {
                let shown = item.to_json(&mut handles, 0);
                let value = shown["value"].as_str().unwrap_or("");
                assert!(
                    value.chars().count() <= VALUE_CHARS_MAX + 1,
                    "a value is not cut"
                );
                assert!(shown["variablesReference"].as_i64().is_some_and(|r| r >= 0));
            }
            assert!(handles.len() <= HANDLES_MAX);
        }
        if let Err(error) = first {
            assert!(!error.to_string().is_empty());
            if !matches!(error.reason, ParseReason::Undecodable(_)) {
                assert_eq!(
                    Ok(error.frame.as_str()),
                    encoding.decode(frame).as_deref().map_err(|_| ()),
                    "the error does not hold the frame"
                );
            }
        }
    }
});
