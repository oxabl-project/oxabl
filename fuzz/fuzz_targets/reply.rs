#![no_main]

use libfuzzer_sys::fuzz_target;
use oxabl_debug::{Encoding, FrameBuffer, ParseReason, parse_frame};

const LIMIT_BYTES: usize = 64 * 1024;

// The frames of a stream pushed in pieces of `piece` bytes, and whether the framing failed.
fn frames_of(stream: &[u8], piece: usize) -> (Vec<Vec<u8>>, bool) {
    let mut buffer = FrameBuffer::with_limit(LIMIT_BYTES);
    let mut frames = Vec::new();
    for bytes in stream.chunks(piece) {
        if buffer.push(bytes).is_err() {
            return (frames, true);
        }
        loop {
            match buffer.next_frame() {
                Ok(Some(frame)) => frames.push(frame),
                Ok(None) => break,
                Err(_) => return (frames, true),
            }
        }
    }
    (frames, false)
}

// The first byte picks the code page and the size of the pieces; the rest is the stream. The
// framing never depends on where the stream is cut, and a frame the parser cannot read is an
// error that holds the frame, never a panic.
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
