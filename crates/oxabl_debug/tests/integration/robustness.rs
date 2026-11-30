//! The reply parser and the framing on damaged input: a fixed set of valid frames, cut and
//! changed by a seeded generator. No input may panic, the frames may not depend on the cuts, and
//! an error holds the frame text. The fuzz target `reply` does the same with libFuzzer.

use oxabl_debug::{Encoding, FrameBuffer, ParseReason, parse_frame};

use crate::fake_avm::frames;
use crate::rig::{listing, must};

const ROUNDS: u32 = 20_000;

struct Lcg(u64);

impl Lcg {
    fn next(&mut self) -> u64 {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        self.0 >> 33
    }

    fn below(&mut self, bound: usize) -> usize {
        usize::try_from(self.next() % u64::try_from(bound).unwrap_or(1)).unwrap_or(0)
    }
}

fn seed_stream() -> Vec<u8> {
    frames(&[
        "MSG_DISPLAY",
        "MSG_ENTER;",
        &listing("inc1.i", 14829, 2, &[(2, 1), (-11, 2), (-11, 3)]),
        "MSG_STATUS;\nStopped at 16 in Greet Child. (3061)\n",
        "STACK-IDE;\nN;5;*LOCAL*;N;/work/wrap.p;/work/wrap.p;*NO_LABEL*;/work/wrap.p;5;\nY;45;*LOCAL*;N;/work/dbg1.p;/work/dbg1.p;*NO_LABEL*;/work/inc1.i;2;\n\n",
        "MSG_VARIABLES;\ncSemi;CHARACTER;?;V;0;RW;\u{12}11\"a;b~nc~rd\";\nl;LONGCHAR;?;V;0;R;\u{12}15(9) \"long text\";\n",
        "MSG_PARAMETERS;\nINPUT;ipName;CHARACTER;0;RW;\u{12}5\"abc\";\n",
        "MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\n",
        "MSG_FIELDS;ttOrder;\nordNum;INTEGER;RW;2;\n",
        "MSG_CLASSINFO;1;oKid;Base;Y;Progress.Lang.Object;P;BaseName;CHARACTER;1;RW;\u{12}9\"kidname\";\n",
        "MSG_ARRAY;aStr;\n1;W;\u{12}6\"t;wo\";\n",
        "MSG_WATCHPOINTS;\n1;iCount;INTEGER;0;RW;202;\n",
        "MSG_ERROR;\nInvalid debugger command: bogus command (2986)\n",
        "MSG_EXIT;",
    ])
}

fn mutate(random: &mut Lcg, stream: &mut Vec<u8>) {
    for _ in 0..=random.below(4) {
        let at = random.below(stream.len());
        match random.below(4) {
            0 => stream[at] = u8::try_from(random.below(256)).unwrap_or(0),
            1 => stream.truncate(at.max(1)),
            2 => {
                stream.remove(at);
            }
            _ => stream.insert(at, b";\n\0\x12\"~0123456789"[random.below(16)]),
        }
        if stream.is_empty() {
            stream.push(0);
        }
    }
}

fn frames_of(stream: &[u8], piece: usize) -> Vec<Vec<u8>> {
    let mut buffer = FrameBuffer::new();
    let mut out = Vec::new();
    for bytes in stream.chunks(piece) {
        must(buffer.push(bytes));
        while let Some(frame) = must(buffer.next_frame()) {
            out.push(frame);
        }
    }
    out
}

#[test]
fn damaged_streams_never_panic_and_errors_hold_their_frame() {
    let seed = seed_stream();
    let mut random = Lcg(7);
    let mut errors = 0u32;
    let mut parsed = 0u32;
    for _ in 0..ROUNDS {
        let mut stream = seed.clone();
        mutate(&mut random, &mut stream);
        let piece = 1 + random.below(64);
        let whole = frames_of(&stream, stream.len());
        assert_eq!(
            whole,
            frames_of(&stream, piece),
            "the frames depend on the cut"
        );
        for frame in &whole {
            for encoding in [Encoding::Latin1, Encoding::Utf8] {
                match parse_frame(frame, encoding) {
                    Ok(_) => parsed += 1,
                    Err(error) => {
                        errors += 1;
                        assert!(!error.to_string().is_empty());
                        if !matches!(error.reason, ParseReason::Undecodable(_)) {
                            assert_eq!(Ok(error.frame), encoding.decode(frame).map_err(|_| ()));
                        }
                    }
                }
            }
        }
    }
    // The generator reaches both outcomes: a test of only errors, or only frames, tests nothing.
    assert!(errors > 1_000, "{errors} errors");
    assert!(parsed > 1_000, "{parsed} frames");
}
