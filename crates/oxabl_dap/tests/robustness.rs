//! Damaged input never panics. The fuzz target `dap` does the same with libFuzzer; this keeps the
//! check in `cargo test`, with a seeded generator so a failure repeats.

use std::io::{BufReader, Cursor};

use oxabl_dap::args::{self, AttachArguments, LaunchArguments, SetBreakpointsArguments};
use oxabl_dap::framing::{BODY_BYTES_MAX, read_message};
use oxabl_dap::message::parse_request;

struct Generator(u64);

impl Generator {
    fn next(&mut self) -> u64 {
        // xorshift64
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }

    fn below(&mut self, limit: usize) -> usize {
        let limit = u64::from(u32::try_from(limit).unwrap_or(u32::MAX));
        usize::try_from(self.next() % limit).unwrap_or(0)
    }
}

const REQUESTS: [&str; 4] = [
    r#"{"seq":1,"type":"request","command":"launch","arguments":{"command":["_progres","-p","{wrapper}"],"program":"/w/a.p","propath":["/w"],"port":4000,"stopOnEntry":true}}"#,
    r#"{"seq":2,"type":"request","command":"attach","arguments":{"host":"h","port":70000}}"#,
    r#"{"seq":3,"type":"request","command":"setBreakpoints","arguments":{"source":{"path":"/w/a.p"},"breakpoints":[{"line":3}]}}"#,
    r#"{"seq":4,"type":"request","command":"stackTrace","arguments":{"threadId":1,"levels":"x"}}"#,
];

fn framed(body: &[u8]) -> Vec<u8> {
    let mut message = format!("Content-Length: {}\r\n\r\n", body.len()).into_bytes();
    message.extend_from_slice(body);
    message
}

// Reads every message of the stream and parses each as a request with every kind of arguments.
fn drive(stream: &[u8]) {
    let mut reader = BufReader::with_capacity(7, Cursor::new(stream));
    for _ in 0..64 {
        match read_message(&mut reader) {
            Ok(Some(body)) => {
                assert!(body.len() <= BODY_BYTES_MAX);
                if let Ok(request) = parse_request(&body) {
                    drop(args::read::<LaunchArguments>(&request.arguments));
                    drop(args::read::<AttachArguments>(&request.arguments));
                    drop(args::read::<SetBreakpointsArguments>(&request.arguments));
                }
            }
            Ok(None) | Err(_) => return,
        }
    }
}

#[test]
fn garbage_and_damaged_requests_never_panic() {
    let mut random = Generator(0x9e37_79b9_7f4a_7c15);
    for round in 0..4000 {
        let mut bytes = match round % 3 {
            0 => (0..random.below(300))
                .map(|_| u8::try_from(random.below(256)).unwrap())
                .collect(),
            _ => framed(REQUESTS[random.below(REQUESTS.len())].as_bytes()),
        };
        // Damage: flip some bytes, drop a tail, or repeat a piece.
        for _ in 0..random.below(4) {
            if bytes.is_empty() {
                break;
            }
            let at = random.below(bytes.len());
            match random.below(3) {
                0 => bytes[at] = u8::try_from(random.below(256)).unwrap(),
                1 => bytes.truncate(at),
                _ => {
                    let piece = bytes[at..].to_vec();
                    bytes.extend(piece);
                }
            }
        }
        drive(&bytes);
    }
}
