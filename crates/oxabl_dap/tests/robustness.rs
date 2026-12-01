//! Damaged input never panics. The fuzz target `dap` does the same with libFuzzer; this keeps the
//! check in `cargo test`, with a seeded generator so a failure repeats.

use std::io::{BufReader, Cursor};

use oxabl_dap::args::{self, AttachArguments, LaunchArguments, SetBreakpointsArguments};
use oxabl_dap::framing::{BODY_BYTES_MAX, read_message};
use oxabl_dap::message::parse_request;
use oxabl_dap::pasoe::words::{self, Variables, WORD_BYTES_MAX, WORDS_MAX};
use oxabl_dap::pasoe::{params, properties};
use oxabl_dap::rules::{Num, Reference, Rule, Scope, Val, decide};
use oxabl_dap::vars::format::VALUE_CHARS_MAX;
use oxabl_dap::vars::{EXPRESSION_CHARS_MAX, HANDLES_MAX, Handles, items_of_reply, validate};
use oxabl_debug::{Encoding, parse_frame};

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

// Frames as the AVM writes them (observed on 12.8.9, with synthetic names and values).
const REPLIES: [&str; 8] = [
    "MSG_VARIABLES;\niCount;INTEGER;?;V;0;RW;1;\ncText;CHARACTER;?;V;0;RW;\u{12}12\"alpha;beta\";\naInt;INTEGER;?;V;3;R;[3];\naDyn;INTEGER;?;V;-32767;R;[2];\noHolder;Progress.Lang.Object;Holder;V;0;R;1002  (Class Holder);\nrRaw;RAW;?;V;0;R;00 00 e8 17 ...;\n",
    "MSG_PARAMETERS;\nINPUT;ipName;CHARACTER;0;RW;\u{12}5\"abc\";\nINPUT TABLE;ttOrder;UNKNOWN;0;R;...;\nOUTPUT DATASET;dsOrder;UNKNOWN;0;R;...;\nBUFFER;pBuf;UNKNOWN;0;R;...;\n",
    "MSG_BUFFERS;\nttOrder;IMPLICIT TEMP-TABLE ;\nbOrder;EXPLICIT TEMP-TABLE (for ttOrder);\n",
    "MSG_FIELDS;ttOrder;\nordNum;INTEGER;RW;2;\nordName;CHARACTER;RW;\u{12}8\"second\";\nordAmt;DECIMAL;R;** Unavailable **;\n",
    "MSG_CLASSINFO;0;oHolder;Holder;Y;HolderBase;V;Tag;CHARACTER;1;RW;\u{12}5\"tag\";V;Sizes;INTEGER;1;R;[2];V;Inner;HolderBase;1;R;1003  (Class HolderBase);\n",
    "MSG_ARRAY;aInt;\n1;W;10;\n2;W;20;\n3;W;?;\n",
    "MSG_WATCHPOINTS;\n1;oHolder:Inner;DECIMAL;0;R;1003  (Class HolderBase);\n2;aInt[2];INTEGER;0;RW;20;\n3;x;UNKNOWN;0;R;** Unavailable **;\n",
    "MSG_ARRAY_ERR;aNo is not an array, is not in scope, or is ambiguous;\n",
];

// Every frame that parses is shown without a panic, within the bounds of the view.
fn show(bytes: &[u8]) {
    for encoding in [Encoding::Utf8, Encoding::Latin1] {
        let Ok(reply) = parse_frame(bytes, encoding) else {
            continue;
        };
        let mut handles = Handles::default();
        for item in items_of_reply(&reply) {
            let shown = item.to_json(&mut handles, 0);
            let value = shown["value"].as_str().unwrap_or("");
            assert!(value.chars().count() <= VALUE_CHARS_MAX + 1, "{value:?}");
            assert!(shown["variablesReference"].as_i64().is_some_and(|r| r >= 0));
        }
        assert!(handles.len() <= HANDLES_MAX);
    }
}

#[test]
fn damaged_replies_never_break_the_variables_view() {
    let mut random = Generator(0x2545_f491_4f6c_dd1d);
    for _ in 0..4000 {
        let mut bytes = REPLIES[random.below(REPLIES.len())].as_bytes().to_vec();
        for _ in 0..=random.below(4) {
            if bytes.is_empty() {
                break;
            }
            let at = random.below(bytes.len());
            match random.below(4) {
                0 => bytes[at] = u8::try_from(random.below(256)).unwrap(),
                1 => bytes.truncate(at),
                2 => bytes.insert(at, b';'),
                _ => {
                    let piece = bytes[at..].to_vec();
                    bytes.extend(piece);
                }
            }
        }
        show(&bytes);
    }
    for frame in REPLIES {
        show(frame.as_bytes());
    }
}

#[test]
fn an_expression_that_passes_is_a_reference_and_nothing_else() {
    // The characters of every expression that the adapter sends to the AVM.
    let alphabet: Vec<char> = "abcZ_-$&%#09:.[]() ;=\"'+,<>@\n\0\u{e9}*".chars().collect();
    let mut random = Generator(0x1234_5678_9abc_def1);
    for _ in 0..20_000 {
        let length = random.below(24);
        let text: String = (0..length)
            .map(|_| alphabet[random.below(alphabet.len())])
            .collect();
        if let Ok(checked) = validate(&text) {
            assert!(!checked.is_empty() && checked.chars().count() <= EXPRESSION_CHARS_MAX);
            assert!(
                checked
                    .chars()
                    .all(|c| c.is_alphanumeric() || "_-$&%#:.[]".contains(c)),
                "{checked:?}"
            );
            // The brackets are balanced and are not nested.
            assert!(checked.matches('[').count() == checked.matches(']').count());
        }
    }
}

// Values for the references of a rule, chosen from the name: a number, a text, a logical value,
// the unknown value, or no value.
struct Anything;

impl Scope for Anything {
    fn read(&mut self, reference: &Reference) -> Result<Val, String> {
        let name = reference.to_string();
        let sum: usize = name.bytes().map(usize::from).sum();
        match sum % 5 {
            0 => Ok(Num::parse("12.5").map_or(Val::Unknown, Val::Num)),
            1 => Ok(Val::Text("Text ".to_string())),
            2 => Ok(Val::Logical(sum.is_multiple_of(2))),
            3 => Ok(Val::Unknown),
            _ => Err(format!("{name} has no value")),
        }
    }
}

#[test]
fn the_text_of_a_rule_never_panics_and_a_rule_that_parses_is_decided() {
    let pieces = [
        "iA", "b.c", "x[2]", "[", "]", "(", ")", "=", "<>", "<", ">=", "AND", "OR", "NOT", " ",
        "\"", "'", "~", "~\"", "1", "2.50", "-3", "?", "yes", "no", "{", "}", "\\", ":", ";", ",",
        ".", "\u{e9}", "%", "== 4", ">= 2", "% 3", "\n", "\0",
    ];
    let mut random = Generator(0x0f0f_1234_dead_beef);
    let mut parsed = 0_u32;
    for _ in 0..30_000 {
        let length = random.below(24);
        let text: String = (0..length)
            .map(|_| pieces[random.below(pieces.len())])
            .collect();
        for (condition, hit, log) in [
            (Some(text.as_str()), None, None),
            (None, Some(text.as_str()), None),
            (None, None, Some(text.as_str())),
            (None, None, Some(&format!("{{{text}}}"))),
        ] {
            if let Ok(Some(rule)) = Rule::parse(condition, hit, log) {
                parsed += 1;
                let mut hits = 0;
                for _ in 0..3 {
                    drop(decide(&rule, &mut hits, &mut Anything));
                }
            }
        }
    }
    // The generator reaches rules that parse: the test is not only about refusals.
    assert!(parsed > 100, "{parsed}");
    // Over the bounds, a text never parses.
    let long = "a".repeat(300);
    assert!(Rule::parse(Some(&long), None, None).is_err());
    let nested = format!("{}iA{}", "(".repeat(100), ")".repeat(100));
    assert!(Rule::parse(Some(&nested), None, None).is_err());
}

const PROPERTIES: &str = "%% a tool\n[AppServer]\n    applications=a,b\n\n\
[AppServer.SessMgr.a]\n    agentStartupParam=-T \"${catalina.base}/temp\" -pf /x.pf -db d -H h\n\
[AppServer.Agent.a]\n    PROPATH=${CATALINA_BASE}/code, /psc/dlc/tty\n[b]\n    k=v\\\nstray words\n";

// A damaged `openedge.properties` never panics, and what the reader keeps is within its bounds.
#[test]
fn a_damaged_properties_file_never_panics_and_stays_within_the_limits() {
    let mut random = Generator(0x0f1e_2d3c_4b5a_6978);
    let launch = std::collections::BTreeMap::new();
    let variables = Variables {
        instance: "/inst",
        launch: &launch,
    };
    for _ in 0..4000 {
        let mut bytes = PROPERTIES.as_bytes().to_vec();
        for _ in 0..=random.below(6) {
            if bytes.is_empty() {
                break;
            }
            let at = random.below(bytes.len());
            match random.below(4) {
                0 => bytes[at] = u8::try_from(random.below(128)).unwrap(),
                1 => bytes.truncate(at),
                2 => bytes.insert(at, b"=[]${}\"'\\\n"[random.below(10)]),
                _ => {
                    let piece = bytes[at..].to_vec();
                    bytes.extend(piece);
                }
            }
        }
        let text = String::from_utf8_lossy(&bytes);
        let lines = u32::try_from(text.lines().count()).unwrap();
        let Ok(read) = properties::parse(&text) else {
            continue;
        };
        for section in &read.sections {
            assert!(section.line <= lines);
            drop(read.section(&section.name));
            drop(section.get("PROPATH"));
            for entry in &section.entries {
                assert!(entry.line <= lines && !entry.key.is_empty());
                if let Ok(cut) = params::cut_comment(&entry.value) {
                    assert!(entry.value.starts_with(cut));
                }
                if let Ok(split) = words::split(&entry.value) {
                    assert!(split.len() <= WORDS_MAX);
                    for word in &split {
                        if let Ok(expanded) =
                            words::expand(word, &variables, words::Place::Word, &mut Vec::new())
                        {
                            assert!(expanded.len() <= WORD_BYTES_MAX);
                        }
                    }
                }
            }
        }
    }
}
