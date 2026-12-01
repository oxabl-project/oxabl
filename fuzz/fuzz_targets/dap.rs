#![no_main]

use std::io::{self, BufReader, Read};

use libfuzzer_sys::fuzz_target;
use oxabl_dap::args::{
    self, AttachArguments, EvaluateArguments, LaunchArguments, ScopesArguments,
    SetBreakpointsArguments, VariablesArguments,
};
use oxabl_dap::framing::{BODY_BYTES_MAX, read_message};
use oxabl_dap::message::parse_request;
use oxabl_dap::pasoe::words::{self, Variables, WORD_BYTES_MAX, WORDS_MAX};
use oxabl_dap::pasoe::{params, properties};
use oxabl_dap::pathmap::PathMap;
use oxabl_dap::rules::{Reference, Rule, Scope, Val, decide};
use oxabl_dap::vars::{EXPRESSION_CHARS_MAX, validate};

// A reader that gives at most `piece` bytes at a time, as a pipe cuts a stream anywhere.
struct Pieces<'a> {
    rest: &'a [u8],
    piece: usize,
}

impl Read for Pieces<'_> {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        let count = self.piece.min(buffer.len()).min(self.rest.len());
        buffer[..count].copy_from_slice(&self.rest[..count]);
        self.rest = &self.rest[count..];
        Ok(count)
    }
}

// The messages of a stream up to its end or its first error, and that error as text.
fn messages_of(stream: &[u8], piece: usize) -> (Vec<Vec<u8>>, Option<String>) {
    let source = Pieces {
        rest: stream,
        piece,
    };
    let mut reader = BufReader::with_capacity(piece.max(1), source);
    let mut bodies = Vec::new();
    loop {
        match read_message(&mut reader) {
            Ok(Some(body)) => bodies.push(body),
            Ok(None) => return (bodies, None),
            Err(error) => return (bodies, Some(error.to_string())),
        }
    }
}

// Values for the references of a rule: none, and the unknown value, by the length of the name.
struct Anything;

impl Scope for Anything {
    fn read(&mut self, reference: &Reference) -> Result<Val, String> {
        match reference.to_string().len() % 2 {
            0 => Ok(Val::Unknown),
            _ => Err("no value".to_string()),
        }
    }
}

// The first byte picks the size of the pieces; the rest is the stream. The messages never depend
// on where the stream is cut, a body is never over the limit, and a body that is not a request
// is a `Malformed` with a reason, never a panic. A request's arguments are read as each request
// type, and an error is text. An expression of `evaluate` that passes is a reference.
fuzz_target!(|data: &[u8]| {
    let Some((&control, stream)) = data.split_first() else {
        return;
    };
    let whole = messages_of(stream, stream.len().max(1));
    let cut = messages_of(stream, usize::from(control) + 1);
    assert_eq!(whole, cut, "the messages depend on the cut");

    // A path map reads any text as roots and paths, and never panics.
    let text = String::from_utf8_lossy(stream);
    let mut lines = text.split('\n');
    if let (Some(local), Some(remote), Some(path)) = (lines.next(), lines.next(), lines.next())
        && let Ok(map) = PathMap::new(&[(local.to_string(), remote.to_string())], Some(remote))
    {
        let _ = map.to_remote(path);
        let _ = map.to_local(path);
        let _ = map.rewrite_output(&text);
    }

    // The text of a condition, of a hit count and of a log message never panics, and a rule that
    // parses is decided with any values.
    let mut parts = text.split('\n');
    if let (Some(condition), Some(hit), Some(log)) = (parts.next(), parts.next(), parts.next()) {
        if let Ok(Some(rule)) = Rule::parse(Some(condition), Some(hit), Some(log)) {
            let mut hits = 0;
            drop(decide(&rule, &mut hits, &mut Anything));
        }
        for one in [
            (Some(condition), None, None),
            (None, Some(hit), None),
            (None, None, Some(log)),
        ] {
            if let Ok(Some(rule)) = Rule::parse(one.0, one.1, one.2) {
                let mut hits = 0;
                drop(decide(&rule, &mut hits, &mut Anything));
            }
        }
    }

    // The reader of `openedge.properties` and its words never panic, and keep to their limits.
    if let Ok(read) = properties::parse(&text) {
        let launch = std::collections::BTreeMap::new();
        let variables = Variables {
            instance: "/instance",
            launch: &launch,
        };
        for section in &read.sections {
            for entry in &section.entries {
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

    for body in &whole.0 {
        assert!(body.len() <= BODY_BYTES_MAX);
        match parse_request(body) {
            Ok(request) => {
                if let Err(text) = args::read::<LaunchArguments>(&request.arguments) {
                    assert!(!text.is_empty());
                }
                if let Err(text) = args::read::<AttachArguments>(&request.arguments) {
                    assert!(!text.is_empty());
                }
                if let Err(text) = args::read::<SetBreakpointsArguments>(&request.arguments) {
                    assert!(!text.is_empty());
                }
                if let Err(text) = args::read::<ScopesArguments>(&request.arguments) {
                    assert!(!text.is_empty());
                }
                if let Err(text) = args::read::<VariablesArguments>(&request.arguments) {
                    assert!(!text.is_empty());
                }
                match args::read::<EvaluateArguments>(&request.arguments) {
                    // An expression that the adapter would send to the AVM is a reference: no
                    // blank, quote, parenthesis, operator or `;`.
                    Ok(evaluate) => {
                        if let Ok(checked) = validate(&evaluate.expression) {
                            assert!(checked.chars().count() <= EXPRESSION_CHARS_MAX);
                            assert!(
                                checked
                                    .chars()
                                    .all(|c| { c.is_alphanumeric() || "_-$&%#:.[]".contains(c) })
                            );
                        }
                    }
                    Err(text) => assert!(!text.is_empty()),
                }
            }
            Err(malformed) => assert!(!malformed.reason.is_empty()),
        }
    }
});
