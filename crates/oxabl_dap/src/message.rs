//! The messages of the Debug Adapter Protocol: how the adapter reads a request and builds a
//! response or an event. A message is JSON, and the adapter takes nothing from it that it does
//! not check.

use std::io::{self, Write};

use serde_json::{Map, Value, json};

use crate::framing::write_message;

#[derive(Debug, Clone, PartialEq)]
pub struct Request {
    pub seq: i64,
    pub command: String,
    pub arguments: Value,
}

/// A body that is not a request the adapter can answer.
#[derive(Debug, Clone, PartialEq)]
pub struct Malformed {
    /// The `seq` of the message when it has one: the response says which request failed.
    pub seq: Option<i64>,
    pub reason: String,
}

/// Reads a request from the bytes of a body.
///
/// # Errors
///
/// `Malformed` for text that is not JSON, a JSON value that is not an object, a message of
/// another `type`, or a request with no `command`.
pub fn parse_request(body: &[u8]) -> Result<Request, Malformed> {
    let value: Value = serde_json::from_slice(body).map_err(|error| Malformed {
        seq: None,
        reason: format!("not JSON: {error}"),
    })?;
    let Some(object) = value.as_object() else {
        return Err(Malformed {
            seq: None,
            reason: "not a JSON object".to_string(),
        });
    };
    let seq = object.get("seq").and_then(Value::as_i64);
    let malformed = |reason: &str| Malformed {
        seq,
        reason: reason.to_string(),
    };
    if object.get("type").and_then(Value::as_str) != Some("request") {
        return Err(malformed("not a request"));
    }
    let command = object
        .get("command")
        .and_then(Value::as_str)
        .ok_or_else(|| malformed("a request with no command"))?;
    Ok(Request {
        seq: seq.ok_or_else(|| malformed("a request with no seq"))?,
        command: command.to_string(),
        arguments: object.get("arguments").cloned().unwrap_or(Value::Null),
    })
}

/// The output stream of the adapter. It numbers each message it sends.
#[derive(Debug)]
pub struct Output<W: Write> {
    writer: W,
    seq: i64,
    /// A write failed: the client is gone and nothing more is sent.
    broken: bool,
}

impl<W: Write> Output<W> {
    pub fn new(writer: W) -> Output<W> {
        Output {
            writer,
            seq: 0,
            broken: false,
        }
    }

    #[must_use]
    pub fn is_broken(&self) -> bool {
        self.broken
    }

    pub fn respond(&mut self, request: &Request, result: Result<Value, String>) {
        let mut message = Map::new();
        message.insert("type".into(), json!("response"));
        message.insert("request_seq".into(), json!(request.seq));
        message.insert("command".into(), json!(request.command));
        match result {
            Ok(body) => {
                message.insert("success".into(), json!(true));
                if !body.is_null() {
                    message.insert("body".into(), body);
                }
            }
            Err(text) => {
                message.insert("success".into(), json!(false));
                message.insert("message".into(), json!(text));
            }
        }
        self.send(message);
    }

    /// A response to a message that was not a request, with the `seq` it had (0 when it had none).
    pub fn reject(&mut self, malformed: &Malformed) {
        let mut message = Map::new();
        message.insert("type".into(), json!("response"));
        message.insert("request_seq".into(), json!(malformed.seq.unwrap_or(0)));
        message.insert("command".into(), json!(""));
        message.insert("success".into(), json!(false));
        message.insert("message".into(), json!(malformed.reason));
        self.send(message);
    }

    pub fn event(&mut self, name: &str, body: Value) {
        let mut message = Map::new();
        message.insert("type".into(), json!("event"));
        message.insert("event".into(), json!(name));
        if !body.is_null() {
            message.insert("body".into(), body);
        }
        self.send(message);
    }

    pub fn output(&mut self, category: &str, text: &str) {
        self.event("output", json!({"category": category, "output": text}));
    }

    /// Output that belongs to a line of a file, as a log message does.
    pub fn output_at(&mut self, category: &str, text: &str, path: &str, line: u32) {
        self.event(
            "output",
            json!({
                "category": category,
                "output": text,
                "source": {"path": path},
                "line": line,
            }),
        );
    }

    fn send(&mut self, mut message: Map<String, Value>) {
        if self.broken {
            return;
        }
        self.seq += 1;
        message.insert("seq".into(), json!(self.seq));
        let body = Value::Object(message).to_string();
        let written: io::Result<()> = write_message(&mut self.writer, body.as_bytes());
        if written.is_err() {
            self.broken = true;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_request_is_read() {
        let request = parse_request(
            br#"{"seq":3,"type":"request","command":"next","arguments":{"threadId":1}}"#,
        )
        .unwrap();
        assert_eq!(request.seq, 3);
        assert_eq!(request.command, "next");
        assert_eq!(request.arguments["threadId"], 1);
    }

    #[test]
    fn a_message_that_is_not_a_request_is_malformed_with_its_seq() {
        for (body, seq) in [
            (&br"not json"[..], None),
            (&b"[1]"[..], None),
            (&br#"{"seq":4,"type":"event"}"#[..], Some(4)),
            (&br#"{"seq":5,"type":"request"}"#[..], Some(5)),
            (&br#"{"type":"request","command":"x"}"#[..], None),
            (&br#"{"seq":"a","type":"request","command":"x"}"#[..], None),
        ] {
            let error = parse_request(body).unwrap_err();
            assert_eq!(error.seq, seq, "{body:?}");
        }
    }

    #[test]
    fn a_response_and_an_event_are_numbered_in_order() {
        let mut bytes = Vec::new();
        {
            let mut output = Output::new(&mut bytes);
            let request = Request {
                seq: 9,
                command: "threads".into(),
                arguments: Value::Null,
            };
            output.respond(&request, Ok(json!({"threads": []})));
            output.event("initialized", Value::Null);
            output.respond(&request, Err("no".into()));
        }
        let text = String::from_utf8(bytes).unwrap();
        let bodies: Vec<Value> = text
            .split("Content-Length: ")
            .skip(1)
            .map(|part| serde_json::from_str(part.split("\r\n\r\n").nth(1).unwrap()).unwrap())
            .collect();
        assert_eq!(bodies[0]["seq"], 1);
        assert_eq!(bodies[0]["request_seq"], 9);
        assert_eq!(bodies[0]["success"], true);
        assert_eq!(bodies[1]["event"], "initialized");
        assert_eq!(bodies[2]["success"], false);
        assert_eq!(bodies[2]["message"], "no");
    }
}
