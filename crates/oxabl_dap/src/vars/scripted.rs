//! A client over a scripted link, for the tests of what the adapter does with a failing AVM: the
//! cases that no fake AVM run can reach, such as an error frame that arrives while the reply to a
//! `break` is due. The frames are those of `docs/design/debugger.md`.

use std::cell::RefCell;
use std::collections::VecDeque;
use std::io;
use std::rc::Rc;
use std::time::Duration;

use oxabl_debug::{Client, Config, Encoding, Link};

#[derive(Default)]
struct Wire {
    incoming: VecDeque<Vec<u8>>,
    sent: Vec<String>,
}

/// The link, and the handle that a test keeps to feed it and to read what the client sent.
#[derive(Clone, Default)]
pub struct Script(Rc<RefCell<Wire>>);

impl Script {
    /// Frames that the AVM sends next, each ended with a NUL.
    pub fn feed(&self, frames: &[&str]) {
        let mut wire = self.0.borrow_mut();
        for frame in frames {
            let mut bytes = frame.as_bytes().to_vec();
            bytes.push(0);
            wire.incoming.push_back(bytes);
        }
    }

    /// The commands that the client sent, in order.
    pub fn sent(&self) -> Vec<String> {
        self.0.borrow().sent.clone()
    }
}

impl Link for Script {
    fn send(&mut self, bytes: &[u8]) -> io::Result<()> {
        let text = String::from_utf8_lossy(bytes.strip_suffix(&[0]).unwrap_or(bytes));
        self.0.borrow_mut().sent.push(text.into_owned());
        Ok(())
    }

    fn receive(&mut self, buffer: &mut [u8], _wait: Duration) -> io::Result<usize> {
        let Some(chunk) = self.0.borrow_mut().incoming.pop_front() else {
            return Err(io::ErrorKind::TimedOut.into());
        };
        assert!(chunk.len() <= buffer.len(), "a scripted frame is small");
        buffer[..chunk.len()].copy_from_slice(&chunk);
        Ok(chunk.len())
    }
}

/// `MSG_LISTING` of a program in `/work`.
pub fn listing(file: &str, stopped: u32) -> String {
    format!("MSG_LISTING;/work/{file};{file} (LOCAL);/work/{file};1;0;{stopped}")
}

/// A stack of three frames (the wrapper, a main block, a procedure) with the newest frame
/// `selected_from_newest` rows from the selected one.
pub fn stack(selected_from_newest: usize) -> String {
    let flag = |from_newest: usize| {
        if from_newest == selected_from_newest {
            "Y"
        } else {
            "N"
        }
    };
    format!(
        "STACK-IDE;\n{};5;*LOCAL*;N;/work/wrap.p;/work/wrap.p;*NO_LABEL*;/work/wrap.p;5;\n\
         {};42;*LOCAL*;N;/work/a.p;/work/a.p;*NO_LABEL*;/work/a.p;42;\n\
         {};24;*LOCAL*;Y;/work/a.p;/work/a.p;sub1;/work/a.p;24;\n\n",
        flag(2),
        flag(1),
        flag(0)
    )
}

/// A client that has done the start-up and is stopped at line 24 of `a.p`.
pub fn stopped() -> (Client<Script>, Script) {
    let script = Script::default();
    let mut client = Client::new(script.clone(), Config::new(Encoding::Utf8));
    script.feed(&["MSG_DISPLAY", "MSG_ENTER;", &listing("a.p", 24)]);
    let started = client.start(|| Ok(()));
    assert!(started.is_ok(), "{started:?}");
    // The tests read what the client sends after the start-up.
    script.0.borrow_mut().sent.clear();
    (client, script)
}
