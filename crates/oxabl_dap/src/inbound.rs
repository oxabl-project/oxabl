//! What the main loop of the adapter waits for. One bounded queue carries it all, so the loop
//! has one place to wait: the messages of the editor, the output of the AVM process and the
//! result of a start that runs on a thread of its own.

use std::io::BufRead;
use std::sync::mpsc::SyncSender;
use std::thread;

use crate::framing::{FrameError, read_message};
use crate::session::Started;

/// The most items that wait for the main loop. A reader that finds the queue full waits, so a
/// client that sends faster than the adapter works is slowed down at its own pipe. With a body
/// of at most `BODY_BYTES_MAX`, the messages that wait take at most 16 MiB.
pub const QUEUE_CAPACITY: usize = 64;

pub enum Inbound {
    /// The body of a message of the editor.
    Message(Vec<u8>),
    /// The input ended: the editor is gone, or sent bytes that cannot be framed.
    InputEnded(Option<FrameError>),
    /// A piece of the standard output or error of the AVM process.
    Output {
        category: &'static str,
        text: String,
    },
    /// A stream of the AVM process ended.
    OutputClosed,
    /// The wrapper wrote the process id of the AVM, as the AVM sees it.
    AvmPid(u32),
    /// The start of the session is over.
    Started(Box<Result<Started, String>>),
}

/// Reads the messages of the editor on a thread of its own.
pub fn spawn_reader<R: BufRead + Send + 'static>(mut input: R, sender: SyncSender<Inbound>) {
    thread::spawn(move || {
        loop {
            match read_message(&mut input) {
                Ok(Some(body)) => {
                    if sender.send(Inbound::Message(body)).is_err() {
                        return;
                    }
                }
                Ok(None) => {
                    if sender.send(Inbound::InputEnded(None)).is_err() {
                        // The adapter has ended.
                    }
                    return;
                }
                Err(error) => {
                    if sender.send(Inbound::InputEnded(Some(error))).is_err() {
                        // The adapter has ended.
                    }
                    return;
                }
            }
        }
    });
}
