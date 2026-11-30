//! A fake AVM for the black-box tests. It listens on a loopback port, takes the two connections
//! in the order the real AVM does, and plays a script: it waits for a command, waits for the key
//! that releases the wrapper, or writes frames, whole or in pieces.
//!
//! It shares no code with `oxabl_debug`: it has its own reading of commands, so a bug in the
//! crate's framing cannot hide behind the same bug here. A command that is not the next one of the
//! script ends the play with an error that `finish` returns.

use std::io::{ErrorKind, Read, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::mpsc::{Receiver, SyncSender, sync_channel};
use std::sync::{Arc, Condvar, Mutex};
use std::thread::{self, JoinHandle};
use std::time::Duration;

const WAIT: Duration = Duration::from_secs(5);
const PAUSE_BETWEEN_PIECES: Duration = Duration::from_millis(30);
const NO_COMMAND: &str = "no command within the wait";
const QUIET: Duration = Duration::from_millis(50);

pub enum Step {
    /// A command frame that must equal this text.
    Expect(String),
    /// The key written to the wrapper's stdin. `Key::press` waits until the play is at this step,
    /// so a key pressed before the commands that precede it were sent fails.
    Key,
    /// No command may arrive for a short time: the client waits for the AVM to speak.
    Quiet,
    /// Frames, each ended with a NUL, in one write.
    Send(Vec<u8>),
    /// Bytes in pieces, with a pause after each so that they arrive as separate reads.
    Pieces(Vec<Vec<u8>>),
    /// Nothing is written for this long: a client that waits less sees a quiet AVM.
    Pause(Duration),
    /// Both sockets are closed.
    Close,
}

pub struct FakeAvm {
    pub address: SocketAddr,
    key: SyncSender<()>,
    at_key: Arc<(Mutex<bool>, Condvar)>,
    play: JoinHandle<Result<(), String>>,
}

pub struct Key {
    sender: SyncSender<()>,
    at_key: Arc<(Mutex<bool>, Condvar)>,
}

impl Key {
    pub fn press(&self) -> std::io::Result<()> {
        let (reached, signal) = &*self.at_key;
        let guard = reached
            .lock()
            .map_err(|_| std::io::Error::other("the fake AVM panicked"))?;
        let (guard, _) = signal
            .wait_timeout_while(guard, WAIT, |reached| !*reached)
            .map_err(|_| std::io::Error::other("the fake AVM panicked"))?;
        if !*guard {
            return Err(std::io::Error::other(
                "the key was pressed before the commands that precede it were sent",
            ));
        }
        self.sender
            .send(())
            .map_err(|_| std::io::Error::other("the fake AVM is gone"))
    }
}

impl FakeAvm {
    pub fn start(script: Vec<Step>) -> FakeAvm {
        let listener = match TcpListener::bind("127.0.0.1:0") {
            Ok(listener) => listener,
            Err(error) => panic!("the fake AVM cannot listen: {error}"),
        };
        let address = match listener.local_addr() {
            Ok(address) => address,
            Err(error) => panic!("the fake AVM has no address: {error}"),
        };
        let (key, pressed) = sync_channel(1);
        let at_key = Arc::new((Mutex::new(false), Condvar::new()));
        let play_at_key = Arc::clone(&at_key);
        let play = thread::spawn(move || play(&listener, &script, &pressed, &play_at_key));
        FakeAvm {
            address,
            key,
            at_key,
            play,
        }
    }

    pub fn key(&self) -> Key {
        Key {
            sender: self.key.clone(),
            at_key: Arc::clone(&self.at_key),
        }
    }

    /// Waits for the end of the script. Drop the client first: the fake waits for the end of
    /// the command stream and fails on a command that the script does not have.
    pub fn finish(self) -> Result<(), String> {
        match self.play.join() {
            Ok(result) => result,
            Err(_) => Err("the fake AVM panicked".to_owned()),
        }
    }
}

/// The frames as bytes: each text and a NUL.
pub fn frames(texts: &[&str]) -> Vec<u8> {
    let mut bytes = Vec::new();
    for text in texts {
        bytes.extend_from_slice(text.as_bytes());
        bytes.push(0);
    }
    bytes
}

pub fn expect(text: &str) -> Step {
    Step::Expect(text.to_owned())
}

pub fn send(texts: &[&str]) -> Step {
    Step::Send(frames(texts))
}

fn play(
    listener: &TcpListener,
    script: &[Step],
    pressed: &Receiver<()>,
    at_key: &(Mutex<bool>, Condvar),
) -> Result<(), String> {
    // The first connection carries what the AVM sends, the second the commands.
    let mut output = accept(listener)?;
    let mut input = accept(listener)?;
    let mut reader = CommandReader::default();
    for (index, step) in script.iter().enumerate() {
        match step {
            Step::Expect(text) => {
                let got = reader.next(&mut input)?;
                if got.as_deref() != Some(text.as_str()) {
                    return Err(format!("step {index}: expected {text:?}, got {got:?}"));
                }
            }
            Step::Key => {
                let (reached, signal) = at_key;
                *reached
                    .lock()
                    .map_err(|_| "the key lock is poisoned".to_owned())? = true;
                signal.notify_all();
                pressed
                    .recv_timeout(WAIT)
                    .map_err(|_| format!("step {index}: the key never came"))?;
            }
            Step::Quiet => {
                let got = reader.quiet(&mut input)?;
                if let Some(command) = got {
                    return Err(format!("step {index}: a command too early: {command:?}"));
                }
            }
            Step::Send(bytes) => write(&mut output, bytes)?,
            Step::Pieces(pieces) => {
                for piece in pieces {
                    write(&mut output, piece)?;
                    thread::sleep(PAUSE_BETWEEN_PIECES);
                }
            }
            Step::Pause(time) => thread::sleep(*time),
            Step::Close => {
                shutdown(&output);
                shutdown(&input);
            }
        }
    }
    // The client ends the session by closing: nothing else may come.
    match reader.next(&mut input) {
        Ok(None) => Ok(()),
        Ok(Some(extra)) => Err(format!("a command after the script: {extra:?}")),
        Err(error) => Err(format!("the client did not close: {error}")),
    }
}

fn accept(listener: &TcpListener) -> Result<TcpStream, String> {
    let (stream, _) = listener
        .accept()
        .map_err(|error| format!("accept: {error}"))?;
    stream
        .set_read_timeout(Some(WAIT))
        .map_err(|error| format!("timeout: {error}"))?;
    stream
        .set_nodelay(true)
        .map_err(|error| format!("nodelay: {error}"))?;
    Ok(stream)
}

fn write(stream: &mut TcpStream, bytes: &[u8]) -> Result<(), String> {
    stream
        .write_all(bytes)
        .and_then(|()| stream.flush())
        .map_err(|error| format!("write: {error}"))
}

fn shutdown(stream: &TcpStream) {
    if stream.shutdown(std::net::Shutdown::Both).is_err() {
        // The client closed first.
    }
}

#[derive(Default)]
struct CommandReader {
    pending: Vec<u8>,
}

impl CommandReader {
    /// A command that comes within a short time, if any.
    fn quiet(&mut self, stream: &mut TcpStream) -> Result<Option<String>, String> {
        stream
            .set_read_timeout(Some(QUIET))
            .map_err(|error| format!("timeout: {error}"))?;
        let outcome = match self.next(stream) {
            Ok(Some(command)) => Ok(Some(command)),
            Ok(None) => Err("the client closed".to_owned()),
            Err(error) if error == NO_COMMAND => Ok(None),
            Err(error) => Err(error),
        };
        stream
            .set_read_timeout(Some(WAIT))
            .map_err(|error| format!("timeout: {error}"))?;
        outcome
    }

    /// The next command, or `None` when the client closed.
    fn next(&mut self, stream: &mut TcpStream) -> Result<Option<String>, String> {
        let mut chunk = [0u8; 4096];
        loop {
            if let Some(end) = self.pending.iter().position(|&byte| byte == 0) {
                let command: Vec<u8> = self.pending.drain(..=end).take(end).collect();
                return Ok(Some(String::from_utf8_lossy(&command).into_owned()));
            }
            match stream.read(&mut chunk) {
                Ok(0) => return Ok(None),
                Ok(count) => self.pending.extend_from_slice(&chunk[..count]),
                Err(error) if error.kind() == ErrorKind::WouldBlock => {
                    return Err(NO_COMMAND.to_owned());
                }
                Err(error) if error.kind() == ErrorKind::TimedOut => {
                    return Err(NO_COMMAND.to_owned());
                }
                Err(error) => return Err(format!("read: {error}")),
            }
        }
    }
}
