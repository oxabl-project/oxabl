//! The framing threads of one connection: a reader and a writer over a byte stream.
//!
//! # No direction waits on the other
//!
//! The reader hands each frame it reads to an unbounded queue, so it never stops
//! reading the peer because the consumer is busy or is itself waiting to write. A
//! bounded inbound channel lets a deadlock form across two processes: the consumer
//! waits for its peer to read a response, the peer waits for this side to read a
//! request, and both socket buffers are full.
//!
//! # No client waits on the writer of another
//!
//! A socket connection ([`Outbound::Queued`]) also queues the frames it writes, so a
//! send never waits for the peer. In the daemon, a worker can hold a database handle
//! while it sends, and a write to the shared database waits for every handle. A send
//! that waited on a client that does not read would then stop every client.
//!
//! The stdio of `oxabl lsp` keeps a rendezvous writer ([`Outbound::Rendezvous`]): a
//! send returns when the writer has taken the frame, after it wrote the one before.
//! Only one thread sends there, so a slow editor slows only its own frames.
//!
//! # What bounds the queues
//!
//! The inbound queue holds frames the peer sent and the consumer has not taken. The
//! outbound queue holds frames this side sent and the peer has not read. A peer that
//! reads its answers keeps both short. A peer that stops reading fills one of them,
//! so each side counts the bytes of the frames that wait (as they are on the wire,
//! not their size in memory) and closes the connection when they pass
//! [`HIGH_WATER_BYTES`]. A test build reads a lower mark from
//! [`TEST_HIGH_WATER_VARIABLE`].
//!
//! A failed write ends the connection too: the peer is gone or does not read. The
//! connection is closed, so the reader stops and the consumer sees the input end.
//! Frames that the consumer still sends are dropped, so nothing collects.

use std::collections::VecDeque;
use std::io::{self, BufRead, BufReader, Read, Write};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::thread;
use std::time::{Duration, Instant};

use crossbeam_channel::{Receiver, Select, Sender, TryRecvError, bounded, unbounded};
use lsp_server::{Connection, Message};

/// The bytes of frames that may wait in one queue of a connection before the
/// connection is closed.
pub const HIGH_WATER_BYTES: usize = 256 << 20;

/// The variable that sets another high-water mark, in bytes, in test builds only.
pub const TEST_HIGH_WATER_VARIABLE: &str = "OXABL_TEST_QUEUE_LIMIT";

/// How long [`Threads::finish`] lets the writer write the frames already sent.
const WRITE_GRACE: Duration = Duration::from_secs(2);

fn high_water() -> usize {
    if oxabl_common::INJECTION_ENABLED
        && let Some(limit) = std::env::var(TEST_HIGH_WATER_VARIABLE)
            .ok()
            .and_then(|value| value.parse().ok())
    {
        return limit;
    }
    HIGH_WATER_BYTES
}

/// How a connection writes the frames sent to it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Outbound {
    /// A send waits until the writer takes the frame.
    Rendezvous,
    /// A send never waits; the frames wait in a queue with a high-water mark.
    Queued,
}

/// How a connection reads the frames it receives.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Inbound {
    /// Each frame is parsed into a [`Message`].
    Messages,
    /// Each frame is passed on as text, as a [`raw_frame`], without a parse. The
    /// proxy of `oxabl lsp` uses it for the daemon's frames, which it only forwards:
    /// a parse and a new write of a large answer cost more than the daemon spent to
    /// make it.
    Frames,
}

/// How a connection writes and reads its frames.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Framing {
    pub outbound: Outbound,
    pub inbound: Inbound,
}

impl Framing {
    /// Frames are written as [`Outbound`] says and parsed into messages.
    pub fn parsed(outbound: Outbound) -> Framing {
        Framing {
            outbound,
            inbound: Inbound::Messages,
        }
    }
}

/// The method of the notification that carries a frame as text.
const RAW_FRAME_METHOD: &str = "$/oxabl/frame";

/// A message that stands for the frame `text`, a JSON-RPC message in its final form.
/// A writer of this module writes the text as it is; the consumer of a connection in
/// [`Inbound::Frames`] mode forwards it to another connection of this module and
/// nothing else.
pub fn raw_frame(text: String) -> Message {
    Message::Notification(lsp_server::Notification {
        method: RAW_FRAME_METHOD.to_string(),
        params: serde_json::Value::String(text),
    })
}

/// The text of a message that [`raw_frame`] made.
fn frame_text(message: &Message) -> Option<&str> {
    match message {
        Message::Notification(notification) if notification.method == RAW_FRAME_METHOD => {
            notification.params.as_str()
        }
        _ => None,
    }
}

/// Write `message` as one frame.
fn write_message(message: &Message, output: &mut impl Write) -> io::Result<()> {
    match frame_text(message) {
        Some(text) => {
            write!(output, "Content-Length: {}\r\n\r\n", text.len())?;
            output.write_all(text.as_bytes())?;
            output.flush()
        }
        None => message.write(output),
    }
}

/// Read one frame as text, with the checks of `lsp_server`: a header line ends in
/// CRLF, has a name and a value, and `Content-Length` says the size of the text.
fn read_frame_text(input: &mut impl BufRead) -> io::Result<Option<String>> {
    fn invalid(text: String) -> io::Error {
        io::Error::new(io::ErrorKind::InvalidData, text)
    }
    let mut size = None;
    let mut line = String::new();
    loop {
        line.clear();
        if input.read_line(&mut line)? == 0 {
            return Ok(None);
        }
        let Some(header) = line.strip_suffix("\r\n") else {
            return Err(invalid(format!("malformed header: {line:?}")));
        };
        if header.is_empty() {
            break;
        }
        let Some((name, value)) = header.split_once(": ") else {
            return Err(invalid(format!("malformed header: {header:?}")));
        };
        if name.eq_ignore_ascii_case("Content-Length") {
            size = Some(value.parse::<usize>().map_err(|e| invalid(e.to_string()))?);
        }
    }
    let size = size.ok_or_else(|| invalid("no Content-Length".to_string()))?;
    let mut body = vec![0; size];
    input.read_exact(&mut body)?;
    String::from_utf8(body)
        .map(Some)
        .map_err(|e| invalid(e.to_string()))
}

/// Ends a connection: makes the peer, the reader and the writer see the disconnect.
pub type Close = Arc<dyn Fn() + Send + Sync>;

/// The framing threads of one connection.
pub struct Threads {
    reader: Option<thread::JoinHandle<()>>,
    writer: Option<thread::JoinHandle<()>>,
    queue: Option<QueueThreads>,
    /// Set when this side closed the connection because a queue passed the mark.
    over_limit: Arc<AtomicBool>,
}

/// The extra state of an [`Outbound::Queued`] connection.
struct QueueThreads {
    forwarder: thread::JoinHandle<()>,
    /// Sees whether frames still wait to go to the forwarder.
    sent: Receiver<Message>,
    progress: Arc<Progress>,
}

/// What the forwarder and the writer of a queued connection have not finished.
#[derive(Default)]
struct Progress {
    /// Bytes of frames the forwarder made and the writer has not written.
    waiting: AtomicUsize,
    /// Held while the forwarder takes a frame from the channel and counts it, so
    /// that [`Threads::finish`] never looks between the two.
    gate: Mutex<()>,
}

impl Threads {
    /// Threads that have already ended.
    pub fn ended() -> Threads {
        Threads {
            reader: None,
            writer: None,
            queue: None,
            over_limit: Arc::default(),
        }
    }

    /// Whether this side closed the connection because a queue passed the mark. The
    /// flag is shared, so it can be read after the threads have moved.
    pub fn over_limit(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.over_limit)
    }

    /// Wait for every thread, so a response is not cut off by an early return.
    pub fn join(self) {
        if let Some(queue) = self.queue {
            let _ = queue.forwarder.join();
        }
        for handle in [self.writer, self.reader].into_iter().flatten() {
            let _ = handle.join();
        }
    }

    /// Wait, for [`WRITE_GRACE`] at most, until the frames already sent are written
    /// or the writer has stopped. A rendezvous writer has taken every frame already.
    pub fn finish(&self) {
        let Some(queue) = &self.queue else { return };
        let deadline = Instant::now() + WRITE_GRACE;
        while Instant::now() < deadline && !self.writer.as_ref().is_some_and(|w| w.is_finished()) {
            {
                let _gate = queue
                    .progress
                    .gate
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner);
                if queue.sent.is_empty() && queue.progress.waiting.load(Ordering::SeqCst) == 0 {
                    return;
                }
            }
            thread::sleep(Duration::from_millis(5));
        }
    }
}

/// Start the reader and the writer of a connection over `input` and `output`.
///
/// `close` runs when a queue passes the high-water mark. `peer` names the other side
/// in the log line that says so.
pub fn spawn<R, W>(
    input: R,
    output: W,
    framing: Framing,
    close: Close,
    peer: String,
) -> io::Result<(Connection, Threads)>
where
    R: Read + Send + 'static,
    W: Write + Send + 'static,
{
    let Framing { outbound, inbound } = framing;
    let limit = high_water();
    let over_limit = Arc::new(AtomicBool::new(false));
    // What a queue past the mark runs: it also tells the owner that this side did it.
    let close_over_limit: Close = {
        let close = Arc::clone(&close);
        let over_limit = Arc::clone(&over_limit);
        Arc::new(move || {
            over_limit.store(true, Ordering::SeqCst);
            close();
        })
    };
    let (inbound_tx, inbound_rx) = unbounded();
    let reader = thread::Builder::new()
        .name("oxabl-conn-read".to_string())
        .spawn({
            let close = Arc::clone(&close_over_limit);
            let peer = peer.clone();
            move || {
                let source = Source {
                    input: BufReader::new(input),
                    inbound,
                };
                read_frames(source, &inbound_tx, limit, &*close, &peer)
            }
        })?;

    let (outbound_tx, writer, queue) = match outbound {
        Outbound::Rendezvous => {
            let (outbound_tx, outbound_rx) = bounded::<Message>(0);
            let writer = thread::Builder::new()
                .name("oxabl-conn-write".to_string())
                .spawn(move || {
                    let mut output = output;
                    for message in outbound_rx {
                        // A write failure means the peer is gone. The reader ends too.
                        if write_message(&message, &mut output).is_err() {
                            break;
                        }
                    }
                })?;
            (outbound_tx, writer, None)
        }
        Outbound::Queued => {
            let (outbound_tx, outbound_rx) = unbounded::<Message>();
            let (bytes_tx, bytes_rx) = unbounded::<Vec<u8>>();
            let progress = Arc::new(Progress::default());
            let writer = thread::Builder::new()
                .name("oxabl-conn-write".to_string())
                .spawn({
                    let progress = Arc::clone(&progress);
                    let close = Arc::clone(&close);
                    let unhandled = inbound_rx.clone();
                    move || write_bytes(output, &bytes_rx, &progress, &*close, &unhandled)
                })?;
            let forwarder = thread::Builder::new()
                .name("oxabl-conn-queue".to_string())
                .spawn({
                    let outbound_rx = outbound_rx.clone();
                    let progress = Arc::clone(&progress);
                    move || {
                        forward_frames(
                            &outbound_rx,
                            &bytes_tx,
                            &progress,
                            limit,
                            &*close_over_limit,
                            &peer,
                        )
                    }
                })?;
            let queue = QueueThreads {
                forwarder,
                sent: outbound_rx,
                progress,
            };
            (outbound_tx, writer, Some(queue))
        }
    };

    Ok((
        Connection {
            sender: outbound_tx,
            receiver: inbound_rx,
        },
        Threads {
            reader: Some(reader),
            writer: Some(writer),
            queue,
            over_limit,
        },
    ))
}

/// Write a log line of the daemon. The daemon's stderr may be a pipe whose reader
/// has gone (see `crate::stderr`), so a failed write is ignored.
fn log(line: std::fmt::Arguments<'_>) {
    crate::stderr::log(&format!("oxabl: {line}"));
}

/// Read frames into `queue` until the peer closes, sends `exit`, sends a frame the
/// framing cannot read, or lets the frames that wait pass `limit`.
fn read_frames<R: BufRead>(
    source: Source<R>,
    queue: &Sender<Message>,
    limit: usize,
    close: &dyn Fn(),
    peer: &str,
) {
    let Source { input, inbound } = source;
    let mut input = Counting {
        inner: input,
        read: 0,
    };
    // The size of each frame still in the queue, oldest first. The queue is FIFO, so
    // the frames the consumer took are the oldest ones.
    let mut sizes = VecDeque::new();
    let mut queued = 0usize;
    while let Ok(Some(message)) = read_message(&mut input, inbound) {
        let is_exit = matches!(&message, Message::Notification(n) if n.method == "exit");
        while sizes.len() > queue.len() {
            queued -= sizes.pop_front().unwrap_or(0);
        }
        // Only frames that wait count. One large frame on an empty queue is already
        // read, so refusing it saves nothing.
        if queued > limit {
            close();
            log(format_args!(
                "closing the connection of {peer}: {queued} bytes of frames from it were \
                 not handled in time"
            ));
            return;
        }
        let size = std::mem::take(&mut input.read);
        sizes.push_back(size);
        queued += size;
        if queue.send(message).is_err() || is_exit {
            return;
        }
    }
}

/// What the reader of a connection reads, and how.
struct Source<R> {
    input: R,
    inbound: Inbound,
}

/// Read the next frame. A frame that asks to be written as it is (a [`raw_frame`]) is
/// refused, so no peer can make this side write bytes it did not check.
fn read_message(input: &mut impl BufRead, inbound: Inbound) -> io::Result<Option<Message>> {
    match inbound {
        Inbound::Messages => {
            let message = Message::read(input)?;
            match message.as_ref().and_then(frame_text) {
                Some(_) => Err(io::Error::from(io::ErrorKind::InvalidData)),
                None => Ok(message),
            }
        }
        Inbound::Frames => Ok(read_frame_text(input)?.map(raw_frame)),
    }
}

/// Turn each frame sent into bytes for the writer, until every sender is gone or the
/// bytes that wait pass `limit`. After the writer or the mark ended the work, the
/// frames that are still sent are dropped, so they do not collect.
fn forward_frames(
    frames: &Receiver<Message>,
    bytes: &Sender<Vec<u8>>,
    progress: &Progress,
    limit: usize,
    close: &dyn Fn(),
    peer: &str,
) {
    forward(frames, bytes, progress, limit, close, peer);
    // The workers still in flight send their answers here until teardown. Drop them,
    // so they do not collect.
    for _dropped in frames {}
}

fn forward(
    frames: &Receiver<Message>,
    bytes: &Sender<Vec<u8>>,
    progress: &Progress,
    limit: usize,
    close: &dyn Fn(),
    peer: &str,
) {
    let mut select = Select::new();
    select.recv(frames);
    loop {
        // Wait without taking a frame, so the gate covers the take and the count.
        select.ready();
        let over_limit = {
            let _gate = progress.gate.lock().unwrap_or_else(PoisonError::into_inner);
            let message = match frames.try_recv() {
                Ok(message) => message,
                Err(TryRecvError::Empty) => continue,
                Err(TryRecvError::Disconnected) => return,
            };
            let waiting = progress.waiting.load(Ordering::SeqCst);
            if waiting > limit {
                Some(waiting)
            } else {
                let mut frame = Vec::new();
                if write_message(&message, &mut frame).is_err() {
                    continue;
                }
                progress.waiting.fetch_add(frame.len(), Ordering::SeqCst);
                if bytes.send(frame).is_err() {
                    return;
                }
                None
            }
        };
        // Outside the gate: a log write to a full stderr pipe can block, and
        // `Threads::finish` must not wait on the gate for longer than its grace.
        if let Some(waiting) = over_limit {
            close();
            log(format_args!(
                "closing the connection of {peer}: {waiting} bytes of frames for it were \
                 not written, because it does not read them"
            ));
            return;
        }
    }
}

/// Write each frame's bytes until the forwarder ends or a write fails. A failed
/// write ends the connection: the peer is gone, so the requests that wait for the
/// consumer are dropped until the reader ends, and no answer is made for them.
fn write_bytes<W: Write>(
    mut output: W,
    bytes: &Receiver<Vec<u8>>,
    progress: &Progress,
    close: &dyn Fn(),
    unhandled: &Receiver<Message>,
) {
    for frame in bytes {
        if output
            .write_all(&frame)
            .and_then(|()| output.flush())
            .is_err()
        {
            close();
            for _dropped in unhandled {}
            return;
        }
        progress.waiting.fetch_sub(frame.len(), Ordering::SeqCst);
    }
}

/// A reader that counts the bytes taken from it.
struct Counting<R> {
    inner: R,
    read: usize,
}

impl<R: BufRead> Read for Counting<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        let n = self.inner.read(buf)?;
        self.read += n;
        Ok(n)
    }
}

impl<R: BufRead> BufRead for Counting<R> {
    fn fill_buf(&mut self) -> io::Result<&[u8]> {
        self.inner.fill_buf()
    }

    fn consume(&mut self, amount: usize) {
        self.read += amount;
        self.inner.consume(amount);
    }
}

/// A connection over this process's stdin and stdout, with a rendezvous writer.
///
/// It replaces `Connection::stdio`, whose reader waits on the consumer for each
/// frame. When the inbound queue passes the high-water mark, stdin becomes
/// `/dev/null` (`NUL` on Windows): the peer's next write fails, and the consumer sees
/// the input end.
#[cfg(unix)]
pub fn stdio() -> io::Result<(Connection, Threads)> {
    let close: Close = Arc::new(|| {
        if let Ok(null) = std::fs::File::open("/dev/null") {
            let _ = rustix::stdio::dup2_stdin(&null);
        }
    });
    spawn(
        io::stdin(),
        io::stdout(),
        Framing::parsed(Outbound::Rendezvous),
        close,
        "the peer on stdin".to_string(),
    )
}

/// The Windows form of [`stdio`]. A read of stdin that waits blocks its thread in the
/// system, and no other thread can end it by closing the handle. So the reader records
/// a handle to its own thread at its first read, and a close sets a flag, cancels the
/// blocked read through that handle (`CancelSynchronousIo`) and points stdin at `NUL`.
/// The cancelled read, and every read after it, is the end of the input.
#[cfg(windows)]
pub fn stdio() -> io::Result<(Connection, Threads)> {
    use std::sync::OnceLock;

    let ended = Arc::new(AtomicBool::new(false));
    let reader_thread = Arc::new(OnceLock::new());
    let close: Close = {
        let ended = Arc::clone(&ended);
        let reader_thread = Arc::clone(&reader_thread);
        Arc::new(move || {
            ended.store(true, Ordering::SeqCst);
            if let Some(thread) = reader_thread.get() {
                let thread: &oxabl_sys::filesystem::ThreadHandle = thread;
                let _ = thread.cancel_synchronous_io();
            }
            let _ = oxabl_sys::console::redirect_stdin_to_null();
        })
    };
    let input = RecordThread {
        inner: Endable::new(io::stdin(), ended),
        thread: reader_thread,
        recorded: false,
    };
    spawn(
        input,
        io::stdout(),
        Framing::parsed(Outbound::Rendezvous),
        close,
        "the peer on stdin".to_string(),
    )
}

/// A reader that another thread can end: once `ended` is set, a read is the end of the
/// input, and so is a read that fails because that thread cancelled it.
#[cfg(any(windows, test))]
struct Endable<R> {
    inner: R,
    ended: Arc<AtomicBool>,
}

#[cfg(any(windows, test))]
impl<R> Endable<R> {
    fn new(inner: R, ended: Arc<AtomicBool>) -> Self {
        Endable { inner, ended }
    }
}

#[cfg(any(windows, test))]
impl<R: Read> Read for Endable<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if self.ended.load(Ordering::SeqCst) {
            return Ok(0);
        }
        match self.inner.read(buf) {
            Err(_) if self.ended.load(Ordering::SeqCst) => Ok(0),
            other => other,
        }
    }
}

/// An [`Endable`] input that records, at its first read, a handle to the thread that
/// reads it.
#[cfg(windows)]
struct RecordThread<R> {
    inner: Endable<R>,
    thread: Arc<std::sync::OnceLock<oxabl_sys::filesystem::ThreadHandle>>,
    recorded: bool,
}

#[cfg(windows)]
impl<R: Read> Read for RecordThread<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if !self.recorded {
            self.recorded = true;
            if let Ok(handle) = oxabl_sys::filesystem::ThreadHandle::of_current_thread() {
                let _ = self.thread.set(handle);
            }
        }
        self.inner.read(buf)
    }
}

#[cfg(test)]
mod endable_tests {
    use super::*;

    /// What a blocked read of a pipe gives when its thread's I/O is cancelled: an error.
    struct Fails;

    impl Read for Fails {
        fn read(&mut self, _buf: &mut [u8]) -> io::Result<usize> {
            Err(io::Error::from(io::ErrorKind::Interrupted))
        }
    }

    #[test]
    fn a_read_gives_the_data_until_the_input_is_ended() {
        let ended = Arc::new(AtomicBool::new(false));
        let mut input = Endable::new(&b"frame"[..], Arc::clone(&ended));
        let mut buffer = [0_u8; 8];
        assert_eq!(input.read(&mut buffer).unwrap(), 5);

        ended.store(true, Ordering::SeqCst);

        assert_eq!(input.read(&mut buffer).unwrap(), 0);
    }

    #[test]
    fn ended_input_does_not_read_what_is_left() {
        let ended = Arc::new(AtomicBool::new(true));
        let mut input = Endable::new(&b"frame"[..], ended);
        assert_eq!(input.read(&mut [0_u8; 8]).unwrap(), 0);
    }

    /// A failure is an error until the thread that ends the input says so: only then is
    /// it the cancelled read that the end causes.
    #[test]
    fn a_failed_read_is_the_end_only_after_an_end() {
        let ended = Arc::new(AtomicBool::new(false));
        let mut input = Endable::new(Fails, Arc::clone(&ended));
        assert!(input.read(&mut [0_u8; 8]).is_err());

        ended.store(true, Ordering::SeqCst);

        assert_eq!(input.read(&mut [0_u8; 8]).unwrap(), 0);
    }
}

#[cfg(test)]
mod raw_frame_tests {
    use super::*;

    /// A writer whose bytes the test reads after the connection ended.
    #[derive(Clone, Default)]
    struct Shared(Arc<Mutex<Vec<u8>>>);

    impl Write for Shared {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.0.lock().unwrap().extend_from_slice(buf);
            Ok(buf.len())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    fn frame(body: &str) -> Vec<u8> {
        format!("Content-Length: {}\r\n\r\n{body}", body.len()).into_bytes()
    }

    fn no_close() -> Close {
        Arc::new(|| {})
    }

    /// Read `input` as `inbound`, send each message it gives to a second connection,
    /// and return the bytes that connection wrote.
    fn pass_through(input: Vec<u8>, inbound: Inbound) -> Vec<u8> {
        let (reading, read_threads) = spawn(
            io::Cursor::new(input),
            io::sink(),
            Framing {
                outbound: Outbound::Rendezvous,
                inbound,
            },
            no_close(),
            "test input".to_string(),
        )
        .unwrap();
        let written = Shared::default();
        let (writing, write_threads) = spawn(
            io::empty(),
            written.clone(),
            Framing::parsed(Outbound::Queued),
            no_close(),
            "test output".to_string(),
        )
        .unwrap();
        for message in reading.receiver.iter() {
            writing.sender.send(message).unwrap();
        }
        drop(reading);
        drop(writing);
        read_threads.join();
        write_threads.join();
        written.0.lock().unwrap().clone()
    }

    /// The writer gives a frame as the reader got it: the order of the keys, the
    /// spaces, the `null` result and the number spelling stay, none of which a parse
    /// and a new write keeps.
    #[test]
    fn a_frame_passes_through_as_it_was() {
        let body = r#"{"result":null, "id":7,"jsonrpc":"2.0","extra":1.50}"#;
        let first = frame(body);
        let second = frame(r#"{"jsonrpc":"2.0","method":"window/logMessage","params":{}}"#);
        let input = [first.clone(), second.clone()].concat();

        assert_eq!(
            pass_through(input, Inbound::Frames),
            [first, second].concat()
        );
    }

    /// A reader in the parsing mode refuses the frame that asks to be written as it
    /// is, so a peer cannot make this side write bytes of its own.
    #[test]
    fn a_peer_cannot_send_a_raw_frame() {
        let forged = frame(
            r#"{"jsonrpc":"2.0","method":"$/oxabl/frame","params":"Content-Length: 2\r\n\r\n{}"}"#,
        );

        assert!(pass_through(forged, Inbound::Messages).is_empty());
    }

    /// The reader of whole frames refuses what the parsing reader refuses.
    #[test]
    fn a_damaged_frame_ends_the_input_in_both_modes() {
        for inbound in [Inbound::Messages, Inbound::Frames] {
            let mut input = frame(r#"{"jsonrpc":"2.0","method":"first","params":{}}"#);
            input.extend_from_slice(b"Content-Length 5\r\n\r\nhello");
            input.extend(frame(r#"{"jsonrpc":"2.0","method":"third","params":{}}"#));

            let written = String::from_utf8(pass_through(input, inbound)).unwrap();

            assert!(written.contains("first"), "{inbound:?}");
            assert!(!written.contains("third"), "{inbound:?}");
        }
    }
}
