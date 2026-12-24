//! One worker process and the request/response exchange with it.

use std::collections::BTreeMap;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use std::process::{Child, ChildStdin, Command, ExitStatus, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

#[cfg(unix)]
use std::os::unix::process::CommandExt;
#[cfg(windows)]
use std::os::windows::process::CommandExt;

use super::cancel::Cancel;
use super::codec::Codec;
use super::error::WorkerError;
use super::frame::{Frame, Reply, Request};
use super::kill::{self, Group};
use super::reader::{self, Event};
use crate::key::{FileDigest, Fingerprint, TreeAnswer, TreeFile};

/// How long a `QUIT` waits for `BYE` and the exit.
const QUIT_WAIT: Duration = Duration::from_secs(10);
/// How long a `SIGTERM` waits before `SIGKILL`. Windows cannot ask a worker to
/// end, so it ends the job at once.
const TERM_GRACE: Duration = Duration::from_secs(5);
/// `CREATE_NO_WINDOW`: a worker that is a console program gets no console
/// window, which would flash under an editor.
#[cfg(windows)]
const CREATE_NO_WINDOW: u32 = 0x0800_0000;

/// The longest wait on the reader before oxabl looks at the cancel flag.
pub(super) const POLL: Duration = Duration::from_millis(100);

/// How to start one worker.
pub struct SpawnSpec<'a> {
    pub argv: &'a [String],
    pub cwd: &'a Path,
    pub env: &'a BTreeMap<String, String>,
    /// Receives the worker's stderr.
    pub stderr: File,
    /// Receives the worker's noise lines.
    pub noise: File,
}

/// A running worker.
pub struct Session {
    child: Child,
    group: Group,
    stdin: Option<ChildStdin>,
    events: Receiver<Event>,
    reader: Option<JoinHandle<()>>,
    pub(super) cancel: Cancel,
    pub codec: Codec,
    next_id: u64,
    /// The logical names of the scratch databases that oxabl named to this
    /// worker with `SCRATCH`: the only places a `.df` file may be loaded into.
    pub(super) scratch: Vec<String>,
}

fn is_hex64(text: &str) -> bool {
    text.len() == 64
        && text
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

impl Session {
    /// Starts the command in a new process group (on Windows, in a job that
    /// ends with the tool) with stdin and stdout piped.
    pub fn spawn(spec: SpawnSpec<'_>, cancel: &Cancel) -> Result<Session, WorkerError> {
        let (program, args) = spec
            .argv
            .split_first()
            .ok_or_else(|| WorkerError::Spawn("the command is empty".into()))?;
        let mut command = Command::new(program);
        command
            .args(args)
            .current_dir(spec.cwd)
            .envs(spec.env)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::from(spec.stderr));
        #[cfg(unix)]
        command.process_group(0);
        #[cfg(windows)]
        command.creation_flags(CREATE_NO_WINDOW);
        let mut child = command
            .spawn()
            .map_err(|error| WorkerError::Spawn(format!("{program}: {error}")))?;
        let group = match Group::of(&child) {
            Ok(group) => group,
            Err(error) => {
                // Nothing would end a worker that is in no group, so none runs.
                kill::reap(&mut child);
                return Err(WorkerError::Spawn(format!(
                    "{program}: cannot put the worker in a group that ends with oxabl: {error}"
                )));
            }
        };
        cancel.register(group.clone());
        let stdin = child.stdin.take();
        let stdout = child.stdout.take().expect("stdout is piped");
        let (sender, events) = channel();
        let reader = reader::spawn(stdout, spec.noise, sender);
        Ok(Session {
            child,
            group,
            stdin,
            events,
            reader: Some(reader),
            cancel: cancel.clone(),
            codec: Codec::utf8(),
            next_id: 1,
            scratch: Vec::new(),
        })
    }

    pub fn pid(&self) -> u32 {
        self.child.id()
    }

    /// Writes one request.
    pub fn send(&mut self, request: &Request<'_>) -> Result<(), WorkerError> {
        let lines = request.lines(&self.codec).map_err(WorkerError::Protocol)?;
        oxabl_common::stopwatch::request_sent();
        let stdin = self
            .stdin
            .as_mut()
            .ok_or_else(|| WorkerError::Lost("stdin is closed".into()))?;
        for line in lines {
            stdin.write_all(&line).map_err(|error| {
                WorkerError::Lost(format!("cannot write to the worker: {error}"))
            })?;
        }
        stdin
            .flush()
            .map_err(|error| WorkerError::Lost(format!("cannot write to the worker: {error}")))
    }

    fn exit_status(&mut self) -> Option<ExitStatus> {
        let deadline = Instant::now() + Duration::from_millis(500);
        loop {
            if let Ok(Some(status)) = self.child.try_wait() {
                return Some(status);
            }
            if Instant::now() >= deadline {
                return None;
            }
            std::thread::sleep(Duration::from_millis(10));
        }
    }

    fn lost(&mut self, what: &str) -> WorkerError {
        match self.exit_status() {
            Some(status) => WorkerError::Lost(format!("{what}; the process exited with {status}")),
            None => WorkerError::Lost(what.to_string()),
        }
    }

    /// Waits up to `wait` for one reply; `None` when nothing came. An `ERROR`
    /// reply is a protocol error.
    pub(super) fn poll_reply(&mut self, wait: Duration) -> Result<Option<Reply>, WorkerError> {
        match self.events.recv_timeout(wait) {
            Ok(Event::Line(line)) => {
                let reply = Frame::parse(&line)
                    .and_then(Reply::from_frame)
                    .map_err(WorkerError::Protocol)?;
                if let Reply::Error { text } = &reply {
                    return Err(WorkerError::Protocol(format!(
                        "the worker reported: {}",
                        String::from_utf8_lossy(text)
                    )));
                }
                Ok(Some(reply))
            }
            Ok(Event::TooLong) => Err(WorkerError::Protocol(
                "a protocol line is longer than 30,000 bytes".into(),
            )),
            Ok(Event::Eof) => Err(self.lost("its stdout ended")),
            Ok(Event::Failed(error)) => Err(self.lost(&format!("cannot read its stdout: {error}"))),
            Err(RecvTimeoutError::Timeout) => Ok(None),
            Err(RecvTimeoutError::Disconnected) => Err(self.lost("its reader stopped")),
        }
    }

    /// Reads the next reply; a cancel stops the wait.
    pub fn recv(&mut self, deadline: Instant) -> Result<Reply, WorkerError> {
        loop {
            if self.cancel.is_cancelled() {
                return Err(WorkerError::Cancelled);
            }
            let wait = deadline.saturating_duration_since(Instant::now());
            if wait.is_zero() {
                return Err(WorkerError::Timeout("no answer before the deadline".into()));
            }
            if let Some(reply) = self.poll_reply(wait.min(POLL))? {
                return Ok(reply);
            }
        }
    }

    pub(super) fn id(&mut self) -> u64 {
        let id = self.next_id;
        self.next_id += 1;
        id
    }

    /// Reads the GUID and the schema stamp of one connected database.
    pub fn fingerprint(
        &mut self,
        ldb: &str,
        deadline: Instant,
    ) -> Result<Fingerprint, WorkerError> {
        self.send(&Request::Fingerprint { ldb })?;
        let Reply::Fprint {
            ldb: got,
            guid,
            stamp,
        } = self.recv(deadline)?
        else {
            return Err(WorkerError::Protocol("expected FPRINT".into()));
        };
        let codec = self.codec;
        let decode = |bytes: &[u8]| codec.decode(bytes).map_err(WorkerError::Protocol);
        if decode(&got)? != ldb {
            return Err(WorkerError::Protocol(format!(
                "FPRINT for another database than {ldb}"
            )));
        }
        Ok(Fingerprint {
            ldb: ldb.to_string(),
            guid: decode(&guid)?,
            stamp: decode(&stamp)?,
        })
    }

    /// The time stamps of the tables of one connected database
    /// (`_File._Last-change`), which r-code that reads a table holds.
    pub fn stamps(&mut self, ldb: &str, deadline: Instant) -> Result<Vec<i32>, WorkerError> {
        self.send(&Request::Stamps { ldb })?;
        let mut stamps = Vec::new();
        loop {
            match self.recv(deadline)? {
                Reply::Stamp { value } => {
                    let stamp = value
                        .parse()
                        .map_err(|_| WorkerError::Protocol(format!("bad time stamp `{value}`")))?;
                    stamps.push(stamp);
                }
                Reply::StampsEnd { ldb: got, count } => {
                    if self.codec.decode(&got).map_err(WorkerError::Protocol)? != ldb {
                        return Err(WorkerError::Protocol(format!(
                            "STAMPS-END for another database than {ldb}"
                        )));
                    }
                    if count != stamps.len().to_string() {
                        return Err(WorkerError::Protocol(format!(
                            "STAMPS-END says {count} stamps; oxabl read {}",
                            stamps.len()
                        )));
                    }
                    return Ok(stamps);
                }
                other => {
                    return Err(WorkerError::Protocol(format!(
                        "unexpected {other:?} in the time stamps"
                    )));
                }
            }
        }
    }

    /// Hashes one worker-side file.
    pub fn hash(&mut self, path: &str, deadline: Instant) -> Result<FileDigest, WorkerError> {
        let id = self.id();
        self.send(&Request::Hash { id, path })?;
        let Reply::Hashed {
            id: got,
            kind,
            size,
            sha256,
        } = self.recv(deadline)?
        else {
            return Err(WorkerError::Protocol("expected HASHED".into()));
        };
        if got != id.to_string() {
            return Err(WorkerError::Protocol(format!(
                "HASHED for request {got}, expected {id}"
            )));
        }
        match kind.as_str() {
            "file" if is_hex64(&sha256) => Ok(FileDigest::File {
                size: size
                    .parse()
                    .map_err(|_| WorkerError::Protocol(format!("bad file size `{size}`")))?,
                sha256,
            }),
            "dir" if size == "-" && sha256 == "-" => Ok(FileDigest::Dir),
            "none" if size == "-" && sha256 == "-" => Ok(FileDigest::Absent),
            "unreadable" if size == "-" && sha256 == "-" => Ok(FileDigest::Unreadable),
            _ => Err(WorkerError::Protocol(format!(
                "bad HASHED answer `{kind} {size} {sha256}`"
            ))),
        }
    }

    /// Hashes a sorted set of worker-side files; the answer is one digest of the list.
    pub fn hash_set(&mut self, paths: &[String], deadline: Instant) -> Result<String, WorkerError> {
        let id = self.id();
        self.send(&Request::HashSet { id, paths })?;
        let Reply::HashsetDone { id: got, sha256 } = self.recv(deadline)? else {
            return Err(WorkerError::Protocol("expected HASHSET-DONE".into()));
        };
        if got != id.to_string() || !is_hex64(&sha256) {
            return Err(WorkerError::Protocol(format!(
                "bad HASHSET-DONE `{got} {sha256}`"
            )));
        }
        Ok(sha256)
    }

    /// Lists the regular files below the worker-side directory `path`, with
    /// their sizes and modification times. At most `limit` files and
    /// directories, and `depth` levels of directories; more is
    /// [`TreeAnswer::Limit`] or [`TreeAnswer::Deep`]. A name that the worker's code page cannot give
    /// is [`TreeAnswer::Failed`].
    pub fn hash_tree(
        &mut self,
        path: &str,
        limit: u64,
        depth: u64,
        deadline: Instant,
    ) -> Result<TreeAnswer, WorkerError> {
        let id = self.id();
        self.send(&Request::HashTree {
            id,
            path,
            limit,
            depth,
        })?;
        let Reply::Tree {
            id: got,
            kind,
            count,
            now,
        } = self.recv(deadline)?
        else {
            return Err(WorkerError::Protocol("expected TREE".into()));
        };
        let bad = |what: &str| WorkerError::Protocol(format!("bad TREE answer: {what}"));
        if got != id.to_string() {
            return Err(WorkerError::Protocol(format!(
                "TREE for request {got}, expected {id}"
            )));
        }
        let count: u64 = count.parse().map_err(|_| bad("count"))?;
        match (kind.as_str(), count) {
            ("none", 0) => return Ok(TreeAnswer::Absent),
            ("limit", _) => return Ok(TreeAnswer::Limit),
            ("deep", _) => return Ok(TreeAnswer::Deep),
            ("tree", count) if count <= limit => {}
            _ => return Err(bad(&kind)),
        }
        let now: i64 = now.parse().map_err(|_| bad("clock"))?;
        let mut files = Vec::with_capacity(usize::try_from(count).unwrap_or(0));
        // A name that the code page cannot give spoils the listing, not the
        // worker: every line is still read, so the protocol stays in step.
        let mut failed: Option<String> = None;
        for _ in 0..count {
            let Reply::TreeFile {
                id: got,
                path,
                size,
                modified,
            } = self.recv(deadline)?
            else {
                return Err(WorkerError::Protocol("expected TREE-FILE".into()));
            };
            if got != id.to_string() {
                return Err(bad("an entry of another request"));
            }
            let size = size.parse().map_err(|_| bad("size"))?;
            let modified = modified.parse().map_err(|_| bad("time"))?;
            match self.codec.decode(&path) {
                Ok(path) => files.push(TreeFile {
                    path,
                    size,
                    modified,
                }),
                Err(why) => {
                    failed.get_or_insert(format!("a file name cannot be read: {why}"));
                }
            }
        }
        Ok(match failed {
            Some(why) => TreeAnswer::Failed(why),
            None => TreeAnswer::Files { files, now },
        })
    }

    /// Checks that the worker answers.
    pub fn ping(&mut self, deadline: Instant) -> Result<(), WorkerError> {
        let n = self.id();
        self.send(&Request::Ping { n })?;
        match self.recv(deadline)? {
            Reply::Pong { n: got } if got == n.to_string() => Ok(()),
            other => Err(WorkerError::Protocol(format!(
                "expected PONG {n}, got {other:?}"
            ))),
        }
    }

    /// Whether the process is still running.
    pub fn is_alive(&mut self) -> bool {
        matches!(self.child.try_wait(), Ok(None))
    }

    fn finish(&mut self) {
        self.cancel.unregister(self.child.id());
        drop(self.stdin.take());
        if let Some(reader) = self.reader.take() {
            let _ = reader.join();
        }
    }

    /// Sends `QUIT`, waits up to ten seconds for `BYE` and the exit, then
    /// stops the process group.
    pub fn quit(&mut self) {
        let deadline = Instant::now() + QUIT_WAIT;
        if self.send(&Request::Quit).is_ok() {
            while let Ok(reply) = self.recv(deadline) {
                if reply == Reply::Bye {
                    break;
                }
            }
        }
        drop(self.stdin.take());
        let remaining = deadline.saturating_duration_since(Instant::now());
        if !kill::wait_exit(&mut self.child, remaining) {
            kill::terminate(&mut self.child, &self.group, TERM_GRACE);
        }
        self.finish();
    }

    /// `SIGTERM` to the process group, `SIGKILL` after five seconds, then reap.
    pub fn kill(&mut self) {
        kill::terminate(&mut self.child, &self.group, TERM_GRACE);
        self.finish();
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        if matches!(self.child.try_wait(), Ok(None)) {
            kill::terminate(&mut self.child, &self.group, Duration::from_millis(200));
        }
        self.cancel.unregister(self.child.id());
    }
}
