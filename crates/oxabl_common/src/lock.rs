use std::fs::{File, OpenOptions, TryLockError};
use std::io::ErrorKind;
use std::path::{Path, PathBuf};

const FILE_NAME: &str = "build.lock";

/// The suffix of the file that names the holder of the lock `<name>`.
///
/// The lock file stays empty. On Windows a locked byte range cannot be read by
/// another process, so a pid written into the lock file is unreadable for the one
/// process that wants it: the one that finds the lock busy. The pid and the yield
/// mark are in a sibling file that nobody locks.
const HOLDER_SUFFIX: &str = ".holder";

/// The exclusive lock on a workspace's state directory. The kernel releases it
/// when the holder exits, so a stale lock cannot exist.
#[derive(Debug)]
pub struct WorkspaceLock {
    file: File,
    holder: PathBuf,
}

impl Drop for WorkspaceLock {
    /// Removes the holder file, then unlocks before the descriptor closes. A
    /// child that another thread of the process forked while the lock was held
    /// shares the lock until it execs, so closing the descriptor alone leaves
    /// the lock taken for that long, and a build that starts at once finds it
    /// busy.
    ///
    /// The holder file goes first: while the lock is held nobody else writes it,
    /// and once the lock is free a new holder writes its own. A holder that is
    /// killed leaves the file behind, and the next holder replaces it.
    fn drop(&mut self) {
        drop(std::fs::remove_file(&self.holder));
        drop(self.file.unlock());
    }
}

/// The outcome of asking for the workspace lock without waiting.
pub enum LockOutcome {
    Held(WorkspaceLock),
    /// Another process holds it, with its process id when the holder file names one.
    Busy(Option<u32>),
    /// The lock file could not be opened, so nothing can be locked.
    Unavailable(String),
}

/// Try to take the lock in `state_dir`, creating the directory when needed.
pub fn try_acquire(state_dir: &Path) -> LockOutcome {
    try_acquire_file(state_dir, FILE_NAME)
}

/// Like [`try_acquire`], and a build that `yield`s marks the holder file so a
/// newer build may stop it.
pub fn try_acquire_marked(state_dir: &Path, yielding: bool) -> LockOutcome {
    try_acquire_as(state_dir, FILE_NAME, yielding)
}

/// The holder of the workspace lock in `state_dir`, as its holder file names it.
///
/// A lock that an older oxabl took names its holder in the lock file itself, so
/// that file is read when there is no holder file.
pub fn holder(state_dir: &Path) -> Option<Holder> {
    read_holder(state_dir, FILE_NAME)
}

fn holder_path(directory: &Path, name: &str) -> PathBuf {
    directory.join(format!("{name}{HOLDER_SUFFIX}"))
}

fn read_holder(directory: &Path, name: &str) -> Option<Holder> {
    match std::fs::read_to_string(holder_path(directory, name)) {
        Ok(text) => parse_holder(&text),
        Err(error) if error.kind() == ErrorKind::NotFound => {
            parse_holder(&std::fs::read_to_string(directory.join(name)).ok()?)
        }
        Err(_) => None,
    }
}

/// Writes `<pid>` or `<pid> yield` to the holder file of `name`. The text goes to a
/// temporary file first and is renamed over the holder file, so a reader never sees
/// half of it.
fn write_holder(directory: &Path, name: &str, yielding: bool) {
    let path = holder_path(directory, name);
    let pid = std::process::id();
    let text = if yielding {
        format!("{pid} yield")
    } else {
        pid.to_string()
    };
    let staged = directory.join(format!("{name}{HOLDER_SUFFIX}.{pid}.tmp"));
    let renamed = std::fs::write(&staged, &text).and_then(|()| std::fs::rename(&staged, &path));
    if renamed.is_err() {
        // A rename can fail on Windows while a reader has the file open with no
        // delete sharing. A write in place is the fallback.
        drop(std::fs::remove_file(&staged));
        drop(std::fs::write(&path, &text));
    }
}

/// The process the holder file names, and whether it marked itself as yielding.
#[derive(Debug, PartialEq, Eq)]
pub struct Holder {
    pub pid: u32,
    pub yielding: bool,
}

/// The first token is the pid; a second token `yield` marks a yielding build.
fn parse_holder(text: &str) -> Option<Holder> {
    let mut tokens = text.split_whitespace();
    let pid = tokens.next()?.parse().ok()?;
    Some(Holder {
        pid,
        yielding: tokens.next() == Some("yield"),
    })
}

/// Try to take the lock file `name` in `directory`, creating the directory
/// when needed.
pub fn try_acquire_file(directory: &Path, name: &str) -> LockOutcome {
    try_acquire_as(directory, name, false)
}

fn try_acquire_as(directory: &Path, name: &str, yielding: bool) -> LockOutcome {
    if let Err(e) = std::fs::create_dir_all(directory) {
        return LockOutcome::Unavailable(e.to_string());
    }
    let path = directory.join(name);
    let file = match OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(&path)
    {
        Ok(file) => file,
        Err(e) => return LockOutcome::Unavailable(e.to_string()),
    };
    match file.try_lock() {
        Ok(()) => {
            // The pid is for messages and for the yield mark only: the lock
            // itself is held, so a failed write does not undo it. The lock file
            // is emptied, as a lock of an older oxabl left its pid in it.
            drop(file.set_len(0));
            write_holder(directory, name, yielding);
            LockOutcome::Held(WorkspaceLock {
                file,
                holder: holder_path(directory, name),
            })
        }
        Err(TryLockError::WouldBlock) => {
            LockOutcome::Busy(read_holder(directory, name).map(|holder| holder.pid))
        }
        Err(TryLockError::Error(e)) => LockOutcome::Unavailable(e.to_string()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::{BufRead, BufReader, Write};
    use std::process::{Command, Stdio};
    use std::sync::atomic::{AtomicU32, Ordering};

    /// A fresh directory under the temporary directory, removed on drop.
    struct TestDir(PathBuf);

    impl TestDir {
        fn new(tag: &str) -> Self {
            static NEXT: AtomicU32 = AtomicU32::new(0);
            let number = NEXT.fetch_add(1, Ordering::Relaxed);
            let path = std::env::temp_dir().join(format!(
                "oxabl-lock-test-{tag}-{}-{number}",
                std::process::id()
            ));
            std::fs::create_dir_all(&path).unwrap();
            TestDir(path)
        }
    }

    impl Drop for TestDir {
        fn drop(&mut self) {
            drop(std::fs::remove_dir_all(&self.0));
        }
    }

    fn held(outcome: LockOutcome) -> WorkspaceLock {
        match outcome {
            LockOutcome::Held(lock) => lock,
            LockOutcome::Busy(pid) => panic!("the lock is busy: {pid:?}"),
            LockOutcome::Unavailable(error) => panic!("the lock is unavailable: {error}"),
        }
    }

    #[test]
    fn the_first_token_is_the_pid_and_a_second_marks_a_yield() {
        assert_eq!(
            parse_holder("42"),
            Some(Holder {
                pid: 42,
                yielding: false
            })
        );
        assert_eq!(
            parse_holder("42 yield\n"),
            Some(Holder {
                pid: 42,
                yielding: true
            })
        );
        assert_eq!(parse_holder("42 other").map(|h| h.yielding), Some(false));
        assert_eq!(parse_holder(""), None);
        assert_eq!(parse_holder("yield"), None);
    }

    #[test]
    fn the_holder_file_names_the_holder_and_the_lock_file_stays_empty() {
        let directory = TestDir::new("holder");
        let lock = held(try_acquire(&directory.0));
        assert_eq!(
            holder(&directory.0),
            Some(Holder {
                pid: std::process::id(),
                yielding: false
            })
        );
        assert_eq!(
            std::fs::metadata(directory.0.join(FILE_NAME))
                .unwrap()
                .len(),
            0,
            "a locked file cannot be read by another process on Windows"
        );
        assert_eq!(
            std::fs::read_to_string(directory.0.join("build.lock.holder")).unwrap(),
            std::process::id().to_string()
        );
        drop(lock);
    }

    #[test]
    fn a_yielding_holder_is_marked_in_the_holder_file() {
        let directory = TestDir::new("yield");
        let lock = held(try_acquire_marked(&directory.0, true));
        assert_eq!(
            holder(&directory.0),
            Some(Holder {
                pid: std::process::id(),
                yielding: true
            })
        );
        assert_eq!(
            std::fs::read_to_string(directory.0.join("build.lock.holder")).unwrap(),
            format!("{} yield", std::process::id())
        );
        assert_eq!(
            std::fs::metadata(directory.0.join(FILE_NAME))
                .unwrap()
                .len(),
            0
        );
        drop(lock);
    }

    #[test]
    fn a_second_acquire_is_busy_and_names_the_holder() {
        let directory = TestDir::new("busy");
        let lock = held(try_acquire(&directory.0));
        match try_acquire(&directory.0) {
            LockOutcome::Busy(pid) => assert_eq!(pid, Some(std::process::id())),
            LockOutcome::Held(_) => panic!("a second lock on a held file"),
            LockOutcome::Unavailable(error) => panic!("unavailable: {error}"),
        }
        drop(lock);
    }

    #[test]
    fn the_holder_file_is_removed_when_the_lock_drops() {
        let directory = TestDir::new("cleanup");
        let lock = held(try_acquire(&directory.0));
        assert!(directory.0.join("build.lock.holder").exists());
        drop(lock);
        assert!(!directory.0.join("build.lock.holder").exists());
        assert_eq!(holder(&directory.0), None);
        assert!(matches!(try_acquire(&directory.0), LockOutcome::Held(_)));
    }

    #[test]
    fn a_named_lock_has_its_own_holder_file() {
        let directory = TestDir::new("named");
        let lock = held(try_acquire_file(&directory.0, "update.lock"));
        assert!(directory.0.join("update.lock.holder").exists());
        assert!(!directory.0.join("build.lock.holder").exists());
        assert_eq!(
            read_holder(&directory.0, "update.lock").map(|h| h.pid),
            Some(std::process::id())
        );
        drop(lock);
        assert!(!directory.0.join("update.lock.holder").exists());
    }

    #[test]
    fn a_lock_file_of_an_older_oxabl_is_read_when_there_is_no_holder_file() {
        let directory = TestDir::new("legacy");
        std::fs::write(directory.0.join(FILE_NAME), "42 yield").unwrap();
        assert_eq!(
            holder(&directory.0),
            Some(Holder {
                pid: 42,
                yielding: true
            })
        );
        // A holder file wins over the lock file, and one that says nothing is nothing.
        std::fs::write(directory.0.join("build.lock.holder"), "7").unwrap();
        assert_eq!(holder(&directory.0).map(|h| h.pid), Some(7));
        std::fs::write(directory.0.join("build.lock.holder"), "not a pid").unwrap();
        assert_eq!(holder(&directory.0), None);
    }

    #[test]
    fn a_new_holder_empties_a_lock_file_that_names_an_older_one() {
        let directory = TestDir::new("empties");
        std::fs::write(directory.0.join(FILE_NAME), "42").unwrap();
        let lock = held(try_acquire(&directory.0));
        assert_eq!(
            std::fs::metadata(directory.0.join(FILE_NAME))
                .unwrap()
                .len(),
            0
        );
        assert_eq!(
            holder(&directory.0).map(|h| h.pid),
            Some(std::process::id())
        );
        drop(lock);
    }

    /// The environment variable that makes [`a_child_process_holds_the_lock`] a
    /// holder instead of a test.
    const CHILD_DIRECTORY: &str = "OXABL_LOCK_TEST_CHILD_DIRECTORY";

    /// Runs as the holder when a test starts this binary again with the variable
    /// set, and does nothing in a normal run. It holds the lock until its input
    /// closes, so a parent that dies frees it.
    #[test]
    fn a_child_process_holds_the_lock() {
        let Some(directory) = std::env::var_os(CHILD_DIRECTORY) else {
            return;
        };
        let lock = held(try_acquire_marked(Path::new(&directory), true));
        println!("held");
        std::io::stdout().flush().unwrap();
        let mut line = String::new();
        let mut input = std::io::stdin().lock();
        while input.read_line(&mut line).unwrap() > 0 {
            line.clear();
        }
        drop(lock);
    }

    /// The holder and its output, which the caller keeps open: a closed pipe fails the
    /// holder's own harness when it prints its result.
    fn start_holder(
        directory: &Path,
    ) -> (std::process::Child, BufReader<std::process::ChildStdout>) {
        let mut child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "lock::tests::a_child_process_holds_the_lock",
                "--nocapture",
            ])
            .env(CHILD_DIRECTORY, directory)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut output = BufReader::new(child.stdout.take().unwrap());
        let mut line = String::new();
        // The harness prints its own lines before the test body runs.
        while line.trim() != "held" {
            line.clear();
            assert!(
                output.read_line(&mut line).unwrap() > 0,
                "the holder did not start"
            );
        }
        (child, output)
    }

    #[test]
    fn another_process_reads_the_pid_and_the_yield_mark_of_the_holder() {
        let directory = TestDir::new("process");
        let (mut child, _output) = start_holder(&directory.0);
        let expected = Holder {
            pid: child.id(),
            yielding: true,
        };
        assert_eq!(holder(&directory.0), Some(expected));
        match try_acquire(&directory.0) {
            LockOutcome::Busy(pid) => assert_eq!(pid, Some(child.id())),
            LockOutcome::Held(_) => panic!("took a lock that a child holds"),
            LockOutcome::Unavailable(error) => panic!("unavailable: {error}"),
        }
        drop(child.stdin.take());
        assert!(child.wait().unwrap().success());
        assert!(!directory.0.join("build.lock.holder").exists());
        assert_eq!(holder(&directory.0), None);
    }

    #[test]
    fn a_holder_that_is_killed_leaves_a_file_that_the_next_holder_replaces() {
        let directory = TestDir::new("killed");
        let (mut child, _output) = start_holder(&directory.0);
        let child_pid = child.id();
        child.kill().unwrap();
        child.wait().unwrap();
        assert_eq!(holder(&directory.0).map(|h| h.pid), Some(child_pid));
        let lock = held(try_acquire(&directory.0));
        assert_eq!(
            holder(&directory.0),
            Some(Holder {
                pid: std::process::id(),
                yielding: false
            })
        );
        drop(lock);
    }
}
