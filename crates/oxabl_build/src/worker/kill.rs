//! Stopping worker processes and everything that they started.
//!
//! On Unix a worker leads a process group, and a signal to the group reaches
//! every process in it. On Windows a worker belongs to a job object that ends
//! its processes when the job closes or when the tool ends it. Both are a
//! [`Group`].

use std::io;
use std::process::Child;
use std::time::{Duration, Instant};

#[cfg(unix)]
use rustix::process::{Pid, Signal as RustixSignal, kill_process_group};

#[cfg(unix)]
pub enum Signal {
    Term,
    Kill,
}

/// Sends `signal` to the process group `pgid`; an empty group is not an error.
#[cfg(unix)]
pub fn signal_group(pgid: u32, signal: Signal) {
    let Some(pid) = i32::try_from(pgid).ok().and_then(Pid::from_raw) else {
        return;
    };
    let signal = match signal {
        Signal::Term => RustixSignal::TERM,
        Signal::Kill => RustixSignal::KILL,
    };
    let _ = kill_process_group(pid, signal);
}

/// What ends one worker and the processes that it started. A clone ends the
/// same processes: the cancel flag keeps one for the second signal.
#[derive(Clone)]
pub struct Group {
    pid: u32,
    #[cfg(windows)]
    job: std::sync::Arc<oxabl_sys::job::JobObject>,
}

impl Group {
    /// The group of a worker that was just started. On Unix the worker leads
    /// its own process group already (`process_group(0)`). On Windows the
    /// worker goes into a job that ends its processes when the job closes.
    ///
    /// # Errors
    ///
    /// Windows only: the job could not be made or the worker could not join
    /// it. A job that forbids nesting gives `ERROR_ACCESS_DENIED`. The caller
    /// must end the worker then, because nothing else would.
    #[cfg(unix)]
    pub fn of(child: &Child) -> io::Result<Group> {
        Ok(Group { pid: child.id() })
    }

    #[cfg(windows)]
    pub fn of(child: &Child) -> io::Result<Group> {
        let job = oxabl_sys::job::JobObject::new_kill_on_close()?;
        job.assign_process(child)?;
        Ok(Group {
            pid: child.id(),
            job: std::sync::Arc::new(job),
        })
    }

    /// The process id of the worker.
    pub fn pid(&self) -> u32 {
        self.pid
    }

    /// Asks the group to end and says whether it could ask. Unix sends
    /// `SIGTERM`. Windows has no way to ask from outside, so the answer is
    /// `false` and the caller must not wait for an answer.
    #[cfg(unix)]
    fn ask(&self) -> bool {
        signal_group(self.pid, Signal::Term);
        true
    }

    #[cfg(windows)]
    fn ask(&self) -> bool {
        false
    }

    /// Ends every process of the group at once.
    #[cfg(unix)]
    pub fn force(&self) {
        signal_group(self.pid, Signal::Kill);
    }

    #[cfg(windows)]
    pub fn force(&self) {
        if self.job.terminate(1).is_err() {
            let _ = oxabl_sys::process::terminate_process(self.pid, true);
        }
    }
}

/// Waits for `child` to exit; true when it did within `timeout`.
pub fn wait_exit(child: &mut Child, timeout: Duration) -> bool {
    let deadline = Instant::now() + timeout;
    loop {
        match child.try_wait() {
            Ok(Some(_)) => return true,
            Ok(None) => {}
            Err(_) => return true,
        }
        if Instant::now() >= deadline {
            return false;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

/// Kills `child` itself and reaps it.
pub fn reap(child: &mut Child) {
    let _ = child.kill();
    let _ = child.wait();
}

/// Asks the group to end, ends it after `grace`, then reaps the child. A
/// platform that cannot ask ends it at once.
pub fn terminate(child: &mut Child, group: &Group, grace: Duration) {
    if matches!(child.try_wait(), Ok(Some(_))) {
        return;
    }
    if group.ask() && wait_exit(child, grace) {
        return;
    }
    group.force();
    reap(child);
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::io::{BufRead, BufReader};
    use std::os::unix::process::{CommandExt, ExitStatusExt};
    use std::process::{Command, ExitStatus, Stdio};
    use std::sync::mpsc;

    fn leader(script: &str) -> Child {
        Command::new("sh")
            .args(["-c", script])
            .process_group(0)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .spawn()
            .expect("sh starts")
    }

    /// A shell that leads its own group, sets `trap` and then waits. It
    /// returns when the trap is in place.
    fn trapping(trap: &str) -> Child {
        // The loop ends by itself, so a failed test leaves no shell for long.
        let script =
            format!("{trap}; echo ready; i=0; while [ $i -lt 120 ]; do sleep 1; i=$((i+1)); done");
        let mut child = Command::new("sh")
            .args(["-c", &script])
            .process_group(0)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .spawn()
            .expect("sh starts");
        let mut line = String::new();
        let stdout = child.stdout.take().expect("stdout is piped");
        BufReader::new(stdout).read_line(&mut line).unwrap();
        assert_eq!(line.trim(), "ready");
        child
    }

    fn status_of(child: &mut Child) -> ExitStatus {
        child.try_wait().unwrap().expect("the child ended")
    }

    #[test]
    fn a_group_that_ignores_the_ask_is_forced() {
        let mut child = trapping("trap '' TERM");
        let group = Group::of(&child).expect("a group");
        terminate(&mut child, &group, Duration::from_millis(300));
        assert_eq!(
            status_of(&mut child).signal(),
            Some(RustixSignal::KILL.as_raw())
        );
    }

    /// The group has its grace: a worker that takes a while to end after the
    /// ask ends by itself.
    #[test]
    fn a_group_that_takes_a_while_to_obey_the_ask_is_not_forced() {
        let mut child = trapping("trap 'sleep 0.2; exit 7' TERM");
        let group = Group::of(&child).expect("a group");
        terminate(&mut child, &group, Duration::from_secs(60));
        assert_eq!(status_of(&mut child).code(), Some(7));
    }

    /// The leader ignores the ask, and so does a process that it started. Only
    /// the force reaches that process: killing the leader alone does not.
    #[test]
    fn the_force_reaches_a_descendant_that_ignores_the_ask() {
        use std::io::{BufRead, BufReader};
        let mut child = Command::new("sh")
            .args([
                "-c",
                "trap '' TERM; (trap '' TERM; exec sleep 30) & echo $!; wait",
            ])
            .process_group(0)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .spawn()
            .expect("sh starts");
        let mut line = String::new();
        let stdout = child.stdout.take().expect("stdout is piped");
        BufReader::new(stdout).read_line(&mut line).unwrap();
        let descendant: u32 = line.trim().parse().expect("a process id");
        let group = Group::of(&child).expect("a group");
        assert_eq!(
            oxabl_sys::process::wait_process_exited(descendant),
            Some(false)
        );
        terminate(&mut child, &group, Duration::from_millis(300));
        let deadline = Instant::now() + Duration::from_secs(5);
        while oxabl_sys::process::wait_process_exited(descendant) != Some(true) {
            assert!(Instant::now() < deadline, "the descendant still runs");
            std::thread::sleep(Duration::from_millis(20));
        }
    }

    #[test]
    fn a_group_that_obeys_the_ask_ends_before_the_grace() {
        let mut child = leader("sleep 30");
        let (ended, waited) = mpsc::channel();
        std::thread::spawn(move || {
            let group = Group::of(&child).expect("a group");
            terminate(&mut child, &group, Duration::from_secs(3600));
            let _ = ended.send(status_of(&mut child));
        });
        let status = waited
            .recv_timeout(Duration::from_secs(60))
            .expect("the end of the group waited out the grace");
        assert_eq!(status.signal(), Some(RustixSignal::TERM.as_raw()));
    }
}

/// These run on Windows only, in the `windows-binary` job.
#[cfg(all(test, windows))]
mod windows_tests {
    use super::*;
    use std::process::{Command, Stdio};

    fn waiting() -> Child {
        Command::new("cmd.exe")
            .args(["/c", "ping -n 60 127.0.0.1 > nul"])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .spawn()
            .expect("cmd.exe starts")
    }

    #[test]
    fn the_job_ends_the_worker_and_what_it_started_at_once() {
        let mut child = waiting();
        let (ended, waited) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let group = Group::of(&child).expect("a job");
            std::thread::sleep(Duration::from_millis(500));
            terminate(&mut child, &group, Duration::from_secs(3600));
            let _ = ended.send(matches!(child.try_wait(), Ok(Some(_))));
        });
        // Shorter than the `ping` runs for, so that its own end is no pass.
        let ended = waited
            .recv_timeout(Duration::from_secs(30))
            .expect("the end of the job waited out the grace");
        assert!(ended);
    }

    #[test]
    fn a_second_force_on_an_ended_group_is_not_an_error() {
        let mut child = waiting();
        let group = Group::of(&child).expect("a job");
        group.force();
        let _ = child.wait();
        group.force();
    }
}
