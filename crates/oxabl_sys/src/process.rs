//! Process liveness, identity and ending, by process id.
//!
//! A process id can be reused after its process ends, so a caller that acts on the
//! answer (`terminate_process`) must check [`process_image`] first.

use std::io;
use std::path::PathBuf;

/// Whether a process with this id exists.
///
/// A process that this user may not query counts as alive. Only an answer that says
/// "no such process" gives `false`, so an error never makes a live process look dead.
/// Id 0 is no process. On Unix a zombie still counts as alive: use
/// [`wait_process_exited`] to tell it apart.
#[must_use]
pub fn process_alive(pid: u32) -> bool {
    if pid == 0 {
        return false;
    }
    imp::process_alive(pid)
}

/// The path of the executable of the process, when this user may read it.
#[must_use]
pub fn process_image(pid: u32) -> Option<PathBuf> {
    if pid == 0 {
        return None;
    }
    imp::process_image(pid)
}

/// Ends the process. With `force` the process cannot catch or delay the end
/// (`SIGKILL`); without it Unix sends `SIGTERM`. Windows has one way to end a process
/// from outside, so `force` changes nothing there.
///
/// # Errors
///
/// Id 0 is `InvalidInput`: on Unix it would name the caller's process group. Any other
/// error is the operating system's, and a process that is already gone is `NotFound`.
pub fn terminate_process(pid: u32, force: bool) -> io::Result<()> {
    if pid == 0 {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "process id 0 names no process",
        ));
    }
    imp::terminate_process(pid, force)
}

/// Whether the process has ended, without waiting.
///
/// `Some(true)`: the process is gone, or ended and is not yet collected by its parent
/// (a zombie). `Some(false)`: it still runs. `None`: this platform or this user cannot
/// tell.
#[must_use]
pub fn wait_process_exited(pid: u32) -> Option<bool> {
    if pid == 0 {
        return None;
    }
    imp::wait_process_exited(pid)
}

#[cfg(unix)]
mod imp {
    use rustix::io::Errno;
    use rustix::process::{Pid, Signal, kill_process, test_kill_process};
    use std::io;
    use std::path::PathBuf;

    fn to_pid(pid: u32) -> Option<Pid> {
        Pid::from_raw(i32::try_from(pid).ok()?)
    }

    pub(super) fn process_alive(pid: u32) -> bool {
        let Some(pid) = to_pid(pid) else {
            return false;
        };
        match test_kill_process(pid) {
            Ok(()) => true,
            Err(Errno::SRCH) => false,
            // `EPERM`: it exists and belongs to another user. Anything else is not
            // an answer of "gone".
            Err(_) => true,
        }
    }

    #[cfg(target_os = "linux")]
    pub(super) fn process_image(pid: u32) -> Option<PathBuf> {
        std::fs::read_link(format!("/proc/{pid}/exe")).ok()
    }

    #[cfg(not(target_os = "linux"))]
    pub(super) fn process_image(_pid: u32) -> Option<PathBuf> {
        None
    }

    pub(super) fn terminate_process(pid: u32, force: bool) -> io::Result<()> {
        let pid = to_pid(pid)
            .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "not a process id"))?;
        let signal = if force { Signal::KILL } else { Signal::TERM };
        match kill_process(pid, signal) {
            Ok(()) => Ok(()),
            // `ESRCH` has no `ErrorKind` of its own; both platforms say `NotFound`.
            Err(Errno::SRCH) => Err(io::Error::new(io::ErrorKind::NotFound, "no such process")),
            Err(error) => Err(error.into()),
        }
    }

    pub(super) fn wait_process_exited(pid: u32) -> Option<bool> {
        if !process_alive(pid) {
            return Some(true);
        }
        zombie_or_running(pid)
    }

    /// Linux names a zombie in the state letter of `/proc/<pid>/stat`.
    #[cfg(target_os = "linux")]
    fn zombie_or_running(pid: u32) -> Option<bool> {
        let text = match std::fs::read_to_string(format!("/proc/{pid}/stat")) {
            Ok(text) => text,
            // It ended between the two reads.
            Err(error) if error.kind() == io::ErrorKind::NotFound => return Some(true),
            Err(_) => return None,
        };
        // The command name is in parentheses and may hold spaces and parentheses, so
        // the state is the first field after the last closing one.
        let state = text.rsplit_once(')')?.1.split_whitespace().next()?;
        Some(matches!(state, "Z" | "X"))
    }

    #[cfg(not(target_os = "linux"))]
    fn zombie_or_running(_pid: u32) -> Option<bool> {
        None
    }
}

#[cfg(windows)]
mod imp {
    use crate::win::open_process;
    use std::io;
    use std::os::windows::io::AsRawHandle;
    use std::path::PathBuf;
    use windows_sys::Win32::Foundation::{
        ERROR_INSUFFICIENT_BUFFER, ERROR_INVALID_PARAMETER, WAIT_OBJECT_0, WAIT_TIMEOUT,
    };
    use windows_sys::Win32::System::Threading::{
        GetExitCodeProcess, PROCESS_NAME_WIN32, PROCESS_QUERY_LIMITED_INFORMATION,
        PROCESS_SYNCHRONIZE, PROCESS_TERMINATE, QueryFullProcessImageNameW, TerminateProcess,
        WaitForSingleObject,
    };

    /// The exit code that `GetExitCodeProcess` gives while a process runs. A process
    /// that ends with this very code looks alive; `wait_process_exited` has no such gap.
    const STILL_ACTIVE_EXIT_CODE: u32 = 259;
    /// The longest path in wide characters that a path name can have (`\\?\` form).
    const IMAGE_NAME_LENGTH_MAX: u32 = 32_768;

    fn code_of(error: &io::Error) -> Option<u32> {
        error.raw_os_error().and_then(|raw| u32::try_from(raw).ok())
    }

    pub(super) fn process_alive(pid: u32) -> bool {
        let handle = match open_process(pid, PROCESS_QUERY_LIMITED_INFORMATION) {
            Ok(handle) => handle,
            // No such process.
            Err(error) if code_of(&error) == Some(ERROR_INVALID_PARAMETER) => return false,
            // `ERROR_ACCESS_DENIED` and any other error: it exists, or we cannot say.
            Err(_) => return true,
        };
        let mut code: u32 = 0;
        // SAFETY: `handle` is an open process handle with query access, owned by this
        // function until it returns, and `code` is a writable `u32`.
        let ok = unsafe { GetExitCodeProcess(handle.as_raw_handle(), &raw mut code) };
        if ok == 0 {
            return true;
        }
        code == STILL_ACTIVE_EXIT_CODE
    }

    pub(super) fn process_image(pid: u32) -> Option<PathBuf> {
        use std::os::windows::ffi::OsStringExt;
        let handle = open_process(pid, PROCESS_QUERY_LIMITED_INFORMATION).ok()?;
        let mut length: u32 = 260;
        while length <= IMAGE_NAME_LENGTH_MAX {
            let mut buffer = vec![0_u16; usize::try_from(length).ok()?];
            let mut size = length;
            // SAFETY: `handle` is an open process handle with query access. `buffer`
            // holds `length` wide characters and `size` says so; the call writes at
            // most `size` of them and sets `size` to the count it wrote.
            let ok = unsafe {
                QueryFullProcessImageNameW(
                    handle.as_raw_handle(),
                    PROCESS_NAME_WIN32,
                    buffer.as_mut_ptr(),
                    &raw mut size,
                )
            };
            if ok != 0 {
                assert!(size <= length);
                let written = buffer.get(..usize::try_from(size).ok()?)?;
                return Some(PathBuf::from(std::ffi::OsString::from_wide(written)));
            }
            let error = io::Error::last_os_error();
            if code_of(&error) != Some(ERROR_INSUFFICIENT_BUFFER) {
                return None;
            }
            length *= 2;
        }
        None
    }

    pub(super) fn terminate_process(pid: u32, _force: bool) -> io::Result<()> {
        let handle = open_process(pid, PROCESS_TERMINATE).map_err(|error| {
            if code_of(&error) == Some(ERROR_INVALID_PARAMETER) {
                io::Error::new(io::ErrorKind::NotFound, "no such process")
            } else {
                error
            }
        })?;
        // SAFETY: `handle` is an open process handle with terminate access.
        let ok = unsafe { TerminateProcess(handle.as_raw_handle(), 1) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    pub(super) fn wait_process_exited(pid: u32) -> Option<bool> {
        let handle = match open_process(pid, PROCESS_SYNCHRONIZE) {
            Ok(handle) => handle,
            Err(error) if code_of(&error) == Some(ERROR_INVALID_PARAMETER) => {
                return Some(true);
            }
            // `ERROR_ACCESS_DENIED` among others: we cannot tell.
            Err(_) => return None,
        };
        // SAFETY: `handle` is an open process handle with synchronize access. A wait of
        // 0 ms returns at once.
        let state = unsafe { WaitForSingleObject(handle.as_raw_handle(), 0) };
        match state {
            WAIT_OBJECT_0 => Some(true),
            WAIT_TIMEOUT => Some(false),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(unix)]
    use std::process::{Command, Stdio};
    #[cfg(unix)]
    use std::time::{Duration, Instant};

    #[cfg(unix)]
    fn sleeper() -> std::process::Child {
        Command::new("sleep")
            .arg("30")
            .stdin(Stdio::null())
            .spawn()
            .unwrap()
    }

    #[test]
    fn this_process_is_alive_and_pid_zero_is_not() {
        assert!(process_alive(std::process::id()));
        assert!(!process_alive(0));
        assert_eq!(process_image(0), None);
        assert_eq!(wait_process_exited(0), None);
    }

    #[test]
    fn the_image_of_this_process_is_its_executable() {
        let image = process_image(std::process::id()).unwrap();
        let expected = std::env::current_exe().unwrap();
        assert_eq!(
            image.canonicalize().unwrap(),
            expected.canonicalize().unwrap()
        );
    }

    #[cfg(unix)]
    #[test]
    fn a_running_child_runs_until_it_is_ended() {
        let mut child = sleeper();
        let pid = child.id();
        assert!(process_alive(pid));
        assert_eq!(wait_process_exited(pid), Some(false));
        terminate_process(pid, false).unwrap();
        child.wait().unwrap();
        assert!(!process_alive(pid));
        assert_eq!(wait_process_exited(pid), Some(true));
    }

    #[cfg(unix)]
    #[test]
    fn a_forced_end_stops_a_child_that_ignores_the_gentle_one() {
        let mut child = Command::new("sh")
            .args(["-c", "trap '' TERM; while :; do sleep 1; done"])
            .stdin(Stdio::null())
            .spawn()
            .unwrap();
        terminate_process(child.id(), true).unwrap();
        let status = child.wait().unwrap();
        assert!(!status.success());
    }

    #[cfg(unix)]
    #[test]
    fn an_ended_child_that_nobody_collected_has_exited() {
        let child = Command::new("true").spawn().unwrap();
        let pid = child.id();
        let deadline = Instant::now() + Duration::from_secs(10);
        while wait_process_exited(pid) != Some(true) {
            assert!(Instant::now() < deadline, "the child did not end");
            std::thread::sleep(Duration::from_millis(10));
        }
        // The child is a zombie until `wait`: the signal test still finds it.
        assert!(process_alive(pid));
        drop(child);
    }

    #[test]
    fn pid_zero_is_never_signalled() {
        let error = terminate_process(0, true).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
    }

    #[cfg(unix)]
    #[test]
    fn a_missing_process_is_not_found() {
        let mut child = Command::new("true").spawn().unwrap();
        let pid = child.id();
        child.wait().unwrap();
        let error = terminate_process(pid, false).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }
}
