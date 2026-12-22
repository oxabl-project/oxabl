//! A job object that ends its processes when the last handle to it closes.
//!
//! `oxabl build`, `oxabl run` and `oxabl debug-adapter` put the AVM they start in a
//! job, so the AVM and everything it started die with the tool, also when the tool
//! itself is killed.

use crate::win::owned_or_last_error;
use std::io;
use std::mem::size_of;
use std::os::windows::io::{AsRawHandle, OwnedHandle};
use std::process::Child;
use std::ptr::null;
use windows_sys::Win32::System::JobObjects::{
    AssignProcessToJobObject, CreateJobObjectW, JOB_OBJECT_LIMIT, JOB_OBJECT_LIMIT_BREAKAWAY_OK,
    JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE, JOBOBJECT_EXTENDED_LIMIT_INFORMATION,
    JobObjectExtendedLimitInformation, SetInformationJobObject, TerminateJobObject,
};

/// An unnamed job object. The handle closes on drop, and the processes in the job end
/// with it.
#[derive(Debug)]
pub struct JobObject {
    handle: OwnedHandle,
}

impl JobObject {
    /// Creates a job whose processes end when its last handle closes.
    ///
    /// # Errors
    ///
    /// The operating system's error.
    pub fn new_kill_on_close() -> io::Result<Self> {
        Self::with_limits(JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE)
    }

    /// Creates a job like [`JobObject::new_kill_on_close`] that also lets a process
    /// leave it: a process created with `CREATE_BREAKAWAY_FROM_JOB` is not in the
    /// job and outlives it. Without the limit `JOB_OBJECT_LIMIT_BREAKAWAY_OK` that
    /// flag fails the spawn.
    ///
    /// A test harness uses it for the client of a daemon, because the daemon must
    /// leave the job of the client that started it, as it leaves the job of an
    /// editor.
    ///
    /// # Errors
    ///
    /// The operating system's error.
    pub fn new_kill_on_close_with_breakaway() -> io::Result<Self> {
        Self::with_limits(JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE | JOB_OBJECT_LIMIT_BREAKAWAY_OK)
    }

    fn with_limits(flags: JOB_OBJECT_LIMIT) -> io::Result<Self> {
        assert!(flags & JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE != 0);
        // SAFETY: both arguments are null: default security and no name. A non-null
        // result is a new handle that only `owned_or_last_error` takes.
        let raw = unsafe { CreateJobObjectW(null(), null()) };
        // SAFETY: a non-null `raw` is a new handle that only this value closes.
        let handle = unsafe { owned_or_last_error(raw)? };
        let job = Self { handle };
        job.set_limits(flags)?;
        Ok(job)
    }

    /// Lifts every limit of the job, so that the processes in it outlive its last handle.
    ///
    /// # Errors
    ///
    /// The operating system's error. The job keeps its limits then.
    pub fn release(&self) -> io::Result<()> {
        self.set_limits(0)
    }

    fn set_limits(&self, flags: JOB_OBJECT_LIMIT) -> io::Result<()> {
        let mut limits = JOBOBJECT_EXTENDED_LIMIT_INFORMATION::default();
        limits.BasicLimitInformation.LimitFlags = flags;
        let size = u32::try_from(size_of::<JOBOBJECT_EXTENDED_LIMIT_INFORMATION>())
            .map_err(|_| io::ErrorKind::InvalidInput)?;
        assert!(size > 0);
        // SAFETY: `self.handle` is an open job object, `limits` is a valid
        // `JOBOBJECT_EXTENDED_LIMIT_INFORMATION` of `size` bytes, as the information
        // class `JobObjectExtendedLimitInformation` wants.
        let ok = unsafe {
            SetInformationJobObject(
                self.handle.as_raw_handle(),
                JobObjectExtendedLimitInformation,
                (&raw const limits).cast(),
                size,
            )
        };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    /// Puts a child process in the job. A process that the child started before this
    /// call is not in the job, so assign right after the spawn.
    ///
    /// # Errors
    ///
    /// The operating system's error, for example when the child already ended.
    pub fn assign_process(&self, child: &Child) -> io::Result<()> {
        // SAFETY: both handles are open: the job is owned by `self` and the child
        // handle by `child`, which the caller borrows for the call.
        let ok =
            unsafe { AssignProcessToJobObject(self.handle.as_raw_handle(), child.as_raw_handle()) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    /// Ends every process in the job at once, with this exit code.
    ///
    /// # Errors
    ///
    /// The operating system's error.
    pub fn terminate(&self, exit_code: u32) -> io::Result<()> {
        // SAFETY: the handle is an open job object with terminate access, owned by `self`.
        let ok = unsafe { TerminateJobObject(self.handle.as_raw_handle(), exit_code) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::process::{Command, Stdio};

    fn sleeper() -> Child {
        Command::new("cmd")
            .args(["/C", "ping -n 30 127.0.0.1 >NUL"])
            .stdin(Stdio::null())
            .spawn()
            .unwrap()
    }

    #[test]
    fn closing_the_job_ends_its_process() {
        let job = JobObject::new_kill_on_close().unwrap();
        let mut child = sleeper();
        job.assign_process(&child).unwrap();
        assert!(child.try_wait().unwrap().is_none());
        drop(job);
        assert!(child.wait().is_ok());
    }

    #[test]
    fn a_job_with_breakaway_ends_its_process_when_it_closes() {
        let job = JobObject::new_kill_on_close_with_breakaway().unwrap();
        let mut child = sleeper();
        job.assign_process(&child).unwrap();
        assert!(child.try_wait().unwrap().is_none());
        drop(job);
        assert!(child.wait().is_ok());
    }

    fn limit_flags(job: &JobObject) -> JOB_OBJECT_LIMIT {
        use std::ptr::null_mut;
        use windows_sys::Win32::System::JobObjects::QueryInformationJobObject;
        let mut info = JOBOBJECT_EXTENDED_LIMIT_INFORMATION::default();
        let size = u32::try_from(size_of::<JOBOBJECT_EXTENDED_LIMIT_INFORMATION>()).unwrap();
        // SAFETY: `job.handle` is an open job object and `info` is valid for `size`
        // bytes, matching `JobObjectExtendedLimitInformation`.
        let ok = unsafe {
            QueryInformationJobObject(
                job.handle.as_raw_handle(),
                JobObjectExtendedLimitInformation,
                (&raw mut info).cast(),
                size,
                null_mut(),
            )
        };
        assert_ne!(
            ok,
            0,
            "QueryInformationJobObject: {}",
            io::Error::last_os_error()
        );
        info.BasicLimitInformation.LimitFlags
    }

    #[test]
    fn a_job_sets_the_requested_limit_flags() {
        let strict = JobObject::new_kill_on_close().unwrap();
        let strict_flags = limit_flags(&strict);
        assert_ne!(strict_flags & JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE, 0);
        assert_eq!(strict_flags & JOB_OBJECT_LIMIT_BREAKAWAY_OK, 0);

        let breakaway = JobObject::new_kill_on_close_with_breakaway().unwrap();
        let breakaway_flags = limit_flags(&breakaway);
        assert_ne!(breakaway_flags & JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE, 0);
        assert_ne!(breakaway_flags & JOB_OBJECT_LIMIT_BREAKAWAY_OK, 0);
    }

    #[test]
    fn a_process_that_breaks_away_outlives_a_job_that_allows_it() {
        use std::os::windows::process::CommandExt;
        const CREATE_BREAKAWAY_FROM_JOB: u32 = 0x0100_0000;
        let job = JobObject::new_kill_on_close_with_breakaway().unwrap();
        let mut parent = sleeper();
        job.assign_process(&parent).unwrap();
        let spawned = Command::new("cmd")
            .args(["/C", "ping -n 30 127.0.0.1 >NUL"])
            .stdin(Stdio::null())
            .creation_flags(CREATE_BREAKAWAY_FROM_JOB)
            .spawn();
        let mut child = match spawned {
            Ok(child) => child,
            // Under an outer job that forbids breakaway (e.g. OpenSSH server),
            // CreateProcess with CREATE_BREAKAWAY_FROM_JOB returns ERROR_ACCESS_DENIED.
            // `a_job_sets_the_requested_limit_flags` still verifies the job flags.
            Err(error) if error.kind() == io::ErrorKind::PermissionDenied => {
                drop(job);
                parent.wait().unwrap();
                return;
            }
            Err(error) => panic!("spawn with CREATE_BREAKAWAY_FROM_JOB failed: {error}"),
        };
        // The job holds `parent` only; the child never joined it.
        drop(job);
        parent.wait().unwrap();
        assert!(
            child.try_wait().unwrap().is_none(),
            "the child outlives the job"
        );
        child.kill().unwrap();
        child.wait().unwrap();
    }

    #[test]
    fn a_released_job_leaves_its_process_running_when_it_closes() {
        let job = JobObject::new_kill_on_close().unwrap();
        let mut child = sleeper();
        job.assign_process(&child).unwrap();
        job.release().unwrap();
        assert_eq!(limit_flags(&job), 0);
        drop(job);
        // A job that ends its processes does so within this time.
        std::thread::sleep(std::time::Duration::from_millis(700));
        assert!(child.try_wait().unwrap().is_none(), "the child runs on");
        child.kill().unwrap();
        child.wait().unwrap();
    }

    #[test]
    fn terminating_the_job_gives_the_exit_code() {
        let job = JobObject::new_kill_on_close().unwrap();
        let mut child = sleeper();
        job.assign_process(&child).unwrap();
        job.terminate(7).unwrap();
        assert_eq!(child.wait().unwrap().code(), Some(7));
    }
}
