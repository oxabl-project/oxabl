//! Process-wide console and error-reporting settings of a background process.

use std::io;

/// Turns off the system dialogs that a crash or a missing drive would show, so a
/// background process fails with an exit code and nobody waits for a click.
///
/// On Windows this sets `SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX` and keeps the
/// bits that are already set. On Unix it does nothing.
pub fn suppress_crash_dialogs() {
    imp::suppress_crash_dialogs();
}

/// Points the standard error stream of this process at the null device.
///
/// A daemon that a client started has no console, and a write to a closed pipe on its
/// standard error would fail or block it. Anything the process writes there after this
/// call is dropped. On Unix it does nothing: the daemon's start code redirects the
/// descriptor at the spawn.
///
/// # Errors
///
/// The operating system's error when the null device cannot be opened or installed.
pub fn redirect_stderr_to_null() -> io::Result<()> {
    imp::redirect_stderr_to_null()
}

/// Clears `HANDLE_FLAG_INHERIT` on the process's standard input and standard
/// output handles so detached child processes (such as the background daemon)
/// do not inherit the editor's stdio pipes and delay stream EOF after this
/// process exits. Leaves standard error untouched. On Unix this does nothing.
pub fn clear_stdio_inherit() {
    imp::clear_stdio_inherit();
}

/// Points the standard input of this process at the null device, so reads that start
/// after this call give the end of the input.
///
/// The handle it had stays open until the process exits. Another thread may be between
/// `GetStdHandle` and `ReadFile` on it, and closing it there could close a handle the
/// system has already given to another object, or let that thread read the wrong one.
/// A read that another thread has in flight on the old handle is not ended by the
/// replacement: cancel it first (`filesystem::ThreadHandle::cancel_synchronous_io`).
/// On Unix it does nothing: the daemon's transport replaces the descriptor itself.
///
/// # Errors
///
/// The operating system's error when the null device cannot be opened or installed.
pub fn redirect_stdin_to_null() -> io::Result<()> {
    imp::redirect_stdin_to_null()
}

#[cfg(unix)]
mod imp {
    use std::io;

    pub(super) fn suppress_crash_dialogs() {}

    pub(super) fn redirect_stdin_to_null() -> io::Result<()> {
        Ok(())
    }

    pub(super) fn redirect_stderr_to_null() -> io::Result<()> {
        Ok(())
    }

    pub(super) fn clear_stdio_inherit() {}
}

#[cfg(windows)]
mod imp {
    use std::fs::OpenOptions;
    use std::io;
    use std::os::windows::io::{FromRawHandle, IntoRawHandle};
    use windows_sys::Win32::Foundation::{
        HANDLE, HANDLE_FLAG_INHERIT, INVALID_HANDLE_VALUE, SetHandleInformation,
    };
    use windows_sys::Win32::System::Console::{
        GetStdHandle, STD_ERROR_HANDLE, STD_INPUT_HANDLE, STD_OUTPUT_HANDLE, SetStdHandle,
    };
    use windows_sys::Win32::System::Diagnostics::Debug::{
        SEM_FAILCRITICALERRORS, SEM_NOGPFAULTERRORBOX, SetErrorMode,
    };

    pub(super) fn suppress_crash_dialogs() {
        let wanted = SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX;
        assert!(wanted != 0);
        // SAFETY: `SetErrorMode` takes and returns flags and has no pointer arguments.
        // The first call reads the current flags, and the second adds ours.
        let before = unsafe { SetErrorMode(0) };
        // SAFETY: as above.
        unsafe { SetErrorMode(before | wanted) };
    }

    pub(super) fn redirect_stderr_to_null() -> io::Result<()> {
        // `NUL` is the null device. The standard library opens it with the share modes
        // and the wide-string conversion that a plain file gets.
        let null_device = OpenOptions::new().write(true).open("NUL")?;
        let handle: HANDLE = null_device.into_raw_handle();
        // SAFETY: `handle` is an open handle that this function owns, and it stays open
        // after the call, because the process keeps it as its standard error.
        let ok = unsafe { SetStdHandle(STD_ERROR_HANDLE, handle) };
        if ok == 0 {
            let error = io::Error::last_os_error();
            // SAFETY: the call failed, so nothing else holds `handle`; the file takes it
            // back and closes it.
            drop(unsafe { std::fs::File::from_raw_handle(handle) });
            return Err(error);
        }
        Ok(())
    }

    pub(super) fn redirect_stdin_to_null() -> io::Result<()> {
        let null_device = OpenOptions::new().read(true).open("NUL")?;
        let handle: HANDLE = null_device.into_raw_handle();
        // SAFETY: `handle` is an open handle that this function owns, and it stays open
        // after the call, because the process keeps it as its standard input.
        let ok = unsafe { SetStdHandle(STD_INPUT_HANDLE, handle) };
        if ok == 0 {
            let error = io::Error::last_os_error();
            // SAFETY: the call failed, so nothing else holds `handle`; the file takes it
            // back and closes it.
            drop(unsafe { std::fs::File::from_raw_handle(handle) });
            return Err(error);
        }
        // The old handle is deliberately not closed. Another thread may hold its value
        // between `GetStdHandle` and `ReadFile`, and a closed value can be reused by the
        // system for another object. The process exit closes it.
        Ok(())
    }

    pub(super) fn clear_stdio_inherit() {
        for which in [STD_INPUT_HANDLE, STD_OUTPUT_HANDLE] {
            // SAFETY: `GetStdHandle` takes a constant and has no pointer arguments. The
            // handle is one of this process's own standard handles.
            let handle = unsafe { GetStdHandle(which) };
            if handle.is_null() || handle == INVALID_HANDLE_VALUE {
                continue;
            }
            // SAFETY: `handle` is a live standard handle of this process, and
            // `SetHandleInformation` takes no pointers. A console or pseudo handle may
            // refuse the change, so the result is ignored.
            let _ok = unsafe { SetHandleInformation(handle, HANDLE_FLAG_INHERIT, 0) };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn the_unix_forms_do_nothing() {
        suppress_crash_dialogs();
        redirect_stderr_to_null().unwrap();
        redirect_stdin_to_null().unwrap();
        clear_stdio_inherit();
    }

    /// After the redirect a read of the standard input is the end of the input, not an
    /// error and not a wait.
    #[cfg(windows)]
    #[test]
    fn a_redirected_standard_input_is_at_its_end() {
        use std::io::Read;
        redirect_stdin_to_null().unwrap();
        let mut byte = [0_u8; 1];
        assert_eq!(std::io::stdin().read(&mut byte).unwrap(), 0);
    }

    #[cfg(windows)]
    #[test]
    fn crash_dialogs_can_be_suppressed_twice() {
        suppress_crash_dialogs();
        suppress_crash_dialogs();
    }

    /// The call runs on every standard handle the test process has, and a handle that
    /// reports its flags has the inherit flag cleared.
    #[cfg(windows)]
    #[test]
    fn the_standard_handles_are_not_inherited() {
        use windows_sys::Win32::Foundation::{
            GetHandleInformation, HANDLE_FLAG_INHERIT, INVALID_HANDLE_VALUE,
        };
        use windows_sys::Win32::System::Console::{
            GetStdHandle, STD_INPUT_HANDLE, STD_OUTPUT_HANDLE,
        };

        clear_stdio_inherit();
        for which in [STD_INPUT_HANDLE, STD_OUTPUT_HANDLE] {
            // SAFETY: `GetStdHandle` takes a constant and has no pointer arguments.
            let handle = unsafe { GetStdHandle(which) };
            if handle.is_null() || handle == INVALID_HANDLE_VALUE {
                continue;
            }
            let mut flags = 0_u32;
            // SAFETY: `handle` is a live standard handle, and `flags` is a writable
            // slot.
            let ok = unsafe { GetHandleInformation(handle, &mut flags) };
            if ok != 0 {
                assert_eq!(flags & HANDLE_FLAG_INHERIT, 0);
            }
        }
    }
}
