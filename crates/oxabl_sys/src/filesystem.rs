//! Facts about the file system that a path is on.

use std::io;
use std::path::Path;

/// Whether the path is on a network file system.
///
/// On Windows a UNC path (`\\server\share`, `\\?\UNC\…`) and a drive of type
/// `DRIVE_REMOTE` are remote. A drive that `subst` made from a local folder is local, and a
/// mapped network drive is remote. A relative path is made absolute first.
///
/// On Unix this answers `false` for every path. A check by `statfs` of the file system
/// type stays in `oxabl_build`, where the list of network types is.
///
/// # Errors
///
/// A relative path that cannot be made absolute (no current directory) is an error.
pub fn is_remote_filesystem(path: &Path) -> io::Result<bool> {
    imp::is_remote_filesystem(path)
}

/// Cancels a blocking I/O call that another thread started, so the thread wakes up.
///
/// `thread_handle` is the raw handle of that thread (`JoinHandle::as_raw_handle`). Calling
/// this when the thread has no synchronous I/O in flight is not an error: the thread is
/// then not stuck.
///
/// # Errors
///
/// The operating system's error, other than "no such I/O".
#[cfg(windows)]
pub fn cancel_synchronous_io(thread_handle: isize) -> io::Result<()> {
    use windows_sys::Win32::Foundation::{ERROR_NOT_FOUND, HANDLE};
    use windows_sys::Win32::System::IO::CancelSynchronousIo;

    assert!(thread_handle != 0);
    // A raw handle is a pointer-sized integer in the caller's code and a pointer here.
    let handle = thread_handle as HANDLE;
    // SAFETY: the caller names a thread handle with `THREAD_TERMINATE` access that stays
    // open for the call, as `JoinHandle::as_raw_handle` gives. The call has no pointer
    // arguments.
    let ok = unsafe { CancelSynchronousIo(handle) };
    if ok != 0 {
        return Ok(());
    }
    let error = io::Error::last_os_error();
    match error.raw_os_error().map(u32::try_from) {
        Some(Ok(ERROR_NOT_FOUND)) => Ok(()),
        _ => Err(error),
    }
}

/// A handle to the thread that made it, which another thread can use to wake the
/// first one from a blocking I/O call ([`ThreadHandle::cancel_synchronous_io`]).
///
/// `JoinHandle::as_raw_handle` names a thread too, but it is valid only while the
/// `JoinHandle` lives. This handle is a duplicate that the value owns and closes on
/// drop, so a closure that outlives the thread's `JoinHandle` can still hold it.
#[cfg(windows)]
#[derive(Debug)]
pub struct ThreadHandle {
    handle: std::os::windows::io::OwnedHandle,
}

#[cfg(windows)]
impl ThreadHandle {
    /// A handle to the calling thread, with the one access that `CancelSynchronousIo`
    /// needs.
    ///
    /// # Errors
    ///
    /// The operating system's error when the handle cannot be duplicated.
    pub fn of_current_thread() -> io::Result<Self> {
        use std::ptr::null_mut;
        use windows_sys::Win32::Foundation::{DuplicateHandle, HANDLE};
        use windows_sys::Win32::System::Threading::{
            GetCurrentProcess, GetCurrentThread, THREAD_TERMINATE,
        };

        let mut duplicate: HANDLE = null_mut();
        // SAFETY: `GetCurrentProcess` and `GetCurrentThread` give pseudo handles that
        // need no close. `duplicate` is a writable slot, and the call makes a real
        // handle in this process that nothing else owns.
        let ok = unsafe {
            DuplicateHandle(
                GetCurrentProcess(),
                GetCurrentThread(),
                GetCurrentProcess(),
                &raw mut duplicate,
                THREAD_TERMINATE,
                0,
                0,
            )
        };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: on success `duplicate` is a new handle that only this value closes.
        let handle = unsafe { crate::win::owned_or_last_error(duplicate)? };
        Ok(Self { handle })
    }

    /// Cancels the blocking I/O call that the thread of this handle is in, if any. A
    /// thread that is in no such call, or that has ended, is not an error.
    ///
    /// # Errors
    ///
    /// The operating system's error, other than "no such I/O".
    pub fn cancel_synchronous_io(&self) -> io::Result<()> {
        use std::os::windows::io::AsRawHandle;
        cancel_synchronous_io(self.handle.as_raw_handle() as isize)
    }
}

#[cfg(unix)]
mod imp {
    use std::io;
    use std::path::Path;

    pub(super) fn is_remote_filesystem(_path: &Path) -> io::Result<bool> {
        Ok(false)
    }
}

#[cfg(windows)]
mod imp {
    use crate::win::wide_path;
    use std::io;
    use std::path::{Component, Path, PathBuf, Prefix};
    use windows_sys::Win32::Storage::FileSystem::GetDriveTypeW;

    /// The value of `DRIVE_REMOTE` in `winbase.h`.
    const DRIVE_REMOTE: u32 = 4;

    pub(super) fn is_remote_filesystem(path: &Path) -> io::Result<bool> {
        let absolute = std::path::absolute(path)?;
        let Some(Component::Prefix(prefix)) = absolute.components().next() else {
            // An absolute path on Windows has a prefix, but a path with none (a root
            // `\` that `absolute` kept) has no drive to ask.
            return Ok(false);
        };
        match prefix.kind() {
            Prefix::UNC(..) | Prefix::VerbatimUNC(..) => Ok(true),
            Prefix::Disk(letter) | Prefix::VerbatimDisk(letter) => drive_is_remote(letter),
            Prefix::DeviceNS(_) | Prefix::Verbatim(_) => Ok(false),
        }
    }

    fn drive_is_remote(letter: u8) -> io::Result<bool> {
        assert!(letter.is_ascii_alphabetic());
        let root = PathBuf::from(format!("{}:\\", char::from(letter)));
        let wide = wide_path(&root)?;
        // SAFETY: `wide` is a NUL-terminated wide string that outlives the call.
        let kind = unsafe { GetDriveTypeW(wide.as_ptr()) };
        Ok(kind == DRIVE_REMOTE)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn unix_paths_are_never_remote_here() {
        assert!(!is_remote_filesystem(Path::new("/")).unwrap());
        assert!(!is_remote_filesystem(Path::new("relative/path")).unwrap());
    }

    /// A thread that waits on an empty pipe with a blocking read wakes when another
    /// thread cancels its I/O through the handle that the first thread made.
    #[cfg(windows)]
    #[test]
    fn a_thread_handle_wakes_a_blocked_read() {
        use std::io::Read;
        use std::os::windows::io::FromRawHandle;
        use std::ptr::null_mut;
        use windows_sys::Win32::System::Pipes::CreatePipe;

        let (mut read_end, _write_end) = {
            let (mut reader, mut writer) = (null_mut(), null_mut());
            // SAFETY: both slots are writable handle slots, and the security attributes
            // and the size are the defaults.
            let ok = unsafe { CreatePipe(&raw mut reader, &raw mut writer, null_mut(), 0) };
            assert!(ok != 0);
            // SAFETY: `CreatePipe` made two new handles that only these files own.
            unsafe {
                (
                    std::fs::File::from_raw_handle(reader),
                    std::fs::File::from_raw_handle(writer),
                )
            }
        };
        let (handle_tx, handle_rx) = std::sync::mpsc::sync_channel(1);
        let reader = std::thread::spawn(move || {
            handle_tx
                .send(ThreadHandle::of_current_thread().unwrap())
                .unwrap();
            let mut byte = [0_u8; 1];
            read_end.read(&mut byte)
        });
        let handle = handle_rx.recv().unwrap();
        // The read may not have started yet: the call is repeated until the thread ends.
        while !reader.is_finished() {
            handle.cancel_synchronous_io().unwrap();
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
        assert!(reader.join().unwrap().is_err());
    }

    #[cfg(windows)]
    #[test]
    fn unc_paths_are_remote_and_a_local_drive_is_not() {
        assert!(is_remote_filesystem(Path::new(r"\\server\share\dir")).unwrap());
        assert!(is_remote_filesystem(Path::new(r"\\?\UNC\server\share\dir")).unwrap());
        let temporary = std::env::temp_dir();
        assert!(!is_remote_filesystem(&temporary).unwrap());
    }
}
