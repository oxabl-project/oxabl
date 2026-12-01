//! A named event, for one process to wake another by name.
//!
//! The daemon stops on `Local\oxabl-daemon-stop-<pid>`, and a build that is asked to
//! yield sees `Local\oxabl-build-yield-<pid>`. An event has a kernel name that any
//! process of the session can try to open, so [`NamedEvent::create`] gives it a
//! protected DACL that only the current user can use, and refuses a name that already
//! exists: an existing event with this name is not ours.

use crate::win::{PrivateAttributes, owned_or_last_error, wide_text};
use std::io;
use std::os::windows::io::{AsRawHandle, OwnedHandle};
use std::time::Duration;
use windows_sys::Win32::Foundation::{ERROR_ALREADY_EXISTS, WAIT_OBJECT_0, WAIT_TIMEOUT};
use windows_sys::Win32::System::Threading::{
    CreateEventW, EVENT_MODIFY_STATE, INFINITE, OpenEventW, ResetEvent, SetEvent,
    WaitForSingleObject,
};

/// `SYNCHRONIZE` access: the right to wait on the object.
const SYNCHRONIZE: u32 = 0x0010_0000;
/// The longest wait in milliseconds that is not `INFINITE`.
const WAIT_MS_MAX: u32 = INFINITE - 1;
/// A kernel object name is at most `MAX_PATH` wide characters with its NUL.
const NAME_LENGTH_MAX: usize = 260;

/// How an event goes back to the unsignalled state.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ResetMode {
    /// Stays signalled until [`NamedEvent::reset`]. Every waiter wakes.
    Manual,
    /// A successful wait puts it back. One waiter wakes for one signal.
    Auto,
}

/// A handle to a named event. The handle closes on drop. Every method takes `&self`,
/// and an event is safe to signal and to wait on from several threads.
#[derive(Debug)]
pub struct NamedEvent {
    handle: OwnedHandle,
}

impl NamedEvent {
    /// Creates a manual-reset event, not signalled, that only the current user can use.
    ///
    /// # Errors
    ///
    /// `AlreadyExists` when an event with this name exists. Another process made it,
    /// so it cannot be trusted. `InvalidInput` for a name with a NUL or a name that is
    /// too long. Otherwise the operating system's error.
    pub fn create(name: &str) -> io::Result<Self> {
        Self::create_with(name, ResetMode::Manual)
    }

    /// Like [`NamedEvent::create`], and a successful wait puts the event back in the
    /// unsignalled state.
    ///
    /// # Errors
    ///
    /// The same as [`NamedEvent::create`].
    pub fn create_auto_reset(name: &str) -> io::Result<Self> {
        Self::create_with(name, ResetMode::Auto)
    }

    fn create_with(name: &str, mode: ResetMode) -> io::Result<Self> {
        let wide = wide_name(name)?;
        let attributes = PrivateAttributes::new()?;
        let manual = i32::from(mode == ResetMode::Manual);
        // SAFETY: `attributes` holds a valid security descriptor and `wide` is a
        // NUL-terminated wide string; both outlive the call.
        let raw = unsafe { CreateEventW(attributes.as_ptr(), manual, 0, wide.as_ptr()) };
        // The error must be read before anything else can change it.
        let existed =
            io::Error::last_os_error().raw_os_error() == i32::try_from(ERROR_ALREADY_EXISTS).ok();
        // SAFETY: a non-null `raw` is a new handle, or a handle to an event that existed.
        // Either way it is ours to close.
        let handle = unsafe { owned_or_last_error(raw)? };
        if existed {
            drop(handle);
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                "an event with this name already exists",
            ));
        }
        Ok(Self { handle })
    }

    /// Opens an event that another process created, to signal it and to wait on it.
    ///
    /// # Errors
    ///
    /// `NotFound` when no such event exists, `PermissionDenied` when its DACL does not
    /// give this user access. Otherwise the operating system's error.
    pub fn open(name: &str) -> io::Result<Self> {
        let wide = wide_name(name)?;
        // SAFETY: `wide` is a NUL-terminated wide string that outlives the call.
        let raw = unsafe { OpenEventW(EVENT_MODIFY_STATE | SYNCHRONIZE, 0, wide.as_ptr()) };
        // SAFETY: a non-null `raw` is a new handle that only this value closes.
        let handle = unsafe { owned_or_last_error(raw)? };
        Ok(Self { handle })
    }

    /// Sets the event.
    ///
    /// # Errors
    ///
    /// The operating system's error.
    pub fn signal(&self) -> io::Result<()> {
        // SAFETY: the handle is an open event with modify access, owned by `self`.
        let ok = unsafe { SetEvent(self.handle.as_raw_handle()) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    /// Clears the event. A manual-reset event stays set until this call.
    ///
    /// # Errors
    ///
    /// The operating system's error.
    pub fn reset(&self) -> io::Result<()> {
        // SAFETY: the handle is an open event with modify access, owned by `self`.
        let ok = unsafe { ResetEvent(self.handle.as_raw_handle()) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    /// Waits for the event. `None` waits with no limit, and a limit above
    /// 49 days is cut to 49 days. `true` when the event was set, `false` on timeout.
    ///
    /// # Errors
    ///
    /// The operating system's error, for example a handle that cannot be waited on
    /// because it was opened without `SYNCHRONIZE` access.
    pub fn wait(&self, timeout: Option<Duration>) -> io::Result<bool> {
        let milliseconds = match timeout {
            None => INFINITE,
            Some(limit) => {
                u32::try_from(limit.as_millis()).map_or(WAIT_MS_MAX, |ms| ms.min(WAIT_MS_MAX))
            }
        };
        // SAFETY: the handle is an open event with synchronize access, owned by `self`.
        let state = unsafe { WaitForSingleObject(self.handle.as_raw_handle(), milliseconds) };
        match state {
            WAIT_OBJECT_0 => Ok(true),
            WAIT_TIMEOUT => Ok(false),
            _ => Err(io::Error::last_os_error()),
        }
    }

    /// The raw handle, to put in a `WaitForMultipleObjects` call next to another
    /// handle. It stays valid while `self` lives. The caller must not close it.
    #[must_use]
    pub fn raw_handle(&self) -> isize {
        self.handle.as_raw_handle() as isize
    }
}

fn wide_name(name: &str) -> io::Result<Vec<u16>> {
    if name.is_empty() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "an empty event name",
        ));
    }
    let wide = wide_text(name)?;
    if wide.len() > NAME_LENGTH_MAX {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "an event name too long",
        ));
    }
    Ok(wide)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn unique(tag: &str) -> String {
        format!("Local\\oxabl-sys-test-{tag}-{}", std::process::id())
    }

    #[test]
    fn a_signal_is_seen_by_a_second_handle_of_the_same_name() {
        let name = unique("signal");
        let owner = NamedEvent::create(&name).unwrap();
        let peer = NamedEvent::open(&name).unwrap();
        assert!(!owner.wait(Some(Duration::from_millis(10))).unwrap());
        peer.signal().unwrap();
        assert!(owner.wait(Some(Duration::from_secs(5))).unwrap());
        // Manual reset: it stays set until reset.
        assert!(owner.wait(Some(Duration::ZERO)).unwrap());
        owner.reset().unwrap();
        assert!(!owner.wait(Some(Duration::ZERO)).unwrap());
    }

    #[test]
    fn an_auto_reset_event_wakes_one_wait_for_one_signal() {
        let event = NamedEvent::create_auto_reset(&unique("auto")).unwrap();
        event.signal().unwrap();
        assert!(event.wait(Some(Duration::from_secs(5))).unwrap());
        assert!(!event.wait(Some(Duration::ZERO)).unwrap());
    }

    #[test]
    fn a_name_that_exists_is_not_created_again() {
        let name = unique("twice");
        let _first = NamedEvent::create(&name).unwrap();
        let error = NamedEvent::create(&name).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
    }

    #[test]
    fn a_missing_event_is_not_found() {
        let error = NamedEvent::open(&unique("missing")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }

    #[test]
    fn bad_names_are_refused_before_the_system_sees_them() {
        assert!(NamedEvent::create("").is_err());
        assert!(NamedEvent::create("a\0b").is_err());
        assert!(NamedEvent::create(&"a".repeat(300)).is_err());
    }

    #[test]
    fn the_event_is_gone_when_the_last_handle_closes() {
        let name = unique("gone");
        drop(NamedEvent::create(&name).unwrap());
        assert!(NamedEvent::open(&name).is_err());
        drop(NamedEvent::create(&name).unwrap());
    }
}
