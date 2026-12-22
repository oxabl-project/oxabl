//! The debug port of a launch on this machine, and the lock that keeps it for one session.
//!
//! An AVM allows one client for the life of its process, and a port belongs to one AVM. Two
//! debug sessions at once (two launches, or a compound launch of the editor) must never use the
//! same port: the second adapter would connect to the first one's AVM, or start an AVM that
//! cannot listen. A free port found by a bind that is dropped at once can be given again to the
//! next bind, so each port is also claimed with a lock on a file of the user's own directory.
//! The lock lives as long as the AVM runs and ends with the process of the adapter, whatever
//! way it ends. Another program can still take the port: the start then fails with an error that
//! names it.

use std::fs::{self, File};
use std::io;
use std::net::TcpListener;
use std::path::{Path, PathBuf};

/// The most ports that one reservation tries.
const TRIES_MAX: u32 = 64;

/// A port that this adapter claims for one AVM, released when it is dropped.
#[derive(Debug)]
pub struct PortReservation {
    port: u16,
    // The lock is held by this descriptor. The file is removed before the descriptor closes.
    file: File,
    path: PathBuf,
}

impl PortReservation {
    #[must_use]
    pub fn port(&self) -> u16 {
        self.port
    }
}

impl Drop for PortReservation {
    fn drop(&mut self) {
        assert!(self.port > 0);
        // The file goes first, so a session that claims the port after the unlock makes a new
        // one. A file that is gone already needs no removal.
        if fs::remove_file(&self.path).is_err() {
            // Removed already, or the directory was cleaned.
        }
        if self.file.unlock().is_err() {
            // The descriptor closes next, which ends the lock too.
        }
    }
}

/// A port that no process listens on now, from the system.
///
/// # Errors
///
/// The error of the bind.
pub fn probe_port() -> io::Result<u16> {
    let listener = TcpListener::bind(("127.0.0.1", 0))?;
    Ok(listener.local_addr()?.port())
}

/// Whether nothing on this machine listens on `port` (a bind that is dropped at once).
#[must_use]
pub fn is_free(host: &str, port: u16) -> bool {
    TcpListener::bind((host, port)).is_ok()
}

/// The directory of the reservations of this user, in the temporary directory.
fn directory() -> PathBuf {
    #[cfg(unix)]
    let user = rustix::process::geteuid().as_raw().to_string();
    #[cfg(windows)]
    let user = oxabl_sys::security::current_user_sid().unwrap_or_else(|_| "user".to_string());
    std::env::temp_dir().join(format!("oxabl-debug-ports-{user}"))
}

/// Claims a free port of this machine for one AVM.
///
/// # Errors
///
/// The text that says why no port could be claimed.
pub fn reserve_free() -> Result<PortReservation, String> {
    reserve_from(&directory(), probe_port)
}

/// Claims a port that the caller named.
///
/// # Errors
///
/// The text that says that the port is in use, or why it could not be claimed.
pub fn reserve_named(port: u16) -> Result<PortReservation, String> {
    claim(&directory(), port)?.ok_or_else(|| {
        format!("the debug port {port} is in use by another debug session of this adapter")
    })
}

/// Claims a port that `candidate` gives, trying the next one when another session holds it.
fn reserve_from(
    directory: &Path,
    mut candidate: impl FnMut() -> io::Result<u16>,
) -> Result<PortReservation, String> {
    for _ in 0..TRIES_MAX {
        let port = candidate().map_err(|error| format!("no free port: {error}"))?;
        if let Some(reservation) = claim(directory, port)? {
            return Ok(reservation);
        }
    }
    Err(format!(
        "no free port: {TRIES_MAX} ports in a row were in use"
    ))
}

#[cfg(unix)]
fn claim(directory: &Path, port: u16) -> Result<Option<PortReservation>, String> {
    use rustix::fs::{FlockOperation, flock};
    use std::os::unix::fs::{MetadataExt, OpenOptionsExt};

    make_directory(directory).map_err(|error| format!("cannot keep the debug port: {error}"))?;
    let path = directory.join(port.to_string());
    let flags = rustix::fs::OFlags::NOFOLLOW;
    let file = fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .mode(0o600)
        .custom_flags(flags.bits().cast_signed())
        .open(&path)
        .map_err(|error| format!("cannot keep the debug port: {}: {error}", path.display()))?;
    match flock(&file, FlockOperation::NonBlockingLockExclusive) {
        Ok(()) => {}
        Err(error) if error == rustix::io::Errno::WOULDBLOCK => return Ok(None),
        Err(error) => return Err(format!("cannot lock the debug port: {error}")),
    }
    // The session that held the port may have removed its file between our open and our lock: the
    // lock is then on a file that no path names, and another session could claim the same path.
    let held = file.metadata().map_err(|error| error.to_string())?;
    match fs::symlink_metadata(&path) {
        Ok(named) if named.dev() == held.dev() && named.ino() == held.ino() => {}
        _ => return Ok(None),
    }
    Ok(Some(PortReservation { port, file, path }))
}

// The same claim on Windows: a lock on a file of a directory that only the user can use, which
// `File::try_lock` takes with `LockFileEx`. The file is deleted by name while it is open (the
// file system takes the name away at once), so the check that the path still names the locked file
// is the same as on Unix.
#[cfg(windows)]
fn claim(directory: &Path, port: u16) -> Result<Option<PortReservation>, String> {
    use std::fs::TryLockError;

    make_directory(directory).map_err(|error| format!("cannot keep the debug port: {error}"))?;
    let path = directory.join(port.to_string());
    let file = match fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(&path)
    {
        Ok(file) => file,
        // A session that ends has deleted the file, which another process cannot open until the
        // last handle of it is closed.
        Err(error) if error.kind() == io::ErrorKind::PermissionDenied => return Ok(None),
        Err(error) => {
            return Err(format!(
                "cannot keep the debug port: {}: {error}",
                path.display()
            ));
        }
    };
    match file.try_lock() {
        Ok(()) => {}
        Err(TryLockError::WouldBlock) => return Ok(None),
        Err(TryLockError::Error(error)) => {
            return Err(format!("cannot lock the debug port: {error}"));
        }
    }
    // The session that held the port may have removed its file between our open and our lock.
    let held = oxabl_sys::file_facts(&file).map_err(|error| error.to_string())?;
    match oxabl_sys::file_facts_at(&path) {
        Ok(named)
            if (named.volume, named.file_id_high, named.file_id_low)
                == (held.volume, held.file_id_high, held.file_id_low) => {}
        _ => return Ok(None),
    }
    Ok(Some(PortReservation { port, file, path }))
}

// A directory that only the user can use: the lock files in it say which ports are taken.
#[cfg(windows)]
fn make_directory(directory: &Path) -> io::Result<()> {
    match oxabl_sys::security::create_private_dir(directory) {
        Ok(()) => {}
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {}
        Err(error) => return Err(error),
    }
    if oxabl_sys::security::is_private_dir_owned_by_current_user(directory)? {
        Ok(())
    } else {
        Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            format!(
                "{} is not a directory that only you can use",
                directory.display()
            ),
        ))
    }
}

#[cfg(unix)]
fn make_directory(directory: &Path) -> io::Result<()> {
    use std::os::unix::fs::{DirBuilderExt, MetadataExt};
    match fs::DirBuilder::new().mode(0o700).create(directory) {
        Ok(()) => {}
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {}
        Err(error) => return Err(error),
    }
    let meta = fs::symlink_metadata(directory)?;
    let user = rustix::process::geteuid().as_raw();
    if !meta.is_dir() || meta.uid() != user || meta.mode() & 0o077 != 0 {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            format!(
                "{} is not a directory that only you can use",
                directory.display()
            ),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scratch(name: &str) -> PathBuf {
        let directory = std::env::temp_dir().join(format!(
            "oxabl-dap-ports-{name}-{}-{}",
            std::process::id(),
            crate::debuggee::directory_name()
        ));
        make_directory(&directory).unwrap();
        directory
    }

    #[test]
    fn a_port_is_given_to_one_reservation_at_a_time_whatever_the_system_offers() {
        let directory = scratch("one");
        // A system that offers the same port again, as a bind that is dropped at once can: 4001,
        // 4001, 4002.
        let mut offers = vec![4001_u16, 4001, 4002].into_iter();
        let mut next = || Ok(offers.next().unwrap());
        let first = reserve_from(&directory, &mut next).unwrap();
        let second = reserve_from(&directory, &mut next).unwrap();
        assert_eq!(first.port(), 4001);
        assert_eq!(second.port(), 4002);
        assert!(directory.join("4001").exists() && directory.join("4002").exists());
        drop(first);
        drop(second);
        assert!(!directory.join("4001").exists());
        assert!(!directory.join("4002").exists());
        fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn a_port_is_free_again_when_its_reservation_ends() {
        let directory = scratch("again");
        let held = claim(&directory, 4010).unwrap().unwrap();
        assert!(claim(&directory, 4010).unwrap().is_none());
        drop(held);
        let again = claim(&directory, 4010).unwrap();
        assert!(again.is_some());
        drop(again);
        fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn a_session_that_keeps_asking_for_ports_that_are_taken_ends_with_an_error() {
        let directory = scratch("taken");
        let held = claim(&directory, 4020).unwrap().unwrap();
        let error = reserve_from(&directory, || Ok(4020)).unwrap_err();
        assert!(error.contains("in a row"), "{error}");
        drop(held);
        fs::remove_dir(&directory).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_directory_that_others_can_use_or_that_is_a_link_is_refused() {
        use std::os::unix::fs::{PermissionsExt, symlink};
        let directory = scratch("open");
        let open = directory.join("ports");
        fs::create_dir(&open).unwrap();
        fs::set_permissions(&open, fs::Permissions::from_mode(0o755)).unwrap();
        let error = claim(&open, 4030).unwrap_err();
        assert!(error.contains("only you"), "{error}");
        let target = directory.join("target");
        fs::create_dir(&target).unwrap();
        let link = directory.join("link");
        symlink(&target, &link).unwrap();
        assert!(claim(&link, 4031).is_err());
        assert_eq!(fs::read_dir(&target).unwrap().count(), 0);
        fs::remove_file(&link).unwrap();
        fs::remove_dir(&target).unwrap();
        fs::remove_dir(&open).unwrap();
        fs::remove_dir(&directory).unwrap();
    }

    // The directory of a claim that other users can use is refused on Windows as on Unix, and its
    // files are never made there.
    #[cfg(windows)]
    #[test]
    fn a_directory_that_others_can_use_is_refused() {
        let directory = scratch("open");
        let open = directory.join("ports");
        fs::create_dir(&open).unwrap();
        let everyone = std::process::Command::new("icacls")
            .arg(&open)
            .args(["/grant", "*S-1-1-0:(OI)(CI)F"])
            .output()
            .unwrap();
        assert!(everyone.status.success(), "{everyone:?}");
        let error = claim(&open, 4030).unwrap_err();
        assert!(error.contains("only you"), "{error}");
        assert_eq!(fs::read_dir(&open).unwrap().count(), 0);
        fs::remove_dir(&open).unwrap();
        fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn the_system_offers_a_port_that_can_be_bound_and_one_that_is_taken_is_not_free() {
        // Another process can take an offered port before this test binds it, so one of a few is enough.
        let mut offered = (0..20).map(|_| probe_port().unwrap());
        assert!(offered.any(|port| is_free("127.0.0.1", port)));
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let taken = listener.local_addr().unwrap().port();
        assert!(!is_free("127.0.0.1", taken));
    }
}
