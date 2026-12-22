//! The marker that a newer build claims a root, so that a client of an older build does
//! not start a daemon between the stop of the older one and the start of the newer.
//! `docs/design/daemon-takeover.md` is the design of record.
//!
//! A marker that cannot be read, parsed or written counts as none: it must never be
//! able to lock a root.

use std::cmp::Ordering;
use std::fs::{self, OpenOptions};
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use serde::{Deserialize, Serialize};

use crate::registry;

/// How long a marker counts after it was written.
pub const BOUND: Duration = Duration::from_secs(60);
/// The most bytes a reader takes.
const SIZE_MAX: u64 = 4 * 1024;

/// The build that claims a root.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Marker {
    pub daemon_version: String,
    pub contract_version: u32,
    pub build: String,
    pub build_modified_ms: u64,
    /// The client that wrote the marker.
    pub pid: u32,
    pub written_ms: u64,
}

/// How the release of another build stands to this one: the version numbers, then the
/// contract. `Equal` for two builds of one release.
pub fn release_order(version: &str, contract_version: u32) -> Ordering {
    fn numbers(version: &str) -> Option<(u64, u64, u64)> {
        let core = version.split(['-', '+']).next()?;
        let mut parts = core.split('.').map(|part| part.parse::<u64>().ok());
        Some((parts.next()??, parts.next()??, parts.next()??))
    }
    match (numbers(version), numbers(crate::build_version())) {
        (Some(theirs), Some(ours)) if theirs != ours => theirs.cmp(&ours),
        _ => contract_version.cmp(&oxabl_daemon_protocol::CONTRACT_VERSION),
    }
}

/// How the build with these facts stands to this one: `Greater` is newer.
///
/// The release, then the time the executable was written. A time that does not order
/// (equal, or unknown on this side) gives `Equal`: it proves nothing.
pub fn order(version: &str, contract_version: u32, modified_ms: u64) -> Ordering {
    release_order(version, contract_version).then_with(|| {
        match crate::build_identity().modified_ms {
            0 => Ordering::Equal,
            ours => modified_ms.cmp(&ours),
        }
    })
}

impl Marker {
    fn of_this_build() -> Marker {
        let identity = crate::build_identity();
        Marker {
            daemon_version: crate::build_version().to_string(),
            contract_version: oxabl_daemon_protocol::CONTRACT_VERSION,
            build: identity.id.clone(),
            build_modified_ms: identity.modified_ms,
            pid: std::process::id(),
            written_ms: now_ms(),
        }
    }

    /// Whether another build that is strictly newer than this one wrote it.
    fn is_newer(&self) -> bool {
        self.build != crate::build_identity().id
            && order(
                &self.daemon_version,
                self.contract_version,
                self.build_modified_ms,
            ) == Ordering::Greater
    }

    /// Whether it still counts at `now`: it is inside [`BOUND`] and its writer lives.
    fn counts(&self, now: u64, writer_lives: impl FnOnce(u32) -> bool) -> bool {
        u128::from(now.abs_diff(self.written_ms)) <= BOUND.as_millis() && writer_lives(self.pid)
    }
}

fn now_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |since| u64::try_from(since.as_millis()).unwrap_or(0))
}

fn path_for(workspace_root: &Path) -> io::Result<PathBuf> {
    registry::marker_path_for(workspace_root)
}

fn read(path: &Path) -> Option<Marker> {
    registry::verify_registration_dir_of(path).ok()?;
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        let flags = rustix::fs::OFlags::NOFOLLOW | rustix::fs::OFlags::NONBLOCK;
        options.custom_flags(flags.bits().cast_signed());
    }
    let file = options.open(path).ok()?;
    if !file.metadata().ok()?.is_file() {
        return None;
    }
    let mut bytes = Vec::new();
    file.take(SIZE_MAX).read_to_end(&mut bytes).ok()?;
    serde_json::from_slice(&bytes).ok()
}

/// The marker of a build newer than this one that claims `workspace_root` now.
pub fn newer_claim(workspace_root: &Path) -> Option<Marker> {
    let marker = read(&path_for(workspace_root).ok()?)?;
    (marker.is_newer() && marker.counts(now_ms(), oxabl_sys::process::process_alive))
        .then_some(marker)
}

/// Claim `workspace_root` for this build.
pub fn claim(workspace_root: &Path) -> io::Result<()> {
    registry::ensure_registration_dir()?;
    write(&path_for(workspace_root)?, &Marker::of_this_build())
}

/// Write `marker` whole: to a file of this process that is then renamed over `path`.
fn write(path: &Path, marker: &Marker) -> io::Result<()> {
    let mut temporary = path.as_os_str().to_owned();
    temporary.push(format!(".{}", std::process::id()));
    let temporary = PathBuf::from(temporary);
    // Left by a process of the same id that died between the two steps.
    remove_leftover(&temporary);
    let mut options = OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    let written = options
        .open(&temporary)
        .and_then(|mut file| file.write_all(&serde_json::to_vec(marker)?))
        .and_then(|()| fs::rename(&temporary, path));
    if written.is_err() {
        remove_leftover(&temporary);
    }
    written
}

/// Remove a file that may not be there. One that stays holds nobody back, so it is logged.
fn remove_leftover(path: &Path) {
    if let Err(error) = fs::remove_file(path)
        && error.kind() != io::ErrorKind::NotFound
    {
        crate::stderr::log(&format!("cannot remove {}: {error}", path.display()));
    }
}

/// Remove the marker of `workspace_root`, unless it claims the root for a build newer
/// than this one. A daemon calls it once it is registered.
pub(crate) fn release(workspace_root: &Path) {
    let Ok(path) = path_for(workspace_root) else {
        return;
    };
    if read(&path).is_some_and(|marker| !marker.is_newer()) {
        remove_leftover(&path);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn newer() -> Marker {
        Marker {
            daemon_version: "999.0.0".to_string(),
            build: "another".to_string(),
            ..Marker::of_this_build()
        }
    }

    #[test]
    fn a_marker_counts_within_its_bound_and_while_its_writer_lives() {
        let marker = newer();
        let bound = u64::try_from(BOUND.as_millis()).unwrap();
        let written = marker.written_ms;
        assert!(marker.counts(written + bound, |_| true));
        assert!(!marker.counts(written + bound + 1, |_| true));
        assert!(!marker.counts(written - bound - 1, |_| true));
        assert!(!marker.counts(written, |_| false));
    }

    /// A downgrade on purpose: the older build's marker holds nothing back.
    #[test]
    fn only_a_newer_build_claims() {
        crate::set_build_version(env!("CARGO_PKG_VERSION"));
        assert!(newer().is_newer());
        assert!(!Marker::of_this_build().is_newer());
        let older = Marker {
            daemon_version: "0.0.1".to_string(),
            ..newer()
        };
        assert!(!older.is_newer());
    }

    #[test]
    fn a_marker_is_written_whole_and_a_broken_one_counts_as_none() {
        let temporary = tempfile::tempdir().unwrap();
        // The two levels that the registration check looks at.
        let directory = temporary.path().join("oxabl/daemon");
        fs::create_dir_all(&directory).unwrap();
        #[cfg(unix)]
        for level in [directory.parent().unwrap(), &directory] {
            use std::os::unix::fs::PermissionsExt;
            fs::set_permissions(level, fs::Permissions::from_mode(0o700)).unwrap();
        }
        let path = directory.join("root.marker");
        write(&path, &newer()).unwrap();
        assert_eq!(read(&path).unwrap().daemon_version, "999.0.0");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = fs::metadata(&path).unwrap().permissions().mode();
            assert_eq!(mode & 0o777, 0o600);
        }
        fs::write(&path, b"{\"daemon_version\": \"999").unwrap();
        assert!(read(&path).is_none());
    }
}
