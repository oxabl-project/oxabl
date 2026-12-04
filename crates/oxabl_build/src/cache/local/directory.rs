//! Creating the cache directory and checking that only this user can write it.

use std::fs;
use std::path::Path;

use super::layout::Layout;

/// Creates the directories of the cache, closed to other users, and checks the cache
/// directory: another user's directory, or one that others can write, is unusable.
///
/// On Unix the directories get mode `0700`, and the check is the owner and that the group
/// and others cannot write. On Windows each directory made here has a protected DACL for
/// the current user alone, and the check is that no link, owner or ACL entry of another
/// user is in it.
pub fn prepare(directory: &Path, layout: &Layout) -> Result<(), String> {
    make_private(directory)?;
    check_private(directory)?;
    for sub in [
        layout.base().to_path_buf(),
        layout.tmp(),
        layout.quarantine(),
        layout.entries(),
    ] {
        make_private_one(&sub)?;
        if !is_private(&sub)? {
            return Err(format!("{} is not private to this user", sub.display()));
        }
    }
    Ok(())
}

#[cfg(unix)]
fn make_private(directory: &Path) -> Result<(), String> {
    use std::os::unix::fs::DirBuilderExt;
    fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(directory)
        .map_err(|e| format!("cannot create {}: {e}", directory.display()))
}

#[cfg(unix)]
fn make_private_one(directory: &Path) -> Result<(), String> {
    make_private(directory)
}

#[cfg(unix)]
fn check_private(directory: &Path) -> Result<(), String> {
    use std::os::unix::fs::MetadataExt;
    let meta =
        fs::metadata(directory).map_err(|e| format!("cannot read {}: {e}", directory.display()))?;
    if !meta.is_dir() {
        return Err(format!("{} is not a directory", directory.display()));
    }
    if meta.uid() != rustix::process::getuid().as_raw() {
        return Err(format!("{} belongs to another user", directory.display()));
    }
    if meta.mode() & 0o022 != 0 {
        return Err(format!(
            "{} can be written by its group or by others",
            directory.display()
        ));
    }
    Ok(())
}

#[cfg(unix)]
fn is_private(directory: &Path) -> Result<bool, String> {
    use std::os::unix::fs::MetadataExt;
    let meta =
        fs::metadata(directory).map_err(|e| format!("cannot read {}: {e}", directory.display()))?;
    Ok(meta.uid() == rustix::process::getuid().as_raw() && meta.mode() & 0o022 == 0)
}

/// The parents come from `create_dir_all`, with the ACL they inherit. Only the cache
/// directory itself is made private.
#[cfg(not(unix))]
fn make_private(directory: &Path) -> Result<(), String> {
    if let Some(parent) = directory.parent() {
        fs::create_dir_all(parent)
            .map_err(|e| format!("cannot create {}: {e}", parent.display()))?;
    }
    make_private_one(directory)
}

/// An existing directory is not made private: it is checked afterwards, and used or
/// refused, never repaired.
#[cfg(not(unix))]
fn make_private_one(directory: &Path) -> Result<(), String> {
    match oxabl_sys::security::create_private_dir(directory) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => Ok(()),
        Err(error) => Err(format!("cannot create {}: {error}", directory.display())),
    }
}

#[cfg(not(unix))]
fn check_private(directory: &Path) -> Result<(), String> {
    match is_private(directory) {
        Ok(true) => Ok(()),
        Ok(false) => Err(format!(
            "{} can be used by another user",
            directory.display()
        )),
        Err(error) => Err(error),
    }
}

#[cfg(not(unix))]
fn is_private(directory: &Path) -> Result<bool, String> {
    oxabl_sys::security::is_private_dir_owned_by_current_user(directory)
        .map_err(|e| format!("cannot read {}: {e}", directory.display()))
}
