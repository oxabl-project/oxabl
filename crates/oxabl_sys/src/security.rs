//! Who owns a file or a directory, and whether anybody else can use it.
//!
//! The daemon keeps its registration and its endpoint where only the current user
//! can reach them. These functions create such a directory, check one that already
//! exists, and refuse links where a link would send the daemon somewhere else.
//!
//! A check here is a snapshot. The path can change between the check and the next
//! use, so a caller that needs more opens the object first and checks the open
//! handle ([`owner_is_current_user`]).

use std::fs::File;
use std::io;
use std::path::Path;

/// The identity of the current user as text: the numeric user id on Unix, the SID
/// (`S-1-5-21-…`) on Windows. Two users never share it, and it does not change while
/// the process runs.
///
/// # Errors
///
/// The operating system's error when the identity cannot be read.
pub fn current_user_sid() -> io::Result<String> {
    imp::current_user_sid()
}

/// Creates one directory that only the current user may use. The parent must exist,
/// and a directory that already exists is `AlreadyExists`.
///
/// Unix mode `0o700`. On Windows a protected DACL with one entry that gives the current
/// user all access, so nothing is inherited from the parent.
///
/// # Errors
///
/// The operating system's error, or `AlreadyExists`.
pub fn create_private_dir(path: &Path) -> io::Result<()> {
    imp::create_private_dir(path)
}

/// Whether the directory is a real directory (no link), owned by the current user,
/// and closed to everybody else.
///
/// On Unix the mode has no group or other bits. On Windows the owner is the current
/// user (or the Administrators group, which owns what an elevated process creates),
/// and every allow entry of the DACL names the current user, `SYSTEM` or the
/// Administrators group. An entry of a kind this crate cannot read, or a missing DACL
/// (which allows everybody), is `false`. An answer of `false` is never an error.
///
/// # Errors
///
/// The operating system's error when the directory cannot be opened or read, such as
/// `NotFound`.
pub fn is_private_dir_owned_by_current_user(path: &Path) -> io::Result<bool> {
    imp::is_private_dir_owned_by_current_user(path)
}

/// Whether the open file belongs to the current user.
///
/// # Errors
///
/// The operating system's error when the owner cannot be read.
pub fn owner_is_current_user(file: &File) -> io::Result<bool> {
    imp::owner_is_current_user(file)
}

/// Whether the object behind a raw handle, such as a named pipe, belongs to the
/// current user. A client uses it after it connects to refuse an endpoint that another
/// user created first.
///
/// # Errors
///
/// The operating system's error when the owner cannot be read.
#[cfg(windows)]
pub fn handle_owner_is_current_user(raw_handle: isize) -> io::Result<bool> {
    imp::handle_owner_is_current_user(raw_handle)
}

/// Whether the path names a symbolic link or, on Windows, any reparse point (a
/// symbolic link, a junction, a mount point). The path itself is not followed.
///
/// # Errors
///
/// The operating system's error, such as `NotFound`.
pub fn is_reparse_point(path: &Path) -> io::Result<bool> {
    imp::is_reparse_point(path)
}

/// Opens a file for reading, and refuses a link instead of following it.
///
/// # Errors
///
/// `InvalidInput` when the path is a symbolic link or a reparse point. Otherwise the
/// operating system's error.
pub fn open_no_reparse(path: &Path) -> io::Result<File> {
    imp::open_no_reparse(path)
}

fn reparse_refused() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidInput,
        "the path is a symbolic link or a reparse point",
    )
}

/// What a DACL says, as far as this crate reads it.
#[cfg(any(windows, test))]
#[derive(Debug, PartialEq, Eq)]
enum Dacl {
    /// No DACL: the object allows everybody.
    Missing,
    /// An entry of a kind that grants access in a way this crate does not read.
    Unreadable,
    /// The SID (as text) of each plain allow entry.
    Grants(Vec<String>),
}

#[cfg(any(windows, test))]
const SYSTEM_SID: &str = "S-1-5-18";
#[cfg(any(windows, test))]
const ADMINISTRATORS_SID: &str = "S-1-5-32-544";

/// Whether nobody but the current user, `SYSTEM` and the Administrators can use the
/// object. Fails closed on everything it cannot read.
#[cfg(any(windows, test))]
fn dacl_is_private(dacl: &Dacl, current_user: &str) -> bool {
    assert!(!current_user.is_empty());
    match dacl {
        Dacl::Missing | Dacl::Unreadable => false,
        Dacl::Grants(sids) => sids
            .iter()
            .all(|sid| sid == current_user || sid == SYSTEM_SID || sid == ADMINISTRATORS_SID),
    }
}

/// An elevated process owns what it creates as the Administrators group, so that
/// owner counts too: nobody who is not an administrator can make an object with it.
#[cfg(any(windows, test))]
fn owner_is_trusted(owner: &str, current_user: &str) -> bool {
    assert!(!current_user.is_empty());
    owner == current_user || owner == ADMINISTRATORS_SID
}

/// How a DACL entry of this type (`ACE_HEADER::AceType`) counts.
#[cfg(any(windows, test))]
#[derive(Debug, PartialEq, Eq)]
enum AceKind {
    /// `ACCESS_ALLOWED_ACE_TYPE`: a SID follows the mask.
    Allow,
    /// An allow entry of another layout (compound, object, callback), or a type this
    /// crate does not know.
    Unreadable,
    /// Deny, audit, alarm, label and policy entries grant nothing.
    Ignore,
}

#[cfg(any(windows, test))]
fn classify_ace(ace_type: u8) -> AceKind {
    match ace_type {
        0 => AceKind::Allow,
        // 4 compound, 5 object, 9 callback, 11 callback object.
        4 | 5 | 9 | 11 => AceKind::Unreadable,
        // Deny (1, 6, 10, 12), audit (2, 7, 13, 15), alarm (3, 8, 14, 16), mandatory
        // label (17), resource attribute (18), scoped policy (19), process trust label
        // (20), access filter (21).
        1 | 2 | 3 | 6 | 7 | 8 | 10 | 12..=21 => AceKind::Ignore,
        _ => AceKind::Unreadable,
    }
}

#[cfg(unix)]
mod imp {
    use super::reparse_refused;
    use rustix::fs::{Mode, OFlags, fstat, open};
    use rustix::io::Errno;
    use rustix::process::getuid;
    use std::fs::File;
    use std::io;
    use std::os::unix::fs::DirBuilderExt;
    use std::path::Path;

    pub(super) fn current_user_sid() -> io::Result<String> {
        Ok(getuid().as_raw().to_string())
    }

    pub(super) fn create_private_dir(path: &Path) -> io::Result<()> {
        std::fs::DirBuilder::new().mode(0o700).create(path)
    }

    pub(super) fn is_private_dir_owned_by_current_user(path: &Path) -> io::Result<bool> {
        let flags = OFlags::RDONLY | OFlags::DIRECTORY | OFlags::NOFOLLOW | OFlags::CLOEXEC;
        let descriptor = match open(path, flags, Mode::empty()) {
            Ok(descriptor) => descriptor,
            // A link, or not a directory: it is not a private directory.
            Err(Errno::LOOP | Errno::NOTDIR) => return Ok(false),
            Err(error) => return Err(error.into()),
        };
        let facts = fstat(&descriptor)?;
        let owned = facts.st_uid == getuid().as_raw();
        let closed = facts.st_mode & 0o077 == 0;
        Ok(owned && closed)
    }

    pub(super) fn owner_is_current_user(file: &File) -> io::Result<bool> {
        Ok(fstat(file)?.st_uid == getuid().as_raw())
    }

    pub(super) fn is_reparse_point(path: &Path) -> io::Result<bool> {
        Ok(std::fs::symlink_metadata(path)?.file_type().is_symlink())
    }

    pub(super) fn open_no_reparse(path: &Path) -> io::Result<File> {
        let flags = OFlags::RDONLY | OFlags::NOFOLLOW | OFlags::CLOEXEC;
        match open(path, flags, Mode::empty()) {
            Ok(descriptor) => Ok(File::from(descriptor)),
            Err(Errno::LOOP) => Err(reparse_refused()),
            Err(error) => Err(error.into()),
        }
    }
}

#[cfg(windows)]
mod imp {
    use super::{AceKind, Dacl, classify_ace, dacl_is_private, owner_is_trusted, reparse_refused};
    use crate::win::{LocalMemory, PrivateAttributes, sid_to_string, wide_path};
    use std::ffi::c_void;
    use std::fs::{File, OpenOptions};
    use std::io;
    use std::mem::size_of;
    use std::os::windows::fs::{MetadataExt, OpenOptionsExt};
    use std::os::windows::io::AsRawHandle;
    use std::path::Path;
    use std::ptr::null_mut;
    use windows_sys::Win32::Foundation::{ERROR_SUCCESS, HANDLE};
    use windows_sys::Win32::Security::Authorization::{
        GetSecurityInfo, SE_FILE_OBJECT, SE_KERNEL_OBJECT, SE_OBJECT_TYPE,
    };
    use windows_sys::Win32::Security::{
        ACCESS_ALLOWED_ACE, ACE_HEADER, ACL, DACL_SECURITY_INFORMATION, GetAce,
        OWNER_SECURITY_INFORMATION, PSID,
    };
    use windows_sys::Win32::Storage::FileSystem::{
        CreateDirectoryW, FILE_ATTRIBUTE_DIRECTORY, FILE_ATTRIBUTE_REPARSE_POINT,
        FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT, FILE_READ_ATTRIBUTES,
        FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE, READ_CONTROL,
    };

    pub(super) fn current_user_sid() -> io::Result<String> {
        crate::win::current_user_sid()
    }

    pub(super) fn create_private_dir(path: &Path) -> io::Result<()> {
        let wide = wide_path(path)?;
        let attributes = PrivateAttributes::new()?;
        // SAFETY: `wide` is a NUL-terminated wide string and `attributes` holds a valid
        // security descriptor; both outlive the call.
        let ok = unsafe { CreateDirectoryW(wide.as_ptr(), attributes.as_ptr()) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    pub(super) fn is_private_dir_owned_by_current_user(path: &Path) -> io::Result<bool> {
        // Read-only access to the descriptor and the attributes, every share mode, and
        // the link itself instead of its target.
        let directory = OpenOptions::new()
            .access_mode(READ_CONTROL | FILE_READ_ATTRIBUTES)
            .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE)
            .custom_flags(FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT)
            .open(path)?;
        let attributes = directory.metadata()?.file_attributes();
        if attributes & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
            return Ok(false);
        }
        if attributes & FILE_ATTRIBUTE_DIRECTORY == 0 {
            return Ok(false);
        }
        let current = crate::win::current_user_sid()?;
        let security = read_security(directory.as_raw_handle(), SE_FILE_OBJECT)?;
        Ok(
            owner_is_trusted(&security.owner, &current)
                && dacl_is_private(&security.dacl, &current),
        )
    }

    pub(super) fn owner_is_current_user(file: &File) -> io::Result<bool> {
        owner_of(file.as_raw_handle(), SE_FILE_OBJECT)
    }

    pub(super) fn handle_owner_is_current_user(raw_handle: isize) -> io::Result<bool> {
        assert!(raw_handle != 0);
        // A raw handle is a pointer-sized integer in the caller's code and a pointer here.
        owner_of(raw_handle as HANDLE, SE_KERNEL_OBJECT)
    }

    pub(super) fn is_reparse_point(path: &Path) -> io::Result<bool> {
        let attributes = std::fs::symlink_metadata(path)?.file_attributes();
        Ok(attributes & FILE_ATTRIBUTE_REPARSE_POINT != 0)
    }

    pub(super) fn open_no_reparse(path: &Path) -> io::Result<File> {
        let file = OpenOptions::new()
            .read(true)
            .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE)
            .custom_flags(FILE_FLAG_OPEN_REPARSE_POINT)
            .open(path)?;
        // The open took the link itself when there was one; the attributes tell.
        if file.metadata()?.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
            return Err(reparse_refused());
        }
        Ok(file)
    }

    fn owner_of(handle: HANDLE, kind: SE_OBJECT_TYPE) -> io::Result<bool> {
        let current = crate::win::current_user_sid()?;
        let security = read_security(handle, kind)?;
        Ok(owner_is_trusted(&security.owner, &current))
    }

    struct Security {
        owner: String,
        dacl: Dacl,
    }

    /// The owner and the DACL of the object behind `handle`.
    fn read_security(handle: HANDLE, kind: SE_OBJECT_TYPE) -> io::Result<Security> {
        assert!(!handle.is_null());
        let mut owner: PSID = null_mut();
        let mut dacl: *mut ACL = null_mut();
        let mut descriptor: *mut c_void = null_mut();
        // SAFETY: `handle` is a live handle with `READ_CONTROL` access for the call.
        // Each out pointer is a writable pointer slot, and the two that this call does
        // not want (group, SACL) are null. On success `owner` and `dacl` point inside
        // `descriptor`, which the system allocated.
        let status = unsafe {
            GetSecurityInfo(
                handle,
                kind,
                OWNER_SECURITY_INFORMATION | DACL_SECURITY_INFORMATION,
                &raw mut owner,
                null_mut(),
                &raw mut dacl,
                null_mut(),
                &raw mut descriptor,
            )
        };
        if status != ERROR_SUCCESS {
            let code = i32::try_from(status).unwrap_or(i32::MAX);
            return Err(io::Error::from_raw_os_error(code));
        }
        // SAFETY: on success `descriptor` is `LocalAlloc` memory that only this value frees.
        let memory = unsafe { LocalMemory::new(descriptor) };
        if owner.is_null() {
            return Err(io::Error::other("an object with no owner"));
        }
        let owner = sid_to_string(owner)?;
        let dacl = read_dacl(dacl)?;
        drop(memory);
        Ok(Security { owner, dacl })
    }

    /// The smallest ACE that can hold a SID: the header, the mask and an 8-byte SID.
    const ACE_SIZE_MIN: usize = size_of::<ACE_HEADER>() + size_of::<u32>() + 8;

    /// `dacl` is null or points into a descriptor that is alive for this call.
    fn read_dacl(dacl: *const ACL) -> io::Result<Dacl> {
        if dacl.is_null() {
            return Ok(Dacl::Missing);
        }
        // SAFETY: a non-null `dacl` from `GetSecurityInfo` points to an `ACL` header.
        let count = unsafe { (*dacl).AceCount };
        let mut grants = Vec::with_capacity(usize::from(count));
        for index in 0..u32::from(count) {
            let mut entry: *mut c_void = null_mut();
            // SAFETY: `dacl` is a valid ACL, `index` is below its entry count, and
            // `entry` is a writable pointer slot.
            if unsafe { GetAce(dacl, index, &raw mut entry) } == 0 {
                return Err(io::Error::last_os_error());
            }
            // SAFETY: `GetAce` points at an entry inside the ACL, which starts with a
            // header.
            let header = unsafe { *entry.cast::<ACE_HEADER>() };
            if usize::from(header.AceSize) < ACE_SIZE_MIN {
                return Ok(Dacl::Unreadable);
            }
            match classify_ace(header.AceType) {
                AceKind::Ignore => {}
                AceKind::Unreadable => return Ok(Dacl::Unreadable),
                AceKind::Allow => {
                    // SAFETY: an allow entry is an `ACCESS_ALLOWED_ACE`, and `AceSize`
                    // says it holds a SID from `SidStart` on. The SID is read only.
                    let sid: PSID = unsafe {
                        (&raw const (*entry.cast::<ACCESS_ALLOWED_ACE>()).SidStart)
                            .cast_mut()
                            .cast()
                    };
                    grants.push(sid_to_string(sid)?);
                }
            }
        }
        Ok(Dacl::Grants(grants))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn grants(sids: &[&str]) -> Dacl {
        Dacl::Grants(sids.iter().map(|sid| (*sid).to_owned()).collect())
    }

    #[test]
    fn a_dacl_for_the_user_and_the_system_accounts_is_private() {
        assert!(dacl_is_private(&grants(&["S-1-5-21-1"]), "S-1-5-21-1"));
        assert!(dacl_is_private(
            &grants(&["S-1-5-21-1", "S-1-5-18", "S-1-5-32-544"]),
            "S-1-5-21-1"
        ));
        assert!(dacl_is_private(&grants(&[]), "S-1-5-21-1"));
    }

    #[test]
    fn a_dacl_that_names_anybody_else_is_not_private() {
        assert!(!dacl_is_private(&grants(&["S-1-5-21-2"]), "S-1-5-21-1"));
        assert!(!dacl_is_private(
            &grants(&["S-1-5-21-1", "S-1-1-0"]),
            "S-1-5-21-1"
        ));
        assert!(!dacl_is_private(&grants(&["S-1-5-32-545"]), "S-1-5-21-1"));
    }

    #[test]
    fn a_missing_or_unreadable_dacl_is_not_private() {
        assert!(!dacl_is_private(&Dacl::Missing, "S-1-5-21-1"));
        assert!(!dacl_is_private(&Dacl::Unreadable, "S-1-5-21-1"));
    }

    #[test]
    fn the_owner_is_the_user_or_the_administrators() {
        assert!(owner_is_trusted("S-1-5-21-1", "S-1-5-21-1"));
        assert!(owner_is_trusted("S-1-5-32-544", "S-1-5-21-1"));
        assert!(!owner_is_trusted("S-1-5-21-2", "S-1-5-21-1"));
        assert!(!owner_is_trusted("S-1-5-18", "S-1-5-21-1"));
    }

    #[test]
    fn only_the_plain_allow_entry_is_read_and_unknown_types_fail_closed() {
        assert_eq!(classify_ace(0), AceKind::Allow);
        for allow_layout in [4, 5, 9, 11] {
            assert_eq!(classify_ace(allow_layout), AceKind::Unreadable);
        }
        for grants_nothing in [1, 2, 3, 6, 7, 8, 10, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21] {
            assert_eq!(classify_ace(grants_nothing), AceKind::Ignore);
        }
        assert_eq!(classify_ace(22), AceKind::Unreadable);
        assert_eq!(classify_ace(255), AceKind::Unreadable);
    }

    #[test]
    fn the_user_identity_is_stable_and_not_empty() {
        let first = current_user_sid().unwrap();
        assert!(!first.is_empty());
        assert_eq!(first, current_user_sid().unwrap());
    }

    #[test]
    fn a_private_directory_is_private_and_a_second_create_fails() {
        let parent = tempfile::tempdir().unwrap();
        let path = parent.path().join("private");
        create_private_dir(&path).unwrap();
        assert!(is_private_dir_owned_by_current_user(&path).unwrap());
        let error = create_private_dir(&path).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
    }

    #[test]
    fn a_missing_parent_is_an_error_and_not_a_creation() {
        let parent = tempfile::tempdir().unwrap();
        let path = parent.path().join("missing").join("private");
        assert!(create_private_dir(&path).is_err());
        assert!(!path.exists());
    }

    #[test]
    fn a_missing_directory_is_an_error_and_not_false() {
        let parent = tempfile::tempdir().unwrap();
        let error = is_private_dir_owned_by_current_user(&parent.path().join("none")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }

    #[test]
    fn a_file_is_not_a_private_directory() {
        let parent = tempfile::tempdir().unwrap();
        let path = parent.path().join("file");
        std::fs::write(&path, b"x").unwrap();
        assert!(!is_private_dir_owned_by_current_user(&path).unwrap());
    }

    #[test]
    fn a_file_of_this_user_is_owned_by_this_user() {
        let parent = tempfile::tempdir().unwrap();
        let path = parent.path().join("file");
        std::fs::write(&path, b"x").unwrap();
        let file = File::open(&path).unwrap();
        assert!(owner_is_current_user(&file).unwrap());
    }

    #[test]
    fn a_plain_file_is_not_a_reparse_point_and_opens() {
        let parent = tempfile::tempdir().unwrap();
        let path = parent.path().join("file");
        std::fs::write(&path, b"x").unwrap();
        assert!(!is_reparse_point(&path).unwrap());
        open_no_reparse(&path).unwrap();
        let error = is_reparse_point(&parent.path().join("none")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }

    #[cfg(unix)]
    mod unix_only {
        use super::*;
        use std::os::unix::fs::{PermissionsExt, symlink};

        #[test]
        fn the_directory_has_mode_0700() {
            let parent = tempfile::tempdir().unwrap();
            let path = parent.path().join("private");
            create_private_dir(&path).unwrap();
            let mode = std::fs::metadata(&path).unwrap().permissions().mode();
            assert_eq!(mode & 0o777, 0o700);
        }

        #[test]
        fn a_directory_open_to_the_group_or_others_is_not_private() {
            for mode in [0o750, 0o705, 0o770, 0o777] {
                let parent = tempfile::tempdir().unwrap();
                let path = parent.path().join("open");
                create_private_dir(&path).unwrap();
                std::fs::set_permissions(&path, std::fs::Permissions::from_mode(mode)).unwrap();
                assert!(
                    !is_private_dir_owned_by_current_user(&path).unwrap(),
                    "mode {mode:o}"
                );
            }
        }

        #[test]
        fn a_link_to_a_private_directory_is_not_a_private_directory() {
            let parent = tempfile::tempdir().unwrap();
            let target = parent.path().join("target");
            let link = parent.path().join("link");
            create_private_dir(&target).unwrap();
            symlink(&target, &link).unwrap();
            assert!(is_private_dir_owned_by_current_user(&target).unwrap());
            assert!(!is_private_dir_owned_by_current_user(&link).unwrap());
        }

        #[test]
        fn a_symbolic_link_is_a_reparse_point_and_is_not_opened() {
            let parent = tempfile::tempdir().unwrap();
            let target = parent.path().join("target");
            let link = parent.path().join("link");
            std::fs::write(&target, b"x").unwrap();
            symlink(&target, &link).unwrap();
            assert!(is_reparse_point(&link).unwrap());
            assert!(!is_reparse_point(&target).unwrap());
            let error = open_no_reparse(&link).unwrap_err();
            assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
            // A link that points nowhere is a link too.
            let dangling = parent.path().join("dangling");
            symlink(parent.path().join("gone"), &dangling).unwrap();
            assert!(is_reparse_point(&dangling).unwrap());
            assert_eq!(
                open_no_reparse(&dangling).unwrap_err().kind(),
                io::ErrorKind::InvalidInput
            );
        }

        #[test]
        fn the_user_identity_is_the_numeric_user_id() {
            let text = current_user_sid().unwrap();
            assert!(text.parse::<u32>().is_ok());
        }
    }
}
