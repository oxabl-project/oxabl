//! Helpers that the Windows halves of the modules share: wide strings, owned handles,
//! memory that the system allocates, the SID of this user, and a private security
//! descriptor.

use std::ffi::c_void;
use std::io;
use std::mem::size_of;
use std::os::windows::ffi::OsStrExt;
use std::os::windows::io::{HandleOrNull, OwnedHandle};
use std::path::Path;
use std::ptr::null_mut;
use windows_sys::Win32::Foundation::{ERROR_INSUFFICIENT_BUFFER, HANDLE, LocalFree};
use windows_sys::Win32::Security::Authorization::{
    ConvertSidToStringSidW, ConvertStringSecurityDescriptorToSecurityDescriptorW, SDDL_REVISION_1,
};
use windows_sys::Win32::Security::{
    GetTokenInformation, PSID, SECURITY_ATTRIBUTES, TOKEN_QUERY, TOKEN_USER, TokenUser,
};
use windows_sys::Win32::System::Threading::{GetCurrentProcess, OpenProcess, OpenProcessToken};

/// A SID in text form is at most 184 characters (`S-1-` and 15 sub-authorities).
const SID_TEXT_LENGTH_MAX: usize = 256;

/// A NUL-terminated wide string for a path. A NUL inside the path is `InvalidInput`.
pub(crate) fn wide_path(path: &Path) -> io::Result<Vec<u16>> {
    let mut wide: Vec<u16> = path.as_os_str().encode_wide().collect();
    terminate(&mut wide)?;
    Ok(wide)
}

/// A NUL-terminated wide string for a name. A NUL inside the name is `InvalidInput`.
pub(crate) fn wide_text(text: &str) -> io::Result<Vec<u16>> {
    let mut wide: Vec<u16> = text.encode_utf16().collect();
    terminate(&mut wide)?;
    Ok(wide)
}

fn terminate(wide: &mut Vec<u16>) -> io::Result<()> {
    if wide.contains(&0) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "a NUL inside a string for the operating system",
        ));
    }
    wide.push(0);
    assert!(wide.last() == Some(&0));
    Ok(())
}

/// Takes ownership of a handle that a creating call returned, where null is failure.
///
/// # Safety
///
/// `handle` is null, or a handle that nothing else owns or closes.
pub(crate) unsafe fn owned_or_last_error(handle: HANDLE) -> io::Result<OwnedHandle> {
    // SAFETY: the caller states that a non-null `handle` is ours alone.
    let candidate = unsafe { HandleOrNull::from_raw_handle(handle) };
    OwnedHandle::try_from(candidate).map_err(|_| io::Error::last_os_error())
}

/// A handle to the process, with the access the caller names.
pub(crate) fn open_process(pid: u32, access: u32) -> io::Result<OwnedHandle> {
    assert!(pid != 0);
    assert!(access != 0);
    // SAFETY: `OpenProcess` has no pointer arguments. A non-null result is a new
    // handle that only this function holds until `owned_or_last_error` takes it.
    unsafe { owned_or_last_error(OpenProcess(access, 0, pid)) }
}

/// Memory that the system allocated with `LocalAlloc`, freed on drop.
pub(crate) struct LocalMemory(*mut c_void);

impl LocalMemory {
    /// # Safety
    ///
    /// `pointer` is null, or memory from `LocalAlloc` that nothing else frees.
    pub(crate) unsafe fn new(pointer: *mut c_void) -> Self {
        Self(pointer)
    }

    pub(crate) fn as_ptr(&self) -> *mut c_void {
        self.0
    }
}

impl Drop for LocalMemory {
    fn drop(&mut self) {
        if !self.0.is_null() {
            // SAFETY: `new` states that the pointer is `LocalAlloc` memory that only
            // this value frees, and drop runs once.
            unsafe { LocalFree(self.0) };
        }
    }
}

/// The text form of a SID, such as `S-1-5-21-…`.
pub(crate) fn sid_to_string(sid: PSID) -> io::Result<String> {
    assert!(!sid.is_null());
    let mut text: *mut u16 = null_mut();
    // SAFETY: the caller's `sid` is a valid SID, and `text` is a writable pointer.
    let ok = unsafe { ConvertSidToStringSidW(sid, &raw mut text) };
    if ok == 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: on success `text` is `LocalAlloc` memory that only this value frees.
    let memory = unsafe { LocalMemory::new(text.cast()) };
    let mut length = 0;
    // SAFETY: the system wrote a NUL-terminated string at `text`. The loop stops at
    // that NUL, or at a length that no SID text has.
    while length < SID_TEXT_LENGTH_MAX && unsafe { *text.add(length) } != 0 {
        length += 1;
    }
    if length == SID_TEXT_LENGTH_MAX {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "a SID text too long",
        ));
    }
    // SAFETY: the `length` wide characters before the NUL are initialised, and
    // `memory` keeps them alive until this function ends.
    let units = unsafe { std::slice::from_raw_parts(text, length) };
    let sid_text = String::from_utf16(units)
        .map_err(|_| io::Error::new(io::ErrorKind::InvalidData, "a SID text that is not UTF-16"))?;
    drop(memory);
    Ok(sid_text)
}

/// The SID of the user of this process, in text form.
pub(crate) fn current_user_sid() -> io::Result<String> {
    let mut token: HANDLE = null_mut();
    // SAFETY: the pseudo handle of the current process needs no close, and `token` is
    // a writable handle slot.
    let ok = unsafe { OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &raw mut token) };
    if ok == 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: on success `token` is a new handle that only this value closes.
    let token = unsafe { owned_or_last_error(token)? };
    let mut needed: u32 = 0;
    let handle = std::os::windows::io::AsRawHandle::as_raw_handle(&token);
    // SAFETY: a null buffer of length 0 asks only for the size, which goes to `needed`.
    let probe = unsafe { GetTokenInformation(handle, TokenUser, null_mut(), 0, &raw mut needed) };
    let code = io::Error::last_os_error().raw_os_error();
    let wanted = u32::try_from(code.unwrap_or(0)).ok() == Some(ERROR_INSUFFICIENT_BUFFER);
    if probe != 0 || !wanted || needed == 0 {
        return Err(io::Error::other("no size for the token user"));
    }
    // A `Vec<u64>` has the alignment that `TOKEN_USER` needs, a `Vec<u8>` has not.
    let words = usize::try_from(needed)
        .map_err(|_| io::ErrorKind::InvalidInput)?
        .div_ceil(8);
    let mut buffer = vec![0_u64; words];
    assert!(buffer.len() * 8 >= size_of::<TOKEN_USER>());
    // SAFETY: `buffer` has at least `needed` writable bytes and the alignment of
    // `TOKEN_USER`, and `token` is open with query access.
    let ok = unsafe {
        GetTokenInformation(
            handle,
            TokenUser,
            buffer.as_mut_ptr().cast(),
            needed,
            &raw mut needed,
        )
    };
    if ok == 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: the call filled `buffer` with a `TOKEN_USER`, so the read is initialised.
    let sid = unsafe { (*buffer.as_ptr().cast::<TOKEN_USER>()).User.Sid };
    if sid.is_null() {
        return Err(io::Error::other("a token user with no SID"));
    }
    sid_to_string(sid)
}

/// A security descriptor that gives the current user all access and nobody else any:
/// a protected DACL with one allow entry. A name in the kernel namespace (an event) and a
/// directory use it, so another user can neither open nor squat them.
pub(crate) struct PrivateAttributes {
    _descriptor: LocalMemory,
    attributes: SECURITY_ATTRIBUTES,
}

impl PrivateAttributes {
    pub(crate) fn new() -> io::Result<Self> {
        let sddl = format!("D:P(A;;GA;;;{})", current_user_sid()?);
        let wide = wide_text(&sddl)?;
        let mut descriptor: *mut c_void = null_mut();
        // SAFETY: `wide` is a NUL-terminated wide string that outlives the call, and
        // `descriptor` is a writable pointer. The size is not wanted, so null.
        let ok = unsafe {
            ConvertStringSecurityDescriptorToSecurityDescriptorW(
                wide.as_ptr(),
                SDDL_REVISION_1,
                &raw mut descriptor,
                null_mut(),
            )
        };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: on success `descriptor` is `LocalAlloc` memory that only this value frees.
        let memory = unsafe { LocalMemory::new(descriptor) };
        let attributes = SECURITY_ATTRIBUTES {
            nLength: u32::try_from(size_of::<SECURITY_ATTRIBUTES>())
                .map_err(|_| io::ErrorKind::InvalidInput)?,
            lpSecurityDescriptor: memory.as_ptr(),
            bInheritHandle: 0,
        };
        assert!(!attributes.lpSecurityDescriptor.is_null());
        Ok(Self {
            _descriptor: memory,
            attributes,
        })
    }

    /// The pointer for a `lpSecurityAttributes` argument. It is valid while `self` lives.
    pub(crate) fn as_ptr(&self) -> *const SECURITY_ATTRIBUTES {
        &raw const self.attributes
    }
}
