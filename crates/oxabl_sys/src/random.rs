//! Random bytes from the operating system.

use std::io;

/// Fills `out` from the random source of the operating system: `/dev/urandom` on Unix,
/// `BCryptGenRandom` on Windows.
///
/// # Errors
///
/// The operating system's error. `out` may then hold anything.
pub fn fill(out: &mut [u8]) -> io::Result<()> {
    imp::fill(out)
}

#[cfg(unix)]
mod imp {
    use std::fs::File;
    use std::io::{self, Read};

    pub fn fill(out: &mut [u8]) -> io::Result<()> {
        File::open("/dev/urandom")?.read_exact(out)
    }
}

#[cfg(windows)]
mod imp {
    use std::io;

    use windows_sys::Win32::Security::Cryptography::{
        BCRYPT_USE_SYSTEM_PREFERRED_RNG, BCryptGenRandom,
    };

    pub fn fill(out: &mut [u8]) -> io::Result<()> {
        let length =
            u32::try_from(out.len()).map_err(|_| io::Error::from(io::ErrorKind::InvalidInput))?;
        // SAFETY: `out` is valid for writes of `length` bytes for the call. A null algorithm
        // handle is what `BCRYPT_USE_SYSTEM_PREFERRED_RNG` asks for.
        let status = unsafe {
            BCryptGenRandom(
                std::ptr::null_mut(),
                out.as_mut_ptr(),
                length,
                BCRYPT_USE_SYSTEM_PREFERRED_RNG,
            )
        };
        // An NTSTATUS is an error when it is negative.
        if status >= 0 {
            Ok(())
        } else {
            Err(io::Error::other(format!(
                "BCryptGenRandom failed with status {status:#x}"
            )))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_fills_differ_and_fill_every_byte() {
        // A byte that is zero in 64 fills was not written, except once in 2^512 runs.
        let mut seen = [0u8; 40];
        let mut last = [0u8; 40];
        for _ in 0..64 {
            let mut bytes = [0u8; 40];
            fill(&mut bytes).unwrap();
            assert_ne!(bytes, last);
            last = bytes;
            for (seen, byte) in seen.iter_mut().zip(bytes) {
                *seen |= byte;
            }
        }
        assert!(seen.iter().all(|&byte| byte != 0), "{seen:?}");
        fill(&mut []).unwrap();
    }
}
