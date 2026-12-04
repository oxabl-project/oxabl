use std::path::Path;

use super::StoreError;

#[cfg(unix)]
const NFS: u64 = 0x6969;
#[cfg(unix)]
const SMB: u64 = 0x517B;
#[cfg(unix)]
const CIFS: u64 = 0xFF53_4D42;
#[cfg(unix)]
const SMB2: u64 = 0xFE53_4D42;
#[cfg(unix)]
const FUSE: u64 = 0x6573_5546;

fn network_refusal() -> StoreError {
    StoreError::Unsupported(
        "the build store needs a local filesystem (WAL); set [build].store to a local directory"
            .to_string(),
    )
}

/// Refuse a directory on a network or FUSE file system: SQLite's WAL mode needs
/// shared memory that they do not give.
///
/// On Windows a UNC path or a mapped network drive is the network file system. A question
/// that cannot be answered gives no refusal, as `statfs` does on Unix.
#[cfg(unix)]
pub fn require_local(directory: &Path) -> Result<(), StoreError> {
    let Ok(stat) = rustix::fs::statfs(directory) else {
        return Ok(());
    };
    let kind = stat.f_type as u64 & 0xFFFF_FFFF;
    if matches!(kind, NFS | SMB | CIFS | SMB2 | FUSE) {
        return Err(network_refusal());
    }
    Ok(())
}

#[cfg(not(unix))]
pub fn require_local(directory: &Path) -> Result<(), StoreError> {
    match oxabl_sys::filesystem::is_remote_filesystem(directory) {
        Ok(true) => Err(network_refusal()),
        Ok(false) | Err(_) => Ok(()),
    }
}
