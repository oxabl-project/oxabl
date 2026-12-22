//! The schema cache: where `oxabl` keeps the loaded form of the `.df` files so
//! that the next process does not parse them again.
//!
//! An entry is one file below the user cache directory, named by a hash of the
//! build of this program and of every path and byte of the `.df` files it was
//! made from (see `docs/overview.md`, "The schema cache"). It starts with a hash
//! of its key and of the bytes after it, so an entry that changed on disk is
//! not read. Any problem with the cache is a miss: the files are parsed and the
//! run goes on.

use std::ffi::OsStr;
use std::fs;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, SystemTime};

use oxabl_schema::{SchemaCache, SchemaLayoutKey, SchemaSource};

/// Entries kept in the directory. The oldest go first.
const MAX_ENTRIES: usize = 16;
/// Bytes of the hash at the start of an entry.
const HASH_LEN: usize = 32;
/// An entry larger than this is not read.
const MAX_ENTRY_BYTES: u64 = 256 << 20;
/// A temporary file older than this is a write that did not finish.
const STALE_TEMPORARY: Duration = Duration::from_secs(3600);

/// Route the schema loads of this process through the cache, unless the
/// environment turns it off.
pub fn install() {
    if let Some(cache) = DiskCache::from_environment() {
        oxabl_pipeline::set_schema_cache(Box::new(cache));
    }
}

struct DiskCache {
    directory: PathBuf,
    /// What identifies the running build, so a new build never reads an entry
    /// of an old one.
    build: Build,
}

impl DiskCache {
    /// `None` when the cache is off: `OXABL_SCHEMA_CACHE=off`, a cache mode
    /// other than `developer` (the cache trusts every process of the user, as
    /// the local build cache does), or no known directory. With no known build (the
    /// executable cannot be read) every key is empty and no entry is read or written.
    /// It finds the build now, at the start of the process, before an update can
    /// put another executable at its path. A
    /// test build uses only a directory that `OXABL_SCHEMA_CACHE_DIR` names, so
    /// a test never reads or writes the cache of the user.
    fn from_environment() -> Option<Self> {
        let var = |name| std::env::var_os(name).filter(|value| !value.is_empty());
        if var("OXABL_SCHEMA_CACHE").is_some_and(|value| value == "off") {
            return None;
        }
        if !developer_mode(
            std::env::var_os("OXABL_CACHE_MODE").as_deref(),
            std::env::var_os("CI").as_deref(),
        ) {
            return None;
        }
        let directory = match var("OXABL_SCHEMA_CACHE_DIR") {
            Some(directory) => PathBuf::from(directory),
            None if oxabl_common::schema_files_parsed().is_some() => return None,
            None => default_directory(
                var("XDG_CACHE_HOME").map(PathBuf::from),
                var("HOME").map(PathBuf::from),
                var("LOCALAPPDATA").map(PathBuf::from),
            )?,
        };
        Some(DiskCache {
            directory,
            build: Build::of_running_executable(),
        })
    }

    fn entry(&self, key: &str) -> PathBuf {
        self.directory.join(format!("{key}.bin"))
    }
}

impl SchemaCache for DiskCache {
    fn key(&self, files: &[SchemaSource<'_>], layout: &SchemaLayoutKey) -> String {
        let Some(build) = self.build.identity() else {
            return String::new();
        };
        let mut hasher = blake3::Hasher::new();
        hasher.update(build);
        hasher.update(&(files.len() as u64).to_le_bytes());
        for file in files {
            let path = file.path.as_os_str().as_encoded_bytes();
            hasher.update(&(path.len() as u64).to_le_bytes());
            hasher.update(path);
            hasher.update(&(file.text.len() as u64).to_le_bytes());
            hasher.update(file.text.as_bytes());
        }
        // Empty for one database, so that its key is that of its files.
        hasher.update(&layout.bytes());
        hasher.finalize().to_hex().to_string()
    }

    fn fetch(&self, key: &str) -> Option<Vec<u8>> {
        if key.is_empty() {
            return None;
        }
        private_directory(&self.directory).ok()?;
        let mut file = open_regular(&self.entry(key)).ok()?;
        let len = file.metadata().ok().filter(|meta| meta.is_file())?.len();
        if !(HASH_LEN as u64..=MAX_ENTRY_BYTES).contains(&len) {
            return None;
        }
        let mut bytes = Vec::with_capacity(len as usize);
        file.by_ref()
            .take(MAX_ENTRY_BYTES + 1)
            .read_to_end(&mut bytes)
            .ok()?;
        if bytes.len() as u64 != len || bytes[..HASH_LEN] != entry_hash(key, &bytes[HASH_LEN..]) {
            return None;
        }
        // A use keeps the entry from being the first to go. Best effort.
        let _ = file.set_modified(SystemTime::now());
        bytes.drain(..HASH_LEN);
        Some(bytes)
    }

    fn store(&self, key: &str, entry: &[u8]) {
        if !key.is_empty() {
            let _ = self.write(key, entry);
        }
    }
}

impl DiskCache {
    fn write(&self, key: &str, entry: &[u8]) -> std::io::Result<()> {
        create_private_directory(&self.directory)?;
        private_directory(&self.directory)?;
        let target = self.entry(key);
        let temporary = target.with_extension(temporary_extension());
        write_through(&temporary, &target, key, entry)?;
        prune(&self.directory);
        Ok(())
    }
}

/// `<pid>-<number>-<random>.tmp`. The number makes it unique in the process, and
/// the random part among processes that have the same pid (in two PID
/// namespaces that share a home).
fn temporary_extension() -> String {
    use std::hash::{BuildHasher, Hasher};
    static NEXT: AtomicU64 = AtomicU64::new(0);
    // Each `RandomState` has new random keys.
    let mut random = std::collections::hash_map::RandomState::new().build_hasher();
    random.write_u128(
        SystemTime::now()
            .duration_since(SystemTime::UNIX_EPOCH)
            .unwrap_or_default()
            .as_nanos(),
    );
    format!(
        "{}-{}-{:016x}.tmp",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed),
        random.finish()
    )
}

/// Writes the entry to `temporary` and renames it to `target`. It removes
/// `temporary` after a failure only when it made the file: a file that was
/// there is the file of another writer.
fn write_through(
    temporary: &Path,
    target: &Path,
    key: &str,
    payload: &[u8],
) -> std::io::Result<()> {
    use std::io::Write;
    let mut options = fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    let mut file = options.open(temporary)?;
    let written = file
        .write_all(&entry_hash(key, payload))
        .and_then(|()| file.write_all(payload))
        .and_then(|()| fs::rename(temporary, target));
    if written.is_err() {
        let _ = fs::remove_file(temporary);
    }
    written
}

/// Whether the cache mode is `developer`: `OXABL_CACHE_MODE` is exactly that,
/// or it is unset and `CI` is unset too. This is the rule of
/// `oxabl_build::cache::Mode::resolve`, which a Windows binary does not link.
fn developer_mode(mode: Option<&OsStr>, ci: Option<&OsStr>) -> bool {
    match mode {
        Some(value) => value == "developer",
        None => ci.is_none(),
    }
}

/// `$XDG_CACHE_HOME/oxabl/schema`, or `~/.cache/oxabl/schema`
/// (`~/Library/Caches/oxabl/schema` on macOS, `%LOCALAPPDATA%\oxabl\schema` on Windows
/// when `XDG_CACHE_HOME` is not set: the user's profile of a Windows machine has no
/// `HOME`, and the daemon's registration is in the same place).
fn default_directory(
    xdg_cache_home: Option<PathBuf>,
    home: Option<PathBuf>,
    local_app_data: Option<PathBuf>,
) -> Option<PathBuf> {
    if cfg!(target_os = "macos") {
        return home.map(|home| home.join("Library/Caches/oxabl/schema"));
    }
    if cfg!(windows)
        && xdg_cache_home.is_none()
        && let Some(local) = local_app_data
    {
        return Some(local.join("oxabl").join("schema"));
    }
    xdg_cache_home
        .map(|cache| cache.join("oxabl/schema"))
        .or_else(|| home.map(|home| home.join(".cache/oxabl/schema")))
}

/// The identity of the running build. It reads the executable through a handle
/// that it opens at the start of the process: on Linux `/proc/self/exe`, which
/// is the running file also after another file replaced it at its path.
/// Elsewhere the path of the executable, so an update in the short time before
/// the open can still give the identity of the new file.
struct Build {
    #[cfg(unix)]
    identity: Option<[u8; 32]>,
    /// The hash of the bytes costs about 15 ms, so it is made at the first key:
    /// a run that loads no schema does not read the executable.
    #[cfg(not(unix))]
    executable: Option<fs::File>,
    #[cfg(not(unix))]
    identity: std::sync::OnceLock<Option<[u8; 32]>>,
}

impl Build {
    fn of_running_executable() -> Self {
        let executable = if cfg!(target_os = "linux") {
            fs::File::open("/proc/self/exe")
        } else {
            std::env::current_exe().and_then(fs::File::open)
        };
        #[cfg(unix)]
        {
            Build {
                identity: executable.ok().and_then(|file| metadata_identity(&file)),
            }
        }
        #[cfg(not(unix))]
        {
            Build {
                executable: executable.ok(),
                identity: std::sync::OnceLock::new(),
            }
        }
    }

    /// `None` when the executable cannot be read, so the cache is off.
    fn identity(&self) -> Option<&[u8; 32]> {
        #[cfg(unix)]
        {
            self.identity.as_ref()
        }
        #[cfg(not(unix))]
        {
            self.identity
                .get_or_init(|| bytes_identity(self.executable.as_ref()?))
                .as_ref()
        }
    }
}

/// The version, and the size, the times, the inode and the device of the
/// executable. The change time and the inode cannot be set by `touch`, `cp -p`,
/// `rsync -a` or an archive, so another build with the size and the
/// modification time of this one has another identity in practice.
#[cfg(unix)]
fn metadata_identity(executable: &fs::File) -> Option<[u8; 32]> {
    let meta = executable.metadata().ok()?;
    let mut hasher = blake3::Hasher::new();
    hasher.update(env!("CARGO_PKG_VERSION").as_bytes());
    hasher.update(&meta.len().to_le_bytes());
    let modified = meta.modified().ok()?;
    hasher.update(
        &modified
            .duration_since(SystemTime::UNIX_EPOCH)
            .ok()?
            .as_nanos()
            .to_le_bytes(),
    );
    {
        use std::os::unix::fs::MetadataExt;
        for part in [
            meta.ctime(),
            meta.ctime_nsec(),
            meta.ino() as i64,
            meta.dev() as i64,
        ] {
            hasher.update(&part.to_le_bytes());
        }
    }
    Some(*hasher.finalize().as_bytes())
}

/// The version and a hash of the bytes of the executable.
#[cfg(not(unix))]
fn bytes_identity(mut executable: &fs::File) -> Option<[u8; 32]> {
    let mut hasher = blake3::Hasher::new();
    hasher.update(env!("CARGO_PKG_VERSION").as_bytes());
    std::io::copy(&mut executable, &mut hasher).ok()?;
    Some(*hasher.finalize().as_bytes())
}

/// The hash that starts an entry: it covers the key and the payload.
fn entry_hash(key: &str, payload: &[u8]) -> [u8; HASH_LEN] {
    let mut hasher = blake3::Hasher::new();
    hasher.update(&(key.len() as u64).to_le_bytes());
    hasher.update(key.as_bytes());
    hasher.update(payload);
    *hasher.finalize().as_bytes()
}

/// Opens `path` for reading without blocking and without following a link, so
/// a FIFO or a device at the path cannot stop the run.
#[cfg(unix)]
fn open_regular(path: &Path) -> std::io::Result<fs::File> {
    use std::os::unix::fs::OpenOptionsExt;
    let flags = rustix::fs::OFlags::NONBLOCK | rustix::fs::OFlags::NOFOLLOW;
    fs::OpenOptions::new()
        .read(true)
        .custom_flags(flags.bits() as i32)
        .open(path)
}

#[cfg(not(unix))]
fn open_regular(path: &Path) -> std::io::Result<fs::File> {
    if !fs::symlink_metadata(path)?.is_file() {
        return Err(std::io::ErrorKind::InvalidInput.into());
    }
    fs::File::open(path)
}

#[cfg(unix)]
fn create_private_directory(directory: &Path) -> std::io::Result<()> {
    use std::os::unix::fs::DirBuilderExt;
    fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(directory)
}

/// The parents come with the default access of the user's profile, and the cache
/// directory itself is made for this user alone (`oxabl_sys::security`): its DACL has
/// one entry and inherits nothing.
#[cfg(windows)]
fn create_private_directory(directory: &Path) -> std::io::Result<()> {
    if let Some(parent) = directory.parent() {
        fs::create_dir_all(parent)?;
    }
    match oxabl_sys::security::create_private_dir(directory) {
        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => Ok(()),
        other => other,
    }
}

#[cfg(not(any(unix, windows)))]
fn create_private_directory(directory: &Path) -> std::io::Result<()> {
    fs::create_dir_all(directory)
}

/// Checks that only this user can write the directory.
#[cfg(unix)]
fn private_directory(directory: &Path) -> std::io::Result<()> {
    use std::os::unix::fs::MetadataExt;
    let meta = fs::metadata(directory)?;
    if meta.is_dir() && meta.uid() == rustix::process::getuid().as_raw() && meta.mode() & 0o022 == 0
    {
        Ok(())
    } else {
        Err(std::io::ErrorKind::PermissionDenied.into())
    }
}

/// A real directory (no link) that this user owns and no other user may use: the DACL
/// has no entry for anybody else but `SYSTEM` and the Administrators group. A directory
/// that cannot be shown to be private is not used.
#[cfg(windows)]
fn private_directory(directory: &Path) -> std::io::Result<()> {
    if oxabl_sys::security::is_private_dir_owned_by_current_user(directory)? {
        Ok(())
    } else {
        Err(std::io::ErrorKind::PermissionDenied.into())
    }
}

#[cfg(not(any(unix, windows)))]
fn private_directory(directory: &Path) -> std::io::Result<()> {
    if fs::metadata(directory)?.is_dir() {
        Ok(())
    } else {
        Err(std::io::ErrorKind::NotADirectory.into())
    }
}

/// Whether `name` is an entry (`<64 hex digits>.bin`) or a temporary file of
/// ours (`<64 hex digits>.<pid>-<number>-<16 hex digits>.tmp`): nothing else in
/// the directory is touched.
fn kind_of(name: &OsStr) -> Option<bool> {
    let name = name.to_str()?;
    let (stem, rest) = name.split_once('.')?;
    if stem.len() != 64 || !stem.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    if rest == "bin" {
        return Some(true);
    }
    let mut parts = rest.strip_suffix(".tmp")?.split('-');
    let (pid, number, random) = (parts.next()?, parts.next()?, parts.next()?);
    let digits = |part: &str| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
    let random = random.len() == 16 && random.bytes().all(|b| b.is_ascii_hexdigit());
    (parts.next().is_none() && digits(pid) && digits(number) && random).then_some(false)
}

/// Removes the entries beyond `MAX_ENTRIES`, the longest unused first (a read
/// sets the time of an entry), and the temporary
/// files of writes that did not finish.
fn prune(directory: &Path) {
    let Ok(listing) = fs::read_dir(directory) else {
        return;
    };
    let now = SystemTime::now();
    let mut entries = Vec::new();
    for item in listing.flatten() {
        let Some(is_entry) = kind_of(&item.file_name()) else {
            continue;
        };
        let modified = item
            .metadata()
            .and_then(|meta| meta.modified())
            .unwrap_or(SystemTime::UNIX_EPOCH);
        if is_entry {
            entries.push((modified, item.path()));
        } else if now.duration_since(modified).unwrap_or_default() > STALE_TEMPORARY {
            let _ = fs::remove_file(item.path());
        }
    }
    entries.sort();
    let excess = entries.len().saturating_sub(MAX_ENTRIES);
    for (_, path) in entries.into_iter().take(excess) {
        let _ = fs::remove_file(path);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_default_directory_follows_the_platform() {
        let xdg = Some(PathBuf::from("/xdg"));
        let home = Some(PathBuf::from("/home/u"));
        let local = Some(PathBuf::from("/local"));

        // An explicit `XDG_CACHE_HOME` wins on every system but macOS.
        if !cfg!(target_os = "macos") {
            assert_eq!(
                default_directory(xdg, home.clone(), local.clone()),
                Some(PathBuf::from("/xdg/oxabl/schema"))
            );
        }
        let without_xdg = default_directory(None, home, local);
        if cfg!(windows) {
            assert_eq!(without_xdg, Some(PathBuf::from("/local/oxabl/schema")));
        } else if cfg!(target_os = "macos") {
            assert_eq!(
                without_xdg,
                Some(PathBuf::from("/home/u/Library/Caches/oxabl/schema"))
            );
        } else {
            assert_eq!(
                without_xdg,
                Some(PathBuf::from("/home/u/.cache/oxabl/schema"))
            );
        }
        // No place at all is no cache.
        assert_eq!(default_directory(None, None, None), None);
    }

    /// A directory that the cache made passes its own check, also when its parents are
    /// new, and making it again changes nothing.
    #[test]
    fn a_directory_that_the_cache_makes_is_private_and_can_be_made_twice() {
        let parent = tempfile::TempDir::new().unwrap();
        let directory = parent.path().join("a").join("schema");

        create_private_directory(&directory).unwrap();
        create_private_directory(&directory).unwrap();

        assert!(directory.is_dir());
        private_directory(&directory).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_directory_that_others_can_write_is_refused() {
        use std::os::unix::fs::PermissionsExt;
        let parent = tempfile::TempDir::new().unwrap();
        let directory = parent.path().join("schema");
        create_private_directory(&directory).unwrap();
        fs::set_permissions(&directory, fs::Permissions::from_mode(0o777)).unwrap();

        assert!(private_directory(&directory).is_err());
    }

    const KEY: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

    /// The Windows rule and the build tool's rule must agree.
    #[cfg(unix)]
    #[test]
    fn the_developer_rule_is_the_one_of_the_build_cache_mode() {
        use oxabl_build::cache::Mode;
        let values = [
            None,
            Some("developer"),
            Some("ci"),
            Some("read-only"),
            Some(""),
            Some("Developer"),
        ];
        for mode in values {
            for ci in [None, Some("1")] {
                let (mode, ci) = (mode.map(OsStr::new), ci.map(OsStr::new));
                assert_eq!(
                    developer_mode(mode, ci),
                    Mode::resolve(mode, ci).ok() == Some(Mode::Developer),
                    "{mode:?} {ci:?}"
                );
            }
        }
    }

    /// The random part of a temporary name: the pid and the number are the same
    /// in two processes with the same pid in two PID namespaces.
    fn random_part(extension: &str) -> &str {
        extension
            .strip_suffix(".tmp")
            .unwrap()
            .rsplit('-')
            .next()
            .unwrap()
    }

    #[test]
    fn two_writers_with_one_pid_and_number_get_two_temporary_names() {
        let first = temporary_extension();
        let second = temporary_extension();
        for extension in [&first, &second] {
            let name = format!("{KEY}.{extension}");
            assert_eq!(
                kind_of(OsStr::new(&name)),
                Some(false),
                "{name} is not a temporary file of ours"
            );
        }
        assert_ne!(
            random_part(&first),
            random_part(&second),
            "the random part of {first} and {second} is the same"
        );
    }

    #[test]
    fn a_write_does_not_remove_the_temporary_file_of_another_writer() {
        let dir = tempfile::TempDir::new().unwrap();
        let target = dir.path().join(format!("{KEY}.bin"));
        let temporary = target.with_extension(temporary_extension());
        fs::write(&temporary, b"another writer").unwrap();

        assert!(write_through(&temporary, &target, KEY, b"entry").is_err());
        assert!(
            temporary.exists(),
            "the write removed the temporary file of another writer"
        );
        assert_eq!(
            fs::read(&temporary).unwrap(),
            b"another writer",
            "the write changed the temporary file of another writer"
        );
        assert!(!target.exists());
    }
}
