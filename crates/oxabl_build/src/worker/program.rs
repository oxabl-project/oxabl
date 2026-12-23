//! The worker program that ships inside oxabl.
//!
//! It has five parts. The compile part holds what decides how a unit compiles
//! and is the only part the compile key hashes. The view part compiles a unit
//! to show a view of it and makes no r-code. The startup part runs the
//! project's startup program, which the environment identity holds. The schema
//! part dumps a database to a `.df` file and loads a `.df` file into a scratch
//! database. The driver part holds the protocol, the schema image, the hashing
//! and the reports. A test lexes the driver part and refuses the statements
//! that can change a compile, and lexes the schema part and allows only its
//! four statements.

use std::io;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

/// The first line of the program: the protocol version.
const HEADER: &str = "/* oxabl-worker protocol 2 */\n";

/// The compile part of the program.
pub const COMPILE_PART: &str = include_str!("../../resources/oxabl_worker_compile.p");

/// The view part of the program: the compiles that make a listing, an XREF or
/// the messages of the compiler and no r-code. The compile key leaves it out.
pub const VIEW_PART: &str = include_str!("../../resources/oxabl_worker_view.p");

/// The startup part of the program: it runs `[build.workers].startup`. The
/// compile key leaves it out, because the environment identity holds the
/// startup program and its reads.
pub const STARTUP_PART: &str = include_str!("../../resources/oxabl_worker_startup.p");

/// The schema part of the program: `dumpDf` and `loadDf`, which run
/// `prodict/dump_df.p` and `prodict/load_df.p` under the alias `DICTDB`. The
/// compile key leaves it out, because it holds no compile logic.
pub const SCHEMA_PART: &str = include_str!("../../resources/oxabl_worker_schema.p");

/// The driver part of the program.
pub const DRIVER_PART: &str = include_str!("../../resources/oxabl_worker_driver.p");

/// The digest of the compile part that the split of the worker program made,
/// in hex.
const SPLIT_COMPILE_DIGEST: &str =
    "aaff9bcafe00f377f5b7610f549adfe348fac37d1cf6b0eec1009ce10e49c999";

/// The digest of the whole program of release 5.3.2, in hex. The compile part
/// of that program is the compile part above.
const RELEASED_PROGRAM_DIGEST: &str =
    "cdd13b1ffca241532b7ab473551f2f6d3b31a9680baf30b7dbd363603bc9f019";

/// The ABL source of the worker program: the header, the compile part, the
/// view part, the startup part, the schema part and the driver part.
pub fn source() -> &'static str {
    static SOURCE: OnceLock<String> = OnceLock::new();
    SOURCE.get_or_init(|| {
        format!("{HEADER}{COMPILE_PART}{VIEW_PART}{STARTUP_PART}{SCHEMA_PART}{DRIVER_PART}")
    })
}

/// The BLAKE3 hash of the program's bytes. It names the program's directory
/// and binds a stored schema image.
pub fn hash() -> blake3::Hash {
    blake3::hash(source().as_bytes())
}

/// The BLAKE3 hash of the compile part.
pub fn compile_digest() -> blake3::Hash {
    blake3::hash(COMPILE_PART.as_bytes())
}

/// The digest the worker section of the compile key holds for a compile part
/// with digest `compile`. The compile part of the split is the compile part
/// of release 5.3.2, so for exactly that digest the key keeps the whole-program
/// digest of that release and no key moves. Any other compile part stands for
/// itself.
pub fn key_digest_of(compile: blake3::Hash) -> blake3::Hash {
    if compile.to_hex().as_str() == SPLIT_COMPILE_DIGEST {
        return blake3::Hash::from_hex(RELEASED_PROGRAM_DIGEST)
            .expect("the released digest is 64 hex digits");
    }
    compile
}

/// The digest of the worker section of the compile key.
pub fn key_digest() -> blake3::Hash {
    key_digest_of(compile_digest())
}

/// Where the program sits, on the host and as the worker sees it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Program {
    pub host_path: PathBuf,
    pub worker_path: String,
}

/// Writes the program to `<state>/worker/<hash>/oxabl_worker.p` unless it is
/// there already with the right bytes. The write is temp-and-rename.
pub fn materialize(state_dir: &Path, root: &Path, worker_root: &str) -> io::Result<Program> {
    let hex = hash().to_hex().to_string();
    let directory = state_dir.join("worker").join(&hex);
    let host_path = directory.join("oxabl_worker.p");
    if std::fs::read(&host_path).is_ok_and(|bytes| bytes == source().as_bytes()) {
        return Ok(program(state_dir, root, worker_root, &hex, host_path));
    }
    std::fs::create_dir_all(&directory)?;
    let temp = directory.join(temp_name());
    write_then_rename(&temp, &host_path)?;
    Ok(program(state_dir, root, worker_root, &hex, host_path))
}

/// A name no other call of this process and no other process uses: views run
/// in parallel threads of one daemon and write the program at the same time.
fn temp_name() -> String {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let call = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("oxabl_worker.p.tmp-{}-{call}", std::process::id())
}

fn write_then_rename(temp: &Path, target: &Path) -> io::Result<()> {
    std::fs::write(temp, source().as_bytes())?;
    std::fs::rename(temp, target)
}

fn program(
    state_dir: &Path,
    root: &Path,
    worker_root: &str,
    hex: &str,
    host_path: PathBuf,
) -> Program {
    let relative = state_dir.strip_prefix(root).unwrap_or(state_dir);
    Program {
        host_path,
        worker_path: format!(
            "{}/{}/worker/{hex}/oxabl_worker.p",
            worker_root.trim_end_matches('/'),
            crate::paths::windows::worker_text(relative)
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Views of one daemon run in threads of one process and each one writes
    /// the program on the first use of a new binary: no write may use the
    /// temporary file of another.
    #[test]
    fn parallel_writes_of_the_program_do_not_share_a_temporary_file() {
        let names: std::collections::HashSet<String> = (0..64).map(|_| temp_name()).collect();
        assert_eq!(names.len(), 64);

        let state = tempfile::tempdir().unwrap();
        let root = state.path().join("root");
        let barrier = std::sync::Barrier::new(8);
        let failures: Vec<String> = std::thread::scope(|scope| {
            let started: Vec<_> = (0..8)
                .map(|_| {
                    scope.spawn(|| {
                        barrier.wait();
                        materialize(state.path(), &root, ".")
                            .err()
                            .map(|e| e.to_string())
                    })
                })
                .collect();
            started
                .into_iter()
                .filter_map(|thread| thread.join().unwrap())
                .collect()
        });
        assert!(failures.is_empty(), "{failures:?}");
    }
}
