//! The install procedure: download beside the target, verify, try, rename.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use sha2::{Digest, Sha256};

use super::github::{Api, Packaging, Release};

/// The entry of a Windows zip that holds the executable.
const ZIP_ENTRY: &str = "oxabl.exe";
/// The prefix of a file that waits to be deleted: a running executable on
/// Windows can be renamed, not deleted.
#[cfg(any(not(unix), test))]
const ASIDE_PREFIX: &str = ".oxabl-old-";

const MAX_BINARY: u64 = 512 * 1024 * 1024;
const VERSION_TIMEOUT: Duration = Duration::from_secs(15);
/// How many times the start of the downloaded binary is tried while another
/// process holds it open for writing.
const BUSY_TRIES: u32 = 50;
/// The wait between two tries; the longest total wait is about 1 s.
const BUSY_BACKOFF: Duration = Duration::from_millis(20);

/// A staged file, deleted unless it is renamed away.
struct Staged(PathBuf);

impl Drop for Staged {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

fn random() -> String {
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.subsec_nanos());
    format!("{:x}{:x}", std::process::id(), nanos)
}

/// The digest in a `sha256sum` line; its file name, when it has one, must be
/// `asset`.
fn expected_digest(text: &str, asset: &str) -> Result<String, String> {
    let mut fields = text.split_whitespace();
    let digest = fields.next().unwrap_or_default().to_ascii_lowercase();
    if digest.len() != 64 || !digest.bytes().all(|b| b.is_ascii_hexdigit()) {
        return Err("the checksum file holds no SHA-256 digest".into());
    }
    match fields.next().map(|name| name.trim_start_matches('*')) {
        Some(name) if name != asset => Err(format!("the checksum file names {name}")),
        _ => Ok(digest),
    }
}

/// Starts `<binary> --version`. Another thread of this process that forks
/// while we hold the file open for writing gives the child a copy of the
/// descriptor until its own exec, and the kernel then refuses ours with
/// ETXTBSY. Our file is closed by now, so the refusal passes: try again, a
/// bounded number of times, for this error only.
fn spawn_version(binary: &Path) -> std::io::Result<std::process::Child> {
    let mut tries = 1;
    loop {
        let started = Command::new(binary)
            .arg("--version")
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn();
        match started {
            Err(e) if is_text_file_busy(&e) && tries < BUSY_TRIES => {
                tries += 1;
                std::thread::sleep(BUSY_BACKOFF);
            }
            other => return other,
        }
    }
}

fn is_text_file_busy(error: &std::io::Error) -> bool {
    error.kind() == std::io::ErrorKind::ExecutableFileBusy
}

/// Runs `<binary> --version` for at most 15 s.
fn version_of(binary: &Path) -> Result<String, String> {
    let mut child =
        spawn_version(binary).map_err(|e| format!("cannot start the downloaded binary: {e}"))?;
    let deadline = Instant::now() + VERSION_TIMEOUT;
    loop {
        match child.try_wait() {
            Ok(Some(_)) => break,
            Ok(None) if Instant::now() < deadline => {
                std::thread::sleep(Duration::from_millis(20));
            }
            Ok(None) => {
                let _ = child.kill();
                let _ = child.wait();
                return Err("the downloaded binary did not answer --version in 15 s".into());
            }
            Err(e) => return Err(format!("cannot wait for the downloaded binary: {e}")),
        }
    }
    let output = child.wait_with_output().map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err("the downloaded binary failed on --version".into());
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
}

/// The executable of a zip, written to `into`. Only the entry `oxabl.exe` at
/// the top level counts, and it may not grow past `MAX_BINARY`.
fn unzip(archive: &Path, into: &Path) -> Result<(), String> {
    let bytes = std::fs::read(archive).map_err(|e| e.to_string())?;
    let body = super::unzip::read(&bytes, ZIP_ENTRY, MAX_BINARY as usize)?;
    let mut out = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(into)
        .map_err(|e| format!("cannot write {}: {e}", into.display()))?;
    out.write_all(&body)
        .and_then(|()| out.sync_all())
        .map_err(|e| format!("cannot write {}: {e}", into.display()))
}

#[cfg(unix)]
fn make_executable(path: &Path) -> Result<(), String> {
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755))
        .map_err(|e| e.to_string())
}

#[cfg(not(unix))]
fn make_executable(_: &Path) -> Result<(), String> {
    Ok(())
}

/// Puts `staged` at `target` in one rename.
#[cfg(unix)]
fn replace(staged: &Path, target: &Path) -> Result<(), String> {
    std::fs::rename(staged, target).map_err(|e| format!("cannot replace {}: {e}", target.display()))
}

/// Windows cannot overwrite a running executable, but it can rename one: the
/// old file moves aside and stays until a later run deletes it. A failed second
/// rename puts the old file back.
#[cfg(not(unix))]
fn replace(staged: &Path, target: &Path) -> Result<(), String> {
    replace_through_aside(staged, target)
}

/// Its own function so that a test on any system runs it.
#[cfg(any(not(unix), test))]
fn replace_through_aside(staged: &Path, target: &Path) -> Result<(), String> {
    let directory = target.parent().ok_or("the binary has no directory")?;
    remove_asides(directory);
    let aside = directory.join(format!("{ASIDE_PREFIX}{}.exe", random()));
    let moved = match std::fs::rename(target, &aside) {
        Ok(()) => true,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => false,
        Err(e) => return Err(format!("cannot move {} aside: {e}", target.display())),
    };
    if let Err(e) = std::fs::rename(staged, target) {
        if moved {
            let _ = std::fs::rename(&aside, target);
        }
        return Err(format!("cannot replace {}: {e}", target.display()));
    }
    let _ = std::fs::remove_file(&aside);
    Ok(())
}

/// Deletes what earlier updates moved aside, when no process runs it any more.
#[cfg(any(not(unix), test))]
fn remove_asides(directory: &Path) {
    let Ok(entries) = std::fs::read_dir(directory) else {
        return;
    };
    for entry in entries.flatten() {
        if entry
            .file_name()
            .to_string_lossy()
            .starts_with(ASIDE_PREFIX)
        {
            let _ = std::fs::remove_file(entry.path());
        }
    }
}

/// Replaces `target` with the release binary, or leaves it as it is.
pub async fn install(api: &Api, release: &Release, target: &Path) -> Result<(), String> {
    let directory = target.parent().ok_or("the binary has no directory")?;
    let text = api.bytes(&release.checksum, 4096).await?;
    let expected = expected_digest(&String::from_utf8_lossy(&text), release.target.asset)?;

    let staged = Staged(directory.join(format!(".oxabl-install-{}", random())));
    let mut file = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&staged.0)
        .map_err(|e| format!("cannot write in {}: {e}", directory.display()))?;
    let mut response = api.get(&release.binary).await?;
    let mut hasher = Sha256::new();
    let mut size = 0u64;
    while let Some(chunk) = response
        .chunk()
        .await
        .map_err(|e| format!("cannot download {}: {e}", release.binary))?
    {
        size += chunk.len() as u64;
        if size > MAX_BINARY {
            return Err("the download is too large".into());
        }
        hasher.update(&chunk);
        file.write_all(&chunk)
            .map_err(|e| format!("cannot write {}: {e}", staged.0.display()))?;
    }
    file.sync_all().map_err(|e| e.to_string())?;
    drop(file);
    let digest: String = hasher
        .finalize()
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect();
    if digest != expected {
        return Err("the SHA-256 of the download does not match the release".into());
    }
    let binary = match release.target.packaging {
        Packaging::Binary => None,
        Packaging::Zip => {
            let unpacked = Staged(directory.join(format!(".oxabl-unpack-{}", random())));
            unzip(&staged.0, &unpacked.0)?;
            Some(unpacked)
        }
    };
    let ready = binary.as_ref().map_or(&staged.0, |unpacked| &unpacked.0);
    make_executable(ready)?;
    let said = version_of(ready)?;
    let wanted = format!("oxabl {}", release.version);
    if said != wanted {
        return Err(format!(
            "the downloaded binary says {said:?}, not {wanted:?}"
        ));
    }
    replace(ready, target)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::self_update::github::{LINUX_MUSL, WINDOWS_MSVC};

    #[test]
    fn a_checksum_line_must_hold_a_digest_for_the_asset() {
        let digest = "ab".repeat(32);
        let asset = LINUX_MUSL.asset;
        assert_eq!(
            expected_digest(&format!("{digest}  {asset}\n"), asset),
            Ok(digest.clone())
        );
        assert_eq!(expected_digest(&digest, asset), Ok(digest.clone()));
        assert!(expected_digest(&format!("{digest}  other"), asset).is_err());
        assert!(expected_digest("abc", asset).is_err());
        assert!(expected_digest("", asset).is_err());
    }

    #[test]
    fn a_checksum_line_for_one_target_is_refused_for_the_other() {
        let digest = "cd".repeat(32);
        let line = format!("{digest} *{}\n", WINDOWS_MSVC.asset);
        assert_eq!(expected_digest(&line, WINDOWS_MSVC.asset), Ok(digest));
        assert!(expected_digest(&line, LINUX_MUSL.asset).is_err());
    }
}

/// The install of a zip asset and the choice of the asset, against the fake
/// release server of the integration tests. The "binary" is a shell script,
/// so the tests that start it need Unix.
#[cfg(all(test, unix))]
mod zip_tests {
    use reqwest::Url;

    use super::*;
    use crate::self_update::github::{LINUX_MUSL, WINDOWS_MSVC};
    use crate::self_update::zip_writer::{DEFLATED, Member, STORED, build as build_zip};

    use crate::self_update::fake_github::{Server, WINDOWS_ASSET, hex};

    fn build(entries: &[(&str, &[u8], u16)]) -> Vec<u8> {
        let members: Vec<Member<'_>> = entries
            .iter()
            .map(|(name, body, method)| Member::new(name, body, *method))
            .collect();
        build_zip(&members)
    }

    fn script(version: &str) -> Vec<u8> {
        format!("#!/bin/sh\necho 'oxabl {version}'\n").into_bytes()
    }

    struct Setup {
        dir: tempfile::TempDir,
        server: Server,
    }

    impl Setup {
        fn new() -> Setup {
            Setup {
                dir: tempfile::TempDir::new().unwrap(),
                server: Server::start(),
            }
        }

        fn target(&self) -> PathBuf {
            self.dir.path().join("oxabl.exe")
        }

        /// Installs the newest release for `target` over an old file.
        fn install(&self, target: crate::self_update::github::Target) -> Result<(), String> {
            std::fs::write(self.target(), b"old").unwrap();
            let api = Api::at(Url::parse(&self.server.url()).unwrap()).unwrap();
            let runtime = tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()
                .unwrap();
            runtime.block_on(async {
                let release = api.latest(target).await?;
                install(&api, &release, &self.target()).await
            })
        }

        fn files(&self) -> Vec<String> {
            let mut names: Vec<String> = std::fs::read_dir(self.dir.path())
                .unwrap()
                .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
                .collect();
            names.sort();
            names
        }
    }

    #[test]
    fn a_zip_asset_installs_its_exe_whether_stored_or_deflated() {
        for method in [STORED, DEFLATED] {
            let setup = Setup::new();
            let body = script("99.1.0");
            let archive = build(&[("README", b"x", method), ("oxabl.exe", &body, method)]);
            setup
                .server
                .release_asset(WINDOWS_ASSET, "99.1.0", &archive, None);

            setup.install(WINDOWS_MSVC).unwrap();

            assert_eq!(std::fs::read(setup.target()).unwrap(), body, "{method:?}");
            assert_eq!(setup.files(), ["oxabl.exe"], "{method:?}");
        }
    }

    /// Many threads write a script and start it at once, as parallel installs
    /// do. A fork on one thread holds the write descriptor of another.
    #[test]
    #[cfg(unix)]
    fn parallel_writes_and_starts_never_meet_a_busy_file() {
        let dir = tempfile::TempDir::new().unwrap();
        let busy = std::sync::atomic::AtomicU32::new(0);
        std::thread::scope(|scope| {
            for thread in 0..16 {
                let (dir, busy) = (dir.path(), &busy);
                scope.spawn(move || {
                    for round in 0..25 {
                        let path = dir.join(format!("run-{thread}-{round}"));
                        std::fs::write(&path, script("1.0.0")).unwrap();
                        make_executable(&path).unwrap();
                        match version_of(&path) {
                            Ok(said) => assert_eq!(said, "oxabl 1.0.0"),
                            Err(e) if e.contains("Text file busy") => {
                                busy.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                            }
                            Err(e) => panic!("{e}"),
                        }
                    }
                });
            }
        });
        assert_eq!(busy.into_inner(), 0, "starts refused as busy");
    }

    #[test]
    fn a_zip_without_the_exe_at_its_top_level_installs_nothing() {
        for name in ["bin/oxabl.exe", "oxabl", "OXABL.EXE.txt"] {
            let setup = Setup::new();
            let archive = build(&[(name, &script("99.1.0"), STORED)]);
            setup
                .server
                .release_asset(WINDOWS_ASSET, "99.1.0", &archive, None);

            let error = setup.install(WINDOWS_MSVC).unwrap_err();

            assert!(error.contains("holds no oxabl.exe"), "{name}: {error}");
            assert_eq!(std::fs::read(setup.target()).unwrap(), b"old");
            assert_eq!(setup.files(), ["oxabl.exe"], "{name}");
        }
    }

    #[test]
    fn a_download_that_is_not_a_zip_installs_nothing() {
        let setup = Setup::new();
        setup
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &script("99.1.0"), None);

        let error = setup.install(WINDOWS_MSVC).unwrap_err();

        assert!(error.contains("not a zip"), "{error}");
        assert_eq!(setup.files(), ["oxabl.exe"]);
    }

    #[test]
    fn a_zip_whose_digest_differs_installs_nothing() {
        let setup = Setup::new();
        let archive = build(&[("oxabl.exe", &script("99.1.0"), STORED)]);
        setup
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &archive, Some(&hex(b"other")));

        let error = setup.install(WINDOWS_MSVC).unwrap_err();

        assert!(error.contains("SHA-256"), "{error}");
        assert_eq!(std::fs::read(setup.target()).unwrap(), b"old");
        assert_eq!(setup.files(), ["oxabl.exe"]);
    }

    #[test]
    fn a_zip_whose_exe_names_another_version_installs_nothing() {
        let setup = Setup::new();
        let archive = build(&[("oxabl.exe", &script("99.9.9"), STORED)]);
        setup
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &archive, None);

        let error = setup.install(WINDOWS_MSVC).unwrap_err();

        assert!(error.contains("not \"oxabl 99.1.0\""), "{error}");
        assert_eq!(std::fs::read(setup.target()).unwrap(), b"old");
        assert_eq!(setup.files(), ["oxabl.exe"]);
    }

    fn aside_dir() -> tempfile::TempDir {
        tempfile::TempDir::new().unwrap()
    }

    #[test]
    fn a_replace_through_an_aside_deletes_the_leftovers_of_earlier_updates() {
        let dir = aside_dir();
        let target = dir.path().join("oxabl.exe");
        let staged = dir.path().join(".oxabl-install-1");
        let stale = dir.path().join(format!("{ASIDE_PREFIX}stale.exe"));
        std::fs::write(&target, b"old").unwrap();
        std::fs::write(&staged, b"new").unwrap();
        std::fs::write(&stale, b"older").unwrap();

        replace_through_aside(&staged, &target).unwrap();

        assert_eq!(std::fs::read(&target).unwrap(), b"new");
        assert!(!stale.exists(), "the leftover of an earlier update stays");
        assert!(!staged.exists());
    }

    #[test]
    fn a_replace_that_fails_after_the_move_puts_the_old_file_back() {
        let dir = aside_dir();
        let target = dir.path().join("oxabl.exe");
        std::fs::write(&target, b"old").unwrap();

        let error = replace_through_aside(&dir.path().join("missing"), &target).unwrap_err();

        assert!(error.contains("cannot replace"), "{error}");
        assert_eq!(std::fs::read(&target).unwrap(), b"old");
        let names: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(names, ["oxabl.exe"]);
    }

    #[test]
    fn each_target_finds_only_its_own_asset() {
        let setup = Setup::new();
        let archive = build(&[("oxabl.exe", b"x", STORED)]);
        setup
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &archive, None);
        let api = Api::at(Url::parse(&setup.server.url()).unwrap()).unwrap();
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();

        let windows = runtime.block_on(api.latest(WINDOWS_MSVC)).unwrap();
        let linux = runtime.block_on(api.latest(LINUX_MUSL));

        assert!(windows.binary.path().ends_with(WINDOWS_ASSET));
        assert!(windows.checksum.path().ends_with("msvc.zip.sha256"));
        assert!(
            linux.err().unwrap().contains(LINUX_MUSL.asset),
            "the release has no Linux asset"
        );
    }
}
