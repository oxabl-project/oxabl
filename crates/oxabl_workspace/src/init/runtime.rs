//! Passive, read-only local OpenEdge installation discovery.
//!
//! Never spawns a process, never touches the network, and never reads Docker
//! state. Checks `$DLC`, `PATH`, and standard OS install directories using
//! bounded reads of `<candidate>/version`.

use std::collections::BTreeSet;
use std::ffi::OsString;
use std::path::{Path, PathBuf};

use super::host::{Host, Kind, ListedKind, ReadError};
use super::{
    INSTALL_ROOT_CHILDREN_MAX, INSTALLATIONS_MAX, PATH_ENTRIES_MAX, VERSION_FILE_BYTES_MAX,
};

/// Target operating-system family for installation lookup rules.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Platform {
    Unix,
    Windows,
}

/// One standard installation location to check after `DLC` and `PATH`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InstallRoot {
    /// This directory itself may be an OpenEdge installation (`$DLC`).
    Exact(PathBuf),
    /// Each child directory whose name starts with one of `prefixes` (ASCII
    /// case-insensitive) may be an installation. Empty `prefixes` checks every
    /// child directory.
    Children {
        parent: PathBuf,
        prefixes: &'static [&'static str],
    },
}

/// Process environment inputs for [`find`]. Built by `init_cmd.rs` or tests.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuntimeEnvironment {
    pub platform: Platform,
    /// Value of `DLC` when set and non-empty.
    pub dlc: Option<PathBuf>,
    /// Directories of `PATH`, in order.
    pub path: Vec<PathBuf>,
    /// Standard install locations to inspect after `DLC` and `PATH`.
    pub roots: Vec<InstallRoot>,
}

/// How an [`Installation`] was discovered.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FoundBy {
    Dlc,
    Path,
    Root,
}

impl FoundBy {
    /// Human-readable label for the stderr report.
    pub fn label(self) -> &'static str {
        match self {
            FoundBy::Dlc => "DLC",
            FoundBy::Path => "PATH",
            FoundBy::Root => "an install directory",
        }
    }
}

/// A verified local OpenEdge installation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Installation {
    pub dlc: PathBuf,
    pub found_by: FoundBy,
    /// Full release token from `<dlc>/version`, e.g. `12.8.9` or `10.2B08`.
    pub release: String,
    /// `PROVERSION`-compatible prefix, e.g. `12.8` or `10.2B`.
    pub proversion: String,
    /// Whether `<dlc>/src` exists as a directory.
    pub has_sources: bool,
    /// `<dlc>/bin/_progres` (`_progres.exe` on Windows) when present as a file.
    pub executable: Option<PathBuf>,
}

/// Result of [`find`].
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Found {
    pub installations: Vec<Installation>,
    pub rejected: Vec<(PathBuf, &'static str)>,
}

/// Standard install roots for `platform`, reading OS variables via `variable`.
pub fn default_roots(
    platform: Platform,
    variable: &dyn Fn(&str) -> Option<OsString>,
) -> Vec<InstallRoot> {
    match platform {
        Platform::Unix => vec![
            InstallRoot::Exact(PathBuf::from("/usr/dlc")),
            InstallRoot::Exact(PathBuf::from("/psc/dlc")),
            InstallRoot::Exact(PathBuf::from("/opt/progress/dlc")),
            InstallRoot::Exact(PathBuf::from("/opt/dlc")),
            InstallRoot::Children {
                parent: PathBuf::from("/usr"),
                prefixes: &["dlc"],
            },
            InstallRoot::Children {
                parent: PathBuf::from("/psc"),
                prefixes: &["dlc"],
            },
            InstallRoot::Children {
                parent: PathBuf::from("/opt/progress"),
                prefixes: &["dlc", "openedge", "oe"],
            },
            InstallRoot::Children {
                parent: PathBuf::from("/opt"),
                prefixes: &["dlc", "openedge"],
            },
        ],
        Platform::Windows => default_windows_roots(variable),
    }
}

fn default_windows_roots(variable: &dyn Fn(&str) -> Option<OsString>) -> Vec<InstallRoot> {
    let drive = variable("SystemDrive")
        .and_then(|value| value.into_string().ok())
        .filter(|value| !value.is_empty())
        .unwrap_or_else(|| "C:".to_string());
    let mut roots = vec![
        InstallRoot::Exact(PathBuf::from(format!(r"{drive}\Progress\OpenEdge"))),
        InstallRoot::Children {
            parent: PathBuf::from(format!(r"{drive}\Progress")),
            prefixes: &[],
        },
    ];
    for env_name in ["ProgramFiles", "ProgramFiles(x86)"] {
        if let Some(dir) = variable(env_name)
            .and_then(|value| value.into_string().ok())
            .filter(|value| !value.is_empty())
        {
            roots.push(InstallRoot::Children {
                parent: PathBuf::from(format!(r"{dir}\Progress")),
                prefixes: &[],
            });
        }
    }
    roots.push(InstallRoot::Exact(PathBuf::from(format!(r"{drive}\dlc"))));
    roots.push(InstallRoot::Children {
        parent: PathBuf::from(format!(r"{drive}\")),
        prefixes: &["dlc", "openedge"],
    });
    roots
}

/// Search for local OpenEdge installations using only read-only [`Host`] calls.
pub fn find(host: &dyn Host, environment: &RuntimeEnvironment) -> Found {
    let candidates = collect_candidates(host, environment);
    let max_installs = usize::try_from(INSTALLATIONS_MAX).unwrap_or(16);
    let mut found = Found::default();
    for (dlc, found_by) in candidates {
        if found.installations.len() >= max_installs {
            break;
        }
        match inspect_candidate(host, &dlc, found_by, environment.platform) {
            Ok(installation) => {
                assert!(is_proversion(&installation.proversion));
                found.installations.push(installation);
            }
            Err(reason) => found.rejected.push((dlc, reason)),
        }
    }
    assert!(found.installations.len() <= max_installs);
    found
}

fn collect_candidates(
    host: &dyn Host,
    environment: &RuntimeEnvironment,
) -> Vec<(PathBuf, FoundBy)> {
    let max_candidates = usize::try_from(INSTALLATIONS_MAX).unwrap_or(16);
    let mut seen: BTreeSet<PathBuf> = BTreeSet::new();
    let mut candidates: Vec<(PathBuf, FoundBy)> = Vec::new();

    if let Some(dlc) = &environment.dlc {
        push_candidate(host, dlc.clone(), FoundBy::Dlc, &mut seen, &mut candidates);
    }
    collect_from_path(
        host,
        environment,
        max_candidates,
        &mut seen,
        &mut candidates,
    );
    collect_from_roots(
        host,
        &environment.roots,
        max_candidates,
        &mut seen,
        &mut candidates,
    );
    candidates
}

fn collect_from_path(
    host: &dyn Host,
    environment: &RuntimeEnvironment,
    max_candidates: usize,
    seen: &mut BTreeSet<PathBuf>,
    out: &mut Vec<(PathBuf, FoundBy)>,
) {
    let executables: &[&str] = match environment.platform {
        Platform::Unix => &["_progres"],
        Platform::Windows => &["_progres.exe", "prowin.exe", "prowin32.exe"],
    };
    let path_limit = usize::try_from(PATH_ENTRIES_MAX).unwrap_or(256);
    for dir in environment.path.iter().take(path_limit) {
        if out.len() >= max_candidates {
            break;
        }
        for name in executables {
            let candidate_exe = dir.join(name);
            if host.kind(&candidate_exe) != Kind::File {
                continue;
            }
            let resolved = host.canonical(&candidate_exe).unwrap_or(candidate_exe);
            if let Some(dlc) = dlc_from_executable(&resolved) {
                push_candidate(host, dlc, FoundBy::Path, seen, out);
            }
            break;
        }
    }
}

fn collect_from_roots(
    host: &dyn Host,
    roots: &[InstallRoot],
    max_candidates: usize,
    seen: &mut BTreeSet<PathBuf>,
    out: &mut Vec<(PathBuf, FoundBy)>,
) {
    for root in roots {
        if out.len() >= max_candidates {
            break;
        }
        match root {
            InstallRoot::Exact(dir) => {
                if host.kind(dir) == Kind::Directory {
                    push_candidate(host, dir.clone(), FoundBy::Root, seen, out);
                }
            }
            InstallRoot::Children { parent, prefixes } => {
                let Ok(listing) = host.list(parent, INSTALL_ROOT_CHILDREN_MAX) else {
                    continue;
                };
                for entry in listing.entries {
                    if out.len() >= max_candidates {
                        break;
                    }
                    if entry.kind != ListedKind::Directory {
                        continue;
                    }
                    if !matches_any_prefix(&entry.name, prefixes) {
                        continue;
                    }
                    push_candidate(host, parent.join(&entry.name), FoundBy::Root, seen, out);
                }
            }
        }
    }
}

fn matches_any_prefix(name: &str, prefixes: &[&str]) -> bool {
    if prefixes.is_empty() {
        return true;
    }
    let lower = name.to_ascii_lowercase();
    prefixes.iter().any(|prefix| lower.starts_with(prefix))
}

fn dlc_from_executable(exe: &Path) -> Option<PathBuf> {
    let bin_dir = exe.parent()?;
    let bin_name = bin_dir.file_name()?.to_str()?;
    if !bin_name.eq_ignore_ascii_case("bin") {
        return None;
    }
    bin_dir.parent().map(Path::to_path_buf)
}

fn push_candidate(
    host: &dyn Host,
    path: PathBuf,
    found_by: FoundBy,
    seen: &mut BTreeSet<PathBuf>,
    out: &mut Vec<(PathBuf, FoundBy)>,
) {
    let key = host.canonical(&path).unwrap_or_else(|| path.clone());
    if seen.insert(key) {
        out.push((path, found_by));
    }
}

fn inspect_candidate(
    host: &dyn Host,
    dlc: &Path,
    found_by: FoundBy,
    platform: Platform,
) -> Result<Installation, &'static str> {
    let version_path = dlc.join("version");
    let bytes = match host.read(&version_path, VERSION_FILE_BYTES_MAX) {
        Ok(bytes) => bytes,
        Err(ReadError::Missing) => return Err("no version file"),
        Err(ReadError::TooLarge { .. }) => return Err("version file is too large"),
        Err(ReadError::Failed(_)) => return Err("cannot read version file"),
    };
    let text = String::from_utf8(bytes).map_err(|_| "version file is not UTF-8")?;
    let (release, proversion) =
        parse_version(&text).ok_or("version file does not name an OpenEdge release")?;
    let has_sources = host.kind(&dlc.join("src")) == Kind::Directory;
    let exe_name = match platform {
        Platform::Unix => "_progres",
        Platform::Windows => "_progres.exe",
    };
    let exe_path = dlc.join("bin").join(exe_name);
    let executable = if host.kind(&exe_path) == Kind::File {
        Some(exe_path)
    } else {
        None
    };
    Ok(Installation {
        dlc: dlc.to_path_buf(),
        found_by,
        release,
        proversion,
        has_sources,
        executable,
    })
}

/// Parse the first line of an OpenEdge `$DLC/version` file into
/// `(release, proversion)`.
pub fn parse_version(text: &str) -> Option<(String, String)> {
    let first_line = text.split(['\n', '\r']).next()?.trim();
    let rest = first_line
        .strip_prefix("OpenEdge Release ")
        .or_else(|| first_line.strip_prefix("PROGRESS Version "))?;
    let release = rest.split_ascii_whitespace().next()?;
    if release.len() < 3 || release.len() > 16 {
        return None;
    }
    let proversion = split_release_to_proversion(release)?;
    assert!(release.starts_with(&proversion));
    Some((release.to_string(), proversion))
}

fn split_release_to_proversion(release: &str) -> Option<String> {
    let bytes = release.as_bytes();
    let dot = bytes.iter().position(|&b| b == b'.')?;
    let major = &release[..dot];
    if major.is_empty() || major.len() > 2 || !major.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    let after_dot = &release[dot + 1..];
    let minor_len = after_dot.bytes().take_while(u8::is_ascii_digit).count();
    if minor_len == 0 || minor_len > 2 {
        return None;
    }
    let minor = &after_dot[..minor_len];
    let tail = &after_dot[minor_len..];
    if tail.is_empty() {
        return Some(format!("{major}.{minor}"));
    }
    if let Some(after_second_dot) = tail.strip_prefix('.') {
        if after_second_dot.is_empty()
            || !after_second_dot
                .bytes()
                .all(|b| b.is_ascii_digit() || b == b'.')
            || after_second_dot.ends_with('.')
            || after_second_dot.contains("..")
        {
            return None;
        }
        return Some(format!("{major}.{minor}"));
    }
    let tail_bytes = tail.as_bytes();
    if tail_bytes[0].is_ascii_uppercase() && tail_bytes[1..].iter().all(u8::is_ascii_digit) {
        let letter = tail_bytes[0] as char;
        return Some(format!("{major}.{minor}{letter}"));
    }
    None
}

/// Whether `value` matches the `PROVERSION` grammar (`12.8`, `10.2B`, `9.1E`).
pub fn is_proversion(value: &str) -> bool {
    let Some((major, rest)) = value.split_once('.') else {
        return false;
    };
    if major.is_empty() || major.len() > 2 || !major.bytes().all(|b| b.is_ascii_digit()) {
        return false;
    }
    let minor_len = rest.bytes().take_while(u8::is_ascii_digit).count();
    if minor_len == 0 || minor_len > 2 {
        return false;
    }
    let tail = &rest[minor_len..];
    tail.is_empty() || (tail.len() == 1 && tail.as_bytes()[0].is_ascii_uppercase())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::init::host::test_host::MemoryHost;

    #[test]
    fn parse_version_handles_valid_and_invalid_lines() {
        let valid = [
            (
                "OpenEdge Release 12.8.9 as of Mon Jan  1 00:00:00 EST 2026\n",
                "12.8.9",
                "12.8",
            ),
            ("OpenEdge Release 12.8", "12.8", "12.8"),
            ("OpenEdge Release 11.7.15\r\n", "11.7.15", "11.7"),
            ("OpenEdge Release 10.2B08 as of ...", "10.2B08", "10.2B"),
            ("OpenEdge Release 10.2B  ", "10.2B", "10.2B"),
            ("PROGRESS Version 9.1E04 as of ...", "9.1E04", "9.1E"),
        ];
        for (input, release, proversion) in valid {
            assert_eq!(
                parse_version(input),
                Some((release.to_string(), proversion.to_string())),
                "input {input:?}"
            );
            assert!(is_proversion(proversion));
        }

        let invalid = [
            "",
            "OpenEdge 12.8",
            "OpenEdge Release",
            "OpenEdge Release x.y",
            "OpenEdge Release 123.4",
            "OpenEdge Release 12.8beta",
            "openedge release 12.8",
        ];
        for input in invalid {
            assert_eq!(parse_version(input), None, "input {input:?}");
        }
    }

    #[test]
    fn find_respects_order_dedup_platform_and_bounds() {
        let mut host = MemoryHost::new();
        host.add_file("/bad-dlc/readme.txt", b"none");
        host.add_file(
            "/opt/oe128/version",
            b"OpenEdge Release 12.8.9 as of 2026\n",
        );
        host.add_file("/opt/oe128/bin/_progres", b"");
        host.add_dir("/opt/oe128/src");
        host.add_file(
            "/usr/dlc122/version",
            b"OpenEdge Release 12.2.1 as of 2023\n",
        );
        host.add_file("/usr/share/version", b"OpenEdge Release 11.7\n");
        host.add_file("/custom/_progres", b"");
        host.add_link("/usr/local/bin/_progres", "/opt/oe128/bin/_progres");

        let env = RuntimeEnvironment {
            platform: Platform::Unix,
            dlc: Some(PathBuf::from("/bad-dlc")),
            path: vec![PathBuf::from("/custom"), PathBuf::from("/usr/local/bin")],
            roots: vec![
                InstallRoot::Exact(PathBuf::from("/opt/oe128")),
                InstallRoot::Children {
                    parent: PathBuf::from("/usr"),
                    prefixes: &["dlc"],
                },
            ],
        };
        let found = find(&host, &env);
        assert_eq!(found.rejected.len(), 1);
        assert_eq!(found.rejected[0].0, PathBuf::from("/bad-dlc"));
        assert_eq!(found.installations.len(), 2);
        assert_eq!(found.installations[0].dlc, PathBuf::from("/opt/oe128"));
        assert_eq!(found.installations[0].found_by, FoundBy::Path);
        assert!(found.installations[0].has_sources);
        assert_eq!(
            found.installations[0].executable,
            Some(PathBuf::from("/opt/oe128/bin/_progres"))
        );
        assert_eq!(found.installations[1].dlc, PathBuf::from("/usr/dlc122"));
        assert_eq!(found.installations[1].found_by, FoundBy::Root);
    }

    #[test]
    fn find_handles_windows_and_installation_limit() {
        // Windows finds prowin.exe and ignores Unix _progres.
        let mut win_host = MemoryHost::new();
        win_host.add_file("/win-oe/version", b"OpenEdge Release 12.8\n");
        win_host.add_file("/win-oe/bin/prowin.exe", b"");
        let win_env = RuntimeEnvironment {
            platform: Platform::Windows,
            dlc: None,
            path: vec![PathBuf::from("/win-oe/bin")],
            roots: Vec::new(),
        };
        let win_found = find(&win_host, &win_env);
        assert_eq!(win_found.installations.len(), 1);
        assert_eq!(win_found.installations[0].proversion, "12.8");
        assert!(win_found.installations[0].executable.is_none());

        // Caps at INSTALLATIONS_MAX (16).
        let mut many_host = MemoryHost::new();
        let mut many_roots = Vec::new();
        for i in 0..18 {
            let dir = PathBuf::from(format!("/oe/{i:02}"));
            many_host.add_file(dir.join("version"), b"OpenEdge Release 12.8\n");
            many_roots.push(InstallRoot::Exact(dir));
        }
        let many_found = find(
            &many_host,
            &RuntimeEnvironment {
                platform: Platform::Unix,
                dlc: None,
                path: Vec::new(),
                roots: many_roots,
            },
        );
        assert_eq!(
            many_found.installations.len(),
            usize::try_from(INSTALLATIONS_MAX).unwrap()
        );
    }

    #[test]
    fn default_roots_lists_unix_and_windows_locations() {
        let unix = default_roots(Platform::Unix, &|_| None);
        assert!(unix.contains(&InstallRoot::Exact(PathBuf::from("/usr/dlc"))));

        let win_both = default_roots(Platform::Windows, &|name| match name {
            "SystemDrive" => Some(OsString::from("D:")),
            "ProgramFiles" => Some(OsString::from(r"D:\Program Files")),
            "ProgramFiles(x86)" => Some(OsString::from(r"D:\Program Files (x86)")),
            _ => None,
        });
        assert!(win_both.contains(&InstallRoot::Exact(PathBuf::from(r"D:\Progress\OpenEdge"))));
        assert_eq!(win_both.len(), 6);

        let win_no_x86 = default_roots(Platform::Windows, &|name| match name {
            "ProgramFiles" => Some(OsString::from(r"C:\Program Files")),
            _ => None,
        });
        assert_eq!(win_no_x86.len(), 5);
    }
}
