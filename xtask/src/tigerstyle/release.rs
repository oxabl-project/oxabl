//! The clippy release that counts. A newer release has findings that an older one lacks (a std
//! type gains `#[must_use]`, a lint sees more), so an older clippy cannot say what the counts
//! are: it would fail a clean branch, or write down a count that CI does not have.

use std::fmt;
use std::path::Path;
use std::process::Command;

/// The line of the ratchet file that names the release of its counts.
const PREFIX: &str = "# clippy: ";

/// A clippy release, such as `0.1.99` for the clippy of Rust 1.99.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Release([u32; 3]);

impl fmt::Display for Release {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let [major, minor, patch] = self.0;
        write!(formatter, "{major}.{minor}.{patch}")
    }
}

impl Release {
    fn parse(text: &str) -> Option<Release> {
        let mut parts = text.split('.').map(|part| part.parse::<u32>().ok());
        let release = Release([parts.next()??, parts.next()??, parts.next()??]);
        parts.next().is_none().then_some(release)
    }

    pub(super) fn header(self) -> String {
        format!("{PREFIX}{self}\n")
    }

    /// An error when this release is older than the one that counted the ratchet file.
    pub(super) fn require_at_least(self, recorded: Release) -> Result<(), String> {
        if self >= recorded {
            return Ok(());
        }
        Err(format!(
            "cannot establish the counts: the ratchet file was counted with clippy {recorded}, and \
             this is clippy {self}, which lacks findings of the newer release.\n\
             Run `rustup update stable`, then `cargo +stable xtask tigerstyle`.\n"
        ))
    }
}

/// The release of the clippy that `cargo clippy` runs in `root`.
pub(super) fn running(root: &Path) -> Result<Release, String> {
    let output = Command::new("cargo")
        .current_dir(root)
        .args(["clippy", "--version"])
        .output()
        .map_err(|err| format!("cannot establish the counts: `cargo clippy --version`: {err}\n"))?;
    let text = String::from_utf8_lossy(&output.stdout);
    let release = text.split_whitespace().nth(1).and_then(Release::parse);
    match release {
        Some(release) if output.status.success() => Ok(release),
        _ => Err(format!(
            "cannot establish the counts: `cargo clippy --version` gave no release ({}):\n{text}{}\n",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        )),
    }
}

/// The release that the ratchet text names, `None` when it names none.
pub(super) fn recorded(ratchet: &str) -> Result<Option<Release>, String> {
    let Some(value) = ratchet.lines().find_map(|line| line.strip_prefix(PREFIX)) else {
        return Ok(None);
    };
    match Release::parse(value.trim()) {
        Some(release) => Ok(Some(release)),
        None => Err(format!(
            "cannot establish the counts: `{value}` is not a clippy release\n"
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn releases_are_ordered_by_number_and_not_by_text() {
        let older = Release::parse("0.1.99").expect("a release");
        let newer = Release::parse("0.1.100").expect("a release");
        assert!(older < newer);
        assert!(older.require_at_least(newer).is_err());
        assert!(newer.require_at_least(newer).is_ok());
        assert_eq!(newer.to_string(), "0.1.100");
        for text in ["", "0.1", "0.1.x", "0.1.99.1"] {
            assert_eq!(Release::parse(text), None, "{text}");
        }
        assert!(recorded("# clippy: soon\n").is_err());
        assert_eq!(recorded("# TigerStyle\n"), Ok(None));
    }
}
