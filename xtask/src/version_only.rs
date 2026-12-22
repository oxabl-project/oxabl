//! `cargo xtask ci --is-version-only [--base REF]`: does the diff only bump versions?
//!
//! A release pull request changes version numbers and changelogs and nothing else. Its code is
//! the code of the base, so the lint jobs are enough. The decision reads the content of the
//! diff, never the name of a branch, and it fails closed: any doubt is "not version-only".
//!
//! A diff is version-only when every changed file is a `CHANGELOG.md`, the Release Please
//! manifest, a `Cargo.toml`, `Cargo.lock` or `package.json`, and every changed line of the last
//! three is a version line (see `Kind`). Release Please adds the `CHANGELOG.md` of a crate at
//! its first release, so a new changelog is allowed. An empty diff, any other file that is added,
//! a file that is deleted, renamed, binary or has a mode change, an untracked file and any git
//! error are not version-only.

use std::path::Path;
use std::process::Command;

const MANIFEST: &str = ".release-please-manifest.json";
const SCHEMA_URL_HEAD: &str =
    "\"url\": \"https://github.com/oxabl-project/oxabl/releases/download/oxabl-v";
const SCHEMA_URL_TAIL: &str = "/oxabl.schema.json\"";
/// The bound on the lines that one run reads.
const LINES_MAX: usize = 2_000_000;

/// What a file may change.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// Any text: a changelog or the manifest.
    Free,
    CargoToml,
    CargoLock,
    PackageJson,
}

fn kind_of(path: &str) -> Option<Kind> {
    let name = path.rsplit('/').next().unwrap_or(path);
    match name {
        "CHANGELOG.md" => Some(Kind::Free),
        MANIFEST if path == MANIFEST => Some(Kind::Free),
        "Cargo.toml" => Some(Kind::CargoToml),
        "Cargo.lock" => Some(Kind::CargoLock),
        "package.json" if path == "clients/vscode/package.json" => Some(Kind::PackageJson),
        _ => None,
    }
}

/// True when the diff between the merge base of `base` and `HEAD` (with the working tree) only
/// bumps versions.
pub fn is_version_only(root: &Path, base: &str) -> Result<bool, String> {
    let git = |args: &[&str]| -> Result<String, String> {
        let output = Command::new("git")
            .args(args)
            .current_dir(root)
            .output()
            .map_err(|error| format!("cannot run git: {error}"))?;
        if !output.status.success() {
            return Err(format!(
                "git {} failed: {}",
                args.join(" "),
                String::from_utf8_lossy(&output.stderr).trim()
            ));
        }
        String::from_utf8(output.stdout).map_err(|_| "git printed bytes that are not UTF-8".into())
    };
    let merge_base = git(&["merge-base", base, "HEAD"])?;
    let merge_base = merge_base.trim();
    if merge_base.is_empty() {
        return Err(format!("no merge base of {base} and HEAD"));
    }
    if !git(&["ls-files", "--others", "--exclude-standard"])?
        .trim()
        .is_empty()
    {
        return Ok(false);
    }
    let diff = git(&[
        "diff",
        "--unified=0",
        "--no-renames",
        "--no-color",
        "--no-ext-diff",
        "--src-prefix=a/",
        "--dst-prefix=b/",
        merge_base,
    ])?;
    Ok(judge(&diff, |path| {
        std::fs::read_to_string(root.join(path)).ok()
    }))
}

/// The pure decision over the text of `git diff --unified=0`. `read` gives the new text of a
/// file, to find the section of a line.
fn judge(diff: &str, read: impl Fn(&str) -> Option<String>) -> bool {
    let mut files = 0_usize;
    let mut path = String::new();
    let mut new_changelog = false;
    let mut in_hunk = false;
    let mut hunk = Hunk::default();
    for (count, line) in diff.lines().enumerate() {
        if count > LINES_MAX {
            return false;
        }
        if let Some(rest) = line.strip_prefix("diff --git a/") {
            if in_hunk && !hunk.ok(&path, &read) {
                return false;
            }
            in_hunk = false;
            let Some(same) = same_path(rest) else {
                return false;
            };
            if kind_of(same).is_none() {
                return false;
            }
            path = same.to_owned();
            new_changelog = false;
            files += 1;
        } else if let Some(header) = line.strip_prefix("@@ ") {
            if in_hunk && !hunk.ok(&path, &read) {
                return false;
            }
            let Some(start) = new_start(header) else {
                return false;
            };
            hunk = Hunk {
                start,
                ..Hunk::default()
            };
            in_hunk = true;
        } else if in_hunk {
            if let Some(text) = line.strip_prefix('-') {
                hunk.removed.push(text.to_owned());
            } else if let Some(text) = line.strip_prefix('+') {
                hunk.added.push(text.to_owned());
            } else {
                return false;
            }
        } else if line == "new file mode 100644" && is_changelog(&path) {
            new_changelog = true;
        } else if !(line.starts_with("index ")
            || line.starts_with("--- a/")
            || (new_changelog && line == "--- /dev/null")
            || line.starts_with("+++ b/"))
        {
            // A new or deleted file, a mode change, a binary file, a rename.
            return false;
        }
    }
    if in_hunk && !hunk.ok(&path, &read) {
        return false;
    }
    files > 0
}

fn is_changelog(path: &str) -> bool {
    path.rsplit('/').next() == Some("CHANGELOG.md")
}

/// `X b/X` is the rest of a `diff --git a/X b/X` line; a rename or a copy differs.
fn same_path(rest: &str) -> Option<&str> {
    let length = rest.len().checked_sub(3)?;
    if length % 2 != 0 {
        return None;
    }
    let half = length / 2;
    let (old, tail) = (rest.get(..half)?, rest.get(half..)?);
    let new = tail.strip_prefix(" b/")?;
    (old == new).then_some(old)
}

/// The first line of the new side of a hunk header `-a,b +c,d @@`.
fn new_start(header: &str) -> Option<usize> {
    let plus = header.split(' ').find(|part| part.starts_with('+'))?;
    let digits = plus.strip_prefix('+')?.split(',').next()?;
    digits.parse().ok()
}

#[derive(Default)]
struct Hunk {
    start: usize,
    removed: Vec<String>,
    added: Vec<String>,
}

impl Hunk {
    /// The removed and added lines pair in order, and each pair is a version bump.
    fn ok(&self, path: &str, read: &impl Fn(&str) -> Option<String>) -> bool {
        let Some(kind) = kind_of(path) else {
            return false;
        };
        if kind == Kind::Free {
            return true;
        }
        if self.removed.len() != self.added.len() || self.added.is_empty() {
            return false;
        }
        let Some(text) = read(path) else {
            return false;
        };
        let lines: Vec<&str> = text.lines().collect();
        for (index, (old, new)) in self.removed.iter().zip(&self.added).enumerate() {
            let at = self.start + index;
            if at == 0 || at > lines.len() || lines[at - 1] != new {
                return false;
            }
            let good = match kind {
                Kind::CargoToml => cargo_toml_pair(old, new, &lines, at - 1),
                Kind::CargoLock => cargo_lock_pair(old, new, &lines, at - 1),
                Kind::PackageJson => package_json_pair(old, new),
                Kind::Free => true,
            };
            if !good {
                return false;
            }
        }
        true
    }
}

/// `line` with the version between its first `key` and the next `end` replaced by `@`.
fn mask(line: &str, key: &str, end: char) -> Option<String> {
    let start = line.find(key)? + key.len();
    let end = start + line.get(start..)?.find(end)?;
    let value = line.get(start..end)?;
    let semver = !value.is_empty()
        && value.as_bytes()[0].is_ascii_digit()
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'-' | b'+'));
    semver.then(|| format!("{}@{}", &line[..start], &line[end..]))
}

fn same_but_version(old: &str, new: &str, key: &str, end: char) -> Option<String> {
    let (old, new) = (mask(old, key, end)?, mask(new, key, end)?);
    (old == new).then_some(new)
}

/// The version of the extension, or that of the `oxabl` release whose `oxabl.schema.json` the
/// `tomlValidation` entry names: Release Please writes both.
fn package_json_pair(old: &str, new: &str) -> bool {
    same_but_version(old, new, "\"version\": \"", '"')
        .is_some_and(|masked| masked.trim() == "\"version\": \"@\",")
        || same_but_version(old, new, SCHEMA_URL_HEAD, '/')
            .is_some_and(|masked| masked.trim() == format!("{SCHEMA_URL_HEAD}@{SCHEMA_URL_TAIL}"))
}

fn cargo_toml_pair(old: &str, new: &str, lines: &[&str], index: usize) -> bool {
    let Some(masked) = same_but_version(old, new, "version = \"", '"') else {
        return false;
    };
    if masked.trim() == "version = \"@\"" {
        return matches!(
            section_above(lines, index, "["),
            Some("[package]" | "[workspace.package]")
        );
    }
    // A dependency on a crate of this workspace; any other dependency is not a bump of ours.
    masked.contains("path = \"")
}

fn cargo_lock_pair(old: &str, new: &str, lines: &[&str], index: usize) -> bool {
    let Some(masked) = same_but_version(old, new, "version = \"", '"') else {
        return false;
    };
    if masked != "version = \"@\"" {
        return false;
    }
    // A package of the workspace has no `source`; a registry or git package is not ours.
    if section_above(lines, index, "[[package]]") != Some("[[package]]") {
        return false;
    }
    let block_start = lines[..index]
        .iter()
        .rposition(|line| *line == "[[package]]")
        .unwrap_or(index);
    lines[block_start..]
        .iter()
        .skip(1)
        .take_while(|line| !line.trim().is_empty() && !line.starts_with("[["))
        .all(|line| !line.starts_with("source ="))
}

/// The nearest line above `index` that starts a section (starts with `opening`).
fn section_above<'a>(lines: &[&'a str], index: usize, opening: &str) -> Option<&'a str> {
    lines[..index]
        .iter()
        .rev()
        .find(|line| line.starts_with('['))
        .copied()
        .filter(|line| line.starts_with(opening))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_path_must_be_the_same_on_both_sides() {
        assert_eq!(same_path("a/b.toml b/a/b.toml"), Some("a/b.toml"));
        assert_eq!(same_path("a.toml b/c.toml"), None);
        assert_eq!(same_path(""), None);
    }

    #[test]
    fn a_hunk_header_gives_its_new_start() {
        assert_eq!(new_start("-3 +3 @@"), Some(3));
        assert_eq!(new_start("-3,0 +4,2 @@ context"), Some(4));
        assert_eq!(new_start("-3 @@"), None);
    }

    #[test]
    fn a_version_is_masked_only_when_it_is_a_semver() {
        assert_eq!(
            mask("a = { version = \"1.2.3-rc.1\" }", "version = \"", '"').as_deref(),
            Some("a = { version = \"@\" }")
        );
        assert_eq!(mask("version = \"*\"", "version = \"", '"'), None);
        assert_eq!(mask("version = 4", "version = \"", '"'), None);
    }
}
