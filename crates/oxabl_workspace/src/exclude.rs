//! The glob lists that keep files out of a workspace: the `[workspace.sources]`
//! `exclude` patterns, and the `[build]` `exclude` patterns that share their
//! meaning.
//!
//! A pattern is relative to the workspace root and written with `/`. `*` stays
//! inside one directory, `**` crosses directories, and a pattern that matches a
//! directory excludes every file under it. The matcher tests every prefix of a
//! path, so `generated` excludes `generated/a.p` and `a/generated/b.cls` is
//! excluded by `a/generated`.

use std::path::{Component, Path};

use glob::{MatchOptions, Pattern};

const OPTIONS: MatchOptions = MatchOptions {
    case_sensitive: true,
    require_literal_separator: true,
    require_literal_leading_dot: false,
};

/// Compiled exclude globs. A pattern that matches a directory excludes every
/// file under it.
#[derive(Debug, Clone, Default, Hash)]
pub struct Excludes {
    patterns: Vec<Pattern>,
}

impl Excludes {
    /// Compile `patterns` for `[workspace.sources].exclude`.
    pub fn new(patterns: &[String]) -> Result<Self, String> {
        Self::new_for("[workspace.sources].exclude", patterns)
    }

    /// Compile `patterns`, each relative to the workspace root. `table` names
    /// the configuration key in the error, so a caller that combines two lists
    /// can say which one held the bad pattern.
    pub fn new_for(table: &str, patterns: &[String]) -> Result<Self, String> {
        let patterns = patterns
            .iter()
            .map(|pattern| Self::compile(table, pattern))
            .collect::<Result<_, _>>()?;
        Ok(Excludes { patterns })
    }

    /// Compile `patterns`, dropping each one that is not a glob and reporting
    /// it through `rejected`. The rest still applies.
    pub fn new_lenient(table: &str, patterns: &[String], mut rejected: impl FnMut(String)) -> Self {
        let mut compiled = Vec::new();
        for pattern in patterns {
            match Self::compile(table, pattern) {
                Ok(pattern) => compiled.push(pattern),
                Err(message) => rejected(message),
            }
        }
        Excludes { patterns: compiled }
    }

    fn compile(table: &str, pattern: &str) -> Result<Pattern, String> {
        Pattern::new(pattern.trim_start_matches("./"))
            .map_err(|e| format!("{table}: `{pattern}` is not a glob: {e}"))
    }

    /// Whether the root-relative, `/`-separated path `path` is excluded.
    pub fn excludes(&self, path: &str) -> bool {
        if self.patterns.is_empty() {
            return false;
        }
        let mut end = 0;
        for part in path.split('/') {
            end += part.len();
            let prefix = &path[..end];
            if self
                .patterns
                .iter()
                .any(|pattern| pattern.matches_with(prefix, OPTIONS))
            {
                return true;
            }
            end += 1;
        }
        false
    }

    /// Whether `path`, a file below the workspace `root`, is excluded.
    ///
    /// A path outside the root is not matched: the patterns are relative to
    /// the root and say nothing about a file elsewhere.
    pub fn excludes_path(&self, root: &Path, path: &Path) -> bool {
        if self.patterns.is_empty() {
            return false;
        }
        match relative_to_root(root, path) {
            Some(relative) => self.excludes(&slashes(&relative)),
            None => false,
        }
    }

    /// The patterns of `self` and `other`, as one list.
    pub fn merged(&self, other: &Excludes) -> Excludes {
        let mut patterns = self.patterns.clone();
        patterns.extend(other.patterns.iter().cloned());
        Excludes { patterns }
    }

    /// Whether no pattern is configured.
    pub fn is_empty(&self) -> bool {
        self.patterns.is_empty()
    }

    /// How many patterns are configured.
    pub fn len(&self) -> usize {
        self.patterns.len()
    }
}

/// `path` relative to `root`, written with `/` separators. A path that is not
/// below `root` keeps its own spelling, which starts with `/` or a drive and so
/// cannot be matched by a root-relative pattern.
pub fn relative_path(root: &Path, path: &Path) -> String {
    match relative_to_root(root, path) {
        Some(relative) => slashes(&relative),
        None => {
            let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
            slashes(&absolute)
        }
    }
}

/// `path` below `root`, or `None` when it is not below it. One side may be
/// absolute and the other relative, so both are made absolute before the
/// second attempt.
fn relative_to_root(root: &Path, path: &Path) -> Option<std::path::PathBuf> {
    if let Ok(relative) = path.strip_prefix(root) {
        return Some(relative.to_path_buf());
    }
    let absolute_root = std::path::absolute(root).unwrap_or_else(|_| root.to_path_buf());
    let absolute_path = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
    absolute_path
        .strip_prefix(&absolute_root)
        .ok()
        .map(Path::to_path_buf)
}

fn slashes(path: &Path) -> String {
    let mut out = String::new();
    for component in path.components() {
        let part = match component {
            Component::CurDir => continue,
            Component::ParentDir => "..",
            Component::RootDir => {
                out.push('/');
                continue;
            }
            Component::Prefix(prefix) => {
                out.push_str(&prefix.as_os_str().to_string_lossy());
                continue;
            }
            Component::Normal(part) => &part.to_string_lossy(),
        };
        if !out.is_empty() && !out.ends_with('/') {
            out.push('/');
        }
        out.push_str(part);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn patterns(list: &[&str]) -> Vec<String> {
        list.iter().map(|pattern| (*pattern).to_string()).collect()
    }

    #[test]
    fn a_pattern_matches_a_file_and_every_path_below_a_directory() {
        let excludes =
            Excludes::new(&patterns(&["generated", "src/legacy", "**/templates"])).unwrap();
        assert!(excludes.excludes("generated"));
        assert!(excludes.excludes("generated/a.p"));
        assert!(excludes.excludes("src/legacy/old.p"));
        assert!(excludes.excludes("src/templates/Thing.cls"));
        assert!(excludes.excludes("deep/templates/Thing.cls"));
        assert!(!excludes.excludes("src/generated-code/a.p"));
        assert!(!excludes.excludes("src/main.p"));
    }

    #[test]
    fn a_pattern_does_not_cross_a_separator_without_two_stars() {
        let excludes = Excludes::new(&patterns(&["gen/*.p"])).unwrap();
        assert!(excludes.excludes("gen/a.p"));
        assert!(!excludes.excludes("gen/deep/a.p"));
        let excludes = Excludes::new(&patterns(&["gen/**"])).unwrap();
        assert!(excludes.excludes("gen/deep/a.p"));
    }

    #[test]
    fn an_invalid_pattern_names_its_table_and_the_lenient_form_keeps_the_rest() {
        let error = Excludes::new_for("[build].exclude", &patterns(&["a/["]))
            .err()
            .unwrap();
        assert!(error.contains("[build].exclude"), "{error}");
        assert!(error.contains("a/["), "{error}");

        let mut rejected = Vec::new();
        let excludes = Excludes::new_lenient(
            "[workspace.sources].exclude",
            &patterns(&["a/[", "generated"]),
            |message| rejected.push(message),
        );
        assert_eq!(rejected.len(), 1, "{rejected:?}");
        assert!(excludes.excludes("generated/a.p"));
        assert!(!excludes.excludes("other/a.p"));
    }

    #[test]
    fn a_path_below_the_root_is_matched_relative_to_it() {
        let root = Path::new("/work/app");
        let excludes = Excludes::new(&patterns(&["**/templates"])).unwrap();
        assert!(excludes.excludes_path(root, Path::new("/work/app/src/templates/T.cls")));
        assert!(!excludes.excludes_path(root, Path::new("/work/app/src/app/T.cls")));
        assert_eq!(
            relative_path(root, Path::new("/work/app/src/a.p")),
            "src/a.p"
        );
        assert_eq!(relative_path(Path::new("src"), Path::new("src/a.p")), "a.p");

        // A pattern is relative to the root. A file elsewhere is not matched
        // even by `*`, which would match the empty first component of an
        // absolute path.
        let all = Excludes::new(&patterns(&["*"])).unwrap();
        assert!(!all.excludes_path(root, Path::new("/elsewhere/a.p")));
        assert!(all.excludes_path(root, Path::new("/work/app/a.p")));
    }
}
