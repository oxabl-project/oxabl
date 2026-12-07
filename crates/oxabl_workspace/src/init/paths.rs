//! Path classification, Ant-pattern to oxabl-glob conversion, and order-
//! preserving list deduplication shared by all `oxabl init` importers.

use glob::Pattern;

use crate::exclude::Excludes;

use super::{Entry, PATTERNS_PER_ENTRY_MAX, TEXT_BYTES_MAX};

/// Which foreign project file format supplies the raw path string.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Dialect {
    Json,
    Propath,
}

/// Where the imported file sits relative to the project directory `DIR`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum BasePlacement {
    /// At `DIR` (`""`) or below `DIR` (a `/`-separated relative prefix).
    Prefix(String),
    /// Outside `DIR`: relative paths in the file do not stay below `DIR`.
    OutsideRoot,
}

/// Result of classifying one raw path from a foreign project file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PathClass {
    /// Below the project, or `$DLC` / `$DLC/...`: safe as an active entry.
    Portable(String),
    /// Absolute, or leaves the project via `..`: rendered as a comment.
    Outside(String),
    /// Unusable path, with a static reason for the report.
    Rejected(&'static str),
}

/// Classify a raw path string from `openedge-project.json` or `.propath`.
pub(crate) fn classify(raw: &str, dialect: Dialect, placement: &BasePlacement) -> PathClass {
    let trimmed = raw.trim_ascii();
    if trimmed.is_empty() {
        return PathClass::Rejected("an empty path");
    }
    if u64::try_from(trimmed.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX {
        return PathClass::Rejected("longer than 1024 bytes");
    }
    if trimmed.chars().any(char::is_control) {
        return PathClass::Rejected("a control character");
    }
    let slashed = trimmed.replace('\\', "/");
    let (substituted, is_dlc) = match substitute_leading_variable(&slashed, dialect) {
        Ok(value) => value,
        Err(reason) => return PathClass::Rejected(reason),
    };
    if has_unknown_variable(&substituted) {
        return PathClass::Rejected("an unknown variable");
    }
    if is_dlc {
        let rest = substituted.strip_prefix("$DLC").unwrap_or("");
        return classify_dlc(rest);
    }
    if is_absolute_path(&substituted) {
        return PathClass::Outside(substituted);
    }
    classify_relative(&substituted, placement)
}

fn substitute_leading_variable(
    path: &str,
    dialect: Dialect,
) -> Result<(String, bool), &'static str> {
    match dialect {
        Dialect::Json => {
            if let Some(rest) = path.strip_prefix("${DLC}") {
                return check_dlc_tail(rest).map(|s| (s, true));
            }
            if let Some(rest) = path.strip_prefix("$DLC") {
                return check_dlc_tail(rest).map(|s| (s, true));
            }
            Ok((path.to_string(), false))
        }
        Dialect::Propath => {
            if let Some(rest) = path.strip_prefix("@{DLC}") {
                return check_dlc_tail(rest).map(|s| (s, true));
            }
            if let Some(rest) = path.strip_prefix("@{ROOT}") {
                if rest.is_empty() {
                    return Ok((".".to_string(), false));
                }
                if let Some(after_slash) = rest.strip_prefix('/') {
                    return Ok((after_slash.to_string(), false));
                }
                return Err("an unknown variable");
            }
            if path.starts_with("@{WORK}") {
                return Err("the PDSOE working directory is specific to one machine");
            }
            Ok((path.to_string(), false))
        }
    }
}

fn check_dlc_tail(rest: &str) -> Result<String, &'static str> {
    if rest.is_empty() || rest.starts_with('/') {
        Ok(format!("$DLC{rest}"))
    } else {
        Err("text after the DLC variable")
    }
}

fn has_unknown_variable(path: &str) -> bool {
    if path.contains("${") || path.contains("@{") {
        return true;
    }
    if let Some(rest) = path.strip_prefix('%') {
        if let Some(end) = rest.find('%') {
            return end > 0;
        }
    }
    false
}

fn classify_dlc(rest: &str) -> PathClass {
    let mut parts: Vec<&str> = Vec::new();
    for part in rest.split('/') {
        if part.is_empty() || part == "." {
            continue;
        }
        if part == ".." {
            return PathClass::Rejected("`..` below $DLC");
        }
        parts.push(part);
    }
    let result = if parts.is_empty() {
        "$DLC".to_string()
    } else {
        format!("$DLC/{}", parts.join("/"))
    };
    if u64::try_from(result.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX {
        return PathClass::Rejected("longer than 1024 bytes");
    }
    assert_portable_invariants(&result);
    PathClass::Portable(result)
}

pub(crate) fn is_absolute_path(path: &str) -> bool {
    if path.starts_with('/') {
        return true;
    }
    let bytes = path.as_bytes();
    bytes.len() >= 2 && bytes[0].is_ascii_alphabetic() && bytes[1] == b':'
}

fn classify_relative(path: &str, placement: &BasePlacement) -> PathClass {
    let prefix = match placement {
        BasePlacement::Prefix(prefix) => prefix.as_str(),
        BasePlacement::OutsideRoot => return PathClass::Outside(path.to_string()),
    };
    let joined = if prefix.is_empty() {
        path.to_string()
    } else {
        format!("{prefix}/{path}")
    };
    let mut parts: Vec<&str> = Vec::new();
    for part in joined.split('/') {
        if part.is_empty() || part == "." {
            continue;
        }
        if part == ".." {
            if parts.pop().is_none() {
                return PathClass::Outside(path.to_string());
            }
        } else {
            parts.push(part);
        }
    }
    let result = if parts.is_empty() {
        ".".to_string()
    } else {
        parts.join("/")
    };
    if u64::try_from(result.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX {
        return PathClass::Rejected("longer than 1024 bytes");
    }
    if result.chars().any(char::is_control) {
        return PathClass::Rejected("a control character");
    }
    if result.contains('\\') {
        return PathClass::Rejected("a backslash in the base path");
    }
    if is_absolute_path(&result) {
        return PathClass::Outside(result);
    }
    if is_dlc_path(&result) || result.starts_with("$LIB:") {
        return PathClass::Rejected("a name that oxabl reads as a variable");
    }
    assert_portable_invariants(&result);
    PathClass::Portable(result)
}

fn assert_portable_invariants(value: &str) {
    assert!(!value.contains('\\'));
    assert!(u64::try_from(value.len()).unwrap_or(u64::MAX) <= TEXT_BYTES_MAX);
    if value != "." && !value.starts_with("$DLC") {
        assert!(!is_absolute_path(value));
        assert!(!value.starts_with("$LIB:"));
        for part in value.split('/') {
            assert!(!part.is_empty());
            assert!(part != ".");
            assert!(part != "..");
        }
    }
}

/// Whether a directory or relative file path discovered by the plain scan can
/// safely be emitted as an active portable entry in `oxabl.toml`.
pub(crate) fn is_usable_scan_path(path: &str) -> bool {
    !(path.is_empty()
        || u64::try_from(path.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX
        || path.chars().any(char::is_control)
        || path.contains('\\')
        || is_absolute_path(path)
        || is_dlc_path(path)
        || path.starts_with("$LIB:"))
}

/// Convert Ant-style exclude patterns separated by `separator` into oxabl
/// globs anchored under `base`.
///
/// Returns `Err(count)` when the pattern count exceeds `PATTERNS_PER_ENTRY_MAX`.
pub(crate) fn exclude_globs(
    base: &str,
    patterns: &str,
    separator: char,
) -> Result<(Vec<String>, Vec<String>), u32> {
    let mut accepted = Vec::new();
    let mut refused = Vec::new();
    let mut seen: u32 = 0;
    for raw in patterns.split(separator) {
        let trimmed = raw.trim_ascii();
        if trimmed.is_empty() {
            continue;
        }
        seen = seen.saturating_add(1);
        if seen > PATTERNS_PER_ENTRY_MAX {
            return Err(seen);
        }
        if u64::try_from(trimmed.len()).unwrap_or(u64::MAX) > TEXT_BYTES_MAX
            || trimmed.chars().any(char::is_control)
        {
            refused.push(trimmed.to_string());
            continue;
        }
        let glob = normalize_ant_pattern(base, trimmed);
        if u64::try_from(glob.len()).unwrap_or(u64::MAX) <= TEXT_BYTES_MAX
            && Excludes::new(std::slice::from_ref(&glob)).is_ok()
        {
            accepted.push(glob);
        } else {
            refused.push(trimmed.to_string());
        }
    }
    Ok((accepted, refused))
}

fn normalize_ant_pattern(base: &str, raw: &str) -> String {
    let slashed = raw.replace('\\', "/");
    let trimmed = slashed.trim_start_matches('/');
    let mut pattern = trimmed.to_string();
    if pattern.ends_with('/') {
        pattern.push_str("**");
    }
    if base.is_empty() || base == "." {
        pattern
    } else {
        format!("{}/{pattern}", Pattern::escape(base))
    }
}

/// Insert an entry into `list`, preserving first-seen order. An active entry
/// supersedes an earlier commented entry with the same value.
pub(crate) fn push_entry_unique(list: &mut Vec<Entry>, entry: Entry) {
    if let Some(existing) = list.iter_mut().find(|item| item.value == entry.value) {
        if !existing.active && entry.active {
            *existing = entry;
        }
        return;
    }
    list.push(entry);
}

/// Insert a string into `list` if not already present (byte-for-byte).
pub(crate) fn push_string_unique(list: &mut Vec<String>, value: String) {
    if !list.iter().any(|item| item == &value) {
        list.push(value);
    }
}

/// Whether `path` ends with `.pl` (ASCII case-insensitive), safe on non-ASCII text.
pub(crate) fn is_procedure_library(path: &str) -> bool {
    let bytes = path.as_bytes();
    bytes.len() >= 3 && bytes[bytes.len() - 3..].eq_ignore_ascii_case(b".pl")
}

/// Whether `path` is `$DLC` or starts with `$DLC/`.
pub(crate) fn is_dlc_path(path: &str) -> bool {
    path == "$DLC" || path.starts_with("$DLC/")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn root_prefix() -> BasePlacement {
        BasePlacement::Prefix(String::new())
    }

    #[test]
    fn classify_portable_paths() {
        let cases = [
            ("src", Dialect::Json, "src"),
            ("./src/", Dialect::Json, "src"),
            (r"src\app", Dialect::Json, "src/app"),
            ("a/./b/../c", Dialect::Json, "a/c"),
            (".", Dialect::Json, "."),
            ("${DLC}/tty", Dialect::Json, "$DLC/tty"),
            ("$DLC", Dialect::Json, "$DLC"),
            (r"${DLC}\src", Dialect::Json, "$DLC/src"),
            (r"@{ROOT}\src", Dialect::Propath, "src"),
            ("@{ROOT}", Dialect::Propath, "."),
            ("@{DLC}/gui", Dialect::Propath, "$DLC/gui"),
            ("src/données", Dialect::Json, "src/données"),
        ];
        for (raw, dialect, expected) in cases {
            assert_eq!(
                classify(raw, dialect, &root_prefix()),
                PathClass::Portable(expected.to_string()),
                "input {raw:?}"
            );
        }
    }

    #[test]
    fn classify_outside_paths() {
        let cases = [
            ("/opt/x", "/opt/x"),
            (r"C:\x", "C:/x"),
            ("c:/x", "c:/x"),
            ("./c:x", "c:x"),
            (r"\\server\share", "//server/share"),
            ("../x", "../x"),
            ("a/../../x", "a/../../x"),
        ];
        for (raw, expected) in cases {
            assert_eq!(
                classify(raw, Dialect::Json, &root_prefix()),
                PathClass::Outside(expected.to_string()),
                "input {raw:?}"
            );
        }
        assert_eq!(
            classify("src", Dialect::Json, &BasePlacement::OutsideRoot),
            PathClass::Outside("src".to_string())
        );
        assert_eq!(
            classify("${DLC}/src", Dialect::Json, &BasePlacement::OutsideRoot),
            PathClass::Portable("$DLC/src".to_string())
        );
    }

    #[test]
    fn classify_rejected_paths_variables_and_length_border() {
        let rejected = [
            ("", Dialect::Json),
            ("   ", Dialect::Json),
            ("a\nb", Dialect::Json),
            ("${FOO}/x", Dialect::Json),
            ("${DLC}x", Dialect::Json),
            ("$DLC/../x", Dialect::Json),
            ("./$DLC/x", Dialect::Json),
            ("$LIB:foo", Dialect::Json),
            ("./$LIB:foo", Dialect::Json),
            ("@{WORK}", Dialect::Propath),
            ("$DLC/x", Dialect::Propath),
            ("a/${DLC}", Dialect::Json),
            ("%USERPROFILE%/x", Dialect::Json),
        ];
        for (raw, dialect) in rejected {
            assert!(
                matches!(
                    classify(raw, dialect, &root_prefix()),
                    PathClass::Rejected(_)
                ),
                "expected Rejected for {raw:?}"
            );
        }

        let max_len = "a".repeat(usize::try_from(TEXT_BYTES_MAX).unwrap());
        assert_eq!(
            classify(&max_len, Dialect::Json, &root_prefix()),
            PathClass::Portable(max_len.clone())
        );
        // Joining a prefix over the limit, or with control chars / backslashes, rejects instead of panicking.
        assert!(matches!(
            classify(
                &max_len,
                Dialect::Json,
                &BasePlacement::Prefix("sub".to_string())
            ),
            PathClass::Rejected(_)
        ));
        assert!(matches!(
            classify(
                "src",
                Dialect::Json,
                &BasePlacement::Prefix("a\nb".to_string())
            ),
            PathClass::Rejected(_)
        ));
        assert!(matches!(
            classify(
                "src",
                Dialect::Json,
                &BasePlacement::Prefix("a\\b".to_string())
            ),
            PathClass::Rejected(_)
        ));
        assert!(!is_usable_scan_path("a\\b"));
        let too_long = "a".repeat(usize::try_from(TEXT_BYTES_MAX + 1).unwrap());
        assert!(matches!(
            classify(&too_long, Dialect::Json, &root_prefix()),
            PathClass::Rejected(_)
        ));
    }

    #[test]
    fn is_procedure_library_handles_non_ascii_safely() {
        assert!(is_procedure_library("foo.pl"));
        assert!(is_procedure_library("données.PL"));
        assert!(!is_procedure_library("données"));
        assert!(!is_procedure_library("menü.w"));
        assert!(!is_procedure_library("文.p"));
        assert!(!is_procedure_library("🦀"));
    }

    #[test]
    fn exclude_globs_converts_escapes_base_and_enforces_limits() {
        let (ok, bad) = exclude_globs("src", "foo/**,bar/ , /baz.p, a[, a\tb", ',').unwrap();
        assert_eq!(ok, ["src/foo/**", "src/bar/**", "src/baz.p"]);
        assert_eq!(bad, ["a[", "a\tb"]);

        // Base with glob metacharacters is escaped.
        let (esc_ok, esc_bad) = exclude_globs("src[1]", "gen/**", ',').unwrap();
        assert_eq!(esc_ok, ["src[[]1[]]/gen/**"]);
        assert!(esc_bad.is_empty());

        // Very long pattern is refused without quadratic behavior.
        let long = format!("{}a", "/".repeat(2000));
        let (long_ok, long_bad) = exclude_globs(".", &long, ',').unwrap();
        assert!(long_ok.is_empty());
        assert_eq!(long_bad.len(), 1);

        let exact = vec!["a"; usize::try_from(PATTERNS_PER_ENTRY_MAX).unwrap()].join(",");
        assert!(exclude_globs("src", &exact, ',').is_ok());
        let over = vec!["a"; usize::try_from(PATTERNS_PER_ENTRY_MAX + 1).unwrap()].join(",");
        assert_eq!(
            exclude_globs("src", &over, ','),
            Err(PATTERNS_PER_ENTRY_MAX + 1)
        );
    }
}
