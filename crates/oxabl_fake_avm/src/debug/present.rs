//! The roots of the files as the fake shows them. A test sets
//! `OXABL_FAKE_AVM_PRESENT=<real>=<shown>` (several pairs are joined with `|`) and the fake then
//! names every file under `<real>` as the same file under `<shown>` (a container path, or a
//! Windows path with backslashes), and reads the paths that it is given in that form. It makes
//! the path map of the adapter testable with no second machine.

use std::sync::OnceLock;

struct Present {
    real: String,
    shown: String,
    // A Windows form has backslashes, and its letters have no case.
    windows: bool,
}

static PRESENT: OnceLock<Vec<Present>> = OnceLock::new();

fn is_windows(path: &str) -> bool {
    let bytes = path.as_bytes();
    (bytes.len() >= 2 && bytes[0].is_ascii_alphabetic() && bytes[1] == b':')
        || path.starts_with("\\\\")
}

fn pairs() -> &'static [Present] {
    PRESENT.get_or_init(|| {
        let setting = std::env::var("OXABL_FAKE_AVM_PRESENT").unwrap_or_default();
        setting
            .split('|')
            .filter_map(|pair| {
                let (real, shown) = pair.split_once('=')?;
                Some(Present {
                    real: real.trim_end_matches('/').to_string(),
                    shown: shown.trim_end_matches(['/', '\\']).to_string(),
                    windows: is_windows(shown),
                })
            })
            .collect()
    })
}

fn is_path_char(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, '/' | '\\' | '.' | '_' | '-' | '~' | '$')
}

/// The text as the AVM shows it: each path under a real root is under its shown root.
pub fn out(text: &str) -> String {
    pairs()
        .iter()
        .fold(text.to_string(), |text, pair| show_root(&text, pair))
}

fn show_root(text: &str, present: &Present) -> String {
    let mut result = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(&present.real) {
        let end = at + present.real.len();
        let after = &rest[end..];
        let boundary = after
            .chars()
            .next()
            .is_none_or(|c| !is_path_char(c) || matches!(c, '/' | '\\'));
        result.push_str(&rest[..at]);
        if !boundary {
            result.push_str(&present.real);
            rest = after;
            continue;
        }
        result.push_str(&present.shown);
        let tail_len = after
            .char_indices()
            .find(|&(_, c)| !is_path_char(c))
            .map_or(after.len(), |(index, _)| index);
        let tail = &after[..tail_len];
        // A host with backslashes (Windows) names its files with them: the shown form decides.
        match present.windows {
            true => result.push_str(&tail.replace('/', "\\")),
            false => result.push_str(&tail.replace('\\', "/")),
        }
        rest = &after[tail_len..];
    }
    result.push_str(rest);
    result
}

/// A path in a shown form, as the real path. A path that is under no shown root stays.
pub fn inn(path: &str) -> String {
    pairs()
        .iter()
        .find_map(|pair| real_of(path, pair))
        .unwrap_or_else(|| path.to_string())
}

fn real_of(path: &str, present: &Present) -> Option<String> {
    let (path_text, shown_text) = match present.windows {
        true => (path.replace('\\', "/"), present.shown.replace('\\', "/")),
        false => (path.to_string(), present.shown.clone()),
    };
    let held = match present.windows {
        true => path_text
            .to_ascii_lowercase()
            .strip_prefix(&shown_text.to_ascii_lowercase())
            .map(str::len),
        false => path_text.strip_prefix(&shown_text).map(str::len),
    }?;
    let rest = &path_text[path_text.len() - held..];
    (rest.is_empty() || rest.starts_with('/')).then(|| format!("{}{rest}", present.real))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pair(real: &str, shown: &str) -> Present {
        Present {
            real: real.to_string(),
            shown: shown.to_string(),
            windows: is_windows(shown),
        }
    }

    #[test]
    fn a_path_under_the_real_root_is_shown_under_the_shown_root_and_back() {
        let container = pair("/tmp/x", "/u/ws");
        assert_eq!(
            show_root("a /tmp/x/sub/f.p b", &container),
            "a /u/ws/sub/f.p b"
        );
        // A name that only starts like the root is another directory.
        assert_eq!(show_root("/tmp/xy/f.p", &container), "/tmp/xy/f.p");
        assert_eq!(
            real_of("/u/ws/f.p", &container).as_deref(),
            Some("/tmp/x/f.p")
        );
        assert_eq!(real_of("/u/wsx/f.p", &container), None);
    }

    #[test]
    fn a_windows_root_has_backslashes_and_no_case() {
        let windows = pair("/tmp/x", "C:\\Work\\ERP");
        assert_eq!(
            show_root("/tmp/x/sub/f.p", &windows),
            "C:\\Work\\ERP\\sub\\f.p"
        );
        assert_eq!(
            real_of("c:\\work\\erp\\Sub\\f.p", &windows).as_deref(),
            Some("/tmp/x/Sub/f.p")
        );
        assert_eq!(real_of("D:\\Work\\ERP\\f.p", &windows), None);
    }
}
