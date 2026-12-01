//! The path map between the editor and the AVM.
//!
//! The editor names a file by its path on this machine. The AVM names it by its own path, which
//! differs when the AVM runs in a container, on another machine, or on Windows. A map is a list
//! of `(local root, remote root)` pairs. A path belongs to the pair with the longest root that
//! holds it, so a more specific pair wins. The rules are the same in both directions:
//!
//! - A root holds a path when it is the path, or a whole leading part of it (`/w/erp` holds
//!   `/w/erp/a.p` and not `/w/erp2/a.p`).
//! - A path is cleaned first: `.` parts go, `..` parts cancel the part before, and a path that
//!   leaves its root with `..` is not mapped.
//! - A Windows path (a drive letter, a UNC name, or only backslashes) takes `\` and `/` as one
//!   separator, and its letters are compared with no regard to case, as the AVM does. A path of
//!   the other kind is compared exactly. The result has the separator of the side it is for; the
//!   part after the root keeps its own case.
//! - Two pairs may share a remote root (the editor opens one directory by two names): a path of the
//!   AVM then gets the local root of the first of them. Two pairs with one local root and
//!   different remote roots are refused.
//! - A path that no pair holds is not mapped. With no pair at all, every path is its own map.

/// A path as a list of names, with the kind of root it hangs on.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Parsed {
    /// `C:`, or `\\server\share`, or empty.
    drive: String,
    absolute: bool,
    parts: Vec<String>,
    windows: bool,
}

fn has_drive(path: &str) -> bool {
    let bytes = path.as_bytes();
    bytes.len() >= 2
        && bytes[0].is_ascii_alphabetic()
        && bytes[1] == b':'
        && bytes
            .get(2)
            .is_none_or(|&next| next == b'/' || next == b'\\')
}

/// Whether a path is a Windows path: a drive letter, a UNC name, or backslashes only.
#[must_use]
pub fn windows_like(path: &str) -> bool {
    has_drive(path) || path.starts_with("\\\\") || (path.contains('\\') && !path.contains('/'))
}

impl Parsed {
    /// `None` when the path leaves its root with `..`, or is empty.
    fn parse(path: &str, windows: bool) -> Option<Parsed> {
        if path.is_empty() {
            return None;
        }
        let text: String = if windows {
            path.replace('\\', "/")
        } else {
            path.to_string()
        };
        let mut rest: &str = &text;
        let mut drive = String::new();
        let mut unc = false;
        if windows && has_drive(path) {
            drive = rest[..2].to_string();
            rest = &rest[2..];
        } else if windows && text.starts_with("//") {
            unc = true;
        }
        let absolute = rest.starts_with('/') || (!drive.is_empty() && rest.is_empty());
        let mut parts: Vec<String> = Vec::new();
        for name in rest.split('/') {
            match name {
                "" | "." => {}
                ".." => {
                    parts.pop()?;
                }
                other => parts.push(other.to_string()),
            }
        }
        if unc {
            // `\\server\share` is the root.
            if parts.len() < 2 {
                return None;
            }
            let share = parts.remove(1);
            let server = parts.remove(0);
            drive = format!("\\\\{server}\\{share}");
        }
        Some(Parsed {
            drive,
            absolute: absolute || unc,
            parts,
            windows,
        })
    }

    fn render(&self) -> String {
        let separator = if self.windows { "\\" } else { "/" };
        let mut text = self.drive.clone();
        if self.absolute {
            text.push_str(separator);
        }
        text.push_str(&self.parts.join(separator));
        text
    }
}

fn same_name(left: &str, right: &str, ignore_case: bool) -> bool {
    if ignore_case {
        left.eq_ignore_ascii_case(right)
    } else {
        left == right
    }
}

// Two pairs with one localRoot and different remote roots give an answer that depends on their
// order, so the map is refused. Two local roots for one remote root are fine: the editor may
// open the same directory through a link, and the first pair that holds a path of the AVM gives
// the path of the editor.
fn refuse_equal_roots(entries: &[Entry]) -> Result<(), String> {
    let same = |a: &Parsed, b: &Parsed| strip(a, b).is_some_and(<[String]>::is_empty);
    for (first, left) in entries.iter().enumerate() {
        for (offset, right) in entries[first + 1..].iter().enumerate() {
            let second = first + 1 + offset;
            if same(&left.local, &right.local) && !same(&left.remote, &right.remote) {
                return Err(format!(
                    "pathMappings[{first}] and pathMappings[{second}] have the same localRoot and different remoteRoots, so a path would have two maps"
                ));
            }
        }
    }
    Ok(())
}

/// The names of `path` after `root`, when `root` holds `path`.
fn strip<'a>(path: &'a Parsed, root: &Parsed) -> Option<&'a [String]> {
    let ignore_case = root.windows;
    if !same_name(&path.drive, &root.drive, ignore_case) || path.absolute != root.absolute {
        return None;
    }
    if path.parts.len() < root.parts.len() {
        return None;
    }
    let held = root
        .parts
        .iter()
        .zip(&path.parts)
        .all(|(left, right)| same_name(left, right, ignore_case));
    held.then(|| &path.parts[root.parts.len()..])
}

#[derive(Debug, Clone)]
struct Entry {
    local: Parsed,
    remote: Parsed,
}

/// The map of a session. See the module text for the rules.
#[derive(Debug, Clone, Default)]
pub struct PathMap {
    entries: Vec<Entry>,
    // The directory that the AVM resolves a relative path in.
    remote_cwd: Option<Parsed>,
}

impl PathMap {
    /// A map of `(local root, remote root)` pairs. `remote_cwd` is the directory the AVM resolves
    /// a relative path in (a stack frame can name `./a.p` when the PROPATH has a relative entry).
    ///
    /// # Errors
    ///
    /// The text that names the pair and the root that is not an absolute path.
    pub fn new(pairs: &[(String, String)], remote_cwd: Option<&str>) -> Result<PathMap, String> {
        let mut entries = Vec::with_capacity(pairs.len());
        for (index, (local, remote)) in pairs.iter().enumerate() {
            let parse = |side: &str, text: &str| {
                Parsed::parse(text, windows_like(text))
                    .filter(|parsed| parsed.absolute)
                    .ok_or_else(|| {
                        format!(
                            "pathMappings[{index}].{side} is not an absolute path, or it leaves its root with ..: {text:?}"
                        )
                    })
            };
            entries.push(Entry {
                local: parse("localRoot", local)?,
                remote: parse("remoteRoot", remote)?,
            });
        }
        refuse_equal_roots(&entries)?;
        let remote_cwd = remote_cwd
            .and_then(|text| Parsed::parse(text, windows_like(text)))
            .filter(|parsed| parsed.absolute);
        Ok(PathMap {
            entries,
            remote_cwd,
        })
    }

    /// Whether the map has no pair: every path is its own map.
    #[must_use]
    pub fn is_identity(&self) -> bool {
        self.entries.is_empty()
    }

    /// The path of the AVM for a path of the editor.
    ///
    /// # Errors
    ///
    /// The text that says why no remote path exists: the path is not absolute, or no pair holds
    /// it.
    pub fn to_remote(&self, editor: &str) -> Result<String, String> {
        if self.entries.is_empty() {
            return Ok(editor.to_string());
        }
        let best = self
            .entries
            .iter()
            .filter_map(|entry| {
                let path = Parsed::parse(editor, entry.local.windows)?;
                let rest = strip(&path, &entry.local)?.to_vec();
                Some((entry, rest))
            })
            .max_by_key(|(entry, _)| entry.local.parts.len());
        let Some((entry, rest)) = best else {
            return Err(format!(
                "{editor} is not inside a localRoot of the path map, so the AVM cannot be asked about it"
            ));
        };
        let mut remote = entry.remote.clone();
        remote.parts.extend(rest);
        Ok(remote.render())
    }

    /// The path of the editor for a path of the AVM. `None` when no pair holds it. A relative
    /// path with no work directory to resolve it in stays as it is when the map has no pair, and
    /// is `None` otherwise (`needs_root`).
    #[must_use]
    pub fn to_local(&self, remote: &str) -> Option<String> {
        match self.resolve_remote(remote) {
            Some(path) => self.local_of(path),
            None if self.entries.is_empty() && self.is_relative(remote) => Some(remote.to_string()),
            None => None,
        }
    }

    /// Whether `remote` is a relative path that cannot be resolved because the work directory of
    /// the AVM is not known.
    #[must_use]
    pub fn needs_root(&self, remote: &str) -> bool {
        self.remote_cwd.is_none() && self.is_relative(remote)
    }

    fn is_relative(&self, remote: &str) -> bool {
        Parsed::parse(remote, windows_like(remote)).is_some_and(|parsed| !parsed.absolute)
    }

    // The same for a path that is absolute as written; a word is never read as a relative path.
    fn to_local_absolute(&self, remote: &str) -> Option<String> {
        let path = Parsed::parse(remote, windows_like(remote)).filter(|path| path.absolute)?;
        self.local_of(path)
    }

    fn local_of(&self, path: Parsed) -> Option<String> {
        if self.entries.is_empty() {
            return Some(path.render());
        }
        let (entry, rest) = self
            .entries
            .iter()
            .filter_map(|entry| {
                let path = if entry.remote.windows == path.windows {
                    path.clone()
                } else {
                    Parsed::parse(&path.render(), entry.remote.windows)?
                };
                let rest = strip(&path, &entry.remote)?.to_vec();
                Some((entry, rest))
            })
            // The first pair wins among pairs with the same remote root.
            .rev()
            .max_by_key(|(entry, _)| entry.remote.parts.len())?;
        let mut local = entry.local.clone();
        local.parts.extend(rest);
        Some(local.render())
    }

    // The absolute, clean form of a path of the AVM. A relative path is resolved in the
    // directory of the AVM when it is known.
    fn resolve_remote(&self, remote: &str) -> Option<Parsed> {
        let windows = windows_like(remote)
            || (self.remote_cwd.as_ref().is_some_and(|cwd| cwd.windows) && !remote.contains('/'));
        let parsed = Parsed::parse(remote, windows)?;
        if parsed.absolute {
            return Some(parsed);
        }
        let mut full = self.remote_cwd.clone()?;
        full.parts.extend(parsed.parts);
        Some(full)
    }

    /// The text with every path of the AVM under a remote root written as the path of the editor.
    /// A path that no pair holds stays as it is.
    #[must_use]
    pub fn rewrite_output(&self, text: &str) -> String {
        if self.entries.is_empty() {
            return text.to_string();
        }
        let mut out = String::with_capacity(text.len());
        let mut previous: Option<char> = None;
        let mut at = 0;
        while at < text.len() {
            let Some(ch) = text[at..].chars().next() else {
                break;
            };
            let boundary = previous.is_none_or(|before| !is_path_char(before));
            if boundary && is_root_start(ch) {
                if let Some((end, replaced)) = self.replace_at(&text[at..]) {
                    out.push_str(&replaced);
                    previous = replaced.chars().next_back();
                    at += end;
                    continue;
                }
            }
            out.push(ch);
            previous = Some(ch);
            at += ch.len_utf8();
        }
        out
    }

    // The path at the start of `text` and what it is written as for the editor.
    fn replace_at(&self, text: &str) -> Option<(usize, String)> {
        let end = text
            .char_indices()
            .find(|&(_, ch)| !is_path_char(ch))
            .map_or(text.len(), |(index, _)| index);
        let mut candidate = &text[..end];
        // A path before a colon and a line number, or a full stop that ends a sentence, is the
        // path without them.
        while candidate.len() > 1 && candidate.ends_with(['.', ':', ',']) {
            candidate = &candidate[..candidate.len() - 1];
        }
        let local = self.to_local_absolute(candidate)?;
        Some((candidate.len(), local))
    }
}

fn is_path_char(ch: char) -> bool {
    ch.is_alphanumeric()
        || matches!(
            ch,
            '/' | '\\' | '.' | '_' | '-' | ':' | '~' | '$' | '@' | '+'
        )
}

fn is_root_start(ch: char) -> bool {
    ch == '/' || ch == '\\' || ch.is_ascii_alphabetic()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn map(pairs: &[(&str, &str)]) -> PathMap {
        let pairs: Vec<(String, String)> = pairs
            .iter()
            .map(|(local, remote)| ((*local).to_string(), (*remote).to_string()))
            .collect();
        PathMap::new(&pairs, Some("/avm/root")).unwrap()
    }

    #[test]
    fn a_path_moves_from_one_root_to_the_other() {
        let map = map(&[("/home/me/erp", "/u/ws/erp")]);
        assert_eq!(
            map.to_remote("/home/me/erp/code/a.p").unwrap(),
            "/u/ws/erp/code/a.p"
        );
        assert_eq!(
            map.to_local("/u/ws/erp/inc/x.i").as_deref(),
            Some("/home/me/erp/inc/x.i")
        );
        // The root itself is held.
        assert_eq!(map.to_remote("/home/me/erp").unwrap(), "/u/ws/erp");
    }

    #[test]
    fn a_root_holds_whole_names_only() {
        let map = map(&[("/home/me/erp", "/u/ws/erp")]);
        assert!(map.to_remote("/home/me/erp2/a.p").is_err());
        assert_eq!(map.to_local("/u/ws/erp2/a.p"), None);
    }

    #[test]
    fn the_longest_root_wins_whatever_the_order() {
        let pairs = [
            ("/home/me/erp", "/u/ws/erp"),
            ("/home/me/erp/lib", "/opt/lib"),
        ];
        for pairs in [pairs.to_vec(), pairs.iter().rev().copied().collect()] {
            let map = map(&pairs);
            assert_eq!(
                map.to_remote("/home/me/erp/lib/x.i").unwrap(),
                "/opt/lib/x.i"
            );
            assert_eq!(map.to_remote("/home/me/erp/a.p").unwrap(), "/u/ws/erp/a.p");
            assert_eq!(
                map.to_local("/opt/lib/x.i").as_deref(),
                Some("/home/me/erp/lib/x.i")
            );
        }
    }

    #[test]
    fn dots_are_cleaned_and_a_path_that_leaves_its_root_is_refused() {
        let map = map(&[("/home/me/erp", "/u/ws/erp")]);
        assert_eq!(
            map.to_remote("/home/me/erp/./a/../b.p").unwrap(),
            "/u/ws/erp/b.p"
        );
        // `..` out of the root goes where no pair holds it.
        assert!(map.to_remote("/home/me/erp/../other/a.p").is_err());
        assert_eq!(map.to_local("/u/ws/erp/../../etc/passwd"), None);
    }

    #[test]
    fn a_map_with_no_pair_leaves_every_path_alone() {
        let map = PathMap::new(&[], None).unwrap();
        assert!(map.is_identity());
        assert_eq!(map.to_remote("/any/a.p").unwrap(), "/any/a.p");
        assert_eq!(map.to_local("/any/a.p").as_deref(), Some("/any/a.p"));
    }

    #[test]
    fn a_windows_avm_has_backslashes_and_no_case() {
        let map = map(&[("/home/me/erp", "C:\\Work\\ERP")]);
        assert_eq!(
            map.to_remote("/home/me/erp/code/a.p").unwrap(),
            "C:\\Work\\ERP\\code\\a.p"
        );
        // The AVM may say the path with another case and with forward slashes.
        assert_eq!(
            map.to_local("c:/work/erp/Code/A.P").as_deref(),
            Some("/home/me/erp/Code/A.P")
        );
        assert_eq!(
            map.to_local("C:\\WORK\\erp\\inc\\x.i").as_deref(),
            Some("/home/me/erp/inc/x.i")
        );
        assert_eq!(map.to_local("D:\\Work\\ERP\\a.p"), None);
        assert_eq!(map.to_local("C:\\Work\\ERP2\\a.p"), None);
    }

    #[test]
    fn a_windows_editor_has_a_drive_and_a_posix_avm_is_exact() {
        let map = map(&[("C:\\Users\\me\\erp", "/u/ws/erp")]);
        assert_eq!(
            map.to_remote("c:\\users\\ME\\erp\\code\\a.p").unwrap(),
            "/u/ws/erp/code/a.p"
        );
        assert_eq!(
            map.to_local("/u/ws/erp/inc/x.i").as_deref(),
            Some("C:\\Users\\me\\erp\\inc\\x.i")
        );
        // A Posix side is not case-blind.
        assert_eq!(map.to_local("/U/ws/erp/inc/x.i"), None);
    }

    #[test]
    fn a_unc_root_is_one_root() {
        let map = map(&[("/mnt/share", "\\\\srv\\code\\erp")]);
        assert_eq!(
            map.to_remote("/mnt/share/a.p").unwrap(),
            "\\\\srv\\code\\erp\\a.p"
        );
        assert_eq!(
            map.to_local("\\\\SRV\\CODE\\erp\\sub\\b.i").as_deref(),
            Some("/mnt/share/sub/b.i")
        );
    }

    #[test]
    fn a_relative_path_of_the_avm_is_resolved_in_its_directory() {
        let map = map(&[("/home/me/erp", "/avm/root")]);
        assert_eq!(map.to_local("./a.p").as_deref(), Some("/home/me/erp/a.p"));
        assert_eq!(
            map.to_local("sub/b.i").as_deref(),
            Some("/home/me/erp/sub/b.i")
        );
        // With no directory the path cannot be placed.
        let none = PathMap::new(&[("/h".into(), "/avm".into())], None).unwrap();
        assert_eq!(none.to_local("a.p"), None);
    }

    #[test]
    fn a_root_must_be_an_absolute_path() {
        let error = PathMap::new(&[("erp".into(), "/avm".into())], None).unwrap_err();
        assert!(error.contains("pathMappings[0].localRoot"), "{error}");
        let error = PathMap::new(&[("/h".into(), "/avm/../..".into())], None).unwrap_err();
        assert!(error.contains("remoteRoot"), "{error}");
    }

    #[test]
    fn output_paths_are_written_for_the_editor() {
        let map = map(&[("/home/me/erp", "/u/ws/erp")]);
        let text = "** /u/ws/erp/code/a.p Could not understand line 2. (198)\n\
                    in /u/ws/erp/inc/x.i: bad; /usr/lib/y.p stays, x/u/ws/erp/a.p too\n";
        assert_eq!(
            map.rewrite_output(text),
            "** /home/me/erp/code/a.p Could not understand line 2. (198)\n\
             in /home/me/erp/inc/x.i: bad; /usr/lib/y.p stays, x/u/ws/erp/a.p too\n"
        );
    }

    #[test]
    fn output_paths_of_a_windows_avm_get_the_separators_of_the_editor() {
        let map = map(&[("/home/me/erp", "C:\\Work\\ERP")]);
        assert_eq!(
            map.rewrite_output("** C:\\work\\erp\\code\\a.p Could not understand line 2. (198)"),
            "** /home/me/erp/code/a.p Could not understand line 2. (198)"
        );
        assert_eq!(map.rewrite_output("no path here"), "no path here");
    }

    #[test]
    fn a_word_of_the_output_is_never_read_as_a_relative_path() {
        // The directory of the AVM is inside the root, so `Use` would resolve to a file of it.
        let pairs = [("/home/me/erp".to_string(), "/avm/root".to_string())];
        let map = PathMap::new(&pairs, Some("/avm/root")).unwrap();
        let text = "Use port 24701 for the Debugger to connect to. (11725)\n\
                    ** /avm/root/bad.p Could not understand line 2. (198)";
        assert_eq!(
            map.rewrite_output(text),
            "Use port 24701 for the Debugger to connect to. (11725)\n\
             ** /home/me/erp/bad.p Could not understand line 2. (198)"
        );
    }

    #[test]
    fn output_with_no_pair_is_unchanged() {
        let map = PathMap::new(&[], None).unwrap();
        assert_eq!(map.rewrite_output("/u/ws/a.p"), "/u/ws/a.p");
    }

    #[test]
    fn two_pairs_with_one_local_root_and_different_remote_roots_are_refused() {
        let pair = |local: &str, remote: &str| (local.to_string(), remote.to_string());
        for pairs in [
            vec![pair("/h/erp", "/a"), pair("/h/erp", "/b")],
            // The same root with another spelling, and a Windows root with another case.
            vec![pair("/h/erp", "/a"), pair("/h/erp/./", "/b")],
            vec![pair("C:\\Erp", "/a"), pair("c:/erp", "/b")],
        ] {
            let error = PathMap::new(&pairs, None).unwrap_err();
            assert!(
                error.contains("pathMappings[0]") && error.contains("[1]"),
                "{error}"
            );
        }
        // The same pair twice, and two pairs that share nothing, are fine.
        let twice = [pair("/h/erp", "/a"), pair("/h/erp", "/a")];
        assert!(PathMap::new(&twice, None).is_ok());
        let apart = [pair("/h/erp", "/a"), pair("/h/lib", "/b")];
        assert!(PathMap::new(&apart, None).is_ok());
    }

    #[test]
    fn two_local_names_of_one_remote_root_are_a_map_and_the_first_names_a_path_of_the_avm() {
        let map = map(&[("/h/erp", "/avm/erp"), ("/h/link-to-erp", "/avm/erp")]);
        // Each editor name goes to the same path of the AVM.
        assert_eq!(map.to_remote("/h/erp/a.p").unwrap(), "/avm/erp/a.p");
        assert_eq!(map.to_remote("/h/link-to-erp/a.p").unwrap(), "/avm/erp/a.p");
        // The path of the AVM has one name in the editor: the first pair.
        assert_eq!(map.to_local("/avm/erp/a.p").as_deref(), Some("/h/erp/a.p"));
        let swapped = self::map(&[("/h/link-to-erp", "/avm/erp"), ("/h/erp", "/avm/erp")]);
        assert_eq!(
            swapped.to_local("/avm/erp/a.p").as_deref(),
            Some("/h/link-to-erp/a.p")
        );
        // The output is read in the same direction.
        assert_eq!(
            map.rewrite_output("at /avm/erp/a.p line 1"),
            "at /h/erp/a.p line 1"
        );
    }

    #[test]
    fn a_relative_path_needs_the_work_directory_unless_the_map_is_the_identity() {
        let identity = PathMap::new(&[], None).unwrap();
        assert_eq!(identity.to_local("./t1.p").as_deref(), Some("./t1.p"));
        assert!(identity.needs_root("./t1.p"));
        assert!(!identity.needs_root("/abs/t1.p"));
        let pairs = [("/h/erp".to_string(), "/avm".to_string())];
        let mapped = PathMap::new(&pairs, None).unwrap();
        assert_eq!(mapped.to_local("./t1.p"), None);
        assert!(mapped.needs_root("./t1.p"));
        let with_root = PathMap::new(&pairs, Some("/avm")).unwrap();
        assert_eq!(with_root.to_local("./t1.p").as_deref(), Some("/h/erp/t1.p"));
        assert!(!with_root.needs_root("./t1.p"));
    }
}
