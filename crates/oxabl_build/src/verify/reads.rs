//! V3: the compiler opened no file outside the closure of the unit.

use std::borrow::Cow;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::key::tree::ReadSet;
use crate::paths::windows;

/// Maps the names the compiler reports to canonical paths and checks them
/// against a closure.
pub struct Reads<'a> {
    names: &'a [String],
    nodes: FxHashMap<&'a str, u32>,
    /// `$DLC` as the worker sees it.
    worker_dlc: String,
    /// The workspace root as the worker sees it.
    worker_root: String,
    /// The r-code directory, root-relative; `None` when the r-code goes
    /// beside the source.
    rcode: Option<String>,
}

/// The canonical path of a file name as the compiler gave it: relative to the
/// worker root, or absolute under the worker root or the worker's `$DLC`
/// (both without a trailing `/`). `None` when it maps to neither.
///
/// A Windows worker (a `$DLC` or a root that starts with a drive or a share)
/// may write a name with backslashes, and with another case than the
/// directories that it started in. Its names are compared as Windows paths
/// and come out with forward slashes. Any other worker is compared as
/// written.
pub fn canonical_name(name: &str, worker_dlc: &str, worker_root: &str) -> Option<String> {
    let windows = windows::is_windows_path(worker_dlc) || windows::is_windows_path(worker_root);
    let name = match windows {
        true => windows::forward(name),
        false => Cow::Borrowed(name),
    };
    let absolute = windows::is_absolute_on(&name, windows);
    let relative = if absolute {
        if !worker_dlc.is_empty()
            && let Some(rest) = windows::below(&name, worker_dlc)
        {
            return normalise(rest).map(|rest| format!("$DLC/{rest}"));
        }
        windows::below(&name, worker_root)?.to_string()
    } else {
        name.to_string()
    };
    match relative.strip_prefix("$DLC/") {
        Some(rest) => normalise(rest).map(|rest| format!("$DLC/{rest}")),
        None => normalise(&relative),
    }
}

/// `text` without trailing `/` (and, for a Windows path, `\`), unless that
/// leaves nothing.
pub fn trim_slash(text: &str) -> &str {
    windows::trim_separators(text)
}

impl<'a> Reads<'a> {
    pub fn new(
        names: &'a [String],
        worker_dlc: &str,
        worker_root: &str,
        rcode: Option<&str>,
    ) -> Reads<'a> {
        Reads {
            names,
            nodes: names
                .iter()
                .enumerate()
                .map(|(id, name)| (name.as_str(), id as u32))
                .collect(),
            worker_dlc: trim_slash(worker_dlc).to_string(),
            worker_root: trim_slash(worker_root).to_string(),
            rcode: rcode.map(str::to_string),
        }
    }

    fn canonical(&self, name: &str) -> Option<String> {
        canonical_name(name, &self.worker_dlc, &self.worker_root)
    }

    /// `Ok` when every name is the unit, in its closure or in the read set
    /// `set` of a unit that reaches encrypted source. R-code under the
    /// output directory and members of a library are skipped when the closure
    /// holds a class: class resolution is protected by the plan rules. With
    /// no output directory no r-code is skipped: a compile names no class
    /// file, so r-code it names is not one. `Err` names the first file that
    /// is neither.
    pub fn check(
        &self,
        unit: u32,
        closure: &[u32],
        (listed, set): (&[String], Option<&ReadSet>),
    ) -> Result<(), String> {
        let allowed: FxHashSet<u32> = closure.iter().copied().chain([unit]).collect();
        let class_in_closure = allowed
            .iter()
            .any(|id| self.names[*id as usize].ends_with(".cls"));
        for name in listed {
            let Some(canonical) = self.canonical(name) else {
                return Err(name.clone());
            };
            if let Some(id) = self.nodes.get(canonical.as_str())
                && allowed.contains(id)
            {
                continue;
            }
            if set.is_some_and(|set| set.contains(&canonical)) {
                continue;
            }
            let rcode = canonical.ends_with(".r")
                && self.rcode.as_deref().is_some_and(|rcode| {
                    canonical
                        .strip_prefix(rcode)
                        .is_some_and(|rest| rest.starts_with('/'))
                });
            let library = name.contains(".pl<<");
            if class_in_closure && (rcode || library) {
                continue;
            }
            return Err(canonical);
        }
        Ok(())
    }
}

/// `path` without `.` components and doubled slashes; `None` when it has a
/// `..` component or is empty.
pub fn normalise(path: &str) -> Option<String> {
    let mut parts = Vec::new();
    for part in path.split('/') {
        match part {
            "" | "." => {}
            ".." => return None,
            other => parts.push(other),
        }
    }
    (!parts.is_empty()).then(|| parts.join("/"))
}

#[cfg(test)]
mod tests {
    use super::*;

    const DLC: &str = r"C:\Progress\OpenEdge";
    const ROOT: &str = "C:/work/app";

    #[test]
    fn a_windows_name_below_the_dlc_ignores_case_and_separators() {
        for name in [
            r"C:\Progress\OpenEdge\src\adm2\x.i",
            "c:/progress/openedge/src/adm2/x.i",
            r"C:\PROGRESS\OPENEDGE\src/adm2\x.i",
        ] {
            assert_eq!(
                canonical_name(name, DLC, ROOT).as_deref(),
                Some("$DLC/src/adm2/x.i"),
                "{name}"
            );
        }
    }

    #[test]
    fn a_windows_dlc_with_a_trailing_backslash_or_forward_slashes_is_the_same_dlc() {
        let name = r"C:\Progress\OpenEdge\src\x.i";
        for dlc in [
            r"C:\Progress\OpenEdge\",
            "C:/Progress/OpenEdge/",
            "c:/progress/openedge",
        ] {
            assert_eq!(
                canonical_name(name, trim_slash(dlc), ROOT).as_deref(),
                Some("$DLC/src/x.i"),
                "{dlc}"
            );
        }
    }

    #[test]
    fn a_windows_name_below_the_root_or_relative_to_it_is_root_relative() {
        assert_eq!(
            canonical_name(r"C:\Work\App\src\a.p", DLC, ROOT).as_deref(),
            Some("src/a.p")
        );
        assert_eq!(
            canonical_name(r"src\a.p", DLC, ROOT).as_deref(),
            Some("src/a.p")
        );
        assert_eq!(
            canonical_name("./src/./a.p", DLC, ROOT).as_deref(),
            Some("src/a.p")
        );
    }

    #[test]
    fn a_windows_name_outside_the_root_and_the_dlc_has_no_canonical_path() {
        assert_eq!(canonical_name(r"D:\other\a.p", DLC, ROOT), None);
        assert_eq!(canonical_name(r"C:\work\app2\a.p", DLC, ROOT), None);
        assert_eq!(canonical_name(r"C:\work\app\..\a.p", DLC, ROOT), None);
    }

    #[test]
    fn a_unix_worker_reads_a_name_as_written() {
        let (dlc, root) = ("/opt/dlc", "/work/app");
        assert_eq!(
            canonical_name("/opt/dlc/src/x.i", dlc, root).as_deref(),
            Some("$DLC/src/x.i")
        );
        assert_eq!(
            canonical_name("/work/app/src/a.p", dlc, root).as_deref(),
            Some("src/a.p")
        );
        assert_eq!(canonical_name("/OPT/dlc/src/x.i", dlc, root), None);
        // A backslash is a file name character there, and a drive is no root.
        assert_eq!(
            canonical_name(r"src\a.p", dlc, root).as_deref(),
            Some(r"src\a.p")
        );
        assert_eq!(
            canonical_name("C:/x/a.p", dlc, root).as_deref(),
            Some("C:/x/a.p")
        );
    }

    #[test]
    fn the_reads_of_a_windows_worker_are_checked_against_the_closure() {
        let names = vec![
            "src/a.p".to_string(),
            "src/a.i".to_string(),
            "$DLC/src/x.i".to_string(),
        ];
        let reads = Reads::new(&names, r"C:\Progress\OpenEdge\", r"C:\work\app\", None);
        let listed = vec![
            r"C:\work\app\src\a.p".to_string(),
            r"c:\work\app\SRC\a.i".to_string(),
            r"C:\Progress\OpenEdge\src\x.i".to_string(),
        ];
        // `SRC\a.i` is another name for the file on a case-blind file system,
        // but the closure holds names as the graph spelled them: it stays a
        // finding, and the path in the finding is the canonical one.
        let result = reads.check(0, &[1, 2], (&listed, None));
        assert_eq!(result, Err("SRC/a.i".to_string()));
        let exact = vec![listed[0].clone(), listed[2].clone()];
        assert_eq!(reads.check(0, &[1, 2], (&exact, None)), Ok(()));
        let stray = vec![r"C:\elsewhere\b.p".to_string()];
        assert_eq!(
            reads.check(0, &[1, 2], (&stray, None)),
            Err(r"C:\elsewhere\b.p".to_string())
        );
    }
}
