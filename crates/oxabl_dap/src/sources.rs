//! The files that a stop shows to the editor, and what to say about one that has no file.
//!
//! The AVM names a file by its own path. The editor needs a path on this machine, so each path
//! goes through the path map. Some stops have no such file:
//!
//! - A path that no root of the map holds (a library of the installation, or a map that is too
//!   narrow).
//! - Code that runs as r-code. With a debug list, the AVM names the debug-list file as the file
//!   of every line outside an include, and gives the line of the source in it. The debug-list
//!   file is the expanded listing, so that line is no line of it. The source is found by the name
//!   of the r-code (`u3.r`: `u3.p`, `u3.w` or `u3.cls`) in the PROPATH and in the files that
//!   hold breakpoints. Without a debug list, the AVM names the source file itself.
//!
//! A frame with no file gets a `sourceReference`, and the `source` request answers it with the
//! reason, so the editor shows why there is nothing to open.

use std::collections::HashMap;
use std::fs;
use std::io::Read;
use std::path::Path;

use oxabl_debug::StackFrame;
use serde_json::{Value, json};

use crate::pathmap::PathMap;
use crate::stops::file_name;

/// The most files without a source that one session names. Another one is shown by name only.
pub const UNMAPPED_MAX: usize = 256;
/// The most bytes that a `source` request reads from a file.
pub const CONTENT_MAX: u64 = 4 << 20;

const SOURCE_EXTENSIONS: [&str; 6] = [".p", ".w", ".cls", ".i", ".t", ".v"];
const UNIT_EXTENSIONS: [&str; 3] = [".p", ".w", ".cls"];

#[derive(Debug, Default)]
pub struct Sources {
    paths: PathMap,
    // The PROPATH of the AVM, to look for the source of r-code.
    propath: Vec<String>,
    // `reference - 1` is the index. The text says why there is no file.
    unmapped: Vec<(String, String)>,
    by_path: HashMap<String, i64>,
}

fn has_extension(path: &str, extensions: &[&str]) -> bool {
    let name = file_name(path).to_ascii_lowercase();
    extensions.iter().any(|extension| name.ends_with(extension))
}

fn stem(path: &str) -> &str {
    let name = file_name(path);
    name.rsplit_once('.').map_or(name, |(stem, _)| stem)
}

impl Sources {
    #[must_use]
    pub fn new(paths: PathMap, propath: Vec<String>) -> Sources {
        Sources {
            paths,
            propath,
            unmapped: Vec::new(),
            by_path: HashMap::new(),
        }
    }

    #[must_use]
    pub fn paths(&self) -> &PathMap {
        &self.paths
    }

    /// The `source` of a frame, and the line to show in it. `editor_files` are the files that
    /// hold breakpoints: the source of r-code may be among them.
    pub fn frame_source(
        &mut self,
        row: &StackFrame,
        editor_files: &[&str],
    ) -> (Option<Value>, u32) {
        let line = row.source_line.max(1);
        if row.source_file.is_empty() {
            return (None, line);
        }
        if is_debug_list(row) {
            if let Some(found) = self.find_source_of_rcode(&row.program, editor_files) {
                return (Some(named(&found)), line);
            }
            let note = format!(
                "This code runs as r-code ({}) and the AVM names its debug list, {}, as the file. \
                 No source with that name is on the PROPATH or among the files with breakpoints.",
                file_name(&row.program),
                row.source_file
            );
            return (Some(self.unmapped(&row.source_file, note)), line);
        }
        match self.paths.to_local(&row.source_file) {
            Some(local) => (Some(named(&local)), line),
            None => {
                let note = format!(
                    "The AVM runs this file as {}. No remoteRoot of the path map holds it, so the editor has no copy to open.",
                    row.source_file
                );
                (Some(self.unmapped(&row.source_file, note)), line)
            }
        }
    }

    fn find_source_of_rcode(&self, program: &str, editor_files: &[&str]) -> Option<String> {
        let wanted = stem(program).to_ascii_lowercase();
        if wanted.is_empty() {
            return None;
        }
        let from_book = editor_files.iter().find(|file| {
            has_extension(file, &UNIT_EXTENSIONS) && stem(file).eq_ignore_ascii_case(&wanted)
        });
        if let Some(file) = from_book {
            return Some((*file).to_string());
        }
        for entry in &self.propath {
            let Some(directory) = self.paths.to_local(entry) else {
                continue;
            };
            for extension in UNIT_EXTENSIONS {
                let candidate = Path::new(&directory).join(format!("{}{extension}", stem(program)));
                if candidate.is_file() {
                    return Some(candidate.to_string_lossy().into_owned());
                }
            }
        }
        None
    }

    fn unmapped(&mut self, remote: &str, note: String) -> Value {
        let name = file_name(remote);
        if let Some(&reference) = self.by_path.get(remote) {
            return json!({"name": name, "sourceReference": reference, "presentationHint": "deemphasize"});
        }
        if self.unmapped.len() >= UNMAPPED_MAX {
            return json!({"name": name, "presentationHint": "deemphasize"});
        }
        self.unmapped.push((remote.to_string(), note));
        let reference = i64::try_from(self.unmapped.len()).unwrap_or(i64::MAX);
        self.by_path.insert(remote.to_string(), reference);
        json!({"name": name, "sourceReference": reference, "presentationHint": "deemphasize"})
    }

    /// The answer to a `source` request: the text of a file that the editor names by its path,
    /// or the reason that a file of the AVM has no copy.
    ///
    /// # Errors
    ///
    /// The reason, as a text the editor shows.
    pub fn content(&self, path: Option<&str>, reference: i64) -> Result<Value, String> {
        if reference > 0 {
            let index = usize::try_from(reference - 1).unwrap_or(usize::MAX);
            return match self.unmapped.get(index) {
                Some((_, note)) => Err(note.clone()),
                None => Err(format!("no source has the reference {reference}")),
            };
        }
        let Some(path) = path else {
            return Err("the request names no source".to_string());
        };
        let file = fs::File::open(path).map_err(|error| format!("cannot read {path}: {error}"))?;
        let mut bytes = Vec::new();
        file.take(CONTENT_MAX + 1)
            .read_to_end(&mut bytes)
            .map_err(|error| format!("cannot read {path}: {error}"))?;
        if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > CONTENT_MAX {
            return Err(format!("{path} is larger than {CONTENT_MAX} bytes"));
        }
        Ok(json!({"content": String::from_utf8_lossy(&bytes)}))
    }
}

fn named(path: &str) -> Value {
    json!({"name": file_name(path), "path": path})
}

// The file of the line is the debug-list file of r-code: it is the compile unit, it is no source
// by its extension, and the program is r-code.
fn is_debug_list(row: &StackFrame) -> bool {
    row.source_file.eq_ignore_ascii_case(&row.unit)
        && !has_extension(&row.source_file, &SOURCE_EXTENSIONS)
        && has_extension(&row.program, &[".r"])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(unit: &str, program: &str, file: &str, line: u32) -> StackFrame {
        StackFrame {
            current: true,
            expanded_line: line + 4,
            scope: "*LOCAL*".into(),
            internal: false,
            unit: unit.into(),
            program: program.into(),
            procedure: "*NO_LABEL*".into(),
            source_file: file.into(),
            source_line: line,
        }
    }

    fn map(local: &str, remote: &str) -> PathMap {
        PathMap::new(&[(local.to_string(), remote.to_string())], Some(remote)).unwrap()
    }

    #[test]
    fn a_file_under_a_remote_root_is_shown_by_its_local_path() {
        let mut sources = Sources::new(map("/h/erp", "/avm/erp"), Vec::new());
        let (source, line) = sources.frame_source(
            &row("/avm/erp/a.p", "/avm/erp/a.p", "/avm/erp/inc/x.i", 3),
            &[],
        );
        assert_eq!(source.unwrap()["path"], "/h/erp/inc/x.i");
        assert_eq!(line, 3);
    }

    #[test]
    fn a_file_outside_the_map_gets_a_reference_that_says_why() {
        let mut sources = Sources::new(map("/h/erp", "/avm/erp"), Vec::new());
        let r = row(
            "/psc/dlc/src/x.p",
            "/psc/dlc/src/x.p",
            "/psc/dlc/src/x.p",
            9,
        );
        let first = sources.frame_source(&r, &[]).0.unwrap();
        let again = sources.frame_source(&r, &[]).0.unwrap();
        assert_eq!(first, again);
        assert!(first.get("path").is_none());
        let reference = first["sourceReference"].as_i64().unwrap();
        let reason = sources.content(None, reference).unwrap_err();
        assert!(
            reason.contains("/psc/dlc/src/x.p") && reason.contains("remoteRoot"),
            "{reason}"
        );
        assert!(sources.content(None, 99).unwrap_err().contains("99"));
    }

    #[test]
    fn r_code_with_a_debug_list_finds_its_source_in_the_propath_or_the_breakpoints() {
        let dir = std::env::temp_dir().join(format!("oxabl-dap-sources-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let source = dir.join("u3.p");
        std::fs::write(&source, "x").unwrap();
        let local = dir.to_string_lossy().into_owned();
        let r = row("/avm/rc/u3.dbg", "/avm/rc/u3.r", "/avm/rc/u3.dbg", 7);
        let mut by_propath = Sources::new(map(&local, "/avm"), vec!["/avm".to_string()]);
        let shown = by_propath.frame_source(&r, &[]).0.unwrap();
        assert_eq!(shown["path"], source.to_string_lossy().as_ref());
        // No PROPATH entry: only a file with a breakpoint is known.
        let mut by_book = Sources::new(map(&local, "/avm"), Vec::new());
        let name = "/elsewhere/U3.cls";
        assert_eq!(by_book.frame_source(&r, &[name]).0.unwrap()["path"], name);
        let none = by_book.frame_source(&r, &[]).0.unwrap();
        let reason = by_book
            .content(None, none["sourceReference"].as_i64().unwrap())
            .unwrap_err();
        assert!(
            reason.contains("r-code") && reason.contains("u3.dbg"),
            "{reason}"
        );
        std::fs::remove_file(&source).unwrap();
        std::fs::remove_dir(&dir).unwrap();
    }

    #[test]
    fn r_code_with_no_debug_list_names_its_source_as_a_file_does() {
        let mut sources = Sources::new(map("/h", "/avm"), Vec::new());
        let r = row("/avm/u3.p", "/avm/rc/u3.r", "/avm/u3.p", 5);
        assert_eq!(sources.frame_source(&r, &[]).0.unwrap()["path"], "/h/u3.p");
    }

    #[test]
    fn the_names_without_a_file_are_bounded() {
        let mut sources = Sources::new(map("/h", "/avm"), Vec::new());
        for number in 0..UNMAPPED_MAX + 10 {
            let path = format!("/lib/x{number}.p");
            let shown = sources
                .frame_source(&row(&path, &path, &path, 1), &[])
                .0
                .unwrap();
            assert_eq!(
                shown.get("sourceReference").is_some(),
                number < UNMAPPED_MAX
            );
        }
    }

    #[test]
    fn a_source_by_path_reads_the_file_and_refuses_what_is_missing() {
        let sources = Sources::default();
        let missing = sources
            .content(Some("/no/such/oxabl-file.p"), 0)
            .unwrap_err();
        assert!(missing.contains("cannot read"), "{missing}");
        assert!(sources.content(None, 0).is_err());
    }
}
