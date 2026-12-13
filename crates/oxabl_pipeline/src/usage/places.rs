//! The line of a place of the usage rows, for text that a person reads.

use std::cell::RefCell;
use std::path::{Path, PathBuf};

use oxabl_common::SourceMap;
use rustc_hash::FxHashMap;

use super::uses::ReadFile;

/// Turns the byte start of a place into its line. Each file is read once and
/// its line starts are kept, so a report pays one read for each file it names
/// and not one for each place.
pub struct PlaceLines<'a> {
    read: ReadFile<'a>,
    files: RefCell<FxHashMap<PathBuf, Option<(SourceMap, usize)>>>,
}

impl<'a> PlaceLines<'a> {
    pub fn new(read: ReadFile<'a>) -> Self {
        PlaceLines {
            read,
            files: RefCell::default(),
        }
    }

    /// The 1-based line of `start` in `path`. `None` when the file cannot be
    /// read, or is shorter than `start` because it changed since the pass.
    pub fn line(&self, path: &Path, start: u32) -> Option<usize> {
        let mut files = self.files.borrow_mut();
        let file = files
            .entry(path.to_path_buf())
            .or_insert_with(|| (self.read)(path).map(|text| (SourceMap::new(&text), text.len())));
        let (map, len) = file.as_ref()?;
        let at = usize::try_from(start).ok()?;
        (at <= *len).then(|| map.lookup(at).0)
    }

    /// `shown:line`, or `shown` alone when the line is not known: a byte
    /// offset is never shown in the place of a line.
    pub fn text(&self, shown: &Path, path: &Path, start: u32) -> String {
        match self.line(path, start) {
            Some(line) => format!("{}:{line}", shown.display()),
            None => shown.display().to_string(),
        }
    }
}
