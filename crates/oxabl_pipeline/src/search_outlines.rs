//! The outlines of the files that the units of one search name, computed once
//! for each text. An outline is a function of its text alone, so a unit that
//! reads another text (an open buffer, an edit during the search, another
//! expansion) never gets it.

use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

use crate::once_per_path::OncePerPath;
use crate::{OutlineSymbol, outline};

/// The most bytes of text that one search keeps outlines of. A file past this
/// is outlined by each unit that names it.
const KEPT_TEXT_BYTES_MAX: usize = 32 * 1024 * 1024;

/// What an outline of a text is: `None` when the text cannot be outlined.
type Outline = Option<Arc<[OutlineSymbol]>>;

/// The outlines of one search, for the [`LintPipeline`](crate::LintPipeline)
/// of each of its units. Clones share them.
#[derive(Clone, Default)]
pub struct SearchOutlines(Arc<Kept>);

#[derive(Default)]
struct Kept {
    /// By path, the outline of the file's own text.
    written: Texts,
    /// By path, the outline of the file's expanded text.
    expanded: Texts,
    bytes: AtomicUsize,
}

/// The first text that asked for each path, with its outline.
#[derive(Default)]
struct Texts(OncePerPath<(Arc<str>, Outline)>);

impl SearchOutlines {
    /// The outline of `text`, the text of the file at `path`.
    pub(crate) fn written(&self, path: &Path, text: &Arc<str>) -> Outline {
        self.outline(&self.0.written, path, text, || Arc::clone(text))
    }

    /// The outline of `text`, the expanded text of the file at `path`.
    pub(crate) fn expanded(&self, path: &Path, text: &str) -> Outline {
        self.outline(&self.0.expanded, path, text, || Arc::from(text))
    }

    fn outline(
        &self,
        texts: &Texts,
        path: &Path,
        text: &str,
        owned: impl FnOnce() -> Arc<str>,
    ) -> Outline {
        let compute = || outline(text).ok().map(Arc::from);
        if self.0.bytes.load(Ordering::Relaxed) >= KEPT_TEXT_BYTES_MAX {
            return compute();
        }
        let kept = texts.0.get_or_compute(path, || {
            self.0.bytes.fetch_add(text.len(), Ordering::Relaxed);
            (owned(), compute())
        });
        match kept {
            Some((of, outline)) if *of == *text => outline,
            _ => compute(),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::path::Path;
    use std::sync::Arc;

    use super::{Outline, SearchOutlines};

    fn names(outline: Outline) -> Vec<String> {
        let symbols = outline.expect("the text parses");
        symbols.iter().map(|symbol| symbol.name.clone()).collect()
    }

    #[test]
    fn another_text_of_the_same_file_does_not_get_the_kept_outline() {
        let outlines = SearchOutlines::default();
        let other = outlines.clone();
        let path = Path::new("shared.p");
        let saved: Arc<str> = Arc::from("PROCEDURE saved:\nEND PROCEDURE.\n");
        let edited: Arc<str> = Arc::from("PROCEDURE edited:\nEND PROCEDURE.\n");
        assert_eq!(names(outlines.written(path, &saved)), ["saved"]);
        assert_eq!(names(other.written(path, &edited)), ["edited"]);
        assert_eq!(names(other.written(path, &saved)), ["saved"]);
        assert_eq!(names(outlines.expanded(path, &edited)), ["edited"]);
        assert_eq!(names(other.expanded(path, &saved)), ["saved"]);
    }
}
