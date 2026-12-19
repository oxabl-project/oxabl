//! Writing a file of the cache whole, so that a crash leaves the old file or the new one.

use std::fs;
use std::io;
use std::path::Path;

use super::layout::Layout;
use crate::files::rename_replacing;
use crate::worker::random;

/// Writes `target` through a file named `<name>-<random>` in `tmp/` and a rename over it.
/// A failed write or rename leaves `target` as it was. Returns whether `target` was written.
pub fn replace(
    layout: &Layout,
    target: &Path,
    name: &str,
    write: impl FnOnce(&Path) -> io::Result<()>,
) -> bool {
    let temp = layout.tmp().join(format!("{name}-{}", random::token()));
    let written = write(&temp).is_ok() && rename_replacing(&temp, target).is_ok();
    if !written {
        let _ = fs::remove_file(&temp);
    }
    written
}
