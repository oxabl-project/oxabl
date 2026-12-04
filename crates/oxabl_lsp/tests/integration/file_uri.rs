//! The `file:` URI of a path, for the tests that open real files.

use std::path::Path;
use std::str::FromStr;

use lsp_types::Uri;

use crate::support::file_uri_text;

/// The `Uri` of `path`.
pub fn file_uri(path: &Path) -> Uri {
    Uri::from_str(&file_uri_text(path)).expect("a URI that parses")
}
