//! A project for the tests of diagnostics and formatting: with no `oxabl.toml`
//! the server turns both off.

use std::path::Path;
use std::str::FromStr;

use lsp_types::{Uri, WorkspaceFolder};
use tempfile::TempDir;

/// A folder with an `oxabl.toml`. Keep it alive for the length of the test.
pub fn project() -> TempDir {
    let root = TempDir::new().unwrap();
    std::fs::write(
        root.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n",
    )
    .unwrap();
    root
}

/// The `file:` URI of `path`, as text. On Windows a path is `C:\dir\a.p` and its
/// URI is `file:///c%3A/dir/a.p`; `file://{path}` would not be a URI there.
pub fn file_uri_text(path: &Path) -> String {
    if cfg!(windows) {
        return oxabl_lsp::uri::format_file_uri_windows(&path.to_string_lossy())
            .expect("a path that has a file URI");
    }
    format!("file://{}", path.display()).replace(' ', "%20")
}

/// `root` as the one workspace folder of an `initialize` request.
pub fn folders(root: &Path) -> Option<Vec<WorkspaceFolder>> {
    Some(vec![WorkspaceFolder {
        uri: Uri::from_str(&file_uri_text(root)).unwrap(),
        name: "test".to_string(),
    }])
}
