//! Which schema paths a workspace root lets through. All inputs are synthetic.

use std::path::{Path, PathBuf};

use oxabl_schema::{SCHEMA0030, SchemaLoader};
use oxabl_workspace::InMemoryFileSystem;

const TABLE: &str = "ADD TABLE \"x\"\n";

/// Whether a load of `path` under the root `/root` reads the file.
fn allowed(path: &str) -> bool {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(path), TABLE);
    let (schema, diagnostics) =
        SchemaLoader::load_files_with_root(&[PathBuf::from(path)], &fs, Some(Path::new("/root")));
    let refused = diagnostics.iter().any(|d| d.code.0 == SCHEMA0030);
    assert_eq!(!refused, schema.table("x").is_some(), "{path}");
    !refused
}

#[test]
fn a_relative_path_without_a_step_up_is_inside_the_root() {
    for path in ["a.df", "sub/a.df", "./a.df", "sub/sub/a.df"] {
        assert!(allowed(path), "{path}");
    }
}

#[test]
fn a_relative_path_with_a_step_up_is_refused() {
    for path in ["../a.df", "sub/../../a.df", "../root/a.df", "sub/../a.df"] {
        assert!(!allowed(path), "{path}");
    }
}

#[test]
fn an_absolute_path_is_inside_the_root_when_it_starts_with_it() {
    assert!(allowed("/root/a.df"));
    assert!(allowed("/root/sub/a.df"));
    assert!(!allowed("/elsewhere/a.df"));
    assert!(!allowed("/rooted/a.df"));
}

#[test]
fn without_a_root_every_path_is_read() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("../a.df"), TABLE);
    let (schema, diagnostics) = SchemaLoader::load_files(&[PathBuf::from("../a.df")], &fs);
    assert_eq!(diagnostics, []);
    assert!(schema.table("x").is_some());
}
