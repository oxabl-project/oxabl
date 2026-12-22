//! The guards of a removal that no change between the two runs can reach,
//! because a new judgment rejects the file first. They hold when a file
//! changes between that judgment and its removal.

use std::fs;

use tempfile::TempDir;

use super::{stamp, verify};

#[test]
fn a_listed_file_is_removed_only_as_a_regular_file_below_the_root() {
    let dir = TempDir::new().unwrap();
    let root = dir.path().join("root");
    fs::create_dir_all(root.join("a/folder.r")).unwrap();
    fs::write(root.join("a/x.r"), "r").unwrap();
    fs::write(dir.path().join("out.r"), "r").unwrap();

    let inside = stamp(&root.join("a/x.r")).unwrap();
    assert_eq!(verify(&root, &root.join("a/x.r"), &inside), Ok(()));
    assert_eq!(
        verify(&root, &root.join("a/folder.r"), &inside),
        Err("not-a-regular-file")
    );
    let outside = stamp(&dir.path().join("out.r")).unwrap();
    assert_eq!(
        verify(&root, &dir.path().join("out.r"), &outside),
        Err("outside-root")
    );
    assert_eq!(
        verify(&root, &root.join("a/gone.r"), &inside),
        Err("unreadable")
    );
}

#[cfg(unix)]
#[test]
fn a_link_is_no_listed_file_and_leads_nowhere_outside() {
    use std::os::unix::fs::symlink;

    let dir = TempDir::new().unwrap();
    let root = dir.path().join("root");
    fs::create_dir_all(&root).unwrap();
    fs::create_dir_all(dir.path().join("other")).unwrap();
    fs::write(root.join("x.r"), "r").unwrap();
    fs::write(dir.path().join("other/y.r"), "r").unwrap();
    symlink(root.join("x.r"), root.join("link.r")).unwrap();
    symlink(dir.path().join("other"), root.join("linked")).unwrap();

    // The link has the bytes and the time of the listed file.
    let listed = stamp(&root.join("x.r")).unwrap();
    assert_eq!(
        verify(&root, &root.join("link.r"), &listed),
        Err("not-a-regular-file")
    );
    let other = stamp(&root.join("linked/y.r")).unwrap();
    assert_eq!(
        verify(&root, &root.join("linked/y.r"), &other),
        Err("outside-root")
    );
}
