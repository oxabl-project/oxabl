//! A legacy program may end inside its block. Its facts are read when nothing
//! can add the `END` (no `{`, or an expanded text), and not read from the text
//! as written when an include can hold it. All texts are synthetic.

use std::path::{Path, PathBuf};

use oxabl_index::{IncludeContext, index_file_at};
use oxabl_semantic::IndexedFileId;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

fn facts(files: &[(&str, &str)], path: &str) -> (bool, Vec<String>) {
    let mut fs = InMemoryFileSystem::new();
    for (p, text) in files {
        fs.insert(PathBuf::from(p), *text);
    }
    let paths = [PathBuf::from("/src")];
    let predefined = PreprocessorConfig::default();
    let includes = IncludeContext {
        fs: &fs,
        include_paths: &paths,
        root_relative_paths: &[],
        predefined: &predefined,
    };
    let source = files.iter().find(|(p, _)| *p == path).unwrap().1;
    let (facts, _) = index_file_at(IndexedFileId::new(0), Path::new(path), source, &includes);
    let procedures = facts
        .procedures
        .iter()
        .map(|name| name.as_str().to_string())
        .collect();
    (facts.parsed, procedures)
}

#[test]
fn a_text_that_ends_in_its_block_with_no_reference_has_facts() {
    let files = [(
        "/src/open.p",
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nPROCEDURE q:\n  MESSAGE 2.\n",
    )];
    let (parsed, procedures) = facts(&files, "/src/open.p");
    assert!(parsed, "no `{{` can add the END");
    assert_eq!(procedures, ["q"]);
}

#[test]
fn an_expanded_text_that_ends_in_its_block_has_facts() {
    let files = [
        ("/src/open.p", "{head.i}\nPROCEDURE q:\n  MESSAGE 2.\n"),
        ("/src/head.i", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n"),
    ];
    let (parsed, procedures) = facts(&files, "/src/open.p");
    assert!(parsed, "the expansion shows the whole program");
    assert_eq!(procedures, ["q"]);
}

#[test]
fn a_written_text_with_a_reference_that_ends_in_its_block_waits_for_the_expansion() {
    // The include closes the block: with the expansion the facts are those of
    // the closed text, and `r` is no procedure of `p`'s body.
    let files = [
        (
            "/src/via.p",
            "PROCEDURE p:\n  MESSAGE 1.\n{endproc.i}\nPROCEDURE r:\n  MESSAGE 3.\nEND PROCEDURE.\n",
        ),
        ("/src/endproc.i", "END PROCEDURE.\n"),
    ];
    let (parsed, procedures) = facts(&files, "/src/via.p");
    assert!(parsed);
    assert_eq!(procedures, ["p", "r"]);
}
