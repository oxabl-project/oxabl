//! How deep names that hold include references expand: a value that holds
//! `{file.i}` includes the file where the name is used, and a chain of such
//! names stops at the include depth limit. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{MAX_INCLUDE_DEPTH, PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/leaf.i"), "L");
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

/// `names` global defines, each holding the include of `leaf.i` and the next
/// name (defined later, so that its reference stays as written), and a use of
/// the first.
fn chain(names: usize) -> String {
    let mut source = String::new();
    for k in 0..names {
        source.push_str(&format!("&GLOBAL-DEFINE V{k} {{leaf.i}}{{&V{}}}\n", k + 1));
    }
    source.push_str("{&V0}");
    source
}

#[test]
fn a_chain_of_names_that_hold_includes_stops_at_the_depth_limit() {
    let result = preprocess(&chain(MAX_INCLUDE_DEPTH + 3));
    let text = result.to_text();
    let expanded = text.matches('L').count();
    assert_eq!(expanded, MAX_INCLUDE_DEPTH - 1, "{text:?}");
    assert_eq!(result.resolved_includes.len(), MAX_INCLUDE_DEPTH - 1);
    assert!(text.ends_with("{leaf.i}{&V65}"), "{text:?}");
    let limit: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == "PREPROC003")
        .collect();
    assert_eq!(limit.len(), 1, "{:?}", result.diagnostics);
}

#[test]
fn a_chain_inside_the_depth_limit_expands_in_full() {
    let names = MAX_INCLUDE_DEPTH - 4;
    let result = preprocess(&chain(names));
    let text = result.to_text();
    assert_eq!(text.matches('L').count(), names, "{text:?}");
    assert!(!text.contains('{'), "{text:?}");
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
}
