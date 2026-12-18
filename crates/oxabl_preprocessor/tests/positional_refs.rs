//! The positional references `{1}`, `{2}` of an include: where each one reads
//! its argument, what a missing one does, and the text around it. All inputs
//! are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor, SpanNode};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str, include: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/p.i"), include);
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .expect("a source with no fatal error")
}

fn text(source: &str, include: &str) -> String {
    preprocess(source, include).to_text().to_string()
}

fn empty_chunks(nodes: &[SpanNode]) -> usize {
    nodes
        .iter()
        .map(|node| match node {
            SpanNode::Chunk { start, end, .. } => usize::from(start == end),
            SpanNode::Include { children, .. } => empty_chunks(children),
        })
        .sum()
}

#[test]
fn each_reference_reads_its_own_argument() {
    assert_eq!(text("{p.i a b c}", "<{1}|{2}|{3}>"), "<a|b|c>");
    assert_eq!(text("{p.i a b}", "{2}{1}"), "ba");
    assert_eq!(text("{p.i a b}", "[{1}][{2}]"), "[a][b]");
    assert_eq!(
        text("{p.i 1 2 3 4 5 6 7 8 9 10 11}", "{10}-{11}-{1}"),
        "10-11-1"
    );
    assert_eq!(text("{p.i \"x y\" z}", "{1}/{2}"), "x y/z");
}

#[test]
fn references_that_touch_leave_no_empty_chunk() {
    for include in ["{1}{2}", "{1}{2}{1}", "x{1}{2}", "{1}", "{1}\n{2}"] {
        let result = preprocess("{p.i a b}", include);
        assert_eq!(empty_chunks(&result.tree), 0, "{include:?}");
    }
    assert_eq!(text("{p.i a b}", "{1}{2}"), "ab");
}

#[test]
fn a_missing_argument_in_an_include_is_elided_and_the_text_stays() {
    let result = preprocess("{p.i a}", "x{1}y{2}z");
    assert_eq!(&*result.to_text(), "xayz");
    assert_eq!(result.elided_offsets().len(), 1);
    let result = preprocess("{p.i a b}", "x{1}y{2}z");
    assert!(result.elided_offsets().is_empty());
    let result = preprocess("{p.i}", "x{1}y");
    assert_eq!(&*result.to_text(), "xy");
    assert_eq!(result.elided_offsets().len(), 1);
}

#[test]
fn a_reference_outside_an_include_stays_as_written() {
    let result = preprocess("x {1} y {22} z", "unused");
    assert_eq!(&*result.to_text(), "x {1} y {22} z");
    assert!(result.elided_offsets().is_empty());
}

#[test]
fn a_brace_that_is_no_reference_stays_as_written() {
    for include in [
        "{", "{1", "{1a}", "{}", "{ 1}", "a{", "{1 }", "{-1}", "{1}{",
    ] {
        let out = text("{p.i a}", include);
        assert!(!out.is_empty(), "{include:?}");
        assert_eq!(out, include.replace("{1}", "a"), "{include:?}");
    }
    assert_eq!(text("abc {", "unused"), "abc {");
    assert_eq!(text("abc {1", "unused"), "abc {1");
}

#[test]
fn an_argument_that_ends_with_a_tilde_is_reported() {
    let result = preprocess("{p.i a~}", "[{1}]");
    assert_eq!(result.diagnostics.len(), 1, "{:?}", result.diagnostics);
}
