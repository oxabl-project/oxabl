//! Which stretches of text a run keeps, as the span tree shows them: no chunk
//! is empty, and the text of a branch that is not taken is never a chunk, next
//! to every kind of directive. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor, SpanNode};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/a.i"), "AA");
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .expect("a source with no fatal error")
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
fn a_directive_that_follows_another_leaves_no_empty_chunk() {
    // Each source has every kind of directive directly after another one, or
    // at the start of the text.
    for source in [
        "&SCOPED-DEFINE a 1\n&SCOPED-DEFINE b 2\nX",
        "&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE b 2\nX",
        "&SCOPED-DEFINE a 1\n&UNDEFINE a\nX",
        "&UNDEFINE a\n&UNDEFINE b\nX",
        "&MESSAGE one\n&MESSAGE two\nX",
        "&SCOPED-DEFINE a 1\n&IF TRUE &THEN\n&ELSE\nX\n&ENDIF\n",
        "&IF TRUE &THEN\n&ELSE\n&ENDIF\nX",
        "&IF FALSE &THEN\n&ELSEIF TRUE &THEN\n&ENDIF\nX",
        "&IF FALSE &THEN\n&ELSEIF FALSE &THEN\n&ELSE\n&ENDIF\nX",
        "&IF TRUE &THEN\n&IF TRUE &THEN\n&ENDIF\n&ENDIF\nX",
        "&IF TRUE &THEN\n&ELSEIF TRUE &THEN\nX\n&ENDIF\n",
        "&GLOBAL-DEFINE n v\n{&n}X",
        "{a.i}X",
        "\"{a.i}{a.i}\"",
    ] {
        let result = preprocess(source);
        assert_eq!(
            empty_chunks(&result.tree),
            0,
            "{source:?}: {:?}",
            result.tree
        );
    }
}

#[test]
fn a_directive_at_the_end_of_the_text_leaves_no_empty_chunk() {
    for source in [
        "X\n&SCOPED-DEFINE a 1\n",
        "X\n&GLOBAL-DEFINE a 1\n",
        "X\n&UNDEFINE a\n",
        "X\n&IF TRUE &THEN\nY\n&ENDIF\n",
        "X\n&IF TRUE &THEN\nY\n&ELSE\n&ENDIF\n",
        "X\n&IF FALSE &THEN\n&ELSEIF TRUE &THEN\n&ENDIF\n",
        "X\n&MESSAGE note\n",
    ] {
        let result = preprocess(source);
        assert_eq!(
            empty_chunks(&result.tree),
            0,
            "{source:?}: {:?}",
            result.tree
        );
        assert_eq!(result.to_text().chars().next(), Some('X'), "{source:?}");
    }
}

#[test]
fn text_before_a_directive_in_a_branch_that_is_not_taken_is_dropped() {
    for directive in [
        "&SCOPED-DEFINE a 1",
        "&GLOBAL-DEFINE a 1",
        "&UNDEFINE a",
        "&MESSAGE note",
        "&IF TRUE &THEN\nmore\n&ENDIF",
    ] {
        let source = format!("&IF FALSE &THEN\nskipped {directive}\nmore\n&ENDIF\nafter");
        let result = preprocess(&source);
        assert_eq!(&*result.to_text(), "after", "{directive:?}");
    }
    let source = "&IF TRUE &THEN\nA\n&ELSEIF TRUE &THEN\nskipped\n&ELSE\nskipped\n&ENDIF\nafter";
    assert_eq!(&*preprocess(source).to_text(), "A\nafter");
    let source = "&IF FALSE &THEN\nskipped\n&ELSEIF FALSE &THEN\nskipped\n&ELSE\nB\n&ENDIF\nafter";
    assert_eq!(&*preprocess(source).to_text(), "B\nafter");
}

#[test]
fn a_message_directive_ends_at_its_line_feed() {
    assert_eq!(
        &*preprocess("&MESSAGE one\n&MESSAGE two\nX").to_text(),
        "\n\nX"
    );
    assert_eq!(&*preprocess("A\n&MESSAGE one\nB").to_text(), "A\n\nB");
}
