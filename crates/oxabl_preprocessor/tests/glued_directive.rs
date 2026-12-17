//! A `&` directly after a word byte is part of the name: the compiler reads
//! `x&IF` and `x&ENDIF` as names and keeps the text. Each answer was checked
//! on the compiler's own preprocessor. All fixtures are synthetic ABL.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn expand(source: &str) -> (String, usize) {
    let fs = InMemoryFileSystem::new();
    let paths: Vec<PathBuf> = Vec::new();
    let result = Preprocessor::new(&fs, &paths)
        .process(FileId::new(1), source)
        .unwrap();
    (result.to_text().to_string(), result.diagnostics.len())
}

#[test]
fn a_name_with_a_directive_spelling_is_kept_and_raises_nothing() {
    let source = "DEFINE VARIABLE x&IF AS INTEGER NO-UNDO.\nx&IF = 1.\nMESSAGE x&IF.\n";
    assert_eq!(expand(source), (source.to_string(), 0));
    for name in [
        "x&ENDIF", "x&ELSE", "a1&IF", "a-&IF", "a_&IF", "a#&IF", "a$&IF", "a%&IF",
    ] {
        let source = format!("MESSAGE {name}.\n");
        assert_eq!(expand(&source), (source, 0), "{name}");
    }
}

#[test]
fn a_directive_after_a_delimiter_still_works() {
    let source = "MESSAGE a)&IF FALSE &THEN XX &ENDIF end.\n";
    assert_eq!(expand(source).0, "MESSAGE a)end.\n");
    let source = "MESSAGE a.&IF TRUE &THEN YY &ENDIF end.\n";
    assert_eq!(expand(source).0, "MESSAGE a.YY end.\n");
    // A directive at the start of the text and after white space.
    let source = "&IF FALSE &THEN XX &ENDIF\nMESSAGE a.\n";
    assert_eq!(expand(source).0.trim(), "MESSAGE a.");
}

/// A `&` after the keyword of a directive is glued too: `&ELSE&ENDIF` leaves
/// the block open, as the compiler reports.
#[test]
fn a_directive_glued_to_a_directive_is_text() {
    let (_, diagnostics) = expand("&IF TRUE &THEN\nA\n&ELSE&ENDIF\nB\n");
    assert!(diagnostics > 0, "the block must stay open");
}
