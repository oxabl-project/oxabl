//! An include reference that a `&GLOBAL-DEFINE` value opens and a later text
//! closes, read as `COMPILE ... PREPROCESS` reads it (OpenEdge 12.8.9).
//!
//! The compiler reads the value of a name where the name is used and goes on
//! with the text after it, so `{&open} &fact="x" {&close}` is one reference,
//! `{chk.i &fname="..." &fact="x" }`. A reference that nothing closes is an
//! error of the compiler (374).

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

const CHK: &str = "CHECK <{&fname}> <{&fact}>\n";

/// The value opens the reference over a line continuation, a blank line ends
/// the definition.
const OPEN: &str = "&GLOBAL-DEFINE OPEN ~{chk.i ~\n    &fname=\"~{&FILE-NAME}\" ~\n\n";

fn preprocess_with(source: &str, files: &[(&str, &str)]) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), *text);
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn preprocess(source: &str) -> PreprocessedFile {
    preprocess_with(source, &[("/inc/chk.i", CHK)])
}

fn assert_clean(result: &PreprocessedFile) {
    assert!(
        result.unresolved_includes.is_empty(),
        "{:?}",
        result.unresolved_includes
    );
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    assert!(result.text_losses.is_empty(), "{:?}", result.text_losses);
    assert!(!result.missed_expansion);
}

#[test]
fn a_later_name_closes_the_reference() {
    let result = preprocess(&format!(
        "{OPEN}&GLOBAL-DEFINE CLOSE }}\nA {{&OPEN}} &fact=\"x gt 0\" {{&CLOSE}} B"
    ));
    assert_eq!(&*result.to_text(), "A CHECK <main.p> <x gt 0>\n B");
    assert_clean(&result);
    assert_eq!(result.resolved_includes.len(), 1);
    assert_eq!(result.resolved_includes[0].name, "chk.i");
}

#[test]
fn a_brace_in_the_text_closes_the_reference() {
    let result = preprocess(&format!("{OPEN}A {{&OPEN}} &fact=\"1\" }} B"));
    assert_eq!(&*result.to_text(), "A CHECK <main.p> <1>\n B");
    assert_clean(&result);
}

#[test]
fn the_arguments_may_run_over_lines() {
    let result = preprocess(&format!(
        "{OPEN}&GLOBAL-DEFINE CLOSE }}\n{{&OPEN}}\n   &fact=\"1\"\n   {{&CLOSE}} B"
    ));
    assert_eq!(&*result.to_text(), "CHECK <main.p> <1>\n B");
    assert_clean(&result);
}

#[test]
fn the_text_after_the_closing_brace_of_a_value_is_source() {
    let result = preprocess(&format!(
        "{OPEN}&GLOBAL-DEFINE CLOSE }} MORE\nA {{&OPEN}} &fact=\"1\" {{&CLOSE}} B"
    ));
    assert_eq!(&*result.to_text(), "A CHECK <main.p> <1>\n MORE B");
    assert_clean(&result);
}

#[test]
fn a_missing_file_is_unresolved_and_not_unterminated() {
    let result = preprocess_with(
        &format!("{OPEN}A {{&OPEN}} &fact=\"1\" }} B"),
        &[("/inc/other.i", "")],
    );
    assert_eq!(result.unresolved_includes.len(), 1);
    let unresolved = &result.unresolved_includes[0];
    assert_eq!(unresolved.name, "chk.i");
    assert!(!unresolved.unterminated);
    assert!(result.missed_expansion);
}

#[test]
fn a_reference_that_nothing_closes_stays_unterminated() {
    for tail in [
        "A {&OPEN} &fact=\"1\" B",
        "&GLOBAL-DEFINE NOPE z\nA {&OPEN} &fact=\"1\" {&NOPE} B",
        "A {&OPEN} &fact=\"{&UNDEFINED}\" B",
    ] {
        let result = preprocess(&format!("{OPEN}{tail}"));
        assert!(
            result.unresolved_includes.iter().any(|u| u.unterminated),
            "for {tail:?}: {:?}",
            result.unresolved_includes
        );
        assert!(result.missed_expansion, "for {tail:?}");
    }
}

#[test]
fn a_name_that_closes_one_brace_too_many_is_not_read() {
    // The `{` of the text is open, so the value of the name closes it, not
    // the reference.
    let result = preprocess(&format!(
        "{OPEN}&GLOBAL-DEFINE CLOSE }}\nA {{&OPEN}} &fact=\"{{x\" {{&CLOSE}} B"
    ));
    assert!(
        result.unresolved_includes.iter().any(|u| u.unterminated),
        "{:?}",
        result.unresolved_includes
    );
}

#[test]
fn a_scan_window_that_ends_inside_a_character_does_not_panic() {
    // The window of the search for the closing brace is 4,096 bytes from the
    // name. A two-byte character on its edge must not split the text.
    for filler in ["\u{e9}", "\u{20ac}", "\u{1f600}"] {
        for pad in 0..4 {
            let text = format!(
                "&GLOBAL-DEFINE OPEN ~{{chk.i a\nX {{&OPEN}} {{&{}{}",
                "x".repeat(pad),
                filler.repeat(4200)
            );
            let result = preprocess(&text);
            assert!(
                result.unresolved_includes.iter().any(|u| u.unterminated),
                "{:?}",
                result.unresolved_includes
            );
        }
    }
}
