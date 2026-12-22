//! A define value that opens an include reference and leaves it for the text
//! after a use of the name to close: how many braces that text must close, and
//! which braces open nothing. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn run(source: &str) -> (String, Vec<&'static str>) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/chk.i"), "C".to_string());
    // The compiler includes an `{x}` inside the reference, and stops without it.
    fs.insert(PathBuf::from("/inc/x"), String::new());
    let paths = vec![PathBuf::from("/inc")];
    let result = Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap();
    let codes = result.diagnostics.iter().map(|d| d.code.0).collect();
    (result.to_text().to_string(), codes)
}

/// The text of a main file that defines `OPEN` as `value` and then writes
/// `{&OPEN}` and `after`.
fn after_use(value: &str, after: &str) -> (String, Vec<&'static str>) {
    run(&format!("&GLOBAL-DEFINE OPEN {value}\n\n{{&OPEN}} {after}"))
}

#[test]
fn the_text_after_a_use_closes_the_braces_that_the_value_leaves_open() {
    let closed = |text: &str| (text.to_string(), vec![]);
    assert_eq!(after_use("~{chk.i a", "}Z"), closed("\nCZ"));
    // A balanced pair in the value leaves one brace open.
    assert_eq!(after_use("~{chk.i {x}", "}Z"), closed("\nCZ"));
    // A brace that nothing closes in the value needs one more.
    assert_eq!(after_use("~{chk.i {x", "} }Z"), closed("\nCZ"));
    let (text, codes) = after_use("~{chk.i {x", "}Z");
    assert_eq!(text, "\n{chk.i {x }Z");
    assert_eq!(codes, ["PREPROC008", "PREPROC008"]);
    // A tilde escapes the brace after it, so it counts for nothing.
    assert_eq!(after_use("~{chk.i ~}", "}Z"), closed("\nC }Z"));
    assert_eq!(after_use("~{chk.i ~~}", "}Z"), closed("\nC }Z"));
    let (text, codes) = after_use("~{chk.i {x~}", "}Z");
    assert_eq!(text, "\n{chk.i {x~} }Z");
    assert_eq!(codes, ["PREPROC008", "PREPROC008"]);
    let (text, codes) = after_use("~{chk.i ~~{x", "}Z");
    assert_eq!(text, "\n{chk.i ~~{x }Z");
    assert_eq!(codes, ["PREPROC008", "PREPROC008"]);
}

#[test]
fn a_brace_after_an_escaped_tilde_opens_no_reference() {
    let (text, codes) = after_use("~~{chk.i a", "}Z");
    assert_eq!(text, "\n~~{chk.i a }Z");
    assert_eq!(codes, ["PREPROC008"]);
    let (text, codes) = after_use("x ~~{chk.i a", "}Z");
    assert_eq!(text, "\nx ~~{chk.i a }Z");
    assert_eq!(codes, ["PREPROC008"]);
    // A tilde that escapes the brace of the reference opens it, whatever comes before.
    assert_eq!(after_use("x~{chk.i a", "}Z"), ("\nxCZ".to_string(), vec![]));
}
