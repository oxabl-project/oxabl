//! The escaped include references of a define value (`~{file.i ~}`): which ones
//! the run reads as nested references, which stay text, and what the text of
//! one that nothing closes becomes. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

/// The text that `[{&v}]` gives after `v` is defined as `value`, with the
/// codes of the diagnostics.
fn run(value: &str) -> (String, Vec<&'static str>) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/a.i"), "A".to_string());
    fs.insert(PathBuf::from("/inc/b.i"), "B".to_string());
    fs.insert(PathBuf::from("/inc/p.i"), "<{1}>".to_string());
    let paths = vec![PathBuf::from("/inc")];
    let source = format!("&SCOPED-DEFINE v {value}\n[{{&v}}]");
    let result = Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", &source)
        .unwrap();
    let codes = result.diagnostics.iter().map(|d| d.code.0).collect();
    (result.to_text().to_string(), codes)
}

fn text(value: &str) -> String {
    run(value).0
}

#[test]
fn a_whole_escaped_reference_outside_quotes_is_read_as_a_nested_one() {
    assert_eq!(text("x ~{a.i~} y"), "[x A y]");
    assert_eq!(text("~{p.i q~}"), "[<q>]");
    assert_eq!(text("~{a.i~} ~{b.i~}"), "[A B]");
    assert_eq!(text("x ~{a.i ~{b.i ~} ~}"), "[x A]");
    assert_eq!(text("plain"), "[plain]");
}

#[test]
fn a_brace_that_starts_no_include_reference_is_text() {
    for value in [
        "~{&n~}",
        "abc ~{&n~}",
        "~{1~}",
        "~{ ~}",
        "~{~}",
        "~{ &n~}",
        "a~{",
    ] {
        assert_eq!(text(value), format!("[{value}]"), "{value:?}");
    }
    // `~~` is one escaped tilde, so the brace after it is no escape.
    let (shown, codes) = run("~~{a.i~}");
    assert_eq!(shown, "[~~{a.i~}]");
    assert_eq!(codes, ["PREPROC008"]);
}

#[test]
fn a_reference_in_quotes_is_text_and_the_other_quote_does_not_hide_one() {
    for value in ["\"~{a.i~}\"", "'~{a.i~}'"] {
        assert_eq!(text(value), format!("[{value}]"), "{value:?}");
    }
    assert_eq!(text("\"x\" ~{a.i~}"), "[\"x\" A]");
    assert_eq!(text("'x' ~{a.i~}"), "['x' A]");
    assert_eq!(text("\"a'b\" ~{a.i~}"), "[\"a'b\" A]");
    assert_eq!(text("'a\"b' ~{a.i~}"), "['a\"b' A]");
    // The other quote inside a quote does not end it.
    for value in ["\"a'b ~{a.i~}\"", "'a\"b ~{a.i~}'"] {
        assert_eq!(text(value), format!("[{value}]"), "{value:?}");
    }
    assert_eq!(text("\"a'b ~{a.i~}\" ~{b.i~}"), "[\"a'b ~{a.i~}\" B]");
}

#[test]
fn an_open_that_nothing_closes_keeps_its_tilde_inside_quotes_only() {
    for (value, want) in [
        ("x \"~{a.i\" y ~{a.i", "[x \"~{a.i\" y {a.i]"),
        ("x '~{a.i' y ~{a.i", "[x '~{a.i' y {a.i]"),
        ("'a\"~{a.i' ~{a.i", "['a\"~{a.i' {a.i]"),
        ("\"x\" ~{a.i", "[\"x\" {a.i]"),
        ("'x' ~{a.i", "['x' {a.i]"),
    ] {
        assert_eq!(text(value), want, "{value:?}");
    }
    // A quote of the other kind inside a quote does not end it.
    assert_eq!(text("\"~{a.i' ~{a.i"), "[\"~{a.i' ~{a.i]");
}

#[test]
fn plain_braces_inside_an_escaped_reference_balance_or_end_the_search() {
    assert_eq!(text("~{a.i {b} ~}"), "[A]");
    // A plain `}` that no plain `{` opened ends the search for the `~}`.
    assert_eq!(text("~{a.i } ~}"), "[A ~}]");
    assert_eq!(text("}~{a.i~}"), "[}A]");
    // A plain `{` that nothing closes keeps the `~}` from closing anything.
    let (shown, codes) = run("~{a.i {b ~}");
    assert_eq!(shown, "[{a.i {b ~}]");
    assert_eq!(codes, ["PREPROC008", "PREPROC008"]);
}

#[test]
fn an_escaped_open_that_nothing_closes_becomes_a_plain_open() {
    let (shown, codes) = run("~{a.i");
    assert_eq!(shown, "[{a.i]");
    assert_eq!(codes, ["PREPROC008"]);
    // The tilde of any other escape stays.
    assert_eq!(text("~n ~{a.i~}"), "[~n A]");
}
