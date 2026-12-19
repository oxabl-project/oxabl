//! How the body scan reads comments, strings and braces that are not
//! references: they stay text. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

const CHK: &str = "CHECK <{&fname}> <{&fact}>\n";

fn preprocess(source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/chk.i"), CHK);
    fs.insert(PathBuf::from("/inc/self.i"), "x, {self.i}");
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn text(source: &str) -> String {
    preprocess(source).to_text().to_string()
}

#[test]
fn a_line_comment_hides_directives_and_references() {
    assert_eq!(
        text("&GLOBAL-DEFINE n v\n// {&n} &SCOPED-DEFINE z 1\nB {&z}|"),
        "// {&n} &SCOPED-DEFINE z 1\nB |"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE n v\nA /{&n}/ B"),
        "A /v/ B",
        "a single slash starts no comment"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE n v\nA / // {&n}\n{&n}"),
        "A / // {&n}\nv"
    );
}

#[test]
fn a_brace_that_is_no_reference_stays_text() {
    assert_eq!(text("A {1x} B {12"), "A {1x} B {12");
    assert_eq!(text("A {12x} B"), "A {12x} B");
}

#[test]
fn a_string_that_ends_with_the_text_keeps_its_last_bytes() {
    for source in [
        "A \"abc{",
        "A 'abc{",
        "A \"abc{&",
        "A 'abc{&",
        "A \"abc{1",
        "A \"abc~",
        "A \"abc{12",
        "A \"{",
        "A '{",
    ] {
        assert_eq!(text(source), source);
    }
}

#[test]
fn a_reference_inside_a_string_expands() {
    assert_eq!(text("&GLOBAL-DEFINE n v\nA \"x{&n}y\" B"), "A \"xvy\" B");
    assert_eq!(text("A \"x{&n}y\" B"), "A \"xy\" B");
    assert_eq!(text("A \"x~{&n}y\" B"), "A \"x~{&n}y\" B");
}

#[test]
fn a_value_with_text_before_the_open_of_an_include_keeps_the_text() {
    let open = "&GLOBAL-DEFINE OPEN pre ~{chk.i ~\n    &fname=\"x\" ~\n\n";
    assert_eq!(
        text(&format!("{open}{{&OPEN}} &fact=\"1\" }}Z")),
        "pre CHECK <x> <1>\nZ"
    );
    let open = "&GLOBAL-DEFINE OPEN ~{chk.i ~\n    &fname=\"x\" ~\n\n";
    assert_eq!(
        text(&format!("{open}{{&OPEN}} &fact=\"1\" }}Z")),
        "CHECK <x> <1>\nZ"
    );
}

#[test]
fn the_text_after_an_open_include_closes_at_the_first_unescaped_brace() {
    let open = "&GLOBAL-DEFINE OPEN ~{chk.i ~\n    &fname=\"x\" ~\n\n";
    let run = |tail: &str| text(&format!("{open}{tail}"));
    assert_eq!(run("A {&OPEN} &fact=\"1~}\" } B"), "A CHECK <x> <1}>\n B");
    assert_eq!(run("A {&OPEN} &fact=\"~~\" } B"), "A CHECK <x> <~>\n B");
    assert_eq!(
        run("A {&OPEN} &fact=\"1\" ~} B"),
        "A {chk.i     &fname=\"x\"  &fact=\"1\" ~} B",
        "an escaped brace closes nothing"
    );
    assert_eq!(run("A {&OPEN} &fact=\"{x}\" } B"), "A CHECK <x> <>\n B");
    assert_eq!(
        run("A {&OPEN} &fact=\"{x}\" B"),
        "A {chk.i     &fname=\"x\"  &fact=\"{x}\" B",
        "a brace pair is balanced, so nothing closes the reference"
    );
}

#[test]
fn a_name_in_the_text_after_an_open_include_is_read_where_it_is_used() {
    let open = "&GLOBAL-DEFINE OPEN ~{chk.i ~\n    &fname=\"x\" ~\n\n";
    let run = |tail: &str| text(&format!("{open}{tail}"));
    assert_eq!(
        run("&GLOBAL-DEFINE MOVE a\nA {&OPEN} &fact=\"1\" {&MOVE} } B"),
        "A CHECK <x> <1>\n B"
    );
    assert_eq!(
        run("&GLOBAL-DEFINE MOVE a}b\nA {&OPEN} &fact=\"1\" {&MOVE} B"),
        "A {chk.i     &fname=\"x\"  &fact=\"1\" a}b B",
        "a value with a brace of its own moves the end of the reference"
    );
    assert_eq!(
        run("&GLOBAL-DEFINE MOVE a{b\nA {&OPEN} &fact=\"1\" {&MOVE} } B"),
        "A {chk.i     &fname=\"x\"  &fact=\"1\" a B"
    );
    assert_eq!(
        run("&GLOBAL-DEFINE n z\nA {&OPEN} &fact=\"{&n}\" } B"),
        "A CHECK <x> <z>\n B"
    );
}

#[test]
fn an_include_that_closes_a_cycle_leaves_no_text_in_a_list() {
    // A missing file keeps its reference as text, so that a parser sees an
    // include node. A cycle is no missing file: its reference is dropped.
    assert_eq!(text("f(a, {self.i})"), "f(a, x, )");
    assert_eq!(text("f({gone.i}, a)"), "f({gone.i}, a)");
}

#[test]
fn an_empty_brace_pair_in_the_text_after_an_open_include_is_balanced() {
    let open = "&GLOBAL-DEFINE OPEN ~{chk.i ~\n    &fname=\"x\" ~\n\n";
    assert_eq!(
        text(&format!("{open}A {{&OPEN}} &fact=\"{{}}\" }} B")),
        "A CHECK <x> <{}>\n B"
    );
}
