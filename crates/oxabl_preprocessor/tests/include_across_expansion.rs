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

#[test]
fn a_complete_escaped_reference_in_a_value_is_read_at_the_define() {
    // OpenEdge 12.8.9 reads `~{file~}` where the name is defined (error 293 on
    // the line of the define for a missing file) and the text after `{&X}` stays
    // code. The value is the text of the file.
    let result = preprocess_with(
        "&GLOBAL-DEFINE X ~{chk.i~}\nA {&X} B {other.i} C {&X} D",
        &[("/inc/chk.i", "<c>"), ("/inc/other.i", "<o>")],
    );
    assert_eq!(&*result.to_text(), "A <c> B <o> C <c> D");
    assert_clean(&result);
    let names: Vec<&str> = result
        .resolved_includes
        .iter()
        .map(|r| r.name.as_str())
        .collect();
    assert_eq!(names, ["chk.i", "other.i"]);
}

#[test]
fn a_missing_file_of_a_complete_escaped_reference_is_unresolved_at_the_define() {
    for define in ["~{zzm.i~}", "~{zzm.i ~}", "~{ zzm.i &a=\"1\" ~}"] {
        let result = preprocess_with(
            &format!("&GLOBAL-DEFINE X {define}\nA {{&X}} B {{other.i}} /* }} */"),
            &[("/inc/other.i", "<o>")],
        );
        assert_eq!(result.unresolved_includes.len(), 1, "for {define:?}");
        let unresolved = &result.unresolved_includes[0];
        assert_eq!(unresolved.name, "zzm.i", "for {define:?}");
        assert!(!unresolved.unterminated, "for {define:?}");
        // The include after the name is read as an include, and the text of the
        // line stays code.
        assert!(
            result.to_text().contains("A  B <o> /* } */"),
            "{:?}",
            result.to_text()
        );
        assert_eq!(result.resolved_includes.len(), 1, "for {define:?}");
    }
}

#[test]
fn an_escaped_reference_that_the_value_does_not_close_waits_for_the_text() {
    // The `~}` of the first reference closes it; the second has no `~}` of its
    // own and the text after the name closes it, as before.
    let result = preprocess(&format!(
        "&GLOBAL-DEFINE ONE ~{{chk.i ~}}\n{OPEN}A {{&ONE}} B {{&OPEN}} &fact=\"1\" }} C"
    ));
    assert_eq!(
        &*result.to_text(),
        "A CHECK <> <>\n B CHECK <main.p> <1>\n C"
    );
    assert_clean(&result);
}

#[test]
fn the_scans_that_find_no_closer_count_against_the_expansion_limit() {
    // Each use reads the 4,096 bytes after it for a `}` and finds none. The
    // reads add up to more than the limit, so the run stops expanding, as it
    // does for text that it builds.
    // The limit is 32 MiB (`MAX_EXPANSION_BYTES`).
    let uses = 32 * 1024 * 1024 / 4096 + 100;
    let mut text = String::from("&GLOBAL-DEFINE OPEN ~{chk.i a\n");
    for _ in 0..uses {
        text.push_str("{&OPEN}");
        text.push_str(&" ".repeat(4100));
        text.push('\n');
    }
    let result = preprocess(&text);
    let limit: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == "PREPROC011")
        .collect();
    assert_eq!(limit.len(), 1, "{:?}", result.diagnostics);
    assert!(result.missed_expansion);
}

#[test]
fn a_few_scans_that_find_no_closer_stay_inside_the_limit() {
    let mut text = String::from("&GLOBAL-DEFINE OPEN ~{chk.i a\n");
    for _ in 0..200 {
        text.push_str("{&OPEN}");
        text.push_str(&" ".repeat(4100));
        text.push('\n');
    }
    let result = preprocess(&text);
    assert!(
        !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC011"),
        "{:?}",
        result.diagnostics
    );
}
