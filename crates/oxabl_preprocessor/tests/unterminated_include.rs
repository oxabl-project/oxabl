//! An include reference that nothing closes: the report that names it, the
//! cap on the reports of one file, and the file that the name still resolves
//! to. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str, files: &[(&str, &str)]) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), (*text).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn messages(result: &PreprocessedFile) -> Vec<&str> {
    result
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == "PREPROC008")
        .map(|d| d.message.as_str())
        .collect()
}

#[test]
fn an_unclosed_reference_is_named_up_to_the_end_of_its_line_or_a_brace() {
    let result = preprocess("A {gone.i arg\nB\n", &[]);
    assert_eq!(
        messages(&result),
        ["unterminated include reference '{gone.i'"]
    );
    let result = preprocess("A {one.i {two.i\n", &[]);
    assert_eq!(
        messages(&result),
        [
            "unterminated include reference '{one.i'",
            "unterminated include reference '{two.i'"
        ]
    );
    let result = preprocess("A {one.i}x}\n", &[]);
    assert!(messages(&result).is_empty());
    let unresolved: Vec<_> = result.unresolved_includes.iter().collect();
    assert_eq!(unresolved.len(), 1);
    assert!(!unresolved[0].unterminated);
}

#[test]
fn an_unclosed_reference_whose_file_exists_is_still_a_dependency() {
    let result = preprocess("A {there.i\nB\n", &[("/inc/there.i", "T\n")]);
    assert_eq!(result.resolved_includes.len(), 1);
    assert_eq!(result.resolved_includes[0].name, "there.i");
    assert_eq!(messages(&result).len(), 1);
    // The text stays as written.
    assert!(
        result.to_text().contains("{there.i"),
        "{}",
        result.to_text()
    );
    assert!(!result.to_text().contains("T\n"));
}

#[test]
fn an_unclosed_reference_with_no_name_resolves_to_nothing() {
    let result = preprocess("A {\nB {\n", &[("/inc/x.i", "T\n")]);
    assert!(result.resolved_includes.is_empty());
}

#[test]
fn the_reports_of_one_file_stop_at_the_cap_and_the_last_one_says_so() {
    let cap = 100;
    let source: String = (0..cap + 20).map(|i| format!("{{gone{i}.i\n")).collect();
    let result = preprocess(&source, &[]);
    let reported = messages(&result);
    assert_eq!(reported.len(), cap);
    assert!(
        reported[..cap - 1]
            .iter()
            .all(|m| !m.contains("not reported")),
        "only the last one says that more are dropped"
    );
    assert!(reported[cap - 1].ends_with("; any more in this file are not reported"));
    assert_eq!(
        result
            .unresolved_includes
            .iter()
            .filter(|u| u.unterminated)
            .count(),
        cap
    );

    // Exactly as many as the cap: the last one still says so.
    let source: String = (0..cap).map(|i| format!("{{gone{i}.i\n")).collect();
    let result = preprocess(&source, &[]);
    let reported = messages(&result);
    assert_eq!(reported.len(), cap);
    assert!(reported[cap - 1].ends_with("not reported"));

    // One fewer: no report says so.
    let source: String = (0..cap - 1).map(|i| format!("{{gone{i}.i\n")).collect();
    let reported = messages(&preprocess(&source, &[])).len();
    assert_eq!(reported, cap - 1);

    // Past the cap a reference that resolves is still a dependency.
    let mut source: String = (0..cap + 5).map(|i| format!("{{gone{i}.i\n")).collect();
    source.push_str("{there.i\n");
    let result = preprocess(&source, &[("/inc/there.i", "T\n")]);
    assert_eq!(result.resolved_includes.len(), 1);
    assert_eq!(messages(&result).len(), cap);
}
