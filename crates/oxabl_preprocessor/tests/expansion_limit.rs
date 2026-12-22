//! What counts against the expansion limit of a run (`PREPROC011`, 32 MiB):
//! the bytes of the text that it builds, a fixed cost for each node, and the
//! bytes that a search for the closing brace of a reference reads in vain. All
//! inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str, files: &[(&str, String)]) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), text.clone());
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn codes(result: &PreprocessedFile) -> Vec<&'static str> {
    let mut codes: Vec<_> = result.diagnostics.iter().map(|d| d.code.0).collect();
    codes.dedup();
    codes
}

fn limit_diagnostics(result: &PreprocessedFile) -> usize {
    result
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == "PREPROC011")
        .count()
}

/// A text so long that charging each of its bytes the cost of a node (256)
/// would pass the limit with one use.
const LONG: usize = 140_000;

#[test]
fn an_include_costs_its_bytes_and_a_node_and_not_a_node_for_each_byte() {
    let files = [("/inc/big.i", "x".repeat(LONG))];
    let result = preprocess("{big.i}", &files);
    assert_eq!(limit_diagnostics(&result), 0, "{:?}", codes(&result));
    assert_eq!(result.to_text().len(), LONG);
}

#[test]
fn a_name_costs_its_bytes_and_a_node_and_not_a_node_for_each_byte() {
    let source = format!("&GLOBAL-DEFINE big {}\n{{&big}}", "x".repeat(LONG));
    let result = preprocess(&source, &[]);
    assert_eq!(limit_diagnostics(&result), 0, "{:?}", codes(&result));
    assert_eq!(result.to_text().len(), LONG);
}

#[test]
fn an_include_that_a_name_opens_costs_its_bytes_and_a_node() {
    let files = [("/inc/chk.i", "C".to_string())];
    let source = format!(
        "&GLOBAL-DEFINE OPEN ~{{chk.i {} ~\n\n{{&OPEN}} }}Z",
        "x".repeat(LONG)
    );
    let result = preprocess(&source, &files);
    assert_eq!(limit_diagnostics(&result), 0, "{:?}", codes(&result));
    assert_eq!(&*result.to_text(), "CZ");
}

/// The text of an include that holds one use of a name that opens an include
/// reference that nothing closes, after `pad` bytes, and then `gap`: a text in
/// which the search for a closing brace reads some bytes in vain.
fn include_text(pad: usize, gap: &str) -> String {
    format!("{}{{&OPEN}}{gap}\n", "p".repeat(pad))
}

/// The gaps with the part of the search that they make count against the limit.
fn gaps() -> Vec<(&'static str, String)> {
    let spaces = |n: usize| " ".repeat(n);
    vec![
        ("bytes with no brace", spaces(4100)),
        (
            "a name reference that never closes",
            format!("{{&{}", spaces(4100)),
        ),
        (
            "a name whose value moves the end of the reference",
            format!("{}{{&MOVE}}{}", spaces(2000), spaces(2100)),
        ),
    ]
}

fn scan_run(pad: usize, gap: &str, includes: usize) -> PreprocessedFile {
    let source = format!(
        "&GLOBAL-DEFINE OPEN ~{{chk.i a\n&GLOBAL-DEFINE MOVE a}}b\n{}",
        "{f.i}\n".repeat(includes)
    );
    let files = [
        ("/inc/chk.i", "C".to_string()),
        ("/inc/f.i", include_text(pad, gap)),
    ];
    preprocess(&source, &files)
}

#[test]
fn the_scans_that_find_no_closer_count_what_they_read() {
    // Each include costs its bytes and a node, 4,400 or more, and its search
    // reads at least 2,000 bytes. Without the search the run would need over
    // 7,000 includes to pass the limit, and with it fewer than 6,000.
    for (what, gap) in gaps() {
        let result = scan_run(0, &gap, 6000);
        assert_eq!(
            limit_diagnostics(&result),
            1,
            "{what}: {:?}",
            codes(&result)
        );
        assert!(result.missed_expansion, "{what}");
    }
}

#[test]
fn a_search_is_charged_for_the_bytes_it_reads_and_not_for_where_it_starts() {
    // The search of each include starts 150,000 bytes into its text. A cost
    // that grew with the place would pass the limit within 100 includes.
    for (what, gap) in gaps() {
        let result = scan_run(150_000, &gap, 100);
        assert_eq!(
            limit_diagnostics(&result),
            0,
            "{what}: {:?}",
            codes(&result)
        );
    }
}

/// A positional reference that an argument fills costs the bytes of the
/// argument, so a few uses of a long argument pass the limit.
#[test]
fn positional_arguments_count_against_the_limit() {
    let argument = "x".repeat(1 << 20);
    let uses = "{1}".repeat(40);

    // In the value of a define of the include.
    let files = [(
        "/inc/define.i",
        format!("&SCOPED-DEFINE v {uses}\n{{&v}}\n"),
    )];
    let result = preprocess(&format!("{{define.i {argument}}}"), &files);
    assert_eq!(limit_diagnostics(&result), 1, "{:?}", codes(&result));

    // In the condition of an `&IF` of the include.
    let files = [(
        "/inc/condition.i",
        format!("&IF \"{uses}\" = \"x\" &THEN\nyes\n&ENDIF\n"),
    )];
    let result = preprocess(&format!("{{condition.i {argument}}}"), &files);
    assert_eq!(limit_diagnostics(&result), 1, "{:?}", codes(&result));

    // The same uses of a short argument stay far below the limit.
    let result = preprocess(
        "{define.i x}",
        &[(
            "/inc/define.i",
            format!("&SCOPED-DEFINE v {uses}\n{{&v}}\n"),
        )],
    );
    assert_eq!(limit_diagnostics(&result), 0, "{:?}", codes(&result));
}

/// What one use of a 1 MiB argument costs: the limit is crossed at the use that
/// takes the sum past 32 MiB, and not before.
#[test]
fn positional_arguments_cross_the_limit_where_their_bytes_pass_it() {
    let argument = "x".repeat(1 << 20);
    let in_define = |uses: usize| {
        let files = [(
            "/inc/define.i",
            format!("&SCOPED-DEFINE v {}\n{{&v}}\n", "{1}".repeat(uses)),
        )];
        limit_diagnostics(&preprocess(&format!("{{define.i {argument}}}"), &files))
    };
    let in_condition = |uses: usize| {
        let files = [(
            "/inc/condition.i",
            format!(
                "&IF \"{}\" = \"x\" &THEN\nyes\n&ENDIF\n",
                "{1}".repeat(uses)
            ),
        )];
        limit_diagnostics(&preprocess(&format!("{{condition.i {argument}}}"), &files))
    };
    // A define value is charged once for the references and once for its use.
    assert_eq!((in_define(15), in_define(16)), (0, 1));
    // A digit before a brace is no reference, so it is charged nothing.
    let files = [(
        "/inc/define.i",
        format!(
            "&SCOPED-DEFINE v {}{}\n{{&v}}\n",
            "{1}".repeat(15),
            "a1}".repeat(4)
        ),
    )];
    let result = preprocess(&format!("{{define.i {argument}}}"), &files);
    assert_eq!(limit_diagnostics(&result), 0, "{:?}", codes(&result));
    assert_eq!((in_condition(31), in_condition(32)), (0, 1));
}

#[test]
fn the_limit_that_a_built_name_passes_is_reported_at_its_reference() {
    let define = format!("&GLOBAL-DEFINE big {}\n", "x".repeat(LONG));
    // Each name reads the long value, and the uses pass the limit together.
    let source = format!("{define}{}", "{&n-{&big}}".repeat(300));
    let fs = InMemoryFileSystem::new();
    let errors = Preprocessor::new(&fs, &[])
        .process_named(FileId::new(1), "main.p", &source)
        .expect_err("the limit is an error of the run");
    let reported: Vec<&str> = errors
        .iter()
        .filter(|d| d.code.0 == "PREPROC011")
        .map(|d| &source[d.span.span.start as usize..d.span.span.end as usize])
        .collect();
    assert_eq!(reported, ["{"]);
}
