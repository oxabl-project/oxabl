//! `descending-inherited` (DB015).
//!
//! The rows ran on OpenEdge 12.8.9 with `INDEX-INFORMATION` (see the module
//! docs of the rule): a component with no direction takes the direction of the
//! one before it.

use oxabl_common::Severity;
use oxabl_lint::descending_inherited::run;

use super::{
    ACCESS_SCHEMA, check, check_elided_reference, check_lost_include, check_with_chain,
    check_with_recovered, help, labels, lines,
};

fn table(index: &str) -> String {
    format!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER\n    \
         FIELD d AS INTEGER\n    {index}.\n"
    )
}

/// The components that the rule names, in order, for the indexes of `index`.
fn named(index: &str) -> Vec<String> {
    let src = table(index);
    check(run, &src)
        .iter()
        .map(|d| src[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn the_first_component_with_no_direction_after_descending_is_reported() {
    // Directions of a, b, c, d: 0 1 1, 0 1 1 for the short form, 1 1 0 0.
    assert_eq!(named("INDEX i a b DESCENDING c"), ["c"]);
    assert_eq!(named("INDEX i a DESCENDING b"), ["b"]);
    assert_eq!(named("INDEX i IS PRIMARY UNIQUE a DESC b"), ["b"]);
    assert_eq!(named("INDEX i a DESCENDING b c ASCENDING d"), ["b"]);
    assert_eq!(named("INDEX i a DESCENDING b c d"), ["b"]);
    assert_eq!(
        named("INDEX i a DESCENDING b ASCENDING c DESCENDING d"),
        ["d"]
    );
}

#[test]
fn each_index_is_reported_once() {
    assert_eq!(
        named("INDEX i a DESCENDING b c INDEX j b DESCENDING c d INDEX k a b"),
        ["b", "c"]
    );
}

#[test]
fn a_direction_that_is_written_or_that_is_ascending_is_silent() {
    // `a DESCENDING b ASCENDING c` gave 1 0 0: `c` is ascending.
    for index in [
        "INDEX i a b DESCENDING",
        "INDEX i a DESCENDING b DESCENDING",
        "INDEX i a DESCENDING b ASCENDING c",
        "INDEX i a ASCENDING b DESCENDING c ASCENDING",
        "INDEX i a b c",
        "INDEX i a ASCENDING b",
        "INDEX i a DESCENDING",
    ] {
        assert!(named(index).is_empty(), "{index}");
    }
    // The control for them.
    assert_eq!(named("INDEX i a DESCENDING b"), ["b"]);
}

#[test]
fn the_finding_is_info_and_labels_the_descending_component() {
    let src = table("INDEX ByLine a DESCENDING b");
    let diags = check(run, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, Severity::Info);
    assert_eq!(
        diags[0].message,
        "`b` has no direction in the index `ByLine`, and sorts descending like the component \
         before it"
    );
    assert_eq!(
        help(&diags[0]),
        "Write `b DESCENDING` to say so, or `b ASCENDING` to sort it ascending."
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(3, "`a` is DESCENDING".to_string())]
    );
    assert_eq!(lines(&src, &diags), [3]);
}

#[test]
fn the_fix_writes_descending_and_keeps_the_order() {
    let src = table("INDEX i a b DESCENDING c");
    let diags = check(run, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    let fixes = &diags[0].fixes;
    assert_eq!(fixes.len(), 1);
    assert_eq!(fixes[0].title, "Add DESCENDING");
    assert!(fixes[0].preferred);
    let edit = &fixes[0].edits[0];
    assert_eq!(edit.new_text, " DESCENDING");
    let at = edit.span.span.start as usize;
    assert_eq!(edit.span.span.start, edit.span.span.end);
    let fixed = format!("{}{}{}", &src[..at], edit.new_text, &src[at..]);
    assert!(
        fixed.contains("INDEX i a b DESCENDING c DESCENDING."),
        "{fixed}"
    );
    assert!(check(run, &fixed).is_empty());
}

#[test]
fn a_definition_that_an_include_wrote_has_no_fix() {
    use oxabl_common::FileId;
    use oxabl_semantic::{AnalysisContext, analyze_file};

    let src = table("INDEX i a DESCENDING b");
    let tokens = oxabl_lexer::tokenize(&src);
    let program = oxabl_parser::Parser::new(&tokens, &src).parse_program();
    let schema = oxabl_schema::Schema::empty();
    let regions = [oxabl_ast::Span {
        start: 0,
        end: u32::try_from(src.len()).unwrap(),
    }];
    let run_in = |regions: &[oxabl_ast::Span]| {
        let ctx = AnalysisContext::new(FileId::UNKNOWN, &src, &schema, &program.pools)
            .with_include_regions(regions);
        let sem = analyze_file(program.statements, &ctx);
        run(program.statements, &sem, &ctx)
    };
    let written_by_an_include = run_in(&regions);
    assert_eq!(written_by_an_include.len(), 1);
    assert!(written_by_an_include[0].fixes.is_empty());
    let own = run_in(&[]);
    assert_eq!(own[0].fixes.len(), 1);
}

#[test]
fn nothing_is_reported_after_a_recovered_parse_or_a_lost_include() {
    let src = table("INDEX i a DESCENDING b");
    assert_eq!(check(run, &src).len(), 1);
    let broken = format!("{src}DEFINE .\n");
    assert!(check_with_recovered(run, super::ACCESS_SCHEMA, &broken).is_empty());
    assert!(check_lost_include(run, super::ACCESS_SCHEMA, &format!("@\n{src}")).is_empty());
}

/// `src` with every edit of the first fix of `diag` applied.
fn applied(src: &str, diag: &oxabl_common::Diagnostic) -> String {
    let mut out = src.to_string();
    let mut edits: Vec<_> = diag.fixes[0].edits.iter().collect();
    edits.sort_by_key(|e| std::cmp::Reverse(e.span.span.start));
    for edit in edits {
        let at = edit.span.span.start as usize;
        out.insert_str(at, &edit.new_text);
    }
    out
}

#[test]
fn one_fix_writes_descending_after_each_inherited_component_and_leaves_nothing() {
    for (index, edits, fixed) in [
        (
            "INDEX i a DESCENDING b c d",
            3,
            "INDEX i a DESCENDING b DESCENDING c DESCENDING d DESCENDING.",
        ),
        (
            "INDEX i a DESCENDING b ASCENDING c DESCENDING d",
            1,
            "INDEX i a DESCENDING b ASCENDING c DESCENDING d DESCENDING.",
        ),
        (
            "INDEX i a DESC b c d ASCENDING",
            2,
            "INDEX i a DESC b DESCENDING c DESCENDING d ASCENDING.",
        ),
    ] {
        let src = table(index);
        let diags = check(run, &src);
        assert_eq!(diags.len(), 1, "{index}: {diags:?}");
        assert_eq!(diags[0].fixes[0].edits.len(), edits, "{index}");
        let fixed_src = applied(&src, &diags[0]);
        assert!(fixed_src.contains(fixed), "{fixed_src}");
        // A second `--fix` run has nothing to fix.
        assert!(check(run, &fixed_src).is_empty(), "{fixed_src}");
    }
}

#[test]
fn a_definition_that_another_build_can_write_differently_has_no_finding_and_no_fix() {
    let control = table("INDEX i a DESCENDING b");
    assert_eq!(check(run, &control).len(), 1);
    // An `&IF` chain that follows the field and a reference that gave no text
    // can both put a word after it.
    let chain = table("INDEX i a DESCENDING b @");
    assert!(check_with_chain(run, ACCESS_SCHEMA, &chain).is_empty());
    let reference = table("INDEX i a DESCENDING b @");
    assert!(check_elided_reference(run, ACCESS_SCHEMA, &reference).is_empty());
}
