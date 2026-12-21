//! An `ADD` directive that the parser cannot read is an error, never a quiet
//! gap: a file cut inside a directive (OpenEdge refuses it with 11564 and backs
//! out the whole load, step TR06) must not read as a whole file, because
//! `oxabl db diff` and the delta trust a load with no error. All inputs are
//! synthetic or the fixtures of the repository.

use oxabl_common::FileId;
use oxabl_schema::{ObjectKind, Verb, parse_df, parse_df_tree};

const FIXTURES: &[&str] = &[
    include_str!("../fixtures/sp2k.df"),
    include_str!("../fixtures/print/directives.df"),
    include_str!("../fixtures/print/field-types.df"),
    include_str!("../fixtures/print/dump-pr01.df"),
    include_str!("../fixtures/delta/dump-inc/a.df"),
];

/// The `ADD` directives of `text` that make a table, field, index or sequence,
/// and the objects and the errors that the parser gives.
fn counts(text: &str) -> (usize, usize, usize) {
    let tree = parse_df_tree(text, FileId::new(1));
    let adds = tree
        .directives()
        .iter()
        .filter(|d| {
            d.verb == Verb::Add
                && matches!(
                    d.object,
                    ObjectKind::Table
                        | ObjectKind::Field
                        | ObjectKind::Index
                        | ObjectKind::Sequence
                )
        })
        .count();
    let outcome = parse_df(text, FileId::new(1));
    let objects = outcome.tables.len()
        + outcome.fields.len()
        + outcome.indexes.len()
        + outcome.sequences.len();
    let errors = outcome
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == "SCHEMA0001")
        .count();
    (adds, objects, errors)
}

#[test]
fn every_add_directive_gives_an_object_or_an_error_at_each_cut_of_a_file() {
    let mut cuts = 0u32;
    let mut errors_seen = 0u32;
    for text in FIXTURES {
        let tree = parse_df_tree(text, FileId::new(1));
        // The end of every token: a file cut there.
        let ends: Vec<usize> = tree.tokens().iter().map(|t| t.span.end as usize).collect();
        for end in ends.into_iter().step_by(3) {
            let prefix = &text[..end];
            let (adds, objects, errors) = counts(prefix);
            assert!(
                objects + errors >= adds,
                "{adds} ADD directives, {objects} objects and {errors} errors for the cut:\n{}",
                &prefix[prefix.len().saturating_sub(160)..]
            );
            cuts += 1;
            errors_seen += u32::from(errors > 0);
        }
    }
    // The test cuts many files inside a directive, and some of them are errors.
    assert!(
        cuts > 1000 && errors_seen > 100,
        "{cuts} cuts, {errors_seen} with an error"
    );
}

#[test]
fn a_field_with_no_type_and_an_add_header_that_is_not_read_are_errors() {
    for text in [
        "ADD TABLE \"t\"\n\nADD FIELD \"g\" OF \"t\" AS\n",
        "ADD TABLE \"t\"\n\nADD FIELD \"g\" OF \"t\"\n",
        "ADD TABLE \"t\"\n\nADD FIELD \"g\"\n",
        "ADD TABLE \"t\"\n\nADD PRIMARY SEQUENCE \"z\"\n",
        "ADD TABLE \"t\"\n\nADD INDEX \"i\" ON\n",
        "ADD SEQUENCE\n",
    ] {
        let (adds, objects, errors) = counts(text);
        assert!(
            errors > 0,
            "no error for {text:?} ({adds} adds, {objects} objects)"
        );
    }
    // Control: the forms that the model does not keep are no error.
    for text in [
        "ADD DATABASE \"d\"\n  TYPE \"x\"\n",
        "ADD CONSTRAINT \"c\" ON \"t\"\n  PRIMARY\n",
    ] {
        assert_eq!(counts(text).2, 0, "{text:?}");
    }
}
