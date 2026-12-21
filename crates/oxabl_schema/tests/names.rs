use oxabl_schema::{NameProblem, SCHEMA_NAME_LENGTH_MAX, SchemaNameKind, check_schema_name};

fn problem(kind: SchemaNameKind, name: &str) -> NameProblem {
    check_schema_name(kind, name).expect_err("name must be refused")
}

#[test]
fn every_name_problem_is_reported() {
    assert_eq!(problem(SchemaNameKind::Table, ""), NameProblem::Empty);
    assert_eq!(
        problem(SchemaNameKind::Table, "1abc"),
        NameProblem::FirstCharacter { character: '1' }
    );
    assert_eq!(
        problem(SchemaNameKind::Table, "é"),
        NameProblem::FirstCharacter { character: 'é' }
    );
    assert_eq!(
        problem(SchemaNameKind::Table, "a.b"),
        NameProblem::Character {
            offset: 1,
            character: '.'
        }
    );
    assert_eq!(
        problem(SchemaNameKind::Table, "a b"),
        NameProblem::Character {
            offset: 1,
            character: ' '
        }
    );
    assert_eq!(
        problem(SchemaNameKind::Table, "größe"),
        NameProblem::Character {
            offset: 2,
            character: 'ö'
        }
    );
}

#[test]
fn the_length_limit_counts_characters_and_is_checked_after_empty() {
    let valid = "a".repeat(32);
    let too_long = "a".repeat(33);
    assert_eq!(SCHEMA_NAME_LENGTH_MAX, 32);
    assert_eq!(check_schema_name(SchemaNameKind::Table, &valid), Ok(()));
    assert_eq!(
        problem(SchemaNameKind::Table, &too_long),
        NameProblem::TooLong {
            length: 33,
            max: 32,
        }
    );
}

#[test]
fn every_allowed_punctuation_mark_is_accepted_after_the_first_character() {
    assert_eq!(check_schema_name(SchemaNameKind::Table, "a#$%&-_"), Ok(()));
    assert_eq!(check_schema_name(SchemaNameKind::Table, "each2"), Ok(()));
    // The Data Dictionary accepts a leading underscore, including for a name
    // that looks like a metaschema table.
    assert_eq!(check_schema_name(SchemaNameKind::Table, "_mine"), Ok(()));
    assert_eq!(check_schema_name(SchemaNameKind::Table, "_file"), Ok(()));
}

#[test]
fn reserved_words_are_refused_for_every_object_kind() {
    for kind in [
        SchemaNameKind::Table,
        SchemaNameKind::Field,
        SchemaNameKind::Index,
        SchemaNameKind::Sequence,
    ] {
        assert_eq!(problem(kind, "for"), NameProblem::Reserved);
        assert_eq!(problem(kind, "defi"), NameProblem::Reserved);
        assert_eq!(problem(kind, "default"), NameProblem::Reserved);
    }
    assert_eq!(
        problem(SchemaNameKind::Field, "each"),
        NameProblem::Reserved
    );
    assert_eq!(problem(SchemaNameKind::Field, "def"), NameProblem::Reserved);
}
