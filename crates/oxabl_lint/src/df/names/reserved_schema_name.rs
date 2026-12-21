//! `reserved-schema-name` lint (DF001).
//!
//! Fires on a table, field, index or sequence name that OpenEdge refuses when it
//! loads the `.df` file. The load stops and backs out the whole file, so the
//! mistake costs a deployment, not a warning. The snippet ids (`N01` ...) name
//! loads of `prodict/load_df.p` into an empty OpenEdge 12.8.9 database.
//!
//! ```text
//! ADD TABLE "for"
//!   AREA "Schema Area"
//!   DUMP-NAME "for"
//! ```
//!
//! The load says `OpenEdge keywords can not be object names.` Rename the table,
//! for example to `for-rec`, and the file loads.
//!
//! # What is reported
//!
//! The names judged are the first name of an `ADD TABLE`, `ADD FIELD`,
//! `ADD INDEX` and `ADD SEQUENCE`, and the new name of a `RENAME TABLE` and a
//! `RENAME FIELD`. The finding sits on the quoted name. A name is read as the
//! loader reads it: `""` is one quote.
//!
//! | Name | Object | Snippets | OpenEdge says |
//! |---|---|---|---|
//! | an ABL keyword, or a legal abbreviation of one (`for`, `defi`) | table, field, index, sequence; the new name of a table or field rename | N01, N02, N04, N05, N06, N16, N17 | `OpenEdge keywords can not be object names.` |
//! | more than 32 characters | table, field, index, sequence | N08, N18 | `Identifier was left blank or is more than 32 characters. (1700)` (a sequence: `Maximum number of sequences has been reached.`) |
//! | a first character that is not a letter or `_` | table, field, index, sequence | N09, N19 | `The first character of <name> must be alphabetic. (257)` (a sequence: as above) |
//! | a character other than a letter, a digit, `#`, `$`, `%`, `&`, `-` or `_` (a space, a dot, a non-ASCII letter) | table, field, index, sequence | N10, N11, N14, N20 | `The character <c> is not permitted in name <name>. (274)` (a sequence: as above) |
//! | an empty name | table | N21 | `Identifier was left blank or is more than 32 characters. (1700)` |
//!
//! The message that OpenEdge gives for a bad sequence name that is not a
//! keyword is misleading: a valid sequence loads into the same database. The
//! help text of the finding says the rule and not that message.
//!
//! A 32-character name, `_mine`, `a#$%&-_` and the unreserved keyword `date`
//! load (N03, N07, N12, N13, N15) and give no finding.
//!
//! # What is not reported, and why
//!
//! A case that no row of the table in this module names gives no finding,
//! because no OpenEdge load decided it: an empty field, index or sequence name,
//! and the new name of an index or sequence rename, or a rename to a name that
//! is bad for a reason other than a keyword.
//!
//! An `UPDATE` or `DROP` names an object that exists, so it is not judged.

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{NameProblem, ObjectKind, SchemaNameKind, Verb, check_schema_name};

use super::super::{DfInput, directive_name};
use crate::registry::{FnRule, RuleMeta, groups};

/// Diagnostic code for `reserved-schema-name` (DF001).
pub const DF001: &str = "DF001";
pub const NAME: &str = "reserved-schema-name";
pub const GROUP: &str = groups::DEFAULT;
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
pub const DESCRIPTION: &str = "A table, field, index or sequence name that OpenEdge refuses to \
     load: an ABL keyword or abbreviation of one, a name of more than 32 \
     characters, a first character that is not a letter or `_`, or a character that a name does \
     not allow.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF001, NAME, GROUP, DESCRIPTION).with_default_severity(DEFAULT_SEVERITY),
    check,
);

/// What is wrong with a name, without the details that only the message needs.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Shape {
    Reserved,
    TooLong,
    FirstCharacter,
    Character,
    Empty,
}

/// Which name of a directive a row judges.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Place {
    /// The first name of an `ADD`.
    Add,
    /// The `TO` name of a `RENAME`.
    RenameTo,
}

/// One case of the table of OpenEdge results.
#[derive(Debug)]
struct Row {
    place: Place,
    kind: SchemaNameKind,
    shape: Shape,
    /// Whether OpenEdge refused the load. A row that is not confirmed gives no
    /// finding.
    confirmed: bool,
}

const fn row(place: Place, kind: SchemaNameKind, shape: Shape, confirmed: bool) -> Row {
    Row {
        place,
        kind,
        shape,
        confirmed,
    }
}

use Place::{Add, RenameTo};
use SchemaNameKind::{Field, Index, Sequence, Table};
use Shape::{Character, Empty, FirstCharacter, Reserved, TooLong};

/// The snippet ids of the OpenEdge run are in the comment of each row. A case
/// that no row names gives no finding.
const ROWS: &[Row] = &[
    row(Add, Table, Reserved, true),          // N01 N02
    row(Add, Field, Reserved, true),          // N04
    row(Add, Index, Reserved, true),          // N05
    row(Add, Sequence, Reserved, true),       // N06 and a second run with `for`
    row(Add, Table, TooLong, true),           // N08
    row(Add, Table, FirstCharacter, true),    // N09
    row(Add, Table, Character, true),         // N10 N11 N14
    row(Add, Field, TooLong, true),           // N18a
    row(Add, Index, TooLong, true),           // N18b
    row(Add, Sequence, TooLong, true),        // N18c
    row(Add, Field, FirstCharacter, true),    // N19a
    row(Add, Index, FirstCharacter, true),    // N19b
    row(Add, Sequence, FirstCharacter, true), // N19c
    row(Add, Field, Character, true),         // N20a
    row(Add, Index, Character, true),         // N20b
    row(Add, Sequence, Character, true),      // N20c
    row(Add, Table, Empty, true),             // N21
    row(RenameTo, Table, Reserved, true),     // N16
    row(RenameTo, Field, Reserved, true),     // N17
];

fn shape(problem: NameProblem) -> Shape {
    match problem {
        NameProblem::Reserved => Reserved,
        NameProblem::TooLong { .. } => TooLong,
        NameProblem::FirstCharacter { .. } => FirstCharacter,
        NameProblem::Character { .. } => Character,
        NameProblem::Empty => Empty,
    }
}

fn confirmed(place: Place, kind: SchemaNameKind, shape: Shape) -> bool {
    ROWS.iter()
        .find(|row| row.place == place && row.kind == kind && row.shape == shape)
        .is_some_and(|row| row.confirmed)
}

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let tree = input.tree;
    let mut out = Vec::new();
    for directive in tree.directives() {
        let Some((place, kind, at)) = judged_name(directive.verb, directive.object) else {
            continue;
        };
        let Some(name) = directive_name(tree, directive, at) else {
            continue;
        };
        let Err(problem) = check_schema_name(kind, &name) else {
            continue;
        };
        if !confirmed(place, kind, shape(problem)) {
            continue;
        }
        let span = input.name_span(directive, at);
        out.push(finding(input, kind, &name, problem, span));
    }
    out
}

/// Which name of a directive the rule judges: its place, the kind of object and
/// the index in `Directive::names`. `None` for a directive that names no new
/// name.
fn judged_name(verb: Verb, object: ObjectKind) -> Option<(Place, SchemaNameKind, usize)> {
    let kind = match object {
        ObjectKind::Table => Table,
        ObjectKind::Field => Field,
        ObjectKind::Index => Index,
        ObjectKind::Sequence => Sequence,
        _ => return None,
    };
    match verb {
        Verb::Add => Some((Add, kind, 0)),
        // `RENAME TABLE "a" TO "b"`, `RENAME SEQUENCE "a" TO "b"` and
        // `RENAME INDEX "a" TO "b" ON "t"` hold the new name second;
        // `RENAME FIELD "a" OF "t" TO "b"` holds it third.
        Verb::Rename => Some((RenameTo, kind, if kind == Field { 2 } else { 1 })),
        _ => None,
    }
}

fn finding(
    input: &DfInput<'_>,
    kind: SchemaNameKind,
    name: &str,
    problem: NameProblem,
    span: oxabl_ast::Span,
) -> Diagnostic {
    let object = kind_word(kind);
    let article = if kind == Index { "an" } else { "a" };
    let (message, rule) = match problem {
        NameProblem::Reserved => (
            format!("`{name}` is an ABL keyword, so it cannot name {article} {object}"),
            "OpenEdge keywords can not be object names.".to_string(),
        ),
        NameProblem::TooLong { length, max } => (
            format!("`{name}` has {length} characters; {article} {object} name has at most {max}"),
            "Identifier was left blank or is more than 32 characters. (1700)".to_string(),
        ),
        NameProblem::FirstCharacter { character } => (
            format!("{article} {object} name starts with a letter or `_`, not `{character}`"),
            format!("The first character of {name} must be alphabetic. (257)"),
        ),
        NameProblem::Character { character, .. } => (
            format!("`{character}` is not allowed in the {object} name `{name}`"),
            format!("The character {character} is not permitted in name {name}. (274)"),
        ),
        NameProblem::Empty => (
            format!("{article} {object} name is empty"),
            "Identifier was left blank or is more than 32 characters. (1700)".to_string(),
        ),
    };
    // OpenEdge reports a bad sequence name that is not a keyword as a full
    // table of sequences, which names no cause: give the rule instead.
    let help = if kind == Sequence && problem != NameProblem::Reserved {
        format!(
            "OpenEdge refuses to load the file. It reports \"Maximum number of sequences has \
             been reached.\" for this name, which does not name the cause. The rule is: {rule}"
        )
    } else {
        format!("OpenEdge refuses to load the file: \"{rule}\"")
    };
    input.finding(DF001, message, span).with_help(help)
}

fn kind_word(kind: SchemaNameKind) -> &'static str {
    match kind {
        Table => "table",
        Field => "field",
        Index => "index",
        Sequence => "sequence",
    }
}
