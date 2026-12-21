//! `invalid-index-definition` lint (DF007).
//!
//! Fires on an index that OpenEdge refuses when it loads the `.df` file. The
//! load stops and backs out the whole file. The snippet ids (`X01` ...) name
//! loads of `prodict/load_df.p` into an empty OpenEdge 12.8.9 database;
//! `docs/design/schema-rules.md` lists them.
//!
//! ```text
//! ADD INDEX "by-blob" ON "document"
//!   INDEX-FIELD "contents" ASCENDING
//! ```
//!
//! When `contents` is a BLOB, the load says `Neither BLOB nor CLOB fields may
//! participate in an index. (10889)`.
//!
//! # What is reported
//!
//! Each index that an `ADD INDEX` of the file declares is judged as the schema
//! holds it after the file. The finding sits on the field name of the
//! `INDEX-FIELD`, or on the index name when the index has no field.
//!
//! | Index | Snippets | OpenEdge says |
//! |---|---|---|
//! | an index field that the table does not have | X04 | `Cannot find field to index.` |
//! | an `INDEX-FIELD` with an empty name | X17 | `(7129)` |
//! | an index field that is BLOB or CLOB, also in a `WORD` index | X01, X02, X16 | `Neither BLOB nor CLOB fields may participate in an index. (10889)` |
//! | a `WORD` index with more than one component | X05 | `A word index can only have one component. (5394)` |
//! | an index field that is an array (`EXTENT`), in an index that is not `WORD` | X06 | `Array fields cannot be Index-Fields. (370)` |
//! | a `UNIQUE WORD` index | X07 | `A word index cannot be unique. (5395)` |
//! | an `ABBREVIATED` index field that is not the last one | X14 | `Abbreviate only allowed on last Index-Field which must be character. (362)` |
//! | an `ABBREVIATED` index field that is not character | X09 | the same message |
//! | more than 16 components | X10 | `The maximum number of index components is 16. (454)` |
//! | no `INDEX-FIELD` | X11 | `Incorrect attempt to create an index x with 0 index keys. (8176)` |
//!
//! # What is not reported, and why
//!
//! A `WORD` index on an integer field loads (X03), and an index that names the
//! same field twice loads (X08). Those rows were removed from the table above:
//! OpenEdge decides them, and it accepts them. A `WORD` index on a character
//! field and an index on a `datetime-tz` field also load (X12, X13), and so does
//! a `WORD` index on a character array field (X15): the array case is judged for
//! an index that is not `WORD`.
//!
//! An index that the schema does not hold under the name of the `ADD`, because
//! the file renames or drops it, gives no finding. So does an index whose
//! `INDEX-FIELD` attributes do not match the fields of the model, as after a
//! later `UPDATE INDEX` that changes them.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Index, SchemaType, Table};

use super::{field_span, paired_index_fields};
use crate::df::{DfInput, directive_name};
use crate::registry::{FnRule, RuleMeta, groups};

/// Diagnostic code for `invalid-index-definition` (DF007).
pub const DF007: &str = "DF007";
pub const NAME: &str = "invalid-index-definition";
pub const GROUP: &str = groups::DEFAULT;
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
pub const DESCRIPTION: &str = "An index definition that OpenEdge refuses to load: a field the \
     table does not have, a BLOB, CLOB or array field, a WORD index with two components or \
     UNIQUE, an ABBREVIATED field that is not last or not character, more than 16 components, \
     or no component.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF007, NAME, GROUP, DESCRIPTION).with_default_severity(DEFAULT_SEVERITY),
    check,
);

/// One case that an OpenEdge run refused. A case that no row names gives no
/// finding.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Case {
    MissingField,
    EmptyFieldName,
    LobField,
    WordComponents,
    ExtentField,
    WordUnique,
    AbbreviatedNotLast,
    AbbreviatedNotCharacter,
    TooManyFields,
    NoFields,
}

#[derive(Debug)]
struct Row {
    case: Case,
    /// The OpenEdge 12.8.9 loads of `docs/design/schema-rules.md` that decide the row.
    snippets: &'static str,
}

const fn row(case: Case, snippets: &'static str) -> Row {
    Row { case, snippets }
}

const ROWS: &[Row] = &[
    row(Case::MissingField, "X04"),
    row(Case::EmptyFieldName, "X17"),
    row(Case::LobField, "X01 X02 X16"),
    row(Case::WordComponents, "X05"),
    row(Case::ExtentField, "X06"),
    row(Case::WordUnique, "X07"),
    row(Case::AbbreviatedNotLast, "X14"),
    row(Case::AbbreviatedNotCharacter, "X09"),
    row(Case::TooManyFields, "X10"),
    row(Case::NoFields, "X11"),
];

fn refused(case: Case) -> bool {
    ROWS.iter().any(|row| row.case == case)
}

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let tree = input.tree;
    let mut out = Vec::new();
    for directive in tree.directives() {
        if directive.verb != oxabl_schema::Verb::Add
            || directive.object != oxabl_schema::ObjectKind::Index
        {
            continue;
        }
        let Some(table) =
            directive_name(tree, directive, 1).and_then(|name| input.schema.table(&name))
        else {
            continue;
        };
        let Some(index) = directive_name(tree, directive, 0).and_then(|name| {
            table
                .indexes
                .iter()
                .find(|index| index.display_name.eq_ignore_ascii_case(&name))
        }) else {
            continue;
        };
        check_index(input, directive, table, index, &mut out);
    }
    out
}

fn check_index(
    input: &DfInput<'_>,
    directive: &oxabl_schema::Directive,
    table: &Table,
    index: &Index,
    out: &mut Vec<Diagnostic>,
) {
    if index.fields.is_empty() {
        if refused(Case::NoFields) {
            let span = input.name_span(directive, 0);
            out.push(finding(input, Case::NoFields, index, None, span));
        }
        return;
    }
    let Some(fields) = paired_index_fields(input.tree, directive, index) else {
        return;
    };
    check_fields(input, index, table, &fields, out);
    let Some(first) = fields
        .first()
        .and_then(|(tokens, _)| field_span(input, *tokens))
    else {
        return;
    };
    if index.word
        && fields.len() > 1
        && refused(Case::WordComponents)
        && let Some(span) = fields
            .get(1)
            .and_then(|(tokens, _)| field_span(input, *tokens))
    {
        out.push(finding(input, Case::WordComponents, index, None, span));
    }
    if index.word && index.unique && refused(Case::WordUnique) {
        out.push(finding(input, Case::WordUnique, index, None, first));
    }
    if fields.len() > 16
        && refused(Case::TooManyFields)
        && let Some(span) = fields
            .get(16)
            .and_then(|(tokens, _)| field_span(input, *tokens))
    {
        out.push(finding(input, Case::TooManyFields, index, None, span));
    }
}

fn check_fields(
    input: &DfInput<'_>,
    index: &Index,
    table: &Table,
    fields: &[(oxabl_schema::IndexFieldTokens, &oxabl_schema::IndexField)],
    out: &mut Vec<Diagnostic>,
) {
    for (at, (tokens, index_field)) in fields.iter().enumerate() {
        let Some(span) = field_span(input, *tokens) else {
            continue;
        };
        let name = &index_field.display_name;
        let Some(field) = table.field(name) else {
            let case = if name.is_empty() {
                Case::EmptyFieldName
            } else {
                Case::MissingField
            };
            if refused(case) {
                out.push(finding(input, case, index, Some(name), span));
            }
            continue;
        };
        if matches!(field.data_type, SchemaType::Blob | SchemaType::Clob) && refused(Case::LobField)
        {
            out.push(finding(input, Case::LobField, index, Some(name), span));
        }
        // A WORD index on a character array field loads (X15).
        if field.extent.is_some() && !index.word && refused(Case::ExtentField) {
            out.push(finding(input, Case::ExtentField, index, Some(name), span));
        }
        if index_field.abbreviated {
            if at + 1 < fields.len() && refused(Case::AbbreviatedNotLast) {
                out.push(finding(
                    input,
                    Case::AbbreviatedNotLast,
                    index,
                    Some(name),
                    span,
                ));
            }
            if !matches!(field.data_type, SchemaType::Character)
                && refused(Case::AbbreviatedNotCharacter)
            {
                out.push(finding(
                    input,
                    Case::AbbreviatedNotCharacter,
                    index,
                    Some(name),
                    span,
                ));
            }
        }
    }
}

fn finding(
    input: &DfInput<'_>,
    case: Case,
    index: &Index,
    field: Option<&str>,
    span: Span,
) -> Diagnostic {
    let name = &index.display_name;
    let field = field.unwrap_or_default();
    let (message, help) = match case {
        Case::MissingField => (
            format!(
                "`{field}` is not a field of the table, so it cannot be a field of index `{name}`"
            ),
            "OpenEdge refuses to load the file: \"Cannot find field to index.\"".to_string(),
        ),
        Case::EmptyFieldName => (
            format!("an INDEX-FIELD of index `{name}` has an empty name"),
            "OpenEdge refuses to load the file (error 7129): the field name is empty. Write the name of a field of the table."
                .to_string(),
        ),
        Case::LobField => (
            format!("`{field}` is a BLOB or CLOB field, so it cannot be a field of index `{name}`"),
            "OpenEdge refuses to load the file: \"Neither BLOB nor CLOB fields may participate \
             in an index. (10889)\""
                .to_string(),
        ),
        Case::WordComponents => (
            format!("the WORD index `{name}` has more than one component"),
            "OpenEdge refuses to load the file: \"A word index can only have one component. \
             (5394)\""
                .to_string(),
        ),
        Case::ExtentField => (
            format!("`{field}` is an array field, so it cannot be a field of index `{name}`"),
            "OpenEdge refuses to load the file: \"Array fields cannot be Index-Fields. (370)\""
                .to_string(),
        ),
        Case::WordUnique => (
            format!("the WORD index `{name}` is UNIQUE"),
            "OpenEdge refuses to load the file: \"A word index cannot be unique. (5395)\""
                .to_string(),
        ),
        Case::AbbreviatedNotLast => (
            format!("the ABBREVIATED field `{field}` of index `{name}` is not its last field"),
            "OpenEdge refuses to load the file: \"Abbreviate only allowed on last Index-Field \
             which must be character. (362)\""
                .to_string(),
        ),
        Case::AbbreviatedNotCharacter => (
            format!("the ABBREVIATED field `{field}` of index `{name}` is not a character field"),
            "OpenEdge refuses to load the file: \"Abbreviate only allowed on last Index-Field \
             which must be character. (362)\""
                .to_string(),
        ),
        Case::TooManyFields => (
            format!("index `{name}` has more than 16 components"),
            "OpenEdge refuses to load the file: \"The maximum number of index components is 16. \
             (454)\""
                .to_string(),
        ),
        Case::NoFields => (
            format!("index `{name}` has no INDEX-FIELD"),
            format!(
                "OpenEdge refuses to load the file: \"Incorrect attempt to create an index {name} \
                 with 0 index keys. (8176)\""
            ),
        ),
    };
    let evidence = ROWS
        .iter()
        .find(|row| row.case == case)
        .map_or("", |row| row.snippets);
    input
        .finding(DF007, message, span)
        .with_help(format!("{help} OpenEdge 12.8.9, run {evidence}."))
}
