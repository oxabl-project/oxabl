//! Lint rules for `.df` schema files (`docs/design/schema-rules.md`).
//!
//! A `.df` rule is a [`Rule`](crate::Rule) with the target
//! [`RuleTarget::Df`](crate::RuleTarget::Df). It reads one [`DfInput`] and
//! never an analysed ABL file: [`Registry::run_df`](crate::Registry::run_df)
//! runs it, and [`Registry::run_where`](crate::Registry::run_where) skips it.
//!
//! | Code  | Module                              | Group     | What it reports |
//! |-------|-------------------------------------|-----------|-----------------|
//! | DF001 | [`names::reserved_schema_name`]     | `default` | a table, field, index or sequence name that OpenEdge refuses to load |
//! | DF002 | [`values::initial_type_mismatch`]   | `default` | an `INITIAL` value that OpenEdge refuses for the type of its field |
//! | DF003 | [`values::format_type_mismatch`]    | `default` | a `FORMAT` value that OpenEdge refuses for the type of its field |
//! | DF004 | [`values::sql_width_below_format`]  | `schema`  | a character field whose `MAX-WIDTH` is below the width of its `FORMAT` |
//! | DF005 | [`values::mandatory_unknown_initial`] | `schema` | a `MANDATORY` field whose `INITIAL` is `?` |
//! | DF006 | [`values::missing_trigger_procedure`] | `schema` | a trigger procedure that is on none of the include paths |
//! | DF007 | [`indexes::invalid_index_definition`] | `default` | an index definition that OpenEdge refuses to load |
//! | DF008 | [`indexes::redundant_index`]        | `schema`  | an index that another index of its table makes redundant |
//! | DF009 | [`indexes::table_without_unique_index`] | `schema` | a table with no unique index |
//! | DF010 | [`indexes::duplicate_dump_name`]    | `schema`  | two tables of one database with one dump name |
//! | DF011 | [`values::invalid_valexp`]          | `default` | the `VALEXP` of a field that is not valid ABL or names an unknown field |
//! | DF012 | [`names::name_shadows_abbreviation`] | `schema` | a field or table name that is a prefix of another name of its table or database |
//! | DF013 | [`deltas::drops_used_object`]       | `schema`  | a `DROP` or `RENAME` of a table, field, index or sequence that the code uses |
//!
//! # The judged state
//!
//! A rule judges an object as it is in [`DfInput::schema`]: the fold of the
//! configured `.df` files before this one and this one. It judges an object
//! only when a directive of this file names it, and the finding sits on the last
//! directive of the file that names it (the `ADD TABLE` for a table). An object
//! that a later directive of the file renames or drops is not in the schema under
//! the old name, so it gives no finding. A table that the schema does not have
//! gives no finding. Every rule fails closed: what it cannot resolve, it does
//! not report.
//!
//! The tree and the model link by span ([`DfTree::directive_at`]); the helpers
//! below walk the directives once and look each name up in the schema.

pub(crate) mod deltas;
pub(crate) mod indexes;
pub(crate) mod names;
pub(crate) mod values;

use std::borrow::Cow;
use std::collections::HashSet;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};
use oxabl_schema::{
    AttributeValue, DfTree, Directive, Field, Index, ObjectKind, Schema, Sequence, Table, Verb,
};
use oxabl_semantic::WorkspaceIndex;

use crate::registry::FnRule;

pub use deltas::drops_used_object;
pub use deltas::drops_used_object::DF013;
pub use indexes::duplicate_dump_name;
pub use indexes::duplicate_dump_name::DF010;
pub use indexes::invalid_index_definition;
pub use indexes::invalid_index_definition::DF007;
pub use indexes::redundant_index;
pub use indexes::redundant_index::DF008;
pub use indexes::table_without_unique_index;
pub use indexes::table_without_unique_index::DF009;
pub use names::name_shadows_abbreviation;
pub use names::name_shadows_abbreviation::DF012;
pub use names::reserved_schema_name;
pub use names::reserved_schema_name::DF001;
pub use values::format_type_mismatch;
pub use values::format_type_mismatch::DF003;
pub use values::initial_type_mismatch;
pub use values::initial_type_mismatch::DF002;
pub use values::invalid_valexp;
pub use values::invalid_valexp::DF011;
pub use values::mandatory_unknown_initial;
pub use values::mandatory_unknown_initial::DF005;
pub use values::missing_trigger_procedure;
pub use values::missing_trigger_procedure::DF006;
pub use values::sql_width_below_format;
pub use values::sql_width_below_format::DF004;

/// The `.df` rules in registration order: names, then values, then indexes,
/// then deltas. Each group of rules lives in its own list, so a task that adds
/// a rule edits one list.
pub(crate) fn rules() -> impl Iterator<Item = &'static FnRule> {
    names::RULES
        .iter()
        .chain(values::RULES)
        .chain(indexes::RULES)
        .chain(deltas::RULES)
}

/// What a `.df` rule reads.
pub struct DfInput<'a> {
    /// This file, read with [`oxabl_schema::parse_df_tree`].
    pub tree: &'a DfTree,
    /// The id of this file in the fold. The model spans of the file carry it,
    /// and so does the span of every finding that [`DfInput::finding`] makes.
    pub file_id: FileId,
    /// The fold of the configured files before this one and this one.
    pub schema: &'a Schema,
    /// Whether the file reads the files before it: it extends or changes their
    /// objects ([`oxabl_schema::FileSchema::needs_earlier`]).
    pub reads_earlier: bool,
    /// The programs of the include paths, for a rule that looks one up. `None`
    /// when no search is possible: the rule then knows nothing and reports
    /// nothing.
    pub index: Option<&'a dyn WorkspaceIndex>,
    /// Whether the r-code at a path relative to the include paths (`trg/crt.r`)
    /// is in one of them. The index looks up source only. `None` when the paths
    /// cannot be asked: a rule that needs r-code then reports nothing.
    pub rcode: Option<&'a dyn Fn(&str) -> bool>,
    /// The problems that the pipeline found in the `VALEXP` texts of this file.
    /// Empty when it did not compute them.
    pub valexp: &'a [DfProblem],
    /// What the workspace does with the names of the schema, from a workspace
    /// pass. `None` when there is no pass: a rule then gives the plain message.
    pub uses: Option<&'a dyn SchemaUses>,
    /// The database that [`Self::schema`] is of. `None` with one database.
    pub database: Option<&'a str>,
    /// Every database of the project, for a name that a program or a `VALEXP`
    /// reaches in any of them. With one database, [`Self::schema`].
    pub all_databases: &'a Schema,
}

/// The uses of the schema in the programs of the workspace, for a rule that
/// says what a change would break. Each answer is from the last workspace pass
/// and is never waited for.
///
/// `database` is the database of the document, as [`DfInput::database`].
pub trait SchemaUses {
    /// The places (already formatted `path:line`) of the uses that the name of
    /// `new`, a table or a field that the file adds, would make ambiguous or
    /// rebind, at most `limit`, and their count.
    fn breaking_uses(
        &self,
        database: Option<&str>,
        new: &SchemaObject<'_>,
        limit: usize,
    ) -> (Vec<String>, usize);

    /// The [`Self::breaking_uses`] of each of `new`, in order. `new` holds all
    /// the names that one file adds, so an implementation can judge them under
    /// one copy of the schema.
    fn breaking_uses_of_each(
        &self,
        database: Option<&str>,
        new: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<(Vec<String>, usize)> {
        new.iter()
            .map(|object| self.breaking_uses(database, object, limit))
            .collect()
    }

    /// Whether some search of the workspace chooses the index; `None` when it
    /// is not known.
    fn index_chosen(&self, database: Option<&str>, table: &str, index: &str) -> Option<bool>;

    /// For each of `objects`, which one file removes or renames as one change:
    /// the places (already formatted `path:line`) that use it, at most `limit`,
    /// and their count; `None` when they are not known: no pass has run, or the
    /// pass does not have the object. A use that a gap of the pass may hide is
    /// not counted, so the count can be too low, and a count of 0 does not say
    /// that nothing uses the object. A `USE-INDEX` operand with the name of a
    /// field is counted as a use of that field, so the count can be too high.
    /// With two or more databases, a place that is not certain to use the
    /// object, or whose meaning the change may move, ends with
    /// ` (not certain)`.
    ///
    /// The answers are in the order of `objects`. The provided body says "not
    /// known", so an implementation that predates the method keeps compiling
    /// and the rules that need it stay silent.
    fn object_uses(
        &self,
        database: Option<&str>,
        objects: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<Option<(Vec<String>, usize)>> {
        let _ = (database, limit);
        vec![None; objects.len()]
    }
}

/// An object of the schema that a rule asks [`SchemaUses`] about, by the names
/// a directive gives it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SchemaObject<'a> {
    Table(&'a str),
    Field { table: &'a str, name: &'a str },
    Index { table: &'a str, name: &'a str },
    Sequence(&'a str),
}

/// A problem in a validation expression, in the bytes of the `.df` text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfProblem {
    pub span: Span,
    pub message: String,
    /// Whether the expression names a field that its table does not have.
    pub unknown_field: bool,
}

/// An object of the schema that a directive of the file names.
pub struct Named<'a, T> {
    pub object: &'a T,
    /// The table that holds a field or an index. `None` for a table and a
    /// sequence.
    pub table: Option<&'a Table>,
    /// The last directive of the file that names the object (the `ADD TABLE`
    /// for a table that the file adds).
    pub directive: &'a Directive,
}

impl<'a> DfInput<'a> {
    /// The tables of the schema that a directive of the file names, in file
    /// order. A table that the file adds sits on its `ADD TABLE`; a table of an
    /// earlier file sits on the last `UPDATE TABLE`.
    #[must_use]
    pub fn named_tables(&self) -> Vec<Named<'a, Table>> {
        let tree = self.tree;
        let mut seen = HashSet::new();
        let mut found = Vec::new();
        for verb in [Verb::Add, Verb::Update] {
            for directive in tree.directives().iter().rev() {
                if directive.verb != verb || directive.object != ObjectKind::Table {
                    continue;
                }
                let Some(table) =
                    directive_name(tree, directive, 0).and_then(|name| self.schema.table(&name))
                else {
                    continue;
                };
                if seen.insert(std::ptr::from_ref(table)) {
                    found.push(Named {
                        object: table,
                        table: None,
                        directive,
                    });
                }
            }
        }
        in_file_order(found)
    }

    /// The fields of the schema that an `ADD FIELD` or `UPDATE FIELD` of the
    /// file names, each on the last such directive, in file order.
    #[must_use]
    pub fn named_fields(&self) -> Vec<Named<'a, Field>> {
        self.named_in_tables(ObjectKind::Field, |table, name| table.field(name))
    }

    /// The indexes of the schema that an `ADD INDEX` or `UPDATE INDEX` (also
    /// `PRIMARY` and `INACTIVE`) of the file names, each on the last such
    /// directive, in file order.
    #[must_use]
    pub fn named_indexes(&self) -> Vec<Named<'a, Index>> {
        self.named_in_tables(ObjectKind::Index, |table, name| {
            table
                .indexes
                .iter()
                .find(|index| index.display_name.eq_ignore_ascii_case(name))
        })
    }

    /// The sequences of the schema that an `ADD SEQUENCE` or `UPDATE SEQUENCE`
    /// of the file names, each on the last such directive, in file order.
    #[must_use]
    pub fn named_sequences(&self) -> Vec<Named<'a, Sequence>> {
        let tree = self.tree;
        let mut seen = HashSet::new();
        let mut found = Vec::new();
        for directive in tree.directives().iter().rev() {
            if !changes(directive, ObjectKind::Sequence) {
                continue;
            }
            let Some(sequence) =
                directive_name(tree, directive, 0).and_then(|name| self.schema.sequence(&name))
            else {
                continue;
            };
            if seen.insert(std::ptr::from_ref(sequence)) {
                found.push(Named {
                    object: sequence,
                    table: None,
                    directive,
                });
            }
        }
        in_file_order(found)
    }

    /// The place of the last value of `attribute` in `directive`: the value
    /// token of a quoted string or a word, the whole attribute for any other
    /// value, and the first name of the directive when it has no such
    /// attribute.
    #[must_use]
    pub fn value_span(&self, directive: &Directive, attribute: &str) -> Span {
        let tree = self.tree;
        let Some(found) = directive
            .attributes
            .iter()
            .rev()
            .find(|candidate| candidate.name(tree).eq_ignore_ascii_case(attribute))
        else {
            return self.name_span(directive, 0);
        };
        match found.value {
            AttributeValue::Quoted(at) | AttributeValue::Word(at) => {
                tree.tokens()[at as usize].span
            }
            _ => found.span,
        }
    }

    /// The place of the quoted name `at` of the directive (`Directive::names`),
    /// or of the whole directive when it has no such name.
    #[must_use]
    pub fn name_span(&self, directive: &Directive, at: usize) -> Span {
        match directive.names.get(at) {
            Some(&token) => self.tree.tokens()[token as usize].span,
            None => directive.span,
        }
    }

    /// A finding of `code` at `span`. The registry sets its severity.
    #[must_use]
    pub fn finding(&self, code: &'static str, message: String, span: Span) -> Diagnostic {
        Diagnostic::warning(code, message, FileSpan::from((self.file_id, span)))
    }

    /// The objects of `kind` (a field or an index) that an `ADD` or `UPDATE`
    /// directive of the file names, with `find` looking each up in its table.
    fn named_in_tables<T>(
        &self,
        kind: ObjectKind,
        find: impl for<'t> Fn(&'t Table, &str) -> Option<&'t T>,
    ) -> Vec<Named<'a, T>> {
        let tree = self.tree;
        let mut seen = HashSet::new();
        let mut found = Vec::new();
        for directive in tree.directives().iter().rev() {
            if !changes(directive, kind) {
                continue;
            }
            let Some(table) =
                directive_name(tree, directive, 1).and_then(|name| self.schema.table(&name))
            else {
                continue;
            };
            let Some(object) =
                directive_name(tree, directive, 0).and_then(|name| find(table, &name))
            else {
                continue;
            };
            if seen.insert(std::ptr::from_ref(object)) {
                found.push(Named {
                    object,
                    table: Some(table),
                    directive,
                });
            }
        }
        in_file_order(found)
    }
}

/// Whether the directive is an `ADD` or `UPDATE` of an object of `kind`.
fn changes(directive: &Directive, kind: ObjectKind) -> bool {
    directive.object == kind && matches!(directive.verb, Verb::Add | Verb::Update)
}

/// The found objects, which were collected from the last directive to the
/// first, in the order of their directives.
fn in_file_order<T>(mut found: Vec<Named<'_, T>>) -> Vec<Named<'_, T>> {
    found.sort_by_key(|named| named.directive.span.start);
    found
}

/// The quoted name `at` of a directive header, with its quotes removed and each
/// `""` read as one quote. `None` when the directive has no such name.
pub(crate) fn directive_name<'t>(
    tree: &'t DfTree,
    directive: &Directive,
    at: usize,
) -> Option<Cow<'t, str>> {
    // Every walk of the directives reads names through here. Counting the
    // reads lets the scaling test see a quadratic walk that returns.
    oxabl_common::test_tally::count("df.directive_name");
    let token = *directive.names.get(at)?;
    Some(decode_quoted(tree.token_text(token)))
}

/// The text of a quoted string token: the quotes removed, each `""` read as
/// one quote. A token that is not a quoted string (a lone `"` at the end of
/// the text) is its own contents.
pub(crate) fn decode_quoted(raw: &str) -> Cow<'_, str> {
    let inner = match raw.strip_prefix('"') {
        Some(rest) if !rest.is_empty() => rest.strip_suffix('"').unwrap_or(rest),
        _ => raw,
    };
    if inner.contains("\"\"") {
        Cow::Owned(inner.replace("\"\"", "\""))
    } else {
        Cow::Borrowed(inner)
    }
}
