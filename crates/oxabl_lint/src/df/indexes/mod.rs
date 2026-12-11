//! Rules about the tables and the indexes in a `.df` file.

pub mod duplicate_dump_name;
pub mod invalid_index_definition;
pub mod redundant_index;
pub mod table_without_unique_index;

use std::collections::{HashMap, HashSet};

use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    AttributeValue, DfTree, Directive, Index, IndexFieldTokens, ObjectKind, Verb, fold_atom,
};

use crate::registry::FnRule;

use super::{DfInput, directive_name};

/// The rules of this module, in registration order.
pub(crate) const RULES: &[FnRule] = &[
    invalid_index_definition::RULE,
    redundant_index::RULE,
    table_without_unique_index::RULE,
    duplicate_dump_name::RULE,
];

/// The `ADD INDEX` directives of the file, grouped by the folded name of the
/// table they name, in file order. One pass over the directives, so a rule
/// that judges the indexes of every table does not walk the file once per
/// table. An index that a later directive renames is not in the schema under
/// the name of the `ADD`, so it is not in the map.
pub(super) fn added_indexes_by_table<'a>(
    input: &DfInput<'a>,
) -> HashMap<OxablAtom, Vec<(&'a Index, &'a Directive)>> {
    let tree = input.tree;
    let mut seen: HashSet<*const Index> = HashSet::default();
    let mut found: HashMap<OxablAtom, Vec<(&Index, &Directive)>> = HashMap::default();
    for directive in tree.directives() {
        if directive.verb != Verb::Add || directive.object != ObjectKind::Index {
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
        if seen.insert(std::ptr::from_ref(index)) {
            found
                .entry(fold_atom(&table.display_name))
                .or_default()
                .push((index, directive));
        }
    }
    found
}

/// The `INDEX-FIELD` attributes of `directive`, in file order.
pub(super) fn index_fields(tree: &DfTree, directive: &Directive) -> Vec<IndexFieldTokens> {
    directive
        .attributes
        .iter()
        .filter(|attribute| attribute.name(tree).eq_ignore_ascii_case("INDEX-FIELD"))
        .filter_map(|attribute| match attribute.value {
            AttributeValue::IndexField(tokens) => Some(tokens),
            _ => None,
        })
        .collect()
}

/// The `INDEX-FIELD` attributes of `directive` with the field of the model at
/// the same place. `None` when the model and the tree do not list the same
/// fields: a later `UPDATE INDEX` can change them, so the rule then knows too
/// little and stays silent.
pub(super) fn paired_index_fields<'a>(
    tree: &DfTree,
    directive: &'a Directive,
    index: &'a Index,
) -> Option<Vec<(IndexFieldTokens, &'a oxabl_schema::IndexField)>> {
    let written = index_fields(tree, directive);
    if written.len() != index.fields.len() {
        return None;
    }
    let mut paired = Vec::with_capacity(written.len());
    for (tokens, field) in written.into_iter().zip(&index.fields) {
        let at = tokens.field?;
        let name = super::decode_quoted(tree.token_text(at));
        if !field.display_name.eq_ignore_ascii_case(&name) {
            return None;
        }
        paired.push((tokens, field));
    }
    Some(paired)
}

/// The span of the field name of an `INDEX-FIELD`.
pub(super) fn field_span(input: &DfInput<'_>, tokens: IndexFieldTokens) -> Option<oxabl_ast::Span> {
    let at = tokens.field?;
    Some(input.tree.tokens()[at as usize].span)
}
