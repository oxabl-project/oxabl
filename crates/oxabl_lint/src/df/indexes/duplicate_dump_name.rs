//! `duplicate-dump-name` lint (DF010).
//!
//! Fires on a table whose `DUMP-NAME` is the `DUMP-NAME` of an earlier table
//! of the same database. OpenEdge loads such a file, but it does not keep the
//! name that the file gives: it renames the later dump name, so a dump file
//! does not have the name a person or a tool expects. It is a design rule, not
//! a load error, so it is in the opt-in `schema` group.
//!
//! ```text
//! ADD TABLE "first"
//!   DUMP-NAME "same"
//!
//! ADD TABLE "second"
//!   DUMP-NAME "same"
//! ```
//!
//! OpenEdge 12.8.9 loads this file. The dump name of `second` becomes
//! `same-------1` (D01). Write a different `DUMP-NAME` for each table.
//!
//! # What is reported
//!
//! The tables of one database are the tables that an `ADD TABLE` of the file
//! declares, plus every table of the schema when the file extends or changes
//! the files before it (`reads_earlier`). Two independent configured files are
//! two databases, so their dump names are never compared.
//!
//! The comparison is exact, as OpenEdge compares: `Same` and `same` are two
//! names (D02). A table with no `DUMP-NAME` is skipped. When two tables have
//! the same dump name, the later table in fold order is reported, and only
//! when an `ADD TABLE` or `UPDATE TABLE ... DUMP-NAME` of this file sets its
//! name. The finding sits on that `DUMP-NAME` value. A delta that adds a table
//! with the dump name of a table of the base reports the delta table (D03).
//!
//! # What is not reported, and why
//!
//! A table whose name the file renames is not in the schema under the name of
//! its `ADD`: it gives no finding. A later table that only an earlier file
//! names, with no `DUMP-NAME` directive of this file, gives none either. A
//! table that the schema does not hold gives none.

use std::collections::{HashMap, HashSet};

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Directive, ObjectKind, Table, Verb};

use crate::df::{DfInput, directive_name};
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// The test-tally event of one comparison of two dump names.
const WORK: &str = "df010.dump_name_comparisons";

/// The test-tally event of one match of a table to the directive that sets its
/// dump name.
const TABLE_WORK: &str = "df010.table_matches";

/// Diagnostic code for `duplicate-dump-name` (DF010).
pub const DF010: &str = "DF010";
pub const NAME: &str = "duplicate-dump-name";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "Two tables of one database with the same DUMP-NAME: OpenEdge loads the file and renames \
     the later dump name, so a dump does not have the name that the .df gives.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF010, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let considered = considered_tables(input);
    let settings = settings(input);
    let mut earlier_with_name: HashMap<&str, usize> = HashMap::default();
    let mut out = Vec::new();
    for table in considered {
        let Some(dump_name) = table.dump_name.as_deref() else {
            continue;
        };
        let earlier = match earlier_with_name.get_key_value(dump_name) {
            Some((seen, earlier)) => {
                // The hash map found this key. Check the name it holds with
                // the same comparison the rule uses.
                assert!(
                    same_dump_name(seen, dump_name),
                    "the dump-name map returned a different name"
                );
                *earlier
            }
            None => 0,
        };
        *earlier_with_name.entry(dump_name).or_default() += 1;
        if earlier == 0 {
            continue;
        }
        let Some(directive) = setting(&settings, std::ptr::from_ref(table)) else {
            continue;
        };
        let span = input.value_span(directive, "DUMP-NAME");
        out.push(finding(input, table, dump_name, earlier, span));
    }
    out
}

/// The tables that are compared, in fold order. A file that reads no earlier
/// file has only the tables that its own `ADD TABLE` directives declare, so
/// two independent configured files never collide.
fn considered_tables<'a>(input: &DfInput<'a>) -> Vec<&'a Table> {
    if input.reads_earlier {
        return input.schema.tables().map(|(_, table)| table).collect();
    }
    let tree = input.tree;
    let mut seen: HashSet<*const Table> = HashSet::default();
    let mut tables: Vec<&Table> = Vec::new();
    for directive in tree.directives() {
        if directive.verb != Verb::Add || directive.object != ObjectKind::Table {
            continue;
        }
        let Some(table) =
            directive_name(tree, directive, 0).and_then(|name| input.schema.table(&name))
        else {
            continue;
        };
        if seen.insert(std::ptr::from_ref(table)) {
            tables.push(table);
        }
    }
    tables
}

/// The last `ADD TABLE` or `UPDATE TABLE` of the file that sets `DUMP-NAME`
/// for a table, by table.
fn settings<'a>(input: &DfInput<'a>) -> HashMap<*const Table, &'a Directive> {
    let tree = input.tree;
    let mut found: HashMap<*const Table, &Directive> = HashMap::default();
    for directive in tree.directives() {
        if !matches!(directive.verb, Verb::Add | Verb::Update)
            || directive.object != ObjectKind::Table
        {
            continue;
        }
        let sets_dump_name = directive
            .attributes
            .iter()
            .any(|attribute| attribute.name(tree).eq_ignore_ascii_case("DUMP-NAME"));
        if !sets_dump_name {
            continue;
        }
        let Some(table) =
            directive_name(tree, directive, 0).and_then(|name| input.schema.table(&name))
        else {
            continue;
        };
        let key = std::ptr::from_ref(table);
        // The directives come in file order, so the last one replaces the earlier.
        let earlier = setting(&found, key);
        assert!(
            earlier.is_none_or(|before| before.span.start < directive.span.start),
            "the directives are not in file order"
        );
        found.insert(key, directive);
    }
    found
}

/// The directive that sets the dump name of `table`, if one does. Every match of
/// a table goes through here, so the scaling guard counts it.
fn setting<'a>(
    settings: &HashMap<*const Table, &'a Directive>,
    table: *const Table,
) -> Option<&'a Directive> {
    let (key, directive) = settings.get_key_value(&table)?;
    assert!(
        same_table(*key, table),
        "the settings map returned a different table"
    );
    Some(*directive)
}

/// Whether two table pointers name one table.
fn same_table(left: *const Table, right: *const Table) -> bool {
    oxabl_common::test_tally::count(TABLE_WORK);
    std::ptr::eq(left, right)
}

/// Whether two written dump names are the same. The comparison is exact.
fn same_dump_name(left: &str, right: &str) -> bool {
    oxabl_common::test_tally::count(WORK);
    left == right
}

fn finding(
    input: &DfInput<'_>,
    table: &Table,
    dump_name: &str,
    earlier: usize,
    span: oxabl_ast::Span,
) -> Diagnostic {
    // OpenEdge 12.8.9 gave the second table with `DUMP-NAME "same"` the name
    // `same-------1` (D01). The name after more than one collision was not
    // observed, so the message does not invent one.
    let message = if earlier == 1 {
        format!(
            "the dump name `{dump_name}` of table `{}` is already used; OpenEdge loads the file \
             and renames the later one to `{dump_name}-------1`",
            table.display_name
        )
    } else {
        format!(
            "the dump name `{dump_name}` of table `{}` is already used; OpenEdge loads the file \
             and renames the later dump name, so the dump does not use the name written here",
            table.display_name
        )
    };
    input.finding(DF010, message, span).with_help(
        "Give each table its own DUMP-NAME. The comparison is exact: `Same` and `same` are two \
         different names."
            .to_string(),
    )
}
