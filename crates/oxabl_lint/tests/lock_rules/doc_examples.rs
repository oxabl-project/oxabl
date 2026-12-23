//! The two `abl` blocks of each LK, TX, DB and NL rule's module docs: the first is the
//! bad example and must fire; the second is the fixed one and must not, for
//! any of the rules. The `strict.access` rules read indexes, so their examples
//! run against `ACCESS_SCHEMA`.

use oxabl_lint::{
    default_lock, field_after_failed_find, find_in_loop, find_not_unique, implicit_transaction,
    lock_outlives_transaction, lock_upgrade_in_loop, procedure_wide_transaction, scope_widened,
    transaction_spans_call, transaction_spans_ui, unknown_use_index, whole_index_scan,
};

use super::{ACCESS_SCHEMA, RuleFn, check, check_with};

/// The `abl` blocks of a module's `//!` docs.
fn abl_blocks(module: &str) -> Vec<String> {
    let mut blocks = Vec::new();
    let mut current: Option<String> = None;
    for line in module.lines() {
        let Some(doc) = line.strip_prefix("//!") else {
            continue;
        };
        let doc = doc.strip_prefix(' ').unwrap_or(doc);
        match (&mut current, doc.trim_end()) {
            (None, "```abl") => current = Some(String::new()),
            (Some(_), "```") => blocks.extend(current.take()),
            (Some(code), _) => {
                code.push_str(doc);
                code.push('\n');
            }
            (None, _) => {}
        }
    }
    blocks
}

fn examples(name: &str, rule: RuleFn, module: &str) {
    examples_in(name, rule, None, module);
}

/// [`examples`] against the schema text `df`, when there is one.
fn examples_in(name: &str, rule: RuleFn, df: Option<&str>, module: &str) {
    let run = |rule: RuleFn, source: &str| match df {
        Some(df) => check_with(rule, df, source),
        None => check(rule, source),
    };
    let blocks = abl_blocks(module);
    assert_eq!(
        blocks.len(),
        2,
        "{name}: expected a bad and a fixed example"
    );
    let bad = run(rule, &blocks[0]);
    assert!(
        !bad.is_empty(),
        "{name}: the bad example gives no finding\n{}",
        blocks[0]
    );
    let rules: [(&str, RuleFn); 38] = [
        ("LK001", default_lock::run),
        ("LK002", lock_outlives_transaction::run),
        ("LK003", lock_upgrade_in_loop::run),
        ("TX001", implicit_transaction::run),
        ("TX002", procedure_wide_transaction::run),
        ("TX003", transaction_spans_ui::run),
        ("TX004", transaction_spans_call::run),
        ("TX005", scope_widened::run),
        ("DB001", find_in_loop::run),
        ("DB002", whole_index_scan::run),
        ("DB005", find_not_unique::run),
        ("DB006", unknown_use_index::run),
        ("DB008", oxabl_lint::class_buffer_moved::run),
        ("DB009", oxabl_lint::class_buffer_unpositioned::run),
        ("DB010", oxabl_lint::condition_false::run),
        ("DB011", oxabl_lint::first_with_by::run),
        ("DB012", oxabl_lint::walked_index_changed::run),
        ("DB013", oxabl_lint::where_fails_early::run),
        ("DB014", oxabl_lint::preselect_never_ends::run),
        ("DB015", oxabl_lint::descending_inherited::run),
        ("DB016", oxabl_lint::for_without_each::run),
        ("DB017", oxabl_lint::not_on_indexed_logical::run),
        ("NL001", oxabl_lint::unknown_in_comparison::run),
        ("NL002", oxabl_lint::unknown_propagation::run),
        ("NL003", field_after_failed_find::run),
        ("NL004", oxabl_lint::nullable_db_field::run),
        ("NL005", oxabl_lint::missing_return::run),
        ("PF001", oxabl_lint::assign_when_order::run),
        ("PF003", oxabl_lint::empty_then::run),
        ("PF004", oxabl_lint::run_surplus_parenthesis::run),
        ("PF002", oxabl_lint::json_write_output::run),
        ("PF005", oxabl_lint::app_error_without_number::run),
        ("PF006", oxabl_lint::buffer_compare_mode::run),
        ("PF007", oxabl_lint::set_parameter_output::run),
        ("PF008", oxabl_lint::find_next_not_caught::run),
        ("PF009", oxabl_lint::import_dynamic_extent::run),
        ("PF010", oxabl_lint::time_format_decimal::run),
        ("HD006", oxabl_lint::memptr_not_resized::run),
    ];
    for (other, f) in rules {
        let fixed = run(f, &blocks[1]);
        assert!(
            fixed.is_empty(),
            "{name}: the fixed example gives {other} {:?}\n{}",
            fixed.iter().map(|d| &d.message).collect::<Vec<_>>(),
            blocks[1]
        );
    }
}

#[test]
fn lk001_examples() {
    examples(
        "LK001",
        default_lock::run,
        include_str!("../../src/rules/default_lock.rs"),
    );
}

#[test]
fn lk002_examples() {
    examples(
        "LK002",
        lock_outlives_transaction::run,
        include_str!("../../src/rules/lock_outlives_transaction.rs"),
    );
}

#[test]
fn lk003_examples() {
    examples(
        "LK003",
        lock_upgrade_in_loop::run,
        include_str!("../../src/rules/lock_upgrade_in_loop.rs"),
    );
}

#[test]
fn tx001_examples() {
    examples(
        "TX001",
        implicit_transaction::run,
        include_str!("../../src/rules/implicit_transaction.rs"),
    );
}

#[test]
fn tx002_examples() {
    examples(
        "TX002",
        procedure_wide_transaction::run,
        include_str!("../../src/rules/procedure_wide_transaction.rs"),
    );
}

#[test]
fn tx003_examples() {
    examples(
        "TX003",
        transaction_spans_ui::run,
        include_str!("../../src/rules/transaction_spans_ui.rs"),
    );
}

#[test]
fn tx004_examples() {
    examples(
        "TX004",
        transaction_spans_call::run,
        include_str!("../../src/rules/transaction_spans_call.rs"),
    );
}

#[test]
fn tx005_examples() {
    examples(
        "TX005",
        scope_widened::run,
        include_str!("../../src/rules/scope_widened.rs"),
    );
}

#[test]
fn db001_examples() {
    examples(
        "DB001",
        find_in_loop::run,
        include_str!("../../src/rules/find_in_loop.rs"),
    );
}

#[test]
fn db002_examples() {
    examples_in(
        "DB002",
        whole_index_scan::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/whole_index_scan.rs"),
    );
}

#[test]
fn db005_examples() {
    examples_in(
        "DB005",
        find_not_unique::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/find_not_unique.rs"),
    );
}

#[test]
fn db006_examples() {
    examples_in(
        "DB006",
        unknown_use_index::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/unknown_use_index.rs"),
    );
}

#[test]
fn nl003_examples() {
    examples(
        "NL003",
        field_after_failed_find::run,
        include_str!("../../src/rules/field_after_failed_find.rs"),
    );
}

#[test]
fn nl001_examples() {
    examples(
        "NL001",
        oxabl_lint::unknown_in_comparison::run,
        include_str!("../../src/rules/unknown_in_comparison.rs"),
    );
}

#[test]
fn nl002_examples() {
    examples(
        "NL002",
        oxabl_lint::unknown_propagation::run,
        include_str!("../../src/rules/unknown_propagation.rs"),
    );
}

#[test]
fn nl004_examples() {
    examples(
        "NL004",
        oxabl_lint::nullable_db_field::run,
        include_str!("../../src/rules/nullable_db_field.rs"),
    );
}

#[test]
fn nl005_examples() {
    examples(
        "NL005",
        oxabl_lint::missing_return::run,
        include_str!("../../src/rules/missing_return.rs"),
    );
}

#[test]
fn db008_examples() {
    examples_in(
        "DB008",
        oxabl_lint::class_buffer_moved::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/class_buffer_moved.rs"),
    );
}

#[test]
fn db009_examples() {
    examples_in(
        "DB009",
        oxabl_lint::class_buffer_unpositioned::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/class_buffer_unpositioned.rs"),
    );
}

#[test]
fn db010_examples() {
    examples_in(
        "DB010",
        oxabl_lint::condition_false::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/condition_false.rs"),
    );
}

#[test]
fn db011_examples() {
    examples_in(
        "DB011",
        oxabl_lint::first_with_by::run,
        None,
        include_str!("../../src/rules/first_with_by.rs"),
    );
}

#[test]
fn db012_examples() {
    examples_in(
        "DB012",
        oxabl_lint::walked_index_changed::run,
        None,
        include_str!("../../src/rules/walked_index_changed.rs"),
    );
}

#[test]
fn db013_examples() {
    examples_in(
        "DB013",
        oxabl_lint::where_fails_early::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/where_fails_early.rs"),
    );
}

#[test]
fn db014_examples() {
    examples_in(
        "DB014",
        oxabl_lint::preselect_never_ends::run,
        None,
        include_str!("../../src/rules/preselect_never_ends.rs"),
    );
}

#[test]
fn db015_examples() {
    examples_in(
        "DB015",
        oxabl_lint::descending_inherited::run,
        None,
        include_str!("../../src/rules/descending_inherited.rs"),
    );
}

#[test]
fn db016_examples() {
    examples_in(
        "DB016",
        oxabl_lint::for_without_each::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/for_without_each.rs"),
    );
}

#[test]
fn db017_examples() {
    examples_in(
        "DB017",
        oxabl_lint::not_on_indexed_logical::run,
        Some(ACCESS_SCHEMA),
        include_str!("../../src/rules/not_on_indexed_logical.rs"),
    );
}

#[test]
fn pf001_examples() {
    examples(
        "PF001",
        oxabl_lint::assign_when_order::run,
        include_str!("../../src/rules/assign_when_order.rs"),
    );
}

#[test]
fn pf003_examples() {
    examples(
        "PF003",
        oxabl_lint::empty_then::run,
        include_str!("../../src/rules/empty_then.rs"),
    );
}

#[test]
fn pf004_examples() {
    examples(
        "PF004",
        oxabl_lint::run_surplus_parenthesis::run,
        include_str!("../../src/rules/run_surplus_parenthesis.rs"),
    );
}

#[test]
fn pf002_examples() {
    examples(
        "PF002",
        oxabl_lint::json_write_output::run,
        include_str!("../../src/rules/json_write_output.rs"),
    );
}

#[test]
fn pf005_examples() {
    examples(
        "PF005",
        oxabl_lint::app_error_without_number::run,
        include_str!("../../src/rules/app_error_without_number.rs"),
    );
}

#[test]
fn pf006_examples() {
    examples(
        "PF006",
        oxabl_lint::buffer_compare_mode::run,
        include_str!("../../src/rules/buffer_compare_mode.rs"),
    );
}

#[test]
fn pf007_examples() {
    examples(
        "PF007",
        oxabl_lint::set_parameter_output::run,
        include_str!("../../src/rules/set_parameter_output.rs"),
    );
}

#[test]
fn pf008_examples() {
    examples(
        "PF008",
        oxabl_lint::find_next_not_caught::run,
        include_str!("../../src/rules/find_next_not_caught.rs"),
    );
}

#[test]
fn pf009_examples() {
    examples(
        "PF009",
        oxabl_lint::import_dynamic_extent::run,
        include_str!("../../src/rules/import_dynamic_extent.rs"),
    );
}

#[test]
fn pf010_examples() {
    examples(
        "PF010",
        oxabl_lint::time_format_decimal::run,
        include_str!("../../src/rules/time_format_decimal.rs"),
    );
}

#[test]
fn hd006_examples() {
    examples(
        "HD006",
        oxabl_lint::memptr_not_resized::run,
        include_str!("../../src/rules/memptr_not_resized.rs"),
    );
}
