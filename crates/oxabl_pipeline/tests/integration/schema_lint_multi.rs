//! The `.df` rules with two databases (`docs/design/multi-database.md`, "What
//! each existing consumer does" and "Which changes reach each kind of name").

use std::fs;
use std::path::Path;
use std::sync::Arc;

use oxabl_common::test_tally;
use oxabl_lint::{DF011, DF012, DF013, SchemaUses};
use oxabl_pipeline::schema_lint::{LintAids, lint_df_text_with};
use oxabl_pipeline::usage::{UsageIndex, UsageUses};
use oxabl_pipeline::{ConfigOverrides, PipelineConfig};
use oxabl_workspace::RealFileSystem;

use crate::usage_multi_database::{TableDef, df, load, usage};

/// The message of each finding of `code` on the delta `delta` of `database`,
/// after `dba` and `dbb`, with the uses that `source` has under the schema
/// before the delta. The file of the delta is empty: the text is an edit that
/// is not saved.
fn findings(
    (dba, dbb): (&[TableDef<'_>], &[TableDef<'_>]),
    (database, delta): (&str, &str),
    (source, no_file): (&str, &[&str]),
    code: &str,
) -> Vec<String> {
    let (dba, dbb) = (df(dba), df(dbb));
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path();
    for (name, text) in [("dba.df", &*dba), ("dbb.df", &*dbb), ("delta.df", "")] {
        fs::write(root.join(name), text).unwrap();
    }
    let listed: Vec<String> = ["dba", "dbb"]
        .iter()
        .chain(no_file)
        .map(|name| format!("\"{name}\""))
        .collect();
    let listed = listed.join(", ");
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\n\
             files = [\"dba.df\", \"dbb.df\", \"delta.df\"]\n\
             database = {{ \"delta.df\" = \"{database}\" }}\n\n\
             [workspace.preprocessor]\ndatabases = [{listed}]\n\n\
             [workspace.lint]\nenable = [\"schema\"]\n"
        ),
    )
    .unwrap();
    let overrides = ConfigOverrides {
        allow_multi_database: true,
        ..ConfigOverrides::default()
    };
    let (config, warnings) = PipelineConfig::resolve(root, &overrides);
    assert!(warnings.is_empty(), "{warnings:?}");

    let schema = load(&[("dba", &dba), ("dbb", &dbb)], no_file);
    let index = UsageIndex::build(vec![Arc::new(usage(&schema, source))], Vec::new());
    let text = Arc::<str>::from(source);
    let read = |_: &Path| Some(Arc::clone(&text));
    let uses = UsageUses::new(&index, &schema, Path::new("/proj"), &read);
    let aids = LintAids {
        cache: None,
        uses: Some(&uses as &dyn SchemaUses),
    };
    let lint = lint_df_text_with(
        &config,
        &RealFileSystem,
        &root.join("delta.df"),
        delta,
        &aids,
    );
    let found = lint
        .findings
        .into_iter()
        .filter(|found| found.code.0 == code);
    found.map(|found| found.message).collect()
}

/// The places that DF013 names for `DROP TABLE "table"` of `database`.
fn dropped(
    databases: (&[TableDef<'_>], &[TableDef<'_>]),
    (database, table): (&str, &str),
    source: &str,
) -> Option<String> {
    let delta = format!("DROP TABLE \"{table}\"\n");
    let found = findings(databases, (database, &delta), (source, &[]), DF013);
    assert!(found.len() <= 1, "{found:?}");
    let message = found.into_iter().next()?;
    let (_, places) = message.split_once(", such as ").expect("a place");
    Some(places.to_string())
}

const ACCT_IN_DBA: (&[TableDef<'_>], &[TableDef<'_>]) = (&[("acct", &["k"])], &[("onlyb", &["k"])]);
const ACCT_IN_BOTH: (&[TableDef<'_>], &[TableDef<'_>]) =
    (&[("acct", &["k", "ka"])], &[("acct", &["k", "kb"])]);

#[test]
fn a_drop_marks_a_use_whose_database_is_not_known() {
    let drop = |source| dropped(ACCT_IN_DBA, ("dba", "acct"), source);
    assert_eq!(
        drop("FIND FIRST xx.acct.\n").as_deref(),
        Some("a.p:1 (not certain)")
    );
    assert_eq!(drop("FIND FIRST dba.acct.\n").as_deref(), Some("a.p:1"));
}

/// The name after a block whose phrase names another field is not known to
/// mean one of the two tables.
#[test]
fn a_drop_marks_a_use_that_lists_the_table_as_a_candidate() {
    let source = "FOR EACH dba.acct BY acct.ka: END.\nDISPLAY acct.kb.\n";
    let dbb = dropped(ACCT_IN_BOTH, ("dbb", "acct"), source);
    assert_eq!(dbb.as_deref(), Some("a.p:2 (not certain)"));
    let dba = dropped(ACCT_IN_BOTH, ("dba", "acct"), source);
    assert_eq!(dba.as_deref(), Some("a.p:1, a.p:2 (not certain)"));
}

#[test]
fn a_drop_of_a_hyphenated_table_does_not_count_the_table_it_starts_with() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) = (
        &[("order", &["k"]), ("order-line", &["k"])],
        &[("onlyb", &["k"])],
    );
    let drop = |source| dropped(tables, ("dba", "order-line"), source);
    assert_eq!(drop("FIND FIRST order.\nFIND FIRST dba.order.\n"), None);
    assert_eq!(drop("FIND FIRST order-line.\n").as_deref(), Some("a.p:1"));
}

#[test]
fn a_drop_leaves_out_a_use_of_the_other_database() {
    let source = "FIND FIRST dbb.acct.\n";
    assert_eq!(dropped(ACCT_IN_BOTH, ("dba", "acct"), source), None);
}

/// One line that certainly uses the table is not marked for its other names.
#[test]
fn a_line_with_a_certain_use_is_not_marked() {
    let source = "FIND FIRST dba.acct NO-LOCK. RELEASE xx.acct.\n";
    let found = dropped(ACCT_IN_DBA, ("dba", "acct"), source);
    assert_eq!(found.as_deref(), Some("a.p:1"));
}

#[test]
fn a_new_field_that_takes_an_abbreviation_names_the_use() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) =
        (&[("customer", &["custname"])], &[("onlyb", &["k"])]);
    let delta = "ADD FIELD \"CustNa\" OF \"customer\" AS integer\n";
    let source = "FIND FIRST customer.\nDISPLAY customer.custna.\n";
    let found = findings(tables, ("dba", delta), (source, &[]), DF012);
    let [message] = found.as_slice() else {
        panic!("{found:?}");
    };
    assert!(
        message.ends_with("; 1 use would break, such as a.p:2"),
        "{message}"
    );
}

/// The database with no file may hold `customer` too: its exact name is a use
/// of the one known table, and not a certain one.
#[test]
fn a_drop_marks_an_exact_name_beside_a_database_with_no_file() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) = (
        &[("customer", &["custnum", "custname"])],
        &[("onlyb", &["k"])],
    );
    let source = "FIND FIRST customer.\nDISPLAY customer.custname.\n";
    let found =
        |delta: &str, no_file: &[&str]| findings(tables, ("dba", delta), (source, no_file), DF013);
    let places = |delta: &str, no_file: &[&str]| {
        let found = found(delta, no_file);
        let [message] = found.as_slice() else {
            panic!("{found:?}");
        };
        let (_, places) = message.split_once(", such as ").expect("a place");
        places.to_string()
    };
    let table = "DROP TABLE \"customer\"\n";
    assert_eq!(
        places(table, &["audit"]),
        "a.p:1 (not certain), a.p:2 (not certain)"
    );
    assert_eq!(places(table, &[]), "a.p:1, a.p:2");
    let field = "DROP FIELD \"custname\" OF \"customer\"\n";
    assert_eq!(places(field, &["audit"]), "a.p:2 (not certain)");
}

#[test]
fn a_new_table_name_is_compared_with_the_tables_of_every_database() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) = (
        &[("customer", &["k"]), ("cust", &["k"])],
        &[("order", &["k"])],
    );
    let found = |database: &str, name: &str| {
        let delta = format!("ADD TABLE \"{name}\"\n");
        findings(tables, (database, &delta), ("", &[]), DF012)
    };
    let pairs = |database: &str, name: &str| -> Vec<String> {
        let found = found(database, name);
        let head = |message: &String| message.split(": ").next().unwrap_or_default().to_string();
        found.iter().map(head).collect()
    };
    assert_eq!(
        pairs("dbb", "custom"),
        [
            "the table `custom` begins with the name of the table `dba.cust`",
            "the table `custom` is a prefix of the table `dba.customer`",
        ]
    );
    // `dba` has `cust` too: the pairs of the new name are still found, and the
    // pair of `dba.cust` with `dba.customer` is not of this file.
    assert_eq!(
        pairs("dbb", "cust"),
        ["the table `cust` is a prefix of the table `dba.customer`"]
    );
    assert_eq!(pairs("dbb", "stock"), Vec::<String>::new());
}

#[test]
fn a_valexp_may_name_a_table_of_any_database() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) =
        (&[("customer", &["k"])], &[("order", &["k"])]);
    let found = |name: &str| {
        let delta = format!(
            "ADD TABLE \"stock\"\n\n\
             ADD FIELD \"n\" OF \"order\" AS integer\n  VALEXP \"AVAILABLE({name})\"\n"
        );
        findings(tables, ("dbb", &delta), ("", &[]), DF011).len()
    };
    assert_eq!(found("customer"), 0);
    assert_eq!(found("order"), 0);
    // A table that only the unsaved text adds.
    assert_eq!(found("stock"), 0);
    assert_eq!(found("nowhere"), 1);
}

/// The copy of the schema with the new names is the cost of the judge: one for
/// a document, however many tables it adds.
#[test]
fn the_new_tables_of_a_document_are_judged_in_one_copy_of_the_schema() {
    let tables: (&[TableDef<'_>], &[TableDef<'_>]) = (
        &[("customer", &["k"]), ("ordhead", &["k"])],
        &[("onlyb", &["k"])],
    );
    let delta = "ADD TABLE \"cust\"\n\nADD TABLE \"ord\"\n\nADD TABLE \"onlybus\"\n";
    let source = "FIND FIRST cus.\nFIND FIRST ord.\nFIND FIRST ordh.\n";
    let label = "df012-one-copy";
    let found = test_tally::within(
        || label.to_string(),
        || findings(tables, ("dbb", delta), (source, &[]), DF012),
    );
    let broken: Vec<(&str, &str)> = found
        .iter()
        .filter_map(|message| {
            let (name, _) = message.split_once(" begins with ").unwrap_or_else(|| {
                message
                    .split_once(" is a prefix of ")
                    .expect("one of the two messages")
            });
            let (_, uses) = message.split_once("; ")?;
            Some((name, uses))
        })
        .collect();
    assert_eq!(
        broken,
        [
            ("the table `cust`", "1 use would break, such as a.p:1"),
            ("the table `ord`", "1 use would break, such as a.p:2"),
        ],
        "{found:?}"
    );
    let copies: usize = test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(of, event, _)| of == label && *event == test_tally::SCHEMA_WITH_NAMES)
        .map(|(_, _, count)| count)
        .sum();
    assert_eq!(copies, 1);
}
