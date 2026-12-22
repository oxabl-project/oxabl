//! The `.df` rules that read the uses of the workspace, with two databases
//! (`docs/design/multi-database.md`, "Which changes reach each kind of name").

use std::fs;
use std::path::Path;
use std::sync::Arc;

use oxabl_lint::{DF012, DF013, SchemaUses};
use oxabl_pipeline::schema_lint::{LintAids, lint_df_text_with};
use oxabl_pipeline::usage::{UsageIndex, UsageUses};
use oxabl_pipeline::{ConfigOverrides, PipelineConfig};
use oxabl_workspace::RealFileSystem;

use crate::usage_multi_database::{TableDef, df, load, usage};

/// The message of each finding of `code` on the delta `delta` of `database`,
/// after `dba` and `dbb`, with the uses that `source` has under the schema
/// before the delta.
fn findings(
    (dba, dbb): (&[TableDef<'_>], &[TableDef<'_>]),
    (database, delta): (&str, &str),
    (source, no_file): (&str, &[&str]),
    code: &str,
) -> Vec<String> {
    let (dba, dbb) = (df(dba), df(dbb));
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path();
    for (name, text) in [("dba.df", &*dba), ("dbb.df", &*dbb), ("delta.df", delta)] {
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
