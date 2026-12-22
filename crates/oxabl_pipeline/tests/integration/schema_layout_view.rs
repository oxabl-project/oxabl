//! The schema views read each `.df` file after the earlier files of its own
//! database (`docs/design/multi-database.md`, "A schema of one database").

use std::fs;
use std::path::PathBuf;

use oxabl_pipeline::schema_lint::lint_df_files;
use oxabl_pipeline::{
    ConfigOverrides, PipelineConfig, SchemaDatabase, schema_view, schema_view_table,
};

fn table(name: &str, field: &str) -> String {
    format!(
        "ADD TABLE \"{name}\"\n\nADD FIELD \"{field}\" OF \"{name}\" AS integer\n  ORDER 10\n\n"
    )
}

fn field(table: &str, name: &str) -> String {
    format!("ADD FIELD \"{name}\" OF \"{table}\" AS integer\n  ORDER 20\n\n")
}

/// `dba` has `item` and `onlya`, `dbb` has `item`, both read `shared.df`, and
/// `delta.df` adds to `onlya` and to the table of `shared.df` in `dbb`.
fn project() -> (tempfile::TempDir, PathBuf) {
    let dir = tempfile::TempDir::new().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let dba = table("item", "a") + &table("onlya", "q");
    let delta = field("onlya", "z") + &field("both", "late");
    for (name, text) in [
        ("dba.df", dba),
        ("dbb.df", table("item", "b")),
        ("shared.df", table("both", "id")),
        ("delta.df", delta),
    ] {
        fs::write(root.join(name), text).unwrap();
    }
    fs::write(
        root.join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n\n[workspace.schema]\n\
         files = [\"dba.df\", \"dbb.df\", \"shared.df\", \"delta.df\"]\n\
         database = { \"shared.df\" = [\"dba\", \"dbb\"], \"delta.df\" = \"dbb\" }\n\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    )
    .unwrap();
    (dir, root)
}

/// The overrides of a client with two name spaces (`false`: with one only).
fn overrides(single_schema: bool) -> ConfigOverrides {
    ConfigOverrides {
        single_schema,
        ..ConfigOverrides::default()
    }
}

fn tables(database: &SchemaDatabase) -> Vec<&str> {
    database.tables.iter().map(|t| t.name.as_str()).collect()
}

#[test]
fn the_tree_of_a_delta_sees_the_tables_of_its_database_only() {
    let (_dir, root) = project();
    let multi = schema_view(&root, &overrides(false));
    let delta = &multi.databases[4];
    // `both` comes from the file that `dbb` shares with `dba`.
    assert_eq!(tables(delta), ["both"], "{:?}", delta.problems);
    assert!(!delta.complete);

    let single = schema_view(&root, &overrides(true));
    let delta = &single.databases[3];
    assert_eq!(tables(delta), ["onlya", "both"], "{:?}", delta.problems);
    assert!(delta.complete);
}

#[test]
fn one_table_of_a_delta_is_read_after_the_files_of_its_database() {
    let (_dir, root) = project();
    let delta = root.join("delta.df");
    let found = |single: bool, name: &str| {
        schema_view_table(&root, &overrides(single), &delta, None, name)
            .unwrap()
            .is_some()
    };
    assert!(!found(false, "onlya"));
    assert!(found(false, "both"));
    assert!(found(true, "onlya"));
}

/// `shared.df` is not selected, and both databases still read it.
#[test]
fn the_lint_of_one_file_folds_a_shared_file_into_each_database() {
    let (_dir, root) = project();
    let (config, _) = PipelineConfig::resolve(&root, &overrides(false));
    let fs = config.file_system();
    let linted = lint_df_files(&config, &fs, &|file| file.ends_with("delta.df"));
    let [(_, Ok((_, lint)))] = linted.as_slice() else {
        panic!("{linted:?}");
    };
    let messages: Vec<&str> = lint.loader.iter().map(|d| d.message.as_str()).collect();
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(messages[0].contains("onlya"), "{messages:?}");
}

#[test]
fn a_schema_path_replaces_the_configured_files() {
    let (_dir, root) = project();
    let other = root.join("other");
    fs::create_dir(&other).unwrap();
    fs::write(other.join("dba.df"), table("item", "a")).unwrap();
    fs::write(other.join("dbb.df"), table("item", "b")).unwrap();
    let overrides = ConfigOverrides {
        schema_path: Some(other.clone()),
        ..overrides(false)
    };

    let view = schema_view(&root, &overrides);
    let paths: Vec<&PathBuf> = view.databases.iter().map(|d| &d.path).collect();
    assert_eq!(paths, [&other.join("dba.df"), &other.join("dbb.df")]);
    assert!(view.databases.iter().all(|d| d.complete), "{view:?}");

    let dbb = other.join("dbb.df");
    let (_, item) = schema_view_table(&root, &overrides, &dbb, None, "item")
        .unwrap()
        .unwrap();
    let fields: Vec<&str> = item.fields.iter().map(|f| f.name.as_str()).collect();
    assert_eq!(fields, ["b"]);
}
