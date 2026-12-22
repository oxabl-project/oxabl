//! In multi-database mode a `.df` rule and `database_schema` read the files of
//! one database (`docs/design/multi-database.md`, "A schema of one database").

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_pipeline::schema_lint::{DfLint, FoldCache, lint_df_files, lint_df_text_cached};
use oxabl_pipeline::{ConfigOverrides, PipelineConfig, SchemaLayout};
use oxabl_schema::{DatabaseId, fold_atom};

/// Two tables that each have no unique index, one for each database.
const BASE_DBA: &str = "ADD TABLE \"item\"\n\nADD FIELD \"a\" OF \"item\" AS integer\n  ORDER 10\n";
const BASE_DBB: &str = "ADD TABLE \"item\"\n\nADD FIELD \"b\" OF \"item\" AS integer\n  ORDER 10\n";
const BASE_DBC: &str = "ADD TABLE \"item\"\n\nADD FIELD \"d\" OF \"item\" AS integer\n  ORDER 10\n";
/// An index on the field `b`, which only the `item` of `dbb` has.
const DELTA: &str = "ADD INDEX \"byb\" ON \"item\"\n  INDEX-FIELD \"b\" ASCENDING\n";

struct Project {
    _dir: tempfile::TempDir,
    root: PathBuf,
    config: PipelineConfig,
}

/// A project of `dba.df`, `dbb.df`, `dbc.df` and `delta.df`, the delta in
/// `databases`.
fn project(databases: &str) -> Project {
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path().to_path_buf();
    for (name, text) in [
        ("dba.df", BASE_DBA),
        ("dbb.df", BASE_DBB),
        ("dbc.df", BASE_DBC),
        ("delta.df", DELTA),
    ] {
        fs::write(root.join(name), text).unwrap();
    }
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\n\
             files = [\"dba.df\", \"dbb.df\", \"dbc.df\", \"delta.df\"]\n\
             database = {{ \"delta.df\" = {databases} }}\n\n\
             [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\", \"dbc\"]\n"
        ),
    )
    .unwrap();
    let overrides = ConfigOverrides {
        allow_multi_database: true,
        ..ConfigOverrides::default()
    };
    let (config, warnings) = PipelineConfig::resolve(&root, &overrides);
    assert!(warnings.is_empty(), "{warnings:?}");
    assert!(matches!(config.schema_layout, SchemaLayout::Multi(_)));
    Project {
        _dir: dir,
        root,
        config,
    }
}

impl Project {
    fn lint(&self, name: &str, cache: &FoldCache) -> DfLint {
        let path = self.root.join(name);
        let text = fs::read_to_string(&path).unwrap();
        lint_df_text_cached(
            &self.config,
            &self.config.file_system(),
            &path,
            &text,
            Some(cache),
        )
    }
}

/// The code and message of each loader diagnostic and finding.
fn reported(lint: &DfLint) -> Vec<(&'static str, String)> {
    let all = lint.loader.iter().chain(&lint.findings);
    all.map(|d| (d.code.0, d.message.clone())).collect()
}

#[test]
fn a_delta_reads_the_tables_of_its_own_database() {
    let project = project("\"dbb\"");
    let cache = FoldCache::new();
    let lint = project.lint("delta.df", &cache);
    assert_eq!(reported(&lint), []);
    assert_eq!(lint.folded_files, 1, "only dbb.df");
}

#[test]
fn a_finding_of_one_database_of_a_shared_file_names_it() {
    let project = project("[\"dba\", \"dbb\"]");
    let cache = FoldCache::new();
    let lint = project.lint("delta.df", &cache);
    let found = reported(&lint);
    let [(code, message)] = found.as_slice() else {
        panic!("{found:?}");
    };
    assert_eq!(*code, "DF007");
    assert!(message.ends_with("(database `dba`)"), "{message}");
    assert_eq!(lint.folded_files, 2);
    assert_eq!(cache.len(), 2);
    assert_eq!(project.lint("delta.df", &cache).folded_files, 0);
}

/// The cache keeps a fold for each database of the document.
#[test]
fn a_file_of_three_databases_is_folded_once_for_each() {
    let project = project("[\"dba\", \"dbb\", \"dbc\"]");
    let cache = FoldCache::new();
    assert_eq!(project.lint("delta.df", &cache).folded_files, 3);
    assert_eq!(cache.len(), 3);
    assert_eq!(project.lint("delta.df", &cache).folded_files, 0);
}

/// The delta of a shared file that both databases report the same way.
#[test]
fn a_finding_of_every_database_of_a_shared_file_is_reported_once() {
    let project = project("[\"dba\", \"dbb\"]");
    fs::write(
        project.root.join("delta.df"),
        "ADD INDEX \"byc\" ON \"item\"\n  INDEX-FIELD \"c\" ASCENDING\n",
    )
    .unwrap();
    let lint = project.lint("delta.df", &FoldCache::new());
    let found = reported(&lint);
    let [(code, message)] = found.as_slice() else {
        panic!("{found:?}");
    };
    assert_eq!(*code, "DF007");
    assert!(!message.contains("(database"), "{message}");
}

#[test]
fn the_lint_of_every_file_runs_one_fold_for_each_database() {
    for (databases, expected) in [("\"dbb\"", 0), ("[\"dba\", \"dbb\"]", 1)] {
        let project = project(databases);
        let fs = project.config.file_system();
        let delta = |file: &Path| file.ends_with("delta.df");
        let linted = lint_df_files(&project.config, &fs, &delta);
        let [(_, Ok((_, lint)))] = linted.as_slice() else {
            panic!("{linted:?}");
        };
        let found = reported(lint);
        assert_eq!(found.len(), expected, "{databases}: {found:?}");
        let cached = project.lint("delta.df", &FoldCache::new());
        assert_eq!(reported(&cached), found, "{databases}");
    }
}

#[test]
fn the_schema_of_one_database_holds_its_files_only() {
    let project = project("\"dbb\"");
    let fs = project.config.file_system();
    let layout = &project.config.schema_layout;
    for (database, field, other, indexes) in [(0, "a", "b", 0), (1, "b", "a", 1)] {
        let (schema, diagnostics) = layout
            .database_schema(DatabaseId::new(database), &fs)
            .unwrap();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        assert_eq!(schema.databases().len(), 1);
        let item = schema.tables_named(&fold_atom("item"));
        let [item] = item[..] else {
            panic!("{item:?}");
        };
        let item = schema.get_by_id(item).unwrap();
        assert!(item.field(&fold_atom(field)).is_some());
        assert!(item.field(&fold_atom(other)).is_none());
        assert_eq!(item.indexes.len(), indexes);
    }
    assert!(layout.database_schema(DatabaseId::new(3), &fs).is_none());
    assert!(
        SchemaLayout::Single
            .database_schema(DatabaseId::FIRST, &fs)
            .is_none()
    );
}
