//! The databases that a project declares, and how its schema files divide into
//! them (`docs/design/multi-database.md`, "The configuration").

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan, path_starts_with_windows_str, windows_path_key};
use oxabl_index::search::normalize_lexically;
use oxabl_schema::{
    DATABASES_MAX, DatabaseFile, DatabaseFiles, DatabaseId, MULTI_DATABASE_BUILD, SCHEMA0040,
    SCHEMA0041, SCHEMA0042, SCHEMA0043, SCHEMA0044, SCHEMA0045, Schema, SchemaLoader,
};
use oxabl_workspace::{FileSystem, PreprocessorConfig, WorkspaceConfig, is_logical_name};

use crate::config::ConfigOverrides;

/// How the schema files of a workspace divide into databases.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub enum SchemaLayout {
    /// One name space over all of `schema_files`, in their order.
    #[default]
    Single,
    /// Two or more databases.
    Multi(Arc<MultiLayout>),
}

/// The databases of a workspace in multi-database mode.
#[derive(Debug, PartialEq, Eq, Hash)]
pub struct MultiLayout {
    /// Every declared database, in connection order.
    pub databases: Vec<DatabaseFiles>,
    /// Each declared alias and its database.
    pub aliases: Vec<(String, DatabaseId)>,
}

impl MultiLayout {
    /// The databases that hold the file `id`, each with its position.
    pub(crate) fn holding(&self, id: FileId) -> impl Iterator<Item = (usize, &DatabaseFiles)> {
        let held = move |database: &DatabaseFiles| database.files.iter().any(|file| file.id == id);
        self.databases
            .iter()
            .enumerate()
            .filter(move |(_, database)| held(database))
    }
}

/// The id of the file at place `at` of the list of all schema files.
pub(crate) fn file_id(at: usize) -> FileId {
    FileId::new(u32::try_from(at + 1).unwrap_or(u32::MAX))
}

/// The files before one schema file in one of its databases.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Earlier<'a> {
    /// `None` in single mode.
    pub(crate) database: Option<&'a str>,
    /// Each file with its id, in load order.
    pub(crate) files: Vec<(FileId, &'a Path)>,
}

/// The files that the file at place `at` of `files` is read after, one entry
/// for each database that holds it. In single mode, every file before it.
pub(crate) fn earlier_files_of<'a>(
    at: usize,
    files: &'a [PathBuf],
    layout: &'a SchemaLayout,
) -> Vec<Earlier<'a>> {
    match layout {
        SchemaLayout::Single => vec![Earlier {
            database: None,
            files: (0..)
                .zip(&files[..at])
                .map(|(place, path)| (file_id(place), path.as_path()))
                .collect(),
        }],
        SchemaLayout::Multi(multi) => multi
            .holding(file_id(at))
            .map(|(_, database)| Earlier {
                database: Some(database.name.as_str()),
                files: database
                    .files
                    .iter()
                    .take_while(|file| file.id != file_id(at))
                    .map(|file| (file.id, file.path.as_path()))
                    .collect(),
            })
            .collect(),
    }
}

/// What decides a [`SchemaLayout`].
pub(crate) struct LayoutInput<'a> {
    pub(crate) config: &'a WorkspaceConfig,
    pub(crate) root: &'a Path,
    /// The schema files in load order.
    pub(crate) files: &'a [PathBuf],
    /// The entries that expanded to `files`: files and directories.
    pub(crate) entries: &'a [PathBuf],
    pub(crate) overrides: &'a ConfigOverrides,
}

/// How paths compare. A value, so the Windows rules are tested everywhere.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PathRules {
    Unix,
    Windows,
}

impl PathRules {
    const HOST: PathRules = if cfg!(windows) {
        PathRules::Windows
    } else {
        PathRules::Unix
    };

    fn same(self, a: &Path, b: &Path) -> bool {
        match (self, a.to_str(), b.to_str()) {
            (PathRules::Windows, Some(a), Some(b)) => windows_path_key(a) == windows_path_key(b),
            _ => a == b,
        }
    }

    /// Whether `file` is `folder` or lies under it.
    fn holds(self, folder: &Path, file: &Path) -> bool {
        match (self, folder.to_str(), file.to_str()) {
            (PathRules::Windows, Some(folder), Some(file)) => {
                path_starts_with_windows_str(file, folder)
            }
            _ => file.starts_with(folder),
        }
    }
}

/// The usable entries of `[workspace.schema.database]`.
struct DatabaseTable {
    rules: PathRules,
    /// Each file or folder, with the positions of its databases.
    entries: Vec<(PathBuf, Vec<usize>)>,
}

impl DatabaseTable {
    /// The databases of `file` by its own entry, or else by the entry of the
    /// deepest folder that holds it.
    fn databases_of(&self, file: &Path) -> Option<&[usize]> {
        let file = normalize_lexically(file);
        let own = self
            .entries
            .iter()
            .find(|(path, _)| self.rules.same(path, &file));
        let folder = || {
            self.entries
                .iter()
                .filter(|(path, _)| self.rules.holds(path, &file))
                .max_by_key(|(path, _)| path.components().count())
        };
        own.or_else(folder).map(|(_, databases)| &databases[..])
    }

    /// The table of `input`, and a diagnostic for each entry or name that is
    /// ignored. The keys name entries of `files`, so under `--schema` none
    /// applies.
    fn read(
        input: &LayoutInput<'_>,
        names: &[String],
        rules: PathRules,
        diagnostics: &mut Vec<Diagnostic>,
    ) -> Self {
        let mut table = DatabaseTable {
            rules,
            entries: Vec::new(),
        };
        let replaced = input.overrides.schema_path.is_some();
        for (key, value) in &input.config.workspace.schema.database {
            let path = normalize_lexically(&input.root.join(key));
            let is_known = || {
                (input.files.iter().chain(input.entries))
                    .any(|known| rules.same(&normalize_lexically(known), &path))
            };
            let shown = key.escape_debug();
            if !replaced && !is_known() {
                diagnostics.push(config_diagnostic(
                    SCHEMA0041,
                    format!(
                        "`{shown}` in [workspace.schema.database] is not a file or folder of \
                         [workspace.schema] files; the entry is ignored"
                    ),
                ));
                continue;
            }
            let mut databases = Vec::new();
            for name in value.names() {
                let problem = match position_of(names, name) {
                    Some(at) if !databases.contains(&at) => {
                        databases.push(at);
                        continue;
                    }
                    Some(_) => "is named twice",
                    None => "is not a name of [workspace.preprocessor] databases",
                };
                diagnostics.push(config_diagnostic(
                    SCHEMA0041,
                    format!(
                        "[workspace.schema.database] `{shown}`: `{}` {problem}; it is ignored",
                        name.escape_debug()
                    ),
                ));
            }
            if !replaced && !databases.is_empty() {
                table.entries.push((path, databases));
            }
        }
        table
    }
}

/// The files of one side of a comparison, divided into the databases that
/// `head` declares, by its rules: `head` is the configuration of the other side,
/// of two or more databases.
///
/// # Errors
///
/// The files that map to no database.
///
/// # Panics
///
/// When `head` declares fewer than two databases, or more than OpenEdge
/// connects.
pub fn layout_of_base_files(
    head: &WorkspaceConfig,
    root: &Path,
    files: &[PathBuf],
    overrides: &ConfigOverrides,
) -> Result<SchemaLayout, Vec<PathBuf>> {
    let (declared, _) = declared_databases(&head.workspace.preprocessor);
    assert!((2..=DATABASES_MAX).contains(&declared.names.len()));
    let entries: Vec<PathBuf> = head
        .workspace
        .schema
        .files
        .iter()
        .map(|entry| normalize_lexically(&root.join(entry)))
        .collect();
    let input = LayoutInput {
        config: head,
        root,
        files,
        entries: &entries,
        overrides,
    };
    // The entries of the table are those of the other side, so one that names no
    // file of this side is no problem.
    let table = DatabaseTable::read(&input, &declared.names, PathRules::HOST, &mut Vec::new());
    let of_files = databases_of_files(files, &table, &declared.names);
    let unmapped: Vec<PathBuf> = files
        .iter()
        .zip(&of_files)
        .filter(|(_, of)| of.is_empty())
        .map(|(file, _)| file.clone())
        .collect();
    if !unmapped.is_empty() {
        return Err(unmapped);
    }
    Ok(SchemaLayout::Multi(Arc::new(multi_layout(
        files, &of_files, &declared,
    ))))
}

/// What one side of a comparison is, with its names folded.
struct Shape {
    /// In connection order.
    databases: Vec<String>,
    aliases: BTreeMap<String, String>,
    with_files: BTreeSet<String>,
    /// Each file, by its path below the root, and its databases.
    files: BTreeMap<String, BTreeSet<String>>,
}

impl Shape {
    fn of(multi: &MultiLayout, root: &Path) -> Shape {
        let root = normalize_lexically(root);
        let mut shape = Shape {
            databases: Vec::new(),
            aliases: BTreeMap::new(),
            with_files: BTreeSet::new(),
            files: BTreeMap::new(),
        };
        for database in &multi.databases {
            let name = database.name.to_ascii_lowercase();
            if !database.files.is_empty() {
                shape.with_files.insert(name.clone());
            }
            for file in &database.files {
                let path = normalize_lexically(&file.path);
                let path = path.strip_prefix(&root).unwrap_or(&path);
                let mut key = path.to_string_lossy().replace('\\', "/");
                if cfg!(windows) {
                    key = key.to_ascii_lowercase();
                }
                shape.files.entry(key).or_default().insert(name.clone());
            }
            shape.databases.push(name);
        }
        for (alias, database) in &multi.aliases {
            if let Some(name) = shape.databases.get(database.index()) {
                shape
                    .aliases
                    .insert(alias.to_ascii_lowercase(), name.clone());
            }
        }
        shape
    }
}

/// What differs between two layouts of two or more databases, one sentence for
/// each difference: the databases and their order, the aliases, which databases
/// have files, and the databases of each file that both sides have. A file that
/// one side lacks is a change of the content of its database, and no difference
/// of the layout. Empty when a side has one database.
pub fn layout_changes(
    (base, base_root): (&SchemaLayout, &Path),
    (head, head_root): (&SchemaLayout, &Path),
) -> Vec<String> {
    let (SchemaLayout::Multi(base), SchemaLayout::Multi(head)) = (base, head) else {
        return Vec::new();
    };
    let base = Shape::of(base, base_root);
    let head = Shape::of(head, head_root);
    let mut out = Vec::new();
    if base.databases != head.databases {
        out.push(format!(
            "the databases were {} and are {}",
            base.databases.join(", "),
            head.databases.join(", ")
        ));
    }
    let aliases: BTreeSet<&String> = base.aliases.keys().chain(head.aliases.keys()).collect();
    for alias in aliases {
        let (was, is) = (base.aliases.get(alias), head.aliases.get(alias));
        if was != is {
            let shown =
                |database: Option<&String>| database.cloned().unwrap_or_else(|| "none".to_string());
            out.push(format!(
                "the database of the alias `{alias}` was {} and is {}",
                shown(was),
                shown(is)
            ));
        }
    }
    for name in head.databases.iter().filter(|n| base.databases.contains(n)) {
        match (
            base.with_files.contains(name),
            head.with_files.contains(name),
        ) {
            (false, true) => out.push(format!("`{name}` had no schema file and has one")),
            (true, false) => out.push(format!("`{name}` had a schema file and has none")),
            _ => {}
        }
    }
    for (file, was) in &base.files {
        if let Some(is) = head.files.get(file)
            && is != was
        {
            let joined = |names: &BTreeSet<String>| {
                names
                    .iter()
                    .map(String::as_str)
                    .collect::<Vec<_>>()
                    .join(", ")
            };
            out.push(format!(
                "`{file}` was a file of {} and is a file of {}",
                joined(was),
                joined(is)
            ));
        }
    }
    out
}

/// The database that the stem of `file` names.
fn database_of_stem(file: &Path, names: &[String]) -> Option<usize> {
    position_of(names, file.file_stem()?.to_str()?)
}

/// `file` as a message names it: below `root`, with `/`.
fn shown_path(root: &Path, file: &Path) -> String {
    let file = file.strip_prefix(root).unwrap_or(file);
    file.to_string_lossy().replace('\\', "/")
}

/// The databases of each of `files`, by position; empty for a file of none.
fn databases_of_files(
    files: &[PathBuf],
    table: &DatabaseTable,
    names: &[String],
) -> Vec<Vec<usize>> {
    files
        .iter()
        .map(|file| match table.databases_of(file) {
            Some(databases) => databases.to_vec(),
            None => database_of_stem(file, names).into_iter().collect(),
        })
        .collect()
}

/// Warn about a `delta` list that names two deltas where one is allowed: one
/// for the project in single mode, one for each database in multi mode.
fn check_delta(input: &LayoutInput<'_>, layout: &SchemaLayout, diagnostics: &mut Vec<Diagnostic>) {
    let Some(delta) = &input.config.workspace.schema.delta else {
        return;
    };
    let paths = delta.paths();
    let mut warn = |message: String| diagnostics.push(config_diagnostic(SCHEMA0042, message));
    match layout {
        SchemaLayout::Single => {
            if paths.len() > 1 {
                warn(
                    "[workspace.schema] delta lists two or more files for one database; \
                     the project has no delta"
                        .to_string(),
                );
            }
        }
        SchemaLayout::Multi(multi) => {
            let paths: Vec<PathBuf> = paths
                .iter()
                .map(|path| normalize_lexically(&input.root.join(path)))
                .collect();
            for database in &multi.databases {
                let deltas = paths.iter().filter(|delta| {
                    database
                        .files
                        .iter()
                        .any(|file| PathRules::HOST.same(&normalize_lexically(&file.path), delta))
                });
                if deltas.count() > 1 {
                    warn(format!(
                        "[workspace.schema] delta lists two or more files of `{}`; \
                         that database has no delta",
                        database.name
                    ));
                }
            }
        }
    }
}

/// The layout of `input`, before the delta check.
fn divide(input: &LayoutInput<'_>, diagnostics: &mut Vec<Diagnostic>) -> SchemaLayout {
    // The name checks report their own diagnostics with the configuration.
    let (declared, _) = declared_databases(&input.config.workspace.preprocessor);
    let names = &declared.names;
    let table = DatabaseTable::read(input, names, PathRules::HOST, diagnostics);
    if names.len() < 2 {
        return SchemaLayout::Single;
    }
    let of_files = databases_of_files(input.files, &table, names);
    let mut named = of_files.iter().flatten();
    let Some(first) = named.next() else {
        return SchemaLayout::Single;
    };
    if !MULTI_DATABASE_BUILD || named.all(|database| database == first) {
        return SchemaLayout::Single;
    }
    let unmapped: Vec<&PathBuf> = input
        .files
        .iter()
        .zip(&of_files)
        .filter_map(|(file, of)| of.is_empty().then_some(file))
        .collect();
    if !unmapped.is_empty() {
        diagnostics.extend(unmapped.into_iter().map(|file| {
            config_diagnostic(
                SCHEMA0040,
                format!(
                    "`{}` maps to no database of [workspace.preprocessor] databases; \
                     name it in [workspace.schema.database]",
                    shown_path(input.root, file)
                ),
            )
        }));
        return SchemaLayout::Single;
    }
    if names.len() > DATABASES_MAX {
        diagnostics.push(config_diagnostic(
            SCHEMA0043,
            format!(
                "[workspace.preprocessor] databases lists {} databases and OpenEdge connects at \
                 most {DATABASES_MAX}; the schema is read as one database",
                names.len()
            ),
        ));
        return SchemaLayout::Single;
    }
    SchemaLayout::Multi(Arc::new(multi_layout(input.files, &of_files, &declared)))
}

fn multi_layout(
    files: &[PathBuf],
    of_files: &[Vec<usize>],
    declared: &DeclaredDatabases,
) -> MultiLayout {
    assert_eq!(files.len(), of_files.len());
    let mut databases: Vec<DatabaseFiles> = declared
        .names
        .iter()
        .map(|name| DatabaseFiles {
            name: name.clone(),
            files: Vec::new(),
        })
        .collect();
    for (id, (path, of)) in (1_u32..).zip(files.iter().zip(of_files)) {
        for &database in of {
            databases[database].files.push(DatabaseFile {
                id: FileId::new(id),
                path: path.clone(),
            });
        }
    }
    assert!(databases.len() <= DATABASES_MAX);
    let ids: Vec<DatabaseId> = (0..=u8::MAX)
        .take(databases.len())
        .map(DatabaseId::new)
        .collect();
    let aliases = declared
        .aliases
        .iter()
        .map(|(alias, database)| (alias.clone(), ids[*database]))
        .collect();
    MultiLayout { databases, aliases }
}

impl SchemaLayout {
    /// The number of running folds that a read of the files in order keeps.
    pub(crate) fn database_count(&self) -> usize {
        match self {
            SchemaLayout::Single => 1,
            SchemaLayout::Multi(multi) => multi.databases.len(),
        }
    }

    /// The position and name of each database that holds the file `id`. In
    /// single mode, the one database, which has no name here.
    pub(crate) fn holders(&self, id: FileId) -> Vec<(usize, Option<&str>)> {
        match self {
            SchemaLayout::Single => vec![(0, None)],
            SchemaLayout::Multi(multi) => multi
                .holding(id)
                .map(|(at, database)| (at, Some(database.name.as_str())))
                .collect(),
        }
    }

    /// The schema of the database `database` alone, loaded from its files as the
    /// schema of a one-database project, for what reads one database. `None` in
    /// single mode, where that is the workspace schema, and for a database that
    /// the layout does not have.
    #[must_use]
    pub fn database_schema(
        &self,
        database: DatabaseId,
        fs: &dyn FileSystem,
    ) -> Option<(Schema, Vec<Diagnostic>)> {
        let SchemaLayout::Multi(multi) = self else {
            return None;
        };
        let files = &multi.databases.get(database.index())?.files;
        let paths: Vec<PathBuf> = files.iter().map(|file| file.path.clone()).collect();
        Some(SchemaLoader::load_files(&paths, fs))
    }

    /// [`database_schema`](Self::database_schema) of every database, each with
    /// its name, in connection order. Empty in single mode.
    #[must_use]
    pub fn database_schemas(&self, fs: &dyn FileSystem) -> Vec<(String, Schema)> {
        let SchemaLayout::Multi(multi) = self else {
            return Vec::new();
        };
        (0..=u8::MAX)
            .zip(&multi.databases)
            .filter_map(|(at, database)| {
                let (schema, _) = self.database_schema(DatabaseId::new(at), fs)?;
                Some((database.name.clone(), schema))
            })
            .collect()
    }

    /// The layout of the schema files of `input`, and its problems.
    pub(crate) fn resolve(input: &LayoutInput<'_>) -> (SchemaLayout, Vec<Diagnostic>) {
        let mut diagnostics = Vec::new();
        if input.overrides.single_schema {
            return (SchemaLayout::Single, diagnostics);
        }
        let layout = divide(input, &mut diagnostics);
        check_delta(input, &layout, &mut diagnostics);
        (layout, diagnostics)
    }
}

/// The databases and aliases of `[workspace.preprocessor]` that oxabl can use.
/// The preprocessor, the worker's database check and the analysis identity read
/// the list as written.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct DeclaredDatabases {
    /// In connection order.
    pub(crate) names: Vec<String>,
    /// Each alias with the position of its database in `names`.
    pub(crate) aliases: Vec<(String, usize)>,
}

/// A warning about the configuration itself, which no file position holds.
pub(crate) fn config_diagnostic(code: &'static str, message: String) -> Diagnostic {
    let span = FileSpan {
        file: FileId::new(0),
        span: Span { start: 0, end: 0 },
    };
    Diagnostic::warning(code, message, span)
}

fn refused(name: &str, key: &str) -> Diagnostic {
    let mut diagnostic = config_diagnostic(
        SCHEMA0044,
        format!(
            "`{}` in [workspace.preprocessor] {key} is not a logical database name; it is ignored",
            name.escape_debug()
        ),
    );
    diagnostic.severity = oxabl_common::Severity::Error;
    diagnostic
}

fn position_of(names: &[String], wanted: &str) -> Option<usize> {
    names
        .iter()
        .position(|name| name.eq_ignore_ascii_case(wanted))
}

/// The names of `[workspace.preprocessor] databases` that the layout keeps, in
/// connection order.
pub fn database_names(preprocessor: &PreprocessorConfig) -> Vec<String> {
    declared_databases(preprocessor).0.names
}

/// The usable names of `preprocessor`, and one diagnostic for each entry that
/// is dropped.
pub(crate) fn declared_databases(
    preprocessor: &PreprocessorConfig,
) -> (DeclaredDatabases, Vec<Diagnostic>) {
    let mut declared = DeclaredDatabases::default();
    let mut diagnostics = Vec::new();
    let mut ignore = |message: String| {
        diagnostics.push(config_diagnostic(SCHEMA0045, message));
    };
    let mut refusals = Vec::new();

    for name in preprocessor.databases.iter().flatten() {
        if !is_logical_name(name) {
            refusals.push(refused(name, "databases"));
        } else if position_of(&declared.names, name).is_some() {
            ignore(format!(
                "[workspace.preprocessor] databases lists `{name}` twice; the second entry is ignored"
            ));
        } else {
            declared.names.push(name.clone());
        }
    }

    for (alias, database) in &preprocessor.aliases {
        if let Some(name) = [alias, database].into_iter().find(|n| !is_logical_name(n)) {
            refusals.push(refused(name, "aliases"));
        } else if position_of(&declared.names, alias).is_some() {
            ignore(format!(
                "the alias `{alias}` is also a name of [workspace.preprocessor] databases; \
                 the alias is ignored"
            ));
        } else if declared
            .aliases
            .iter()
            .any(|(earlier, _)| earlier.eq_ignore_ascii_case(alias))
        {
            ignore(format!(
                "[workspace.preprocessor] aliases lists `{alias}` twice; the second entry is ignored"
            ));
        } else if let Some(position) = position_of(&declared.names, database) {
            declared.aliases.push((alias.clone(), position));
        } else {
            ignore(format!(
                "the alias `{alias}` names `{database}`, which is not a name of \
                 [workspace.preprocessor] databases; the alias is ignored"
            ));
        }
    }

    refusals.append(&mut diagnostics);
    (declared, refusals)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn declared(databases: &[&str], aliases: &[(&str, &str)]) -> (DeclaredDatabases, Vec<String>) {
        let preprocessor = PreprocessorConfig {
            databases: Some(databases.iter().map(|name| name.to_string()).collect()),
            aliases: aliases
                .iter()
                .map(|(alias, database)| (alias.to_string(), database.to_string()))
                .collect(),
            ..PreprocessorConfig::default()
        };
        let (declared, diagnostics) = declared_databases(&preprocessor);
        let codes = diagnostics.iter().map(|d| d.code.0.to_string()).collect();
        (declared, codes)
    }

    #[test]
    fn a_name_that_openedge_refuses_is_dropped() {
        let long = "a".repeat(33);
        for name in [
            "", "a/b", "../x", "1ab", "_ab", "a.b", "a{b", "a}b", "a\\b", "a b", "a\nb", &long,
        ] {
            let (declared, codes) = declared(&[name, "dbb"], &[]);
            assert_eq!(declared.names, ["dbb"], "{name:?}");
            assert_eq!(codes, [SCHEMA0044], "{name:?}");
        }
    }

    #[test]
    fn a_name_that_openedge_connects_is_kept_as_written() {
        let longest = "a".repeat(32);
        let names = [
            "a#b", "a$b", "a%b", "a&b", "a-b", "a_b", "Ledger", "a1", &longest,
        ];
        let (declared, codes) = declared(&names, &[]);
        assert_eq!(declared.names, names);
        assert_eq!(codes, Vec::<String>::new());
    }

    #[test]
    fn a_second_name_and_a_bad_alias_are_dropped() {
        let (kept, codes) = declared(&["ledger", "LEDGER", "stock"], &[]);
        assert_eq!(kept.names, ["ledger", "stock"]);
        assert_eq!(codes, [SCHEMA0045]);

        for alias in [("Ledger", "stock"), ("app", "zz")] {
            let (kept, codes) = declared(&["ledger", "stock"], &[alias]);
            assert_eq!(kept.aliases, [], "{alias:?}");
            assert_eq!(codes, [SCHEMA0045], "{alias:?}");
        }

        let (kept, codes) = declared(&["ledger"], &[("APP", "ledger"), ("app", "ledger")]);
        assert_eq!(kept.aliases, [("APP".to_string(), 0)]);
        assert_eq!(codes, [SCHEMA0045]);

        for alias in [("a.b", "ledger"), ("app", "a/b")] {
            let (kept, codes) = declared(&["ledger"], &[alias]);
            assert_eq!(kept.aliases, [], "{alias:?}");
            assert_eq!(codes, [SCHEMA0044], "{alias:?}");
        }
    }

    #[test]
    fn a_key_names_a_windows_path_in_any_spelling() {
        let rules = PathRules::Windows;
        let file = Path::new(r"C:\work\Schema\Live\app.df");
        for key in [
            r"c:\work\schema\live\APP.DF",
            "C:/work/schema/live/app.df",
            r"\\?\C:\work\schema\live\app.df",
        ] {
            assert!(rules.same(Path::new(key), file), "{key}");
        }
        for folder in ["c:/WORK/schema", r"C:\work\schema\live\"] {
            assert!(rules.holds(Path::new(folder), file), "{folder}");
        }
        assert!(!rules.holds(Path::new(r"C:\work\schema\li"), file));
        assert!(!PathRules::Unix.same(Path::new("/w/App.df"), Path::new("/w/app.df")));
    }

    #[test]
    fn an_alias_names_its_database_with_case_ignored() {
        let (kept, codes) = declared(&["ledger", "stock"], &[("dictdb", "STOCK")]);
        assert_eq!(kept.aliases, [("dictdb".to_string(), 1)]);
        assert_eq!(codes, Vec::<String>::new());
    }
}
