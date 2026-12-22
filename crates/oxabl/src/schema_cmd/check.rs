//! `oxabl db check --against <base>`: what the code of a workspace has to say
//! about a schema change (`docs/design/schema-check.md`).
//!
//! The base is the schema before the change; the new schema is the configured
//! `.df` files on disk. The usage of the workspace is built against the base,
//! because the code uses what the change drops, and against the new schema
//! those uses no longer resolve.
//!
//! With two or more databases the objects are compared database by database,
//! under their `database.name`, and a change of the layout of the databases
//! makes every name that it can move not known
//! (`docs/design/multi-database.md`, "How a schema change reaches a name").

use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_common::SourceMap;
use oxabl_lint::SchemaObject;
use oxabl_pipeline::schema_impact::{
    ChangedNames, RETYPED_REASON, affected, changed_names, changed_names_of_databases,
};
use oxabl_pipeline::schema_lint::lint_df_files_with;
use oxabl_pipeline::usage::{
    Conflict, ConflictKind, NewName, PlaceLines, UsageIndex, UsageUses, resolve_table_name,
};
use oxabl_pipeline::what_if::{FileOutcome, WhatIfInput, compare};
use oxabl_pipeline::{
    ConfigInputs, ConfigOverrides, ConfigWarning, PipelineConfig, SchemaLayout, Subject,
    layout_changes,
};
use oxabl_schema::{
    DfTree, Directive, ObjectChange, ObjectKind, RenameHints, Schema, SchemaDiff, Verb, diff,
    diff_databases_with_hints, read_rename_hints,
};
use oxabl_workspace::{FileSystem, discover_path_in_excluding};

use super::base::{self, Base};
use super::diff::read_renames;
use super::report::{
    Compared, ConflictRow, DiagnosticRow, FileRow, Finding, NotKnown, NotKnownRow, Report, UseRow,
};
use crate::usage_walk::{Walk, build_walk};

/// Places that a row of the uses report lists.
const PLACES_SHOWN: usize = 20;

/// Why a name that a layout of the databases can move is not known.
const LAYOUT_REASON: &str = "the database layout changed";

#[derive(clap::Args)]
pub struct CheckArgs {
    /// The workspace to check: a folder or a file of it (default: the current
    /// folder). Its `oxabl.toml` names the schema files, which are the new
    /// schema. The whole workspace is read, so a file or a subfolder only
    /// finds the workspace.
    #[arg(default_value = ".")]
    path: PathBuf,
    /// The schema before the change: a `.df` file, a folder of `.df` files, or
    /// a git revision.
    #[arg(long, value_name = "BASE")]
    against: String,
    /// A rename file in the form of `prodict/dump_inc.p`.
    #[arg(long, value_name = "FILE")]
    renames: Option<PathBuf>,
    /// Output JSON: one document with the lists `findings`, `uses`,
    /// `conflicts`, `notKnown` and `diagnostics`.
    #[arg(long)]
    json: bool,
    /// Include search path (repeatable).
    #[arg(long = "include-path", short = 'I')]
    include_paths: Vec<PathBuf>,
    /// Number of parallel jobs (default: available cores).
    #[arg(long, short = 'j')]
    jobs: Option<u32>,
}

pub fn run(args: &CheckArgs) -> ExitCode {
    match make(args) {
        Ok(report) => {
            if args.json {
                println!(
                    "{}",
                    serde_json::to_string_pretty(&report.json()).unwrap_or_default()
                );
            } else {
                print!("{}", report.text());
            }
            if report.fails() {
                ExitCode::from(1)
            } else {
                ExitCode::SUCCESS
            }
        }
        Err(message) => {
            eprintln!("error: {message}");
            ExitCode::from(2)
        }
    }
}

/// The workspace: its configuration with the new schema, its root and its
/// files.
struct Workspace {
    config: PipelineConfig,
    overrides: ConfigOverrides,
    root: PathBuf,
    files: Vec<PathBuf>,
}

/// The change of one name space: of the one database, or of one of two or more.
struct Part {
    database: Option<String>,
    diff: SchemaDiff,
}

/// The change from the base to the new schema.
struct Change {
    parts: Vec<Part>,
    /// The names that the change touches, as the code of the workspace names
    /// them.
    names: ChangedNames,
    hint_problems: Vec<String>,
    /// The layouts of the databases differ.
    moved: bool,
    /// What the report says about the layout.
    notes: Vec<String>,
    /// The databases with schema files on both sides, folded.
    kept: BTreeSet<String>,
}

fn make(args: &CheckArgs) -> Result<Report, String> {
    let workspace = open_workspace(args)?;
    let base = base::load(
        &args.against,
        &base::Head {
            config: &workspace.config,
            root: &workspace.root,
            overrides: &workspace.overrides,
        },
    )?;
    let (hints, problems) = rename_hints(args)?;
    let mut change = change(&workspace, &base, &hints);
    change.hint_problems.extend(problems);
    for problem in &change.hint_problems {
        eprintln!("warning: rename hint, {problem}");
    }
    let mut report = Report {
        base: base.label.clone(),
        changes: change.parts.iter().map(|p| count_changes(&p.diff)).sum(),
        hint_problems: change.hint_problems.clone(),
        notes: change.notes.clone(),
        ..Report::default()
    };
    // A layout can change with no object that differs.
    if change.parts.iter().all(|part| part.diff.is_empty()) && !change.moved {
        return Ok(report);
    }
    gather(
        &workspace,
        &base,
        &change,
        crate::job_count(args.jobs),
        &mut report,
    );
    Ok(report)
}

fn change(workspace: &Workspace, base: &Base, hints: &RenameHints) -> Change {
    let config = &workspace.config;
    let mut notes: Vec<String> = base.note.into_iter().map(String::from).collect();
    if !matches!(config.schema_layout, SchemaLayout::Multi(_)) {
        let result = diff(&base.schema, &config.schema, hints);
        return Change {
            names: changed_names(&result),
            hint_problems: result.hint_problems.clone(),
            parts: vec![Part {
                database: None,
                diff: result,
            }],
            moved: base.mode_changed,
            notes,
            kept: BTreeSet::new(),
        };
    }
    let databases = base::database_schemas(&config.schema_layout, &config.file_system());
    let diffs = diff_databases_with_hints(&base.databases, &databases, hints);
    let layout = layout_changes(
        (&base.layout, &base.root),
        (&config.schema_layout, &workspace.root),
    );
    let moved = base.mode_changed || !layout.is_empty();
    notes.extend(layout.into_iter().map(|change| format!("layout: {change}")));
    let with_files = |layout: &SchemaLayout| -> BTreeSet<String> {
        let SchemaLayout::Multi(multi) = layout else {
            return BTreeSet::new();
        };
        let held = multi.databases.iter().filter(|d| !d.files.is_empty());
        held.map(|d| fold(&d.name)).collect()
    };
    let before = with_files(&base.layout);
    let kept = with_files(&config.schema_layout)
        .into_iter()
        .filter(|name| before.contains(name))
        .collect();
    // A rename file names no database: a hint is a problem when no database of
    // both sides holds what it names.
    let mut both = diffs.iter().filter(|d| d.in_old && d.in_new);
    let mut hint_problems = both
        .next()
        .map_or_else(Vec::new, |first| first.diff.hint_problems.clone());
    for other in both {
        hint_problems.retain(|problem| other.diff.hint_problems.contains(problem));
    }
    Change {
        names: changed_names_of_databases(&diffs),
        hint_problems,
        parts: diffs
            .into_iter()
            .map(|database| Part {
                database: Some(database.name),
                diff: database.diff,
            })
            .collect(),
        moved,
        notes,
        kept,
    }
}

fn open_workspace(args: &CheckArgs) -> Result<Workspace, String> {
    let overrides = ConfigOverrides {
        include_paths: args.include_paths.clone(),
        style: None,
        ..ConfigOverrides::from_environment()
    };
    let (config, warnings) = PipelineConfig::resolve(&args.path, &overrides);
    if let Some(message) = crate::config_error(&warnings) {
        return Err(message.to_string());
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    if !config.schema_loaded {
        return Err(
            "no schema is loaded: name `.df` files under [workspace.schema] in oxabl.toml"
                .to_string(),
        );
    }
    let blocking = warnings.iter().any(|warning| match warning {
        ConfigWarning::Schema(diagnostic) => base::is_blocking(diagnostic),
        _ => false,
    });
    if blocking {
        return Err(
            "the configured schema did not load whole (an error, or a directive that the loader \
             does not apply, can hide a difference), so no check is made"
                .to_string(),
        );
    }
    let root = ConfigInputs::discover_root(&args.path).unwrap_or_else(|| {
        if args.path.is_dir() {
            args.path.clone()
        } else {
            args.path
                .parent()
                .map(Path::to_path_buf)
                .unwrap_or_default()
        }
    });
    // The whole workspace is read, whatever `PATH` is: a use in a file outside
    // it is a use, and a part of the code cannot say that an object is unused.
    let files = discover_path_in_excluding(
        &root,
        &config.root_extensions,
        config.exclude_root(&root),
        &config.source_excludes,
    )
    .map_err(|e| e.to_string())?;
    if files.is_empty() {
        return Err(format!("no ABL files found in {}", root.display()));
    }
    Ok(Workspace {
        config,
        overrides,
        root,
        files,
    })
}

fn rename_hints(args: &CheckArgs) -> Result<(RenameHints, Vec<String>), String> {
    match &args.renames {
        Some(path) => Ok(read_rename_hints(&read_renames(path)?)),
        None => Ok((RenameHints::default(), Vec::new())),
    }
}

/// The objects of one diff that differ: tables, fields, indexes and sequences.
fn count_changes(result: &SchemaDiff) -> usize {
    let differs = |change: &ObjectChange| *change != ObjectChange::Same;
    let tables = result.tables.iter().map(|table| {
        usize::from(differs(&table.change))
            + table.fields.iter().filter(|f| differs(&f.change)).count()
            + table.indexes.iter().filter(|i| differs(&i.change)).count()
    });
    tables.sum::<usize>() + result.sequences.len()
}

/// The four reports of the check.
fn gather(workspace: &Workspace, base: &Base, change: &Change, jobs: usize, report: &mut Report) {
    let config = &workspace.config;
    // The code is written for the base schema: the usage is built against it.
    let base_config = PipelineConfig {
        schema: base.schema.clone(),
        schema_loaded: true,
        schema_layout: base.layout.clone(),
        ..config.clone()
    };
    let walk = build_walk(&base_config, &workspace.files, jobs);
    let fs = config.file_system();
    let read = |path: &Path| fs.read(path).ok();
    let uses =
        UsageUses::new(&walk.index, &base.schema, &workspace.root, &read).with_graph(&walk.graph);
    report.findings = findings(workspace, &uses, change);
    report.uses = used_objects(&uses, &walk, change);
    report.gaps = gap_lines(&walk.index, &base.schema, change);
    let lines = PlaceLines::new(&read);
    let conflicts = conflicts(&walk.index, &base.schema, &config.schema, change);
    report.conflicts = conflicts
        .iter()
        .map(|conflict| conflict_row(conflict, &lines, &workspace.root))
        .collect();
    report.not_known = not_known(&walk.index, &base.schema, &change.names, &workspace.root);
    let mut moved = Vec::new();
    if change.moved {
        let names = moved_names(&walk, &change.kept);
        moved.extend(names.keys().map(Subject::file));
        report
            .not_known
            .extend(names.into_iter().map(|(path, names)| NotKnownRow {
                path: shown_path(&path, &workspace.root),
                what: NotKnown::Names(names),
                reason: LAYOUT_REASON,
            }));
    }
    // A change of mode can move every name of a file that reads the schema.
    if base.mode_changed {
        moved.extend(walk.graph.schema_subjects().cloned());
    }
    report.compared = compared(
        (workspace, &base_config),
        (&walk, &change.names, &conflicts, &moved),
        jobs,
        &lines,
    );
}

/// The uses whose meaning the change moves: by a new name, and, with two or
/// more databases, by a dropped or renamed table or sequence.
fn conflicts(index: &UsageIndex, base: &Schema, head: &Schema, change: &Change) -> Vec<Conflict> {
    let mut removed = Vec::new();
    for part in &change.parts {
        let Some(database) = &part.database else {
            continue;
        };
        let qualified = |name: &str| format!("{}.{}", fold(database), fold(name));
        for table in &part.diff.tables {
            if change_word(&table.change, &table.name).is_some() {
                removed.push(NewName {
                    table: qualified(old_name(&table.change, &table.name)),
                    field: None,
                    sequence: false,
                });
            }
        }
        for sequence in &part.diff.sequences {
            if change_word(&sequence.change, &sequence.name).is_some() {
                removed.push(NewName {
                    table: qualified(old_name(&sequence.change, &sequence.name)),
                    field: None,
                    sequence: true,
                });
            }
        }
    }
    let mut found = index.abbreviation_conflicts(base, &change.names.new_names());
    found.extend(index.removal_conflicts(base, head, &removed));
    // A use that a new name and a dropped one both reach is one row.
    let mut seen = HashSet::new();
    found.retain(|conflict| {
        let place = &conflict.place;
        let field = conflict.name.field.is_some();
        seen.insert((
            conflict.root.clone(),
            place.path.clone(),
            place.start,
            field,
        ))
    });
    found
}

/// For each root, the names that a change of layout can move: its lookups and
/// its qualifier edges.
fn moved_names(walk: &Walk, kept: &BTreeSet<String>) -> BTreeMap<PathBuf, usize> {
    let mut names = walk.graph.qualifier_files();
    let lookups = walk
        .index
        .names_a_layout_moves(|database| kept.contains(database));
    for (root, count) in lookups {
        *names.entry(root).or_default() += count;
    }
    names
}

/// The programs that read a field whose data type changes: the type check does
/// not judge every expression, so each is listed and none is called unaffected.
fn not_known(
    index: &UsageIndex,
    schema: &Schema,
    changed: &ChangedNames,
    root: &Path,
) -> Vec<NotKnownRow> {
    let mut rows = Vec::new();
    for (table, field) in &changed.retyped_fields {
        let roots = index.field_roots(schema, table, field);
        for path in roots.into_iter().flatten() {
            rows.push(NotKnownRow {
                path: shown_path(&path, root),
                what: NotKnown::Field(format!("{table}.{field}")),
                reason: RETYPED_REASON,
            });
        }
    }
    rows
}

/// The findings of the `schema` rules on the changed objects, over the
/// configured files: DF012 and DF013 name their uses.
fn findings(workspace: &Workspace, uses: &UsageUses<'_>, change: &Change) -> Vec<Finding> {
    let mut config = workspace.config.clone();
    config.lint_severities.base_mut().enable_group("schema");
    let fs = config.file_system();
    let linted = lint_df_files_with(&config, &fs, &|_| true, Some(uses));
    let changed: Vec<(Option<&str>, ChangedObjects)> = change
        .parts
        .iter()
        .map(|part| (part.database.as_deref(), ChangedObjects::of(&part.diff)))
        .collect();
    let mut out = Vec::new();
    for (path, outcome) in linted {
        // A file that could not be read has no findings; the load of the schema
        // would have refused it before.
        let Ok((text, lint)) = outcome else {
            continue;
        };
        let map = SourceMap::new(&text);
        let shown = shown_path(&path, &workspace.root);
        let holders = databases_of(&workspace.config.schema_layout, &path);
        let mut found: Vec<_> = lint
            .findings
            .iter()
            .filter(|d| {
                changed.iter().any(|(database, objects)| {
                    database.is_none_or(|database| holders.contains(&database))
                        && objects.names_directive(&lint.tree, d.span.span.start)
                })
            })
            .collect();
        found.sort_by_key(|d| d.span.span.start);
        for d in found {
            let (line, column) = map.lookup(d.span.span.start as usize);
            out.push(Finding {
                file: shown.clone(),
                line,
                column,
                code: d.code.0.to_string(),
                severity: d.severity.as_str().to_string(),
                message: d.message.clone(),
            });
        }
    }
    out
}

/// The databases that the file is a schema file of. Empty with one database.
fn databases_of<'a>(layout: &'a SchemaLayout, path: &Path) -> Vec<&'a str> {
    let SchemaLayout::Multi(multi) = layout else {
        return Vec::new();
    };
    let holds = multi
        .databases
        .iter()
        .filter(|database| database.files.iter().any(|file| file.path == path));
    holds.map(|database| database.name.as_str()).collect()
}

/// The path as a person reads it: relative to the root when it is below it.
fn shown_path(path: &Path, root: &Path) -> String {
    path.strip_prefix(root)
        .unwrap_or(path)
        .display()
        .to_string()
}

/// The objects of the change, by folded name, for the filter of the findings.
#[derive(Default)]
struct ChangedObjects {
    /// Tables that are added, removed or renamed: every directive of theirs.
    whole_tables: HashSet<String>,
    /// Tables with any change inside or on them.
    tables: HashSet<String>,
    fields: HashSet<(String, String)>,
    indexes: HashSet<(String, String)>,
    sequences: HashSet<String>,
}

fn fold(name: &str) -> String {
    name.to_ascii_lowercase()
}

impl ChangedObjects {
    fn of(result: &SchemaDiff) -> ChangedObjects {
        let mut changed = ChangedObjects::default();
        for table in &result.tables {
            let mut names = vec![fold(&table.name)];
            if let ObjectChange::Renamed { from } = &table.change {
                names.push(fold(from));
            }
            if table.change != ObjectChange::Same {
                changed.tables.extend(names.iter().cloned());
            }
            if matches!(
                table.change,
                ObjectChange::Added | ObjectChange::Removed | ObjectChange::Renamed { .. }
            ) {
                changed.whole_tables.extend(names.iter().cloned());
            }
            for field in &table.fields {
                changed
                    .fields
                    .extend(pairs(&names, &field.name, &field.change));
            }
            for index in &table.indexes {
                changed
                    .indexes
                    .extend(pairs(&names, &index.name, &index.change));
            }
        }
        for sequence in &result.sequences {
            changed.sequences.insert(fold(&sequence.name));
            if let ObjectChange::Renamed { from } = &sequence.change {
                changed.sequences.insert(fold(from));
            }
        }
        changed
    }

    /// Whether the directive that holds `offset` names a changed object, by
    /// any of the names it holds (the old name and the new name of a rename).
    fn names_directive(&self, tree: &DfTree, offset: u32) -> bool {
        let Some(directive) = tree.directive_at(offset) else {
            return false;
        };
        let names = directive_names(tree, directive);
        let at = |i: usize| names.get(i).map(String::as_str).unwrap_or_default();
        let rename = directive.verb == Verb::Rename;
        match directive.object {
            ObjectKind::Table => names.iter().any(|name| self.tables.contains(name)),
            ObjectKind::Sequence => names.iter().any(|name| self.sequences.contains(name)),
            ObjectKind::Field => {
                let table = at(1);
                let touched = [at(0), if rename { at(2) } else { "" }];
                self.whole_tables.contains(table)
                    || touched.iter().any(|name| {
                        self.fields
                            .contains(&(table.to_string(), (*name).to_string()))
                    })
            }
            ObjectKind::Index => {
                let table = if rename { at(2) } else { at(1) };
                let touched = [at(0), if rename { at(1) } else { "" }];
                self.whole_tables.contains(table)
                    || touched.iter().any(|name| {
                        self.indexes
                            .contains(&(table.to_string(), (*name).to_string()))
                    })
            }
            _ => false,
        }
    }
}

/// `(table, name)` for each spelling of the table and of the object: a renamed
/// object is changed under both of its names.
fn pairs(tables: &[String], name: &str, change: &ObjectChange) -> Vec<(String, String)> {
    if *change == ObjectChange::Same {
        return Vec::new();
    }
    let mut names = vec![fold(name)];
    if let ObjectChange::Renamed { from } = change {
        names.push(fold(from));
    }
    tables
        .iter()
        .flat_map(|table| names.iter().map(|name| (table.clone(), name.clone())))
        .collect()
}

/// The quoted names of a directive header, decoded and folded.
fn directive_names(tree: &DfTree, directive: &Directive) -> Vec<String> {
    directive
        .names
        .iter()
        .map(|&token| {
            let raw = tree.token_text(token);
            let inner = raw
                .strip_prefix('"')
                .map(|rest| rest.strip_suffix('"').unwrap_or(rest))
                .unwrap_or(raw);
            fold(&inner.replace("\"\"", "\""))
        })
        .collect()
}

/// An object that the change takes away, under its name in the base schema.
struct Gone {
    object: String,
    change: String,
    what: GoneObject,
}

enum GoneObject {
    Table(String),
    Field { table: String, name: String },
    Index { table: String, name: String },
    Sequence(String),
}

impl GoneObject {
    fn schema_object(&self) -> SchemaObject<'_> {
        match self {
            GoneObject::Table(name) => SchemaObject::Table(name),
            GoneObject::Field { table, name } => SchemaObject::Field { table, name },
            GoneObject::Index { table, name } => SchemaObject::Index { table, name },
            GoneObject::Sequence(name) => SchemaObject::Sequence(name),
        }
    }
}

fn change_word(change: &ObjectChange, new: &str) -> Option<String> {
    match change {
        ObjectChange::Removed => Some("dropped".to_string()),
        ObjectChange::Renamed { .. } => Some(format!("renamed to {new}")),
        _ => None,
    }
}

fn old_name<'a>(change: &'a ObjectChange, name: &'a str) -> &'a str {
    match change {
        ObjectChange::Renamed { from } => from,
        _ => name,
    }
}

/// The objects that the change drops or renames, in the order of the diffs,
/// under the names of the base schema: `database.name` with two or more
/// databases.
fn gone_objects(parts: &[Part]) -> Vec<Gone> {
    let mut out = Vec::new();
    for part in parts {
        let qualified = |name: &str| match &part.database {
            Some(database) => format!("{database}.{name}"),
            None => name.to_string(),
        };
        for table in &part.diff.tables {
            let old_table = qualified(old_name(&table.change, &table.name));
            if let Some(change) = change_word(&table.change, &table.name) {
                out.push(Gone {
                    object: format!("table {old_table}"),
                    change,
                    what: GoneObject::Table(old_table.clone()),
                });
            }
            for field in &table.fields {
                if let Some(change) = change_word(&field.change, &field.name) {
                    let name = old_name(&field.change, &field.name).to_string();
                    out.push(Gone {
                        object: format!("field {old_table}.{name}"),
                        change,
                        what: GoneObject::Field {
                            table: old_table.clone(),
                            name,
                        },
                    });
                }
            }
            for index in &table.indexes {
                if let Some(change) = change_word(&index.change, &index.name) {
                    let name = old_name(&index.change, &index.name).to_string();
                    out.push(Gone {
                        object: format!("index {old_table}.{name}"),
                        change,
                        what: GoneObject::Index {
                            table: old_table.clone(),
                            name,
                        },
                    });
                }
            }
        }
        for sequence in &part.diff.sequences {
            if let Some(change) = change_word(&sequence.change, &sequence.name) {
                let name = qualified(old_name(&sequence.change, &sequence.name));
                out.push(Gone {
                    object: format!("sequence {name}"),
                    change,
                    what: GoneObject::Sequence(name),
                });
            }
        }
    }
    out
}

/// For each dropped or renamed object, the places of the code that use it. The
/// answer is the one the rule DF013 reads (`SchemaUses::object_uses`).
fn used_objects(uses: &UsageUses<'_>, walk: &Walk, change: &Change) -> Vec<UseRow> {
    // `DYNAMIC-NEXT-VALUE` and `DYNAMIC-CURRENT-VALUE` can read any sequence.
    let dynamic_sequence = !walk.graph.dependents(&Subject::any_sequence()).is_empty();
    gone_objects(&change.parts)
        .into_iter()
        .map(|gone| {
            let is_sequence = matches!(gone.what, GoneObject::Sequence(_));
            let object = [gone.what.schema_object()];
            let found = uses
                .places_and_copies(None, &object, PLACES_SHOWN)
                .pop()
                .flatten();
            // An object that the pass does not know is not known to be unused.
            let doubt =
                walk.index.has_gaps() || found.is_none() || (is_sequence && dynamic_sequence);
            let found = found.unwrap_or_default();
            UseRow {
                object: gone.object,
                change: gone.change,
                places: found.places,
                copies: found.copies,
                count: found.total,
                doubt,
            }
        })
        .collect()
}

/// The gaps of the pass in words, once: each can hide a use of any object.
fn gap_lines(index: &UsageIndex, schema: &Schema, change: &Change) -> Vec<String> {
    use oxabl_pipeline::usage::Window;
    let table = change.parts.iter().find_map(|part| {
        part.diff.tables.iter().find_map(|table| {
            let name = old_name(&table.change, &table.name);
            match &part.database {
                Some(database) => resolve_table_name(schema, Some(database), name),
                None => schema.table_id(&oxabl_schema::fold_atom(name)),
            }
        })
    });
    let Some(table) = table.or_else(|| schema.tables().next().map(|(id, _)| id)) else {
        return Vec::new();
    };
    let window = Window {
        offset: 0,
        limit: 0,
    };
    let Some(usage) = index.table_usage(schema, table, window) else {
        return Vec::new();
    };
    let mut counts: Vec<(String, usize)> = Vec::new();
    for gap in &usage.gaps.rows {
        match counts.iter_mut().find(|(reason, _)| *reason == gap.reason) {
            Some((_, n)) => *n += 1,
            None => counts.push((gap.reason.clone(), 1)),
        }
    }
    counts.sort();
    counts
        .into_iter()
        .map(|(reason, n)| format!("{reason}: {n} place{}", if n == 1 { "" } else { "s" }))
        .collect()
}

fn conflict_row(conflict: &Conflict, lines: &PlaceLines<'_>, root: &Path) -> ConflictRow {
    let path = &conflict.place.path;
    let shown = path.strip_prefix(root).unwrap_or(path);
    let name = match &conflict.name.field {
        Some(field) => format!("{}.{field}", conflict.name.table),
        None => conflict.name.table.clone(),
    };
    ConflictRow {
        name,
        kind: match conflict.kind {
            ConflictKind::Ambiguous => "ambiguous",
            ConflictKind::Rebinds => "rebinds",
            ConflictKind::Unsure => "unsure",
            ConflictKind::Breaks => "breaks",
        },
        place: lines.text(shown, path, conflict.place.start),
        written: conflict.written.clone(),
        resolved: conflict.resolved.clone(),
    }
}

/// The affected roots under both schemas: the diagnostics that only the new
/// schema gives.
fn compared(
    (workspace, base_config): (&Workspace, &PipelineConfig),
    (walk, changed, conflicts, moved): (&Walk, &ChangedNames, &[Conflict], &[Subject]),
    jobs: usize,
    lines: &PlaceLines<'_>,
) -> Compared {
    let mut affected = affected(&walk.graph, changed, Some(conflicts));
    if !moved.is_empty() {
        affected.roots.extend(walk.graph.rebuild_set_of(moved));
        affected.roots.sort();
        affected.roots.dedup();
    }
    let fs = workspace.config.file_system();
    let cancel = AtomicBool::new(false);
    let outcomes = compare(&WhatIfInput {
        config: base_config,
        proposed: Arc::new(workspace.config.schema.clone()),
        roots: &affected.roots,
        fs: &fs,
        cancel: &cancel,
        jobs,
    });
    // `compare` gives nothing only when it was cancelled, which this run never
    // does. An answer with no outcome is never read as "no change".
    let Some(outcomes) = outcomes else {
        return Compared {
            affected: affected.roots.len(),
            unanalysed: vec![(
                "(all)".to_string(),
                "the comparison did not run".to_string(),
            )],
            ..Compared::default()
        };
    };
    Compared {
        affected: affected.roots.len(),
        files: outcomes
            .iter()
            .map(|outcome| file_row(outcome, lines, &workspace.root))
            .collect(),
        unanalysed: affected
            .unanalysed
            .iter()
            .map(|(path, reason)| (shown_path(path, &workspace.root), reason.clone()))
            .collect(),
    }
}

fn file_row(outcome: &FileOutcome, lines: &PlaceLines<'_>, root: &Path) -> FileRow {
    FileRow {
        path: shown_path(&outcome.path, root),
        failed: outcome.failed.clone(),
        added: outcome
            .added
            .iter()
            .map(|found| {
                let path = found.include.as_deref().unwrap_or(&outcome.path);
                let d = &found.diagnostic;
                DiagnosticRow {
                    place: lines.text(
                        path.strip_prefix(root).unwrap_or(path),
                        path,
                        d.span.span.start,
                    ),
                    code: d.code.0.to_string(),
                    severity: d.severity.as_str().to_string(),
                    message: d.message.clone(),
                }
            })
            .collect(),
    }
}
