//! `oxabl db check --against <base>`: what the code of a workspace has to say
//! about a schema change (`docs/design/schema-check.md`).
//!
//! The base is the schema before the change; the new schema is the configured
//! `.df` files on disk. The usage of the workspace is built against the base,
//! because the code uses what the change drops, and against the new schema
//! those uses no longer resolve.

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_common::SourceMap;
use oxabl_lint::SchemaObject;
use oxabl_pipeline::schema_impact::{ChangedNames, RETYPED_REASON, affected, changed_names};
use oxabl_pipeline::schema_lint::{SchemaUses, lint_df_files_with};
use oxabl_pipeline::usage::{Conflict, ConflictKind, PlaceLines, ShownUses, UsageIndex, UsageUses};
use oxabl_pipeline::what_if::{FileOutcome, WhatIfInput, compare};
use oxabl_pipeline::{ConfigInputs, ConfigOverrides, ConfigWarning, PipelineConfig, Subject};
use oxabl_schema::{
    DfTree, Directive, ObjectChange, ObjectKind, RenameHints, Schema, SchemaDiff, Verb, diff,
    read_rename_hints,
};
use oxabl_workspace::{FileSystem, discover_path_in_excluding};

use super::base::{self, Base};
use super::diff::read_renames;
use super::report::{
    Compared, ConflictRow, DiagnosticRow, FileRow, Finding, NotKnownRow, Report, UseRow,
};
use crate::usage_walk::{Walk, build_walk};

/// Places that a row of the uses report lists.
const PLACES_SHOWN: usize = 20;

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
    root: PathBuf,
    files: Vec<PathBuf>,
}

fn make(args: &CheckArgs) -> Result<Report, String> {
    let workspace = open_workspace(args)?;
    let base = base::load(&args.against, &workspace.root, &workspace.config)?;
    let (hints, problems) = rename_hints(args)?;
    let mut result = diff(&base.schema, &workspace.config.schema, &hints);
    result.hint_problems.extend(problems);
    for problem in &result.hint_problems {
        eprintln!("warning: rename hint, {problem}");
    }
    let mut report = Report {
        base: base.label.clone(),
        changes: count_changes(&result),
        hint_problems: result.hint_problems.clone(),
        ..Report::default()
    };
    if result.is_empty() {
        return Ok(report);
    }
    gather(
        &workspace,
        &base,
        &result,
        crate::job_count(args.jobs),
        &mut report,
    );
    Ok(report)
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

/// The objects that differ: tables, fields, indexes and sequences.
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
fn gather(
    workspace: &Workspace,
    base: &Base,
    result: &SchemaDiff,
    jobs: usize,
    report: &mut Report,
) {
    let config = &workspace.config;
    // The code is written for the base schema: the usage is built against it.
    let base_config = PipelineConfig {
        schema: base.schema.clone(),
        schema_loaded: true,
        ..config.clone()
    };
    let walk = build_walk(&base_config, &workspace.files, jobs);
    let fs = config.file_system();
    let read = |path: &Path| fs.read(path).ok();
    let uses =
        UsageUses::new(&walk.index, &base.schema, &workspace.root, &read).with_graph(&walk.graph);
    let changed = changed_names(result);
    report.findings = findings(workspace, &uses, result);
    report.uses = used_objects(&uses, &walk, result);
    report.gaps = gap_lines(&walk.index, &base.schema, result);
    let lines = PlaceLines::new(&read);
    let conflicts = walk
        .index
        .abbreviation_conflicts(&base.schema, &changed.new_names());
    report.conflicts = conflicts
        .iter()
        .map(|conflict| conflict_row(conflict, &lines, &workspace.root))
        .collect();
    report.not_known = not_known(&walk.index, &base.schema, &changed, &workspace.root);
    report.compared = compared(
        (workspace, &base_config),
        (&walk, &changed, &conflicts),
        jobs,
        &lines,
    );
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
                field: format!("{table}.{field}"),
                reason: RETYPED_REASON,
            });
        }
    }
    rows
}

/// The findings of the `schema` rules on the changed objects, over the
/// configured files: DF012 and DF013 name their uses.
fn findings(workspace: &Workspace, uses: &UsageUses<'_>, result: &SchemaDiff) -> Vec<Finding> {
    let mut config = workspace.config.clone();
    config.lint_severities.base_mut().enable_group("schema");
    let fs = config.file_system();
    let linted = lint_df_files_with(&config, &fs, &|_| true, Some(uses));
    let changed = ChangedObjects::of(result);
    let mut out = Vec::new();
    for (path, outcome) in linted {
        // A file that could not be read has no findings; the load of the schema
        // would have refused it before.
        let Ok((text, lint)) = outcome else {
            continue;
        };
        let map = SourceMap::new(&text);
        let shown = shown_path(&path, &workspace.root);
        let mut found: Vec<_> = lint
            .findings
            .iter()
            .filter(|d| changed.names_directive(&lint.tree, d.span.span.start))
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

/// The objects that the change drops or renames, in the order of the diff,
/// under the names of the base schema.
fn gone_objects(result: &SchemaDiff) -> Vec<Gone> {
    let mut out = Vec::new();
    for table in &result.tables {
        let old_table = old_name(&table.change, &table.name).to_string();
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
    for sequence in &result.sequences {
        if let Some(change) = change_word(&sequence.change, &sequence.name) {
            let name = old_name(&sequence.change, &sequence.name).to_string();
            out.push(Gone {
                object: format!("sequence {name}"),
                change,
                what: GoneObject::Sequence(name),
            });
        }
    }
    out
}

/// For each dropped or renamed object, the places of the code that use it. The
/// answer is the one the rule DF013 reads (`SchemaUses::object_uses`).
fn used_objects(uses: &UsageUses<'_>, walk: &Walk, result: &SchemaDiff) -> Vec<UseRow> {
    // `DYNAMIC-NEXT-VALUE` and `DYNAMIC-CURRENT-VALUE` can read any sequence.
    let dynamic_sequence = !walk.graph.dependents(&Subject::any_sequence()).is_empty();
    gone_objects(result)
        .into_iter()
        .map(|gone| {
            let object = gone.what.schema_object();
            let is_sequence = matches!(gone.what, GoneObject::Sequence(_));
            // The graph answers for a sequence, and it has no copies.
            let found = if is_sequence {
                uses.object_uses(&object, PLACES_SHOWN)
                    .map(|(places, total)| ShownUses {
                        places,
                        copies: Vec::new(),
                        total,
                    })
            } else {
                uses.places_and_copies(&object, PLACES_SHOWN)
            };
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
fn gap_lines(index: &UsageIndex, schema: &Schema, result: &SchemaDiff) -> Vec<String> {
    use oxabl_pipeline::usage::Window;
    let table = result.tables.iter().find_map(|table| {
        schema.table_id(&oxabl_schema::fold_atom(old_name(
            &table.change,
            &table.name,
        )))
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
    (walk, changed, conflicts): (&Walk, &ChangedNames, &[Conflict]),
    jobs: usize,
    lines: &PlaceLines<'_>,
) -> Compared {
    let affected = affected(&walk.graph, changed, Some(conflicts));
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
