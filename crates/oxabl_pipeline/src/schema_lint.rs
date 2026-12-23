//! The lint of `.df` files (`docs/design/schema-rules.md`).
//!
//! A `.df` rule reads one file of the configured schema with the schema that the
//! files before it fold into. In multi-database mode those are the earlier files
//! of its own database. A file of two databases is read once after each, and a
//! finding that not all of them give names its database. [`lint_df_text`] lints one text, and
//! [`lint_df_files`] lints several configured files with one fold. Each gives the
//! loader's own diagnostics apart from the findings of the rules, because the
//! loader's diagnostics are the `SCHEMA*` codes that `oxabl check` reports as
//! configuration warnings.
//!
//! Every span that a [`DfLint`] returns is in [`ROOT_FILE_ID`], so a client
//! renders it against the text it passed in.

use std::collections::VecDeque;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, PoisonError};

use oxabl_common::{Diagnostic, FileId, LintSeverityMap};
pub use oxabl_lint::SchemaUses;
use oxabl_lint::{DfInput, DfProblem, Registry};
use oxabl_schema::{DfTree, FileSchema, Schema, SchemaLoader, parse_df_tree};
use oxabl_semantic::WorkspaceIndex;
use oxabl_workspace::FileSystem;

use crate::ROOT_FILE_ID;
use crate::config::PipelineConfig;
use crate::layout::{Earlier, earlier_files_of, file_id};
use crate::lint::batch_index;
use crate::schema_valexp::{ValexpProblemKind, check_tree_valexps};

/// The code of the rule that reads [`DfInput::valexp`]. The problems are found
/// only when this rule is enabled: each one parses an expression.
const VALEXP_RULE: &str = "DF011";

/// What the lint of one `.df` file found. For a file of two databases, `tree`
/// and `file` are those of the first one.
#[derive(Debug)]
pub struct DfLint {
    /// The text read into a tree.
    pub tree: DfTree,
    /// What the file declares or changes, read after the files before it. When
    /// [`lint_df_files`] folds on to a next file, it takes `folded` out of the
    /// file and leaves an empty schema there.
    pub file: FileSchema,
    /// The diagnostics of the loader for this file (`SCHEMA*`).
    pub loader: Vec<Diagnostic>,
    /// The findings of the `.df` rules, at the severity the configuration gives
    /// each rule. Empty when `[workspace.features]` turns diagnostics off.
    pub findings: Vec<Diagnostic>,
    /// The configured files before this one that the call parsed and folded.
    /// 0 when a [`FoldCache`] gave their fold, or when the file has none before
    /// it.
    pub folded_files: usize,
}

/// The folds that a [`FoldCache`] keeps, or one for each database of the
/// document when that is more. A fold holds the whole schema that the files
/// before a document make, which can be large.
const MAX_FOLDS: usize = 2;

/// What identifies a file that went into a fold: its path and what it held.
#[derive(Clone, PartialEq, Eq)]
struct FileKey {
    path: PathBuf,
    /// The fold holds spans with this id.
    id: FileId,
    /// `None` for a file that could not be read: the fold skips it.
    content: Option<(usize, u64)>,
}

struct Fold {
    key: Vec<FileKey>,
    schema: Arc<Schema>,
}

/// The folds of the configured files before a document, kept for the next lint
/// of a document that has the same files before it.
///
/// A fold is found by the paths and the bytes of the files it was made from, so
/// a file that changed on disk never gives an old fold. [`FoldCache::forget`]
/// only frees what a changed file made useless. At most two folds are kept, or
/// one for each database of the linted document when that is more.
#[derive(Default)]
pub struct FoldCache {
    folds: Mutex<VecDeque<Fold>>,
}

impl FoldCache {
    #[must_use]
    pub fn new() -> Self {
        FoldCache::default()
    }

    /// Drop each fold that was made from one of `changed`.
    pub fn forget(&self, changed: &[PathBuf]) {
        let canonical: Vec<PathBuf> = changed
            .iter()
            .map(|path| oxabl_common::canonical_path(path).unwrap_or_else(|_| path.clone()))
            .collect();
        let names = |path: &Path| {
            changed.iter().any(|changed| changed == path) || {
                let own = oxabl_common::canonical_path(path).unwrap_or_else(|_| path.to_path_buf());
                canonical.contains(&own)
            }
        };
        self.lock()
            .retain(|fold| !fold.key.iter().any(|file| names(&file.path)));
    }

    /// The number of folds kept.
    #[must_use]
    pub fn len(&self) -> usize {
        self.lock().len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, VecDeque<Fold>> {
        self.folds.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn get(&self, key: &[FileKey]) -> Option<Arc<Schema>> {
        self.lock()
            .iter()
            .find(|fold| fold.key == key)
            .map(|fold| Arc::clone(&fold.schema))
    }

    fn put(&self, key: Vec<FileKey>, schema: Arc<Schema>, kept: usize) {
        let mut folds = self.lock();
        folds.retain(|fold| fold.key != key);
        folds.push_back(Fold { key, schema });
        while folds.len() > kept {
            folds.pop_front();
        }
    }
}

/// The result of linting one configured file: its text and its lint, or the
/// text of the error that stopped the read.
pub type DfFileOutcome = Result<(String, DfLint), String>;

/// Lint `text`, the text of the `.df` file at `path`.
///
/// When `path` is a configured file ([`PipelineConfig::schema_files`]), the
/// files before it are read through `fs` and folded first, so a delta file reads
/// the objects it changes. Any other path starts from an empty schema.
#[must_use]
pub fn lint_df_text(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    path: &Path,
    text: &str,
) -> DfLint {
    lint_df_text_cached(config, fs, path, text, None)
}

/// As [`lint_df_text`], and a fold that `cache` holds for the same files before
/// the document is used instead of reading and folding them again. A fold that
/// the call makes is put in `cache`.
#[must_use]
pub fn lint_df_text_cached(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    path: &Path,
    text: &str,
    cache: Option<&FoldCache>,
) -> DfLint {
    lint_df_text_with(config, fs, path, text, &LintAids { cache, uses: None })
}

/// What a lint of a document may read besides the document and the files.
#[derive(Clone, Copy, Default)]
pub struct LintAids<'a> {
    /// A fold of the files before the document: see [`lint_df_text_cached`].
    pub cache: Option<&'a FoldCache>,
    /// The uses of the workspace, for the rules that say what a change would
    /// break. `None`: they give their plain message. The answers are those of
    /// the last workspace pass and are never waited for.
    pub uses: Option<&'a dyn SchemaUses>,
}

/// As [`lint_df_text_cached`], with the `aids` the caller has.
#[must_use]
pub fn lint_df_text_with(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    path: &Path,
    text: &str,
    aids: &LintAids<'_>,
) -> DfLint {
    let place = place_of(config, path);
    let id = file_id(place.unwrap_or(0));
    let mut histories = place.map_or_else(Vec::new, |place| {
        earlier_files_of(place, &config.schema_files, &config.schema_layout)
    });
    // A file that is not configured is read after nothing.
    if histories.is_empty() {
        histories.push(Earlier::default());
    }
    let index = batch_index(config, fs);
    let run = Run {
        config,
        fs,
        index: &index,
        uses: aids.uses,
    };
    let kept = MAX_FOLDS.max(histories.len());
    let mut folded_files = 0;
    let lints = histories
        .iter()
        .map(|history| {
            let (earlier, folded) = earlier_fold(fs, &history.files, aids.cache, kept);
            folded_files += folded;
            let file = SchemaLoader::load_file_after(text, id, earlier);
            let database = history.database;
            (
                database,
                lint_loaded(&run, path, text, id, (file, database)),
            )
        })
        .collect();
    let mut lint = merged(lints);
    lint.folded_files = folded_files;
    lint
}

/// The one lint of a file, from its lint in each database that holds it.
fn merged(mut lints: Vec<(Option<&str>, DfLint)>) -> DfLint {
    if lints.len() == 1 {
        return lints.swap_remove(0).1;
    }
    let loader = merged_diagnostics(&lints, |lint| &lint.loader);
    let findings = merged_diagnostics(&lints, |lint| &lint.findings);
    let mut lint = lints.swap_remove(0).1;
    lint.loader = loader;
    lint.findings = findings;
    lint
}

/// Each diagnostic once when every database gives it, and otherwise once for
/// each database that does, with its name.
fn merged_diagnostics(
    lints: &[(Option<&str>, DfLint)],
    of: fn(&DfLint) -> &Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    let same = |a: &Diagnostic, b: &Diagnostic| {
        a.code == b.code && a.span == b.span && a.message == b.message
    };
    let gives = |lint: &DfLint, wanted: &Diagnostic| of(lint).iter().any(|d| same(d, wanted));
    let mut out = Vec::new();
    for (at, (_, lint)) in lints.iter().enumerate() {
        for diagnostic in of(lint) {
            if lints[..at].iter().any(|(_, lint)| gives(lint, diagnostic)) {
                continue;
            }
            if lints.iter().all(|(_, lint)| gives(lint, diagnostic)) {
                out.push(diagnostic.clone());
                continue;
            }
            for (database, _) in lints.iter().filter(|(_, lint)| gives(lint, diagnostic)) {
                let mut named = diagnostic.clone();
                if let Some(database) = database {
                    named.message = format!("{} (database `{database}`)", named.message);
                }
                out.push(named);
            }
        }
    }
    out
}

/// Lint each configured file that `select` accepts, in the order of
/// [`PipelineConfig::schema_files`], with one fold over the files up to the last
/// selected one. A file that cannot be read gives its error text. Nothing is
/// read after the last selected file.
#[must_use]
pub fn lint_df_files(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    select: &dyn Fn(&Path) -> bool,
) -> Vec<(PathBuf, DfFileOutcome)> {
    lint_df_files_with(config, fs, select, None)
}

/// As [`lint_df_files`], with the `uses` of a workspace pass for the rules that
/// say what a change would break (DF012, DF013). `None` gives the plain
/// findings.
#[must_use]
pub fn lint_df_files_with(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    select: &dyn Fn(&Path) -> bool,
    uses: Option<&dyn SchemaUses>,
) -> Vec<(PathBuf, DfFileOutcome)> {
    let Some(last) = config.schema_files.iter().rposition(|path| select(path)) else {
        return Vec::new();
    };
    let index = batch_index(config, fs);
    let run = Run {
        config,
        fs,
        index: &index,
        uses,
    };
    // One running fold for each database: single mode has one.
    let count = config.schema_layout.database_count();
    let mut folds: Vec<Schema> = (0..count).map(|_| Schema::empty()).collect();
    let mut out = Vec::new();
    for (at, path) in config.schema_files[..=last].iter().enumerate() {
        let selected = select(path);
        let text = match fs.read(path) {
            Ok(text) => text,
            Err(error) => {
                if selected {
                    out.push((path.clone(), Err(error.to_string())));
                }
                continue;
            }
        };
        let id = file_id(at);
        let mut lints = Vec::new();
        for (database, name) in config.schema_layout.holders(id) {
            let earlier = std::mem::replace(&mut folds[database], Schema::empty());
            let file = SchemaLoader::load_file_after(&text, id, earlier);
            if !selected {
                folds[database] = file.folded;
                continue;
            }
            let mut lint = lint_loaded(&run, path, &text, id, (file, name));
            folds[database] = std::mem::replace(&mut lint.file.folded, Schema::empty());
            lints.push((name, lint));
        }
        if !lints.is_empty() {
            out.push((path.clone(), Ok((text.to_string(), merged(lints)))));
        }
    }
    out
}

/// What the lint of every file of one call shares.
struct Run<'a> {
    config: &'a PipelineConfig,
    fs: &'a dyn FileSystem,
    index: &'a dyn WorkspaceIndex,
    uses: Option<&'a dyn SchemaUses>,
}

/// Run the rules over one file that the loader has read.
fn lint_loaded(
    run: &Run<'_>,
    path: &Path,
    text: &str,
    id: FileId,
    (file, database): (FileSchema, Option<&str>),
) -> DfLint {
    let tree = parse_df_tree(text, id);
    let loader = file
        .diagnostics
        .iter()
        .cloned()
        .map(|diagnostic| at_root(diagnostic, id))
        .collect();
    let findings = if run.config.features.diagnostics {
        run_rules(run, path, id, &tree, (&file, database))
    } else {
        Vec::new()
    };
    DfLint {
        tree,
        file,
        loader,
        findings,
        folded_files: 0,
    }
}

fn run_rules(
    run: &Run<'_>,
    path: &Path,
    id: FileId,
    tree: &DfTree,
    (file, database): (&FileSchema, Option<&str>),
) -> Vec<Diagnostic> {
    let registry = Registry::builtin_shared();
    let severities = run.config.lint_severities.for_path(path);
    // The fold has the database of the file as the document writes it, and the
    // workspace schema has the other databases.
    let all_databases = if database.is_some() && run.config.schema.is_multi() {
        &run.config.schema
    } else {
        &file.folded
    };
    let valexp = if valexp_wanted(registry, &severities) {
        valexp_problems(tree, &file.folded, all_databases)
    } else {
        Vec::new()
    };
    let rcode = |relative: &str| {
        run.config.include_paths.iter().any(|dir| {
            run.fs
                .resolve_existing_in(dir, Path::new(relative))
                .is_some()
        })
    };
    let input = DfInput {
        tree,
        file_id: id,
        schema: &file.folded,
        reads_earlier: file.needs_earlier,
        index: Some(run.index),
        rcode: Some(&rcode),
        valexp: &valexp,
        uses: run.uses,
        database,
        all_databases,
    };
    registry
        .run_df(&input, &severities)
        .into_iter()
        .map(|diagnostic| at_root(diagnostic, id))
        .collect()
}

fn valexp_wanted(registry: &Registry, severities: &LintSeverityMap) -> bool {
    registry
        .rule(VALEXP_RULE)
        .is_some_and(|rule| registry.severity_for(rule, severities).is_some())
}

fn valexp_problems(tree: &DfTree, schema: &Schema, all_databases: &Schema) -> Vec<DfProblem> {
    check_tree_valexps(tree, schema, all_databases)
        .into_iter()
        .map(|problem| DfProblem {
            span: problem.span,
            message: problem.message,
            unknown_field: problem.kind == ValexpProblemKind::UnknownField,
        })
        .collect()
}

/// A diagnostic of the file `id`, placed in the root text. A label in another
/// file has no place in this text: it is dropped.
fn at_root(mut diagnostic: Diagnostic, id: FileId) -> Diagnostic {
    diagnostic.span.file = ROOT_FILE_ID;
    diagnostic.labels.retain(|label| label.span.file == id);
    for label in &mut diagnostic.labels {
        label.span.file = ROOT_FILE_ID;
    }
    diagnostic
}

/// The place of `path` in the configured list, compared as written first and
/// then by canonical path.
pub(crate) fn place_of(config: &PipelineConfig, path: &Path) -> Option<usize> {
    if let Some(place) = config.schema_files.iter().position(|file| file == path) {
        return Some(place);
    }
    let wanted = oxabl_common::canonical_path(path).ok()?;
    config.schema_files.iter().position(|file| {
        oxabl_common::canonical_path(file).is_ok_and(|canonical| canonical == wanted)
    })
}

/// The schema that `files` fold into, each read after the ones before it, and
/// how many files were folded for it. A file that cannot be read is skipped. With
/// a `cache`, a fold of the same files is taken from it, and a new one is kept
/// among at most `kept`.
fn earlier_fold(
    fs: &dyn FileSystem,
    files: &[(FileId, &Path)],
    cache: Option<&FoldCache>,
    kept: usize,
) -> (Schema, usize) {
    if files.is_empty() {
        return (Schema::empty(), 0);
    }
    let texts: Vec<(FileId, Option<Arc<str>>)> = files
        .iter()
        .map(|&(id, path)| (id, fs.read(path).ok()))
        .collect();
    let Some(cache) = cache else {
        return fold_texts(&texts);
    };
    let key: Vec<FileKey> = files
        .iter()
        .zip(&texts)
        .map(|(&(id, path), (_, text))| FileKey {
            path: path.to_path_buf(),
            id,
            content: text.as_deref().map(|text| (text.len(), content_hash(text))),
        })
        .collect();
    if let Some(schema) = cache.get(&key) {
        return (Schema::clone(&schema), 0);
    }
    let (schema, folded) = fold_texts(&texts);
    cache.put(key, Arc::new(schema.clone()), kept);
    (schema, folded)
}

/// The fold of `texts`, in order, and how many it read.
fn fold_texts(texts: &[(FileId, Option<Arc<str>>)]) -> (Schema, usize) {
    let mut earlier = Schema::empty();
    let mut folded = 0;
    for (id, text) in texts {
        if let Some(text) = text {
            let held = std::mem::replace(&mut earlier, Schema::empty());
            earlier = SchemaLoader::load_file_after(text, *id, held).folded;
            folded += 1;
        }
    }
    (earlier, folded)
}

fn content_hash(text: &str) -> u64 {
    let mut hasher = std::hash::DefaultHasher::new();
    text.hash(&mut hasher);
    hasher.finish()
}

#[cfg(test)]
mod tests {
    use oxabl_workspace::InMemoryFileSystem;

    use super::*;

    /// A file that moves in the list keeps its bytes and gets another id.
    #[test]
    fn a_fold_is_not_used_for_the_same_file_under_another_id() {
        let mut fs = InMemoryFileSystem::new();
        let path = Path::new("/p/a.df");
        fs.insert(path.to_path_buf(), "ADD TABLE \"a\"\n");
        let cache = FoldCache::new();
        let folded = |id| earlier_fold(&fs, &[(file_id(id), path)], Some(&cache), MAX_FOLDS).1;
        assert_eq!(folded(1), 1);
        assert_eq!(folded(1), 0);
        assert_eq!(folded(0), 1);
    }
}
