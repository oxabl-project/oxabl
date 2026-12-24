//! Multi-file schema loader with merge and conflict diagnostics.

use std::collections::BTreeMap;
use std::iter::Peekable;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};
use oxabl_workspace::{FileSystem, RealFileSystem};

use crate::diagnostics::{
    SCHEMA0001, SCHEMA0010, SCHEMA0011, SCHEMA0012, SCHEMA0020, SCHEMA0030, SCHEMA0031,
};
use oxabl_lexer::oxabl_atom::OxablAtom;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::atom::fold_atom;
use crate::database::{DATABASES_MAX, Database};
use crate::layout::{DatabaseFile, DatabaseFiles, DeclaredAliases, SchemaLayoutKey, sort_aliases};
use crate::parser::{ParseOutcome, PendingField, PendingIndex, SkippedDirective, parse_df};
use crate::schema::{Field, Schema, SchemaType, Sequence, Table, TableId};

mod changes;
use changes::apply_change;

/// Hard upper bound on table count before `SCHEMA0031` fires. Guards against
/// crafted `.df` files growing the global `OxablAtom` pool unboundedly.
pub const LOAD_TABLE_CAP: usize = 100_000;
/// Hard upper bound on fields per table before `SCHEMA0031` fires.
pub const LOAD_FIELD_CAP: usize = 10_000;

/// One schema file as a [`SchemaCache`] sees it: where it is and what it said.
#[derive(Debug, Clone, Copy)]
pub struct SchemaSource<'a> {
    pub path: &'a Path,
    pub text: &'a str,
}

/// A store for loaded schemas, keyed by the files they were loaded from.
///
/// A cache is an optimisation: a `fetch` that fails or doubts an entry gives
/// `None`, and a `store` that fails is silent.
pub trait SchemaCache: Send + Sync {
    /// The key of a load of `files`, given in load order. It must depend on
    /// every path and every byte of them, on
    /// [`layout.bytes()`](SchemaLayoutKey::bytes), and on whatever else decides
    /// what the loader makes of them (the build of the program). The loader
    /// asks once for each load and passes the key to `fetch` and `store`.
    fn key(&self, files: &[SchemaSource<'_>], layout: &SchemaLayoutKey) -> String;

    /// The entry that [`store`](Self::store) kept under `key`.
    fn fetch(&self, key: &str) -> Option<Vec<u8>>;

    /// Keep `entry` under `key`.
    fn store(&self, key: &str, entry: &[u8]);
}

/// Merges one or more `.df` files into a single `Schema`.
///
/// Last-write-wins for duplicate `ADD TABLE` records (with a `SCHEMA0010`
/// warning); duplicate fields within a table warn with `SCHEMA0011`; a
/// field re-declared with an incompatible `SchemaType` across files emits
/// `SCHEMA0012` (error) and poisons the field to `SchemaType::Error`.
pub struct SchemaLoader;

impl SchemaLoader {
    /// Load every `.df` file in `paths`, merging into a single `Schema`.
    ///
    /// `workspace_root` is the directory that schema paths must not escape;
    /// use `None` when the caller is not enforcing containment (CLI
    /// `--schema <path>`). When `Some`, any path in `paths` that resolves
    /// outside the root is rejected with `SCHEMA0030`.
    pub fn load_files(paths: &[PathBuf], fs: &dyn FileSystem) -> (Schema, Vec<Diagnostic>) {
        Self::load_files_with_root(paths, fs, None)
    }

    /// As [`load_files`](Self::load_files), but without merging the built-in
    /// OpenEdge metaschema. Used to build the metaschema catalog itself, and
    /// available to a caller that wants only what the `.df` files said.
    pub fn load_files_without_metaschema(
        paths: &[PathBuf],
        fs: &dyn FileSystem,
    ) -> (Schema, Vec<Diagnostic>) {
        Self::load(paths, fs, None, false, None)
    }

    pub fn load_files_with_root(
        paths: &[PathBuf],
        fs: &dyn FileSystem,
        workspace_root: Option<&Path>,
    ) -> (Schema, Vec<Diagnostic>) {
        Self::load(paths, fs, workspace_root, true, None)
    }

    /// As [`load_files`](Self::load_files), but a load of files the `cache`
    /// already holds the result of parses nothing.
    ///
    /// The result is the one `load_files` gives, diagnostics included. A file
    /// that cannot be read is a load with diagnostics of its own, and runs
    /// without the cache, as does an entry that does not decode.
    pub fn load_files_cached(
        paths: &[PathBuf],
        fs: &dyn FileSystem,
        cache: Option<&dyn SchemaCache>,
    ) -> (Schema, Vec<Diagnostic>) {
        Self::load(paths, fs, None, true, cache)
    }

    fn load(
        paths: &[PathBuf],
        fs: &dyn FileSystem,
        workspace_root: Option<&Path>,
        with_metaschema: bool,
        cache: Option<&dyn SchemaCache>,
    ) -> (Schema, Vec<Diagnostic>) {
        // A cached load reads its texts with no containment check against a root.
        assert!(
            cache.is_none() || workspace_root.is_none(),
            "a load with a workspace root must not go through a cache"
        );
        // The texts, read ahead only to ask the cache about them. One that
        // cannot be read leaves the load to report it in its own order. Only
        // `load_files_cached` passes a cache, and it passes no root.
        let texts = cache
            .filter(|_| with_metaschema)
            .and_then(|_| read_all(paths, fs));
        let inputs: Vec<SchemaSource<'_>> = texts
            .iter()
            .flatten()
            .zip(paths)
            .map(|(text, path)| SchemaSource { path, text })
            .collect();
        let keyed = cache
            .filter(|_| texts.is_some())
            .map(|cache| (cache, cache.key(&inputs, &SchemaLayoutKey::default())));
        if let Some((cache, key)) = &keyed
            && let Some((schema, diagnostics)) =
                cache.fetch(key).and_then(|entry| Schema::decode(&entry))
            && schema.has_sources(paths)
        {
            return (schema, diagnostics);
        }

        let mut schema = Schema::empty();
        let mut diagnostics = Vec::new();

        for (idx, path) in paths.iter().enumerate() {
            let file_id = FileId::new(idx as u32 + 1);

            if let Some(root) = workspace_root
                && !path_within(root, path)
            {
                diagnostics.push(Diagnostic::error(
                    SCHEMA0030,
                    format!(
                        "schema path `{}` escapes workspace root `{}`",
                        path.display(),
                        root.display()
                    ),
                    FileSpan {
                        file: file_id,
                        span: Span { start: 0, end: 0 },
                    },
                ));
                continue;
            }

            let source = match texts.as_ref() {
                Some(texts) => Ok(Arc::clone(&texts[idx])),
                None => fs.read(path),
            };
            let source = match source {
                Ok(s) => s,
                Err(err) => {
                    diagnostics.push(unreadable(path, file_id, &err));
                    continue;
                }
            };

            oxabl_common::schema_file_parsed();
            ingest(&mut schema, &source, file_id, &mut diagnostics, None);
            schema.record_source_file(file_id, path.clone());
        }

        schema.shrink();

        // The catalog is enabled for any load that went through this
        // function, empty result or not. It is safe to do unconditionally
        // because it is borrowed rather than merged: `is_empty`, `len` and
        // `tables` keep reporting this schema's own tables, so a schema that
        // loaded nothing still reads as "nothing configured". That also
        // covers the case a non-empty gate would miss — a configured `.df`
        // that happens to yield no tables, where the pipeline still reports
        // the schema as loaded and the schema-backed rules are live.
        if with_metaschema {
            schema.enable_metaschema();
        }
        if !schema.is_empty() {
            schema.bump_revision();
        }

        if let Some((cache, key)) = &keyed
            && let Some(entry) = schema.encode(&diagnostics)
        {
            cache.store(key, &entry);
        }
        (schema, diagnostics)
    }
}

impl SchemaLoader {
    /// Load two or more databases, in connection order, into one `Schema`.
    ///
    /// Each database is loaded on its own with the rules of
    /// [`load_files`](Self::load_files), so two databases that declare one
    /// table are no conflict. A file of two databases is read and parsed once.
    /// [`LOAD_TABLE_CAP`] counts the tables of all databases together.
    ///
    /// # Panics
    /// When there are fewer than two or more than
    /// [`DATABASES_MAX`](crate::DATABASES_MAX) databases, two names or aliases
    /// are equal, or an alias names no database of the list.
    pub fn load_databases(
        databases: &[DatabaseFiles],
        aliases: &DeclaredAliases,
        fs: &dyn FileSystem,
    ) -> (Schema, Vec<Diagnostic>) {
        Self::load_databases_cached(databases, aliases, fs, None)
    }

    /// As [`load_databases`](Self::load_databases), with the cache of
    /// [`load_files_cached`](Self::load_files_cached).
    pub fn load_databases_cached(
        databases: &[DatabaseFiles],
        aliases: &DeclaredAliases,
        fs: &dyn FileSystem,
        cache: Option<&dyn SchemaCache>,
    ) -> (Schema, Vec<Diagnostic>) {
        assert!(
            (2..=DATABASES_MAX).contains(&databases.len()),
            "a load of databases takes two or more, at most DATABASES_MAX"
        );
        // Every file once, in the order of the ids.
        let mut files: Vec<DatabaseFile> = databases
            .iter()
            .flat_map(|database| database.files.iter().cloned())
            .collect();
        files.sort_by_key(|file| file.id.raw());
        files.dedup();
        assert!(
            files.windows(2).all(|pair| pair[0].id != pair[1].id),
            "one file id must not name two paths"
        );
        let paths: Vec<PathBuf> = files.iter().map(|file| file.path.clone()).collect();

        let layout = SchemaLayoutKey::new(databases, aliases);
        let texts = cache.and_then(|_| read_all(&paths, fs));
        let inputs: Vec<SchemaSource<'_>> = texts
            .iter()
            .flatten()
            .zip(&paths)
            .map(|(text, path)| SchemaSource { path, text })
            .collect();
        let keyed = cache
            .filter(|_| texts.is_some())
            .map(|cache| (cache, cache.key(&inputs, &layout)));
        if let Some((cache, key)) = &keyed
            && let Some((schema, diagnostics)) =
                cache.fetch(key).and_then(|entry| Schema::decode(&entry))
            && schema.has_layout(&layout, &files)
        {
            return (schema, diagnostics);
        }

        let mut parsed = ParsedFiles::new(&files, databases, texts, fs);
        let mut diagnostics = Vec::new();
        let mut parts = Vec::with_capacity(databases.len());
        let mut before = Counts::default();
        for database in databases {
            let mut part = Schema::empty();
            let mut read = Vec::with_capacity(database.files.len());
            for file in &database.files {
                let Some(outcome) = parsed.take(file, &mut diagnostics) else {
                    continue;
                };
                fold_outcome(&mut part, outcome, &mut diagnostics, None, before);
                read.push(file.id);
            }
            before.tables += part.len();
            before.sequences += part.sequence_count();
            let joined = Database {
                name: Some(fold_atom(&database.name)),
                display_name: database.name.clone(),
                has_files: !read.is_empty(),
                files: read,
            };
            parts.push((joined, part));
        }
        if parsed.shares_a_file {
            drop_repeats(&mut diagnostics);
        }

        let mut aliases = aliases.to_vec();
        sort_aliases(&mut aliases);
        let mut schema = Schema::join(parts, aliases, parsed.source_files());
        schema.shrink();
        if let Some((cache, key)) = &keyed
            && let Some(entry) = schema.encode(&diagnostics)
        {
            cache.store(key, &entry);
        }
        (schema, diagnostics)
    }
}

/// The tables and sequences of the databases loaded before the one in hand.
#[derive(Debug, Clone, Copy, Default)]
struct Counts {
    tables: usize,
    sequences: usize,
}

/// One file of a load of databases.
struct ParsedFile {
    file: DatabaseFile,
    /// The databases that have yet to take the file.
    uses: usize,
    text: Option<Arc<str>>,
    /// `None` before the first use and for a file that cannot be read.
    outcome: Option<ParseOutcome>,
    tried: bool,
    read: bool,
}

/// The files of a load of databases, each read and parsed once, at its first
/// use.
struct ParsedFiles<'a> {
    /// In the order of the ids.
    files: Vec<ParsedFile>,
    fs: &'a dyn FileSystem,
    shares_a_file: bool,
}

impl<'a> ParsedFiles<'a> {
    fn new(
        files: &[DatabaseFile],
        databases: &[DatabaseFiles],
        texts: Option<Vec<Arc<str>>>,
        fs: &'a dyn FileSystem,
    ) -> Self {
        let mut texts = texts.map(Vec::into_iter);
        let mut files: Vec<ParsedFile> = files
            .iter()
            .map(|file| ParsedFile {
                file: file.clone(),
                uses: 0,
                text: texts.as_mut().and_then(Iterator::next),
                outcome: None,
                tried: false,
                read: false,
            })
            .collect();
        for file in databases.iter().flat_map(|database| &database.files) {
            if let Ok(at) = files.binary_search_by_key(&file.id.raw(), |f| f.file.id.raw()) {
                files[at].uses += 1;
            }
        }
        ParsedFiles {
            shares_a_file: files.iter().any(|file| file.uses > 1),
            files,
            fs,
        }
    }

    /// The records of `file`. The diagnostics of reading and parsing it go to
    /// `diagnostics` at the first use only.
    fn take(
        &mut self,
        file: &DatabaseFile,
        diagnostics: &mut Vec<Diagnostic>,
    ) -> Option<ParseOutcome> {
        let found = self
            .files
            .binary_search_by_key(&file.id.raw(), |f| f.file.id.raw());
        let Ok(at) = found else {
            unreachable!("the files are those of the databases");
        };
        let known = &mut self.files[at];
        known.uses -= 1;
        if !known.tried {
            known.tried = true;
            let text = match known.text.take() {
                Some(text) => Ok(text),
                None => self.fs.read(&known.file.path),
            };
            match text {
                Ok(text) => {
                    oxabl_common::schema_file_parsed();
                    let mut outcome = parse_df(&text, file.id);
                    diagnostics.append(&mut outcome.diagnostics);
                    known.outcome = Some(outcome);
                    known.read = true;
                }
                Err(error) => diagnostics.push(unreadable(&known.file.path, file.id, &error)),
            }
        }
        if known.uses == 0 {
            known.outcome.take()
        } else {
            oxabl_common::test_tally::count(oxabl_common::test_tally::SCHEMA_RECORDS_COPIED);
            known.outcome.clone()
        }
    }

    /// The files that were read, in the order of their ids.
    fn source_files(self) -> Vec<(FileId, PathBuf)> {
        self.files
            .into_iter()
            .filter(|file| file.read)
            .map(|file| (file.file.id, file.file.path))
            .collect()
    }
}

/// Keep the first of equal diagnostics: a file of two databases gives what it
/// says of itself once for each.
fn drop_repeats(diagnostics: &mut Vec<Diagnostic>) {
    let mut seen = FxHashSet::default();
    diagnostics.retain(|d| {
        seen.insert((
            d.code.0,
            d.span.file.raw(),
            d.span.span.start,
            d.span.span.end,
            d.message.clone(),
        ))
    });
}

fn unreadable(path: &Path, file: FileId, error: &std::io::Error) -> Diagnostic {
    Diagnostic::error(
        SCHEMA0001,
        format!("cannot read schema file `{}`: {error}", path.display()),
        FileSpan {
            file,
            span: Span { start: 0, end: 0 },
        },
    )
}

/// The text of every path, or `None` when one cannot be read. Only a load with
/// no root asks: a load with a root never goes through a cache.
fn read_all(paths: &[PathBuf], fs: &dyn FileSystem) -> Option<Vec<Arc<str>>> {
    paths.iter().map(|path| fs.read(path).ok()).collect()
}

/// Build a `Schema` from `.df` text that has no file behind it.
///
/// `file_id` is what every `Table`/`Field`/`Index` records as its source, so
/// the built-in catalog passes [`FileId::UNKNOWN`]: its tables were not
/// declared in any of the user's files, and pointing them at one would make a
/// "defined at" answer name a file that never mentions them.
pub(crate) fn schema_from_source(source: &str, file_id: FileId) -> (Schema, Vec<Diagnostic>) {
    let mut schema = Schema::empty();
    let mut diagnostics = Vec::new();
    ingest(&mut schema, source, file_id, &mut diagnostics, None);
    (schema, diagnostics)
}

/// What one `.df` file declares or changes, read after the files before it:
/// the same duplicate warnings, type conflicts and caps as
/// [`SchemaLoader::load_files`].
#[derive(Debug)]
pub struct FileSchema {
    /// The tables the file declares, and each table of an earlier file that
    /// the file adds to or changes, as they are after the file. A table
    /// that the file drops is absent. A table of an earlier file keeps only
    /// the fields and indexes the file itself declares.
    pub schema: Schema,
    /// Tables of `schema` that the file adds fields or indexes to, or changes,
    /// without an `ADD TABLE`, because an earlier file declares them. Each is
    /// placed at the first directive of the file that names it.
    pub extended: Vec<TableId>,
    /// The directives that were not applied: a form the parser does not read,
    /// and a change that names an object the schema does not have.
    pub skipped: Vec<SkippedDirective>,
    pub diagnostics: Vec<Diagnostic>,
    /// The schema of the files before this one and this one, folded with the
    /// loader's rules: the `earlier` of the next file.
    pub folded: Schema,
    /// Whether the file reads the files before it: it has a change, or a field
    /// or an index of a table that it does not declare. A file that does not
    /// reads the same alone as after any other files.
    pub needs_earlier: bool,
}

impl SchemaLoader {
    /// Read one `.df` file after the files that `earlier` folds. A field or
    /// index of a table the file does not declare is kept when `earlier` has
    /// that table, as the loader accepts it; otherwise it is the loader's
    /// `SCHEMA0001` error and is dropped. An `UPDATE`, `RENAME` or `DROP`
    /// directive is applied to `earlier`'s objects, in file order.
    ///
    /// `file_id` must differ from the id of every file that `earlier` was
    /// folded from: it tells the spans of this file from theirs.
    ///
    /// `earlier` is taken by value and comes back as `folded` with the file in
    /// it, so folding N files copies no schema.
    pub fn load_file_after(source: &str, file_id: FileId, earlier: Schema) -> FileSchema {
        let mut folded = earlier;
        let mut diagnostics = Vec::new();
        let done = ingest(
            &mut folded,
            source,
            file_id,
            &mut diagnostics,
            Some(ViewFold::default()),
        );
        let (schema, extended) = view_schema(&folded, done.view.unwrap_or_default(), file_id);
        FileSchema {
            schema,
            extended,
            skipped: done.skipped,
            diagnostics,
            folded,
            needs_earlier: done.has_changes || done.orphans,
        }
    }
}

/// The tables a file declared, added to or changed, for the view of that file.
#[derive(Debug, Default)]
struct ViewFold {
    touched: Vec<Touch>,
    last: Option<OxablAtom>,
}

#[derive(Debug)]
struct Touch {
    table: OxablAtom,
    /// Where the file first names the table: its `ADD TABLE` when it has one,
    /// else the directive that comes first.
    first: FileSpan,
    /// Whether the file has an `ADD TABLE` for it.
    declared: bool,
}

impl Touch {
    /// Take in one more place where the file names the table.
    fn merge(&mut self, first: FileSpan, declared: bool) {
        if declared && !self.declared {
            self.first = first;
            self.declared = true;
        } else if !self.declared {
            self.first = std::cmp::min_by_key(self.first, first, |place| place.span.start);
        }
    }
}

/// The schema of one file's view: each touched table that is still in
/// `folded`, with the fields and indexes of `file` only, and the sequences of
/// `file`.
fn view_schema(folded: &Schema, view: ViewFold, file: FileId) -> (Schema, Vec<TableId>) {
    let mut places: Vec<Touch> = Vec::new();
    let mut at: FxHashMap<OxablAtom, usize> = FxHashMap::default();
    for touch in view.touched {
        match at.get(&touch.table) {
            Some(&known) => places[known].merge(touch.first, touch.declared),
            None => {
                at.insert(touch.table.clone(), places.len());
                places.push(touch);
            }
        }
    }
    let mut schema = Schema::empty();
    let mut extended = Vec::new();
    for touch in places {
        let Some(id) = folded.own_table_id(&touch.table) else {
            continue;
        };
        let Some(mut table) = folded.get_by_id(id).cloned() else {
            continue;
        };
        table.fields.retain(|f| f.source.file == file);
        table.indexes.retain(|i| i.source.file == file);
        if !touch.declared {
            table.source = touch.first;
        }
        let at = schema.insert_table(table);
        if !touch.declared {
            extended.push(at);
        }
    }
    for sequence in folded.sequences().filter(|s| s.source.file == file) {
        schema.insert_sequence(sequence.clone());
    }
    (schema, extended)
}

/// What a fold of one file leaves for its caller.
struct Ingested {
    skipped: Vec<SkippedDirective>,
    view: Option<ViewFold>,
    has_changes: bool,
    /// A field or an index named a table that no table of the schema or of
    /// the file is.
    orphans: bool,
}

/// The state of folding one file into a schema.
struct Fold<'a> {
    diagnostics: &'a mut Vec<Diagnostic>,
    view: Option<ViewFold>,
    /// The tables that the file declares and has not merged yet, for a file
    /// with changes only: a field or index of one of them waits for the end of
    /// the file.
    declared_here: Option<FxHashSet<OxablAtom>>,
    deferred_fields: Vec<PendingField>,
    deferred_indexes: Vec<PendingIndex>,
    skipped: Vec<SkippedDirective>,
    tables_capped: bool,
    orphans: bool,
    before: Counts,
}

impl Fold<'_> {
    /// Whether to report that `current` replaces `previous`. A view of one
    /// file reports only what that file does to itself: a declaration that
    /// an earlier file made is a fact of the whole schema.
    fn reports(&self, previous: FileSpan, current: FileSpan) -> bool {
        self.view.is_none() || previous.file == current.file
    }

    fn touch(&mut self, table: &OxablAtom, first: FileSpan, declared: bool) {
        let Some(view) = self.view.as_mut() else {
            return;
        };
        if view.last.as_ref() == Some(table)
            && let Some(last) = view.touched.last_mut()
        {
            last.merge(first, declared);
            return;
        }
        view.last = Some(table.clone());
        view.touched.push(Touch {
            table: table.clone(),
            first,
            declared,
        });
    }

    /// Take in a rename of `from` to `to`. A table that the file declares
    /// stays declared by the file under its new name.
    fn touch_rename(&mut self, from: &OxablAtom, to: &OxablAtom, source: FileSpan) {
        let declared = self.view.as_ref().and_then(|view| {
            view.touched
                .iter()
                .find(|t| t.declared && t.table == *from)
                .map(|t| t.first)
        });
        match declared {
            Some(first) => self.touch(to, first, true),
            None => self.touch(to, source, false),
        }
    }

    /// A field or index of table `table` that waits for the end of the file:
    /// the file declares the table and has not merged its `ADD TABLE` yet, so
    /// the field belongs to that table and not to the one of an earlier file
    /// that the `ADD TABLE` replaces.
    fn defers(&self, table: &OxablAtom) -> bool {
        self.declared_here
            .as_ref()
            .is_some_and(|names| names.contains(table))
    }

    /// Report a directive that was not applied.
    fn unapplied(&mut self, keyword: &str, source: FileSpan, what: &str, why: &str) {
        self.diagnostics.push(Diagnostic::warning(
            SCHEMA0020,
            format!("`{keyword}` of {what} not applied: {why}"),
            source,
        ));
        self.skipped.push(SkippedDirective {
            keyword: keyword.to_string(),
            source,
        });
    }
}

/// The records of one file that no change has met yet, each list in file order.
struct Items {
    tables: Peekable<std::vec::IntoIter<Table>>,
    sequences: Peekable<std::vec::IntoIter<Sequence>>,
    fields: std::vec::IntoIter<PendingField>,
    indexes: std::vec::IntoIter<PendingIndex>,
}

impl Items {
    /// Merge the records that come before `before` (a byte of the file): the
    /// tables, then the sequences, the fields and the indexes, as a file with
    /// no change merges all of them.
    fn merge_before(&mut self, fold: &mut Fold<'_>, schema: &mut Schema, before: u32) {
        let run = ..before;
        let in_run = |source: FileSpan| run.contains(&source.span.start);
        while let Some(table) = self.tables.next_if(|t| in_run(t.source)) {
            merge_table(fold, schema, table);
        }
        while let Some(sequence) = self.sequences.next_if(|s| in_run(s.source)) {
            merge_sequence(fold, schema, sequence);
        }
        while let Some(first) = self.fields.as_slice().first()
            && in_run(first.field.source)
            && let Some(pending) = self.fields.next()
        {
            merge_field(fold, schema, pending, self.fields.as_slice());
        }
        while let Some(first) = self.indexes.as_slice().first()
            && in_run(first.index.source)
            && let Some(pending) = self.indexes.next()
        {
            merge_index(fold, schema, pending, self.indexes.as_slice());
        }
    }
}

/// Parse one `.df` source into `schema`, merging over whatever is already
/// there. Factored out of [`SchemaLoader::load_files_with_root`] so the
/// built-in metaschema catalog goes through exactly the same path as a user
/// `.df` — there is no second parser and no second merge policy.
///
/// The records and the changes of the file are folded in file order: the
/// records between two changes merge as one run (tables, sequences, fields,
/// then indexes), and a change applies to what the records before it made.
fn ingest(
    schema: &mut Schema,
    source: &str,
    file_id: FileId,
    diagnostics: &mut Vec<Diagnostic>,
    view: Option<ViewFold>,
) -> Ingested {
    let mut outcome = parse_df(source, file_id);
    diagnostics.append(&mut outcome.diagnostics);
    fold_outcome(schema, outcome, diagnostics, view, Counts::default())
}

/// [`ingest`] of a file that is parsed.
fn fold_outcome(
    schema: &mut Schema,
    outcome: ParseOutcome,
    diagnostics: &mut Vec<Diagnostic>,
    view: Option<ViewFold>,
    before: Counts,
) -> Ingested {
    let has_changes = !outcome.changes.is_empty() || !outcome.skipped.is_empty();
    let declared_here = (!outcome.changes.is_empty())
        .then(|| outcome.tables.iter().map(|t| t.name.clone()).collect());
    let mut fold = Fold {
        diagnostics,
        view,
        declared_here,
        deferred_fields: Vec::new(),
        deferred_indexes: Vec::new(),
        skipped: Vec::new(),
        tables_capped: false,
        orphans: false,
        before,
    };
    for skipped in outcome.skipped {
        fold.diagnostics.push(Diagnostic::warning(
            SCHEMA0020,
            format!(
                "`{}` directive not applied: the loader does not read this form",
                skipped.keyword
            ),
            skipped.source,
        ));
        fold.skipped.push(skipped);
    }
    let mut items = Items {
        tables: outcome.tables.into_iter().peekable(),
        sequences: outcome.sequences.into_iter().peekable(),
        fields: outcome.fields.into_iter(),
        indexes: outcome.indexes.into_iter(),
    };
    for change in outcome.changes {
        items.merge_before(&mut fold, schema, change.source.span.start);
        apply_change(&mut fold, schema, change);
    }
    items.merge_before(&mut fold, schema, u32::MAX);

    fold.declared_here = None;
    for pending in std::mem::take(&mut fold.deferred_fields) {
        merge_field(&mut fold, schema, pending, &[]);
    }
    for pending in std::mem::take(&mut fold.deferred_indexes) {
        merge_index(&mut fold, schema, pending, &[]);
    }
    schema.compact();
    Ingested {
        skipped: fold.skipped,
        view: fold.view,
        has_changes,
        orphans: fold.orphans,
    }
}

fn merge_table(fold: &mut Fold<'_>, schema: &mut Schema, table: Table) {
    if fold.tables_capped {
        return;
    }
    if fold.before.tables + schema.len() >= LOAD_TABLE_CAP {
        fold.tables_capped = true;
        fold.diagnostics.push(Diagnostic::error(
            SCHEMA0031,
            format!(
                "schema table cap exceeded (> {LOAD_TABLE_CAP} tables); refusing to load further tables"
            ),
            table.source,
        ));
        return;
    }
    fold.touch(&table.name, table.source, true);
    if let Some(names) = fold.declared_here.as_mut() {
        names.remove(&table.name);
    }
    if let Some(existing_id) = schema.own_table_id(&table.name) {
        let previous = schema
            .get_by_id(existing_id)
            .map(|t| t.source)
            .unwrap_or(table.source);
        if fold.reports(previous, table.source) {
            fold.diagnostics.push(
                Diagnostic::warning(
                    SCHEMA0010,
                    format!(
                        "duplicate table `{}`; last definition wins",
                        table.display_name
                    ),
                    table.source,
                )
                .with_label(previous, "previously defined here".to_string()),
            );
        }
        schema.replace_table(existing_id, table);
    } else {
        schema.insert_table(table);
    }
}

fn merge_sequence(fold: &mut Fold<'_>, schema: &mut Schema, sequence: Sequence) {
    if fold.before.sequences + schema.sequence_count() >= LOAD_TABLE_CAP {
        fold.diagnostics.push(Diagnostic::error(
            SCHEMA0031,
            format!(
                "schema sequence cap exceeded (> {LOAD_TABLE_CAP} sequences); refusing to load further sequences"
            ),
            sequence.source,
        ));
        return;
    }
    let (name, source) = (sequence.display_name.clone(), sequence.source);
    if let Some(previous) = schema.insert_sequence(sequence)
        && fold.reports(previous, source)
    {
        fold.diagnostics.push(
            Diagnostic::warning(
                SCHEMA0010,
                format!("duplicate sequence `{name}`; last definition wins"),
                source,
            )
            .with_label(previous, "previously defined here".to_string()),
        );
    }
}

/// Make room for `run` records of one table that come together. A `.df` gives
/// the records of a table together, so this grows a vector once. The exact size
/// is taken only when it at least doubles the vector: records of two tables that
/// take turns would else copy the vector for each record.
fn grow_for_run<T>(records: &mut Vec<T>, run: usize) {
    if run >= records.len() {
        records.reserve_exact(run);
    } else {
        records.reserve(run);
    }
}

/// `following` are the records that the file gives after `pending`.
fn merge_field(
    fold: &mut Fold<'_>,
    schema: &mut Schema,
    pending: PendingField,
    following: &[PendingField],
) {
    let PendingField {
        table,
        table_display,
        field,
    } = pending;
    if fold.defers(&table) {
        fold.deferred_fields.push(PendingField {
            table,
            table_display,
            field,
        });
        return;
    }
    let Some(table_id) = schema.own_table_id(&table) else {
        fold.orphans = true;
        fold.diagnostics.push(Diagnostic::error(
            SCHEMA0001,
            format!(
                "field `{}` declared `OF \"{}\"` but no such table has been added",
                field.display_name, table_display
            ),
            field.source,
        ));
        return;
    };
    fold.touch(&table, field.source, false);

    let t = schema.table_mut(table_id);
    if t.fields.len() >= LOAD_FIELD_CAP {
        fold.diagnostics.push(Diagnostic::error(
            SCHEMA0031,
            format!(
                "field cap exceeded on table `{}` (> {LOAD_FIELD_CAP} fields)",
                t.display_name
            ),
            field.source,
        ));
        return;
    }

    if let Some(existing_idx) = t.fields.iter().position(|f| f.name == field.name) {
        let existing = &t.fields[existing_idx];
        let previous = existing.source;
        let reports = fold.reports(previous, field.source);
        if !types_compatible(&existing.data_type, &field.data_type) {
            if reports {
                fold.diagnostics.push(
                    Diagnostic::error(
                        SCHEMA0012,
                        format!(
                            "field `{}` of table `{}` redeclared with incompatible type",
                            field.display_name, t.display_name
                        ),
                        field.source,
                    )
                    .with_label(previous, "previously declared here".to_string()),
                );
            }
            let poisoned = Field {
                data_type: SchemaType::Error,
                ..field
            };
            t.fields[existing_idx] = poisoned;
        } else {
            if reports {
                fold.diagnostics.push(
                    Diagnostic::warning(
                        SCHEMA0011,
                        format!(
                            "duplicate field `{}` in table `{}`; last definition wins",
                            field.display_name, t.display_name
                        ),
                        field.source,
                    )
                    .with_label(previous, "previously declared here".to_string()),
                );
            }
            t.fields[existing_idx] = field;
        }
    } else {
        if t.fields.len() == t.fields.capacity() {
            let run = following.iter().take_while(|next| next.table == table);
            grow_for_run(&mut t.fields, 1 + run.count());
        }
        t.fields.push(field);
    }
}

fn merge_index(
    fold: &mut Fold<'_>,
    schema: &mut Schema,
    pending: PendingIndex,
    following: &[PendingIndex],
) {
    let PendingIndex {
        table,
        table_display,
        index,
    } = pending;
    if fold.defers(&table) {
        fold.deferred_indexes.push(PendingIndex {
            table,
            table_display,
            index,
        });
        return;
    }
    let Some(table_id) = schema.own_table_id(&table) else {
        fold.orphans = true;
        fold.diagnostics.push(Diagnostic::error(
            SCHEMA0001,
            format!(
                "index `{}` declared `ON \"{}\"` but no such table has been added",
                index.display_name, table_display
            ),
            index.source,
        ));
        return;
    };
    fold.touch(&table, index.source, false);
    let t = schema.table_mut(table_id);
    if let Some(existing_idx) = t.indexes.iter().position(|i| i.name == index.name) {
        let previous = t.indexes[existing_idx].source;
        if fold.reports(previous, index.source) {
            fold.diagnostics.push(
                Diagnostic::warning(
                    SCHEMA0011,
                    format!(
                        "duplicate index `{}` on table `{}`; last definition wins",
                        index.display_name, t.display_name
                    ),
                    index.source,
                )
                .with_label(previous, "previously declared here".to_string()),
            );
        }
        t.indexes[existing_idx] = index;
        t.settle_added_index(existing_idx);
    } else {
        if t.indexes.len() == t.indexes.capacity() {
            let run = following.iter().take_while(|next| next.table == table);
            grow_for_run(&mut t.indexes, 1 + run.count());
        }
        t.indexes.push(index);
        t.settle_added_index(t.indexes.len() - 1);
    }
}

/// Two schema types are compatible if they are equal, or either side is
/// `Unknown` (round-tripped from an unrecognised spelling) — we do not
/// poison a field just because a newer `.df` uses a type name we don't yet
/// classify.
fn types_compatible(a: &SchemaType, b: &SchemaType) -> bool {
    if a == b {
        return true;
    }
    matches!(
        (a, b),
        (SchemaType::Unknown(_), _) | (_, SchemaType::Unknown(_))
    )
}

fn path_within(root: &Path, candidate: &Path) -> bool {
    // Reject absolute paths and `..` traversals relative to the root.
    if candidate.is_absolute() {
        // Allow absolute paths that are rooted under the workspace.
        return candidate.starts_with(root);
    }
    // Walk components; any `..` that pops above root rejects.
    let mut depth: i32 = 0;
    for c in candidate.components() {
        use std::path::Component;
        match c {
            Component::Normal(_) | Component::CurDir => {}
            Component::ParentDir => depth -= 1,
            Component::RootDir | Component::Prefix(_) => return false,
        }
        if depth < 0 {
            return false;
        }
    }
    true
}

/// The `.df` files directly inside `dir` (non-recursive), in sorted path order so
/// any merge/conflict diagnostic downstream is deterministic.
///
/// Returns the read error rather than an empty list, because "this directory
/// holds no `.df`" and "this directory could not be read" are different facts a
/// caller may need to report differently: the pipeline resolver turns each into
/// its own configuration warning, where a single empty `Vec` would have made both
/// silent (A2).
///
/// The extension match is case-insensitive, matching the rest of the loader.
pub fn df_files_in_dir(dir: impl AsRef<Path>) -> std::io::Result<Vec<PathBuf>> {
    let mut paths: Vec<PathBuf> = std::fs::read_dir(dir.as_ref())?
        .filter_map(|e| e.ok())
        .map(|e| e.path())
        .filter(|p| {
            p.extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("df"))
        })
        .collect();
    paths.sort();
    Ok(paths)
}

/// `files` by the database that the stem of each names, without case, as
/// `db diff --databases` reads a folder. The name is the stem of the first file
/// of the database, and the databases are in the order of their folded names.
pub fn df_files_by_database(files: Vec<PathBuf>) -> Vec<(String, Vec<PathBuf>)> {
    let mut stems: BTreeMap<String, (String, Vec<PathBuf>)> = BTreeMap::new();
    for file in files {
        let stem = file.file_stem().unwrap_or_default().to_string_lossy();
        let stem = stem.into_owned();
        let held = stems.entry(stem.to_ascii_lowercase());
        held.or_insert_with(|| (stem, Vec::new())).1.push(file);
    }
    stems.into_values().collect()
}

impl Schema {
    /// Load every `.df` file directly inside `dir` (non-recursive) into a single
    /// merged schema, using the real filesystem. Files are loaded in sorted path
    /// order so merge/conflict diagnostics are deterministic. A directory with
    /// no `.df` files — or one that cannot be read — yields an empty schema and
    /// no diagnostics.
    ///
    /// A caller that needs to *distinguish* those two silent cases should use
    /// [`df_files_in_dir`] and load the result itself.
    ///
    /// This is the explicit-path convenience; workspace-config auto-discovery of
    /// the schema directory is intentionally deferred.
    pub fn from_df_dir(dir: impl AsRef<Path>) -> (Schema, Vec<Diagnostic>) {
        let Ok(paths) = df_files_in_dir(dir) else {
            return (Schema::empty(), Vec::new());
        };
        SchemaLoader::load_files(&paths, &RealFileSystem)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_workspace::InMemoryFileSystem;

    fn fs(files: &[(&str, &str)]) -> (InMemoryFileSystem, Vec<PathBuf>) {
        let mut fs = InMemoryFileSystem::new();
        let mut paths = Vec::new();
        for (p, content) in files {
            let path = PathBuf::from(p);
            fs.insert(path.clone(), content.to_string());
            paths.push(path);
        }
        (fs, paths)
    }

    #[test]
    fn empty_input_yields_empty_schema() {
        let (fs, paths) = fs(&[]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(schema.is_empty());
        assert!(diags.is_empty());
    }

    #[test]
    fn single_file_populates_tables_and_fields() {
        let (fs, paths) = fs(&[(
            "/schema/a.df",
            r#"
ADD TABLE "Customer"
  AREA "Main"

ADD FIELD "CustNum" OF "Customer" AS integer
  FORMAT ">>9"
  MANDATORY
ADD FIELD "Name" OF "Customer" AS character
"#,
        )]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert_eq!(schema.len(), 1);
        let t = schema.get(&fold_atom("customer")).unwrap();
        assert_eq!(t.fields.len(), 2);
        assert_eq!(t.fields[0].data_type, SchemaType::Integer);
        assert!(t.fields[0].mandatory);
        assert_eq!(t.fields[1].data_type, SchemaType::Character);
        assert!(diags.is_empty());
    }

    #[test]
    fn duplicate_table_emits_warning_last_wins() {
        let (fs, paths) = fs(&[
            ("/a.df", "ADD TABLE \"T\"\n  AREA \"First\"\n"),
            ("/b.df", "ADD TABLE \"T\"\n  AREA \"Second\"\n"),
        ]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert_eq!(schema.len(), 1);
        assert_eq!(
            schema.get(&fold_atom("t")).unwrap().area.as_deref(),
            Some("Second")
        );
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, SCHEMA0010);
    }

    #[test]
    fn duplicate_field_within_table_warns() {
        let (fs, paths) = fs(&[(
            "/a.df",
            r#"
ADD TABLE "T"
ADD FIELD "f" OF "T" AS integer
ADD FIELD "f" OF "T" AS integer
"#,
        )]);
        let (_, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(diags.iter().any(|d| d.code.0 == SCHEMA0011));
    }

    #[test]
    fn field_type_conflict_emits_schema0012_and_poisons_field() {
        let (fs, paths) = fs(&[
            (
                "/a.df",
                "ADD TABLE \"T\"\nADD FIELD \"f\" OF \"T\" AS character\n",
            ),
            ("/b.df", "ADD FIELD \"f\" OF \"T\" AS integer\n"),
        ]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        let t = schema.get(&fold_atom("t")).unwrap();
        assert_eq!(t.fields[0].data_type, SchemaType::Error);
        assert!(diags.iter().any(|d| d.code.0 == SCHEMA0012));
    }

    #[test]
    fn field_on_unknown_table_errors() {
        let (fs, paths) = fs(&[("/a.df", "ADD FIELD \"stray\" OF \"Missing\" AS integer\n")]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(schema.is_empty());
        assert!(diags.iter().any(|d| d.code.0 == SCHEMA0001));
    }

    #[test]
    fn read_failure_emits_schema0001() {
        let fs = InMemoryFileSystem::new();
        let paths = vec![PathBuf::from("/missing.df")];
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(schema.is_empty());
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, SCHEMA0001);
    }

    #[test]
    fn workspace_root_containment_rejects_traversal() {
        let (fs, _) = fs(&[("/root/ok.df", "ADD TABLE \"X\"\n")]);
        let root = Path::new("/root");
        let paths = vec![PathBuf::from("../escape.df")];
        let (_, diags) = SchemaLoader::load_files_with_root(&paths, &fs, Some(root));
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, SCHEMA0030);
    }

    #[test]
    fn workspace_root_allows_absolute_inside_root() {
        let (fs, _) = fs(&[("/root/a.df", "ADD TABLE \"X\"\n")]);
        let root = Path::new("/root");
        let paths = vec![PathBuf::from("/root/a.df")];
        let (schema, diags) = SchemaLoader::load_files_with_root(&paths, &fs, Some(root));
        assert_eq!(schema.len(), 1);
        assert!(diags.is_empty());
    }

    #[test]
    fn revision_bumps_once_per_load() {
        let (fs, paths) = fs(&[("/a.df", "ADD TABLE \"T\"\n")]);
        let (schema, _) = SchemaLoader::load_files(&paths, &fs);
        assert_eq!(schema.revision().raw(), 1);
    }

    #[test]
    fn empty_df_keeps_schema_empty_no_revision_bump() {
        let (fs, paths) = fs(&[("/a.df", "# only comments here\n")]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(schema.is_empty());
        assert_eq!(schema.revision().raw(), 0);
        assert!(diags.is_empty());
    }

    #[test]
    fn multi_file_merges_into_one_schema() {
        let (fs, paths) = fs(&[
            (
                "/a.df",
                "ADD TABLE \"A\"\nADD FIELD \"f\" OF \"A\" AS integer\n",
            ),
            (
                "/b.df",
                "ADD TABLE \"B\"\nADD FIELD \"g\" OF \"B\" AS character\n",
            ),
        ]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert_eq!(schema.len(), 2);
        assert!(diags.is_empty());
    }

    #[test]
    fn same_type_duplicate_field_across_files_warns_not_errors() {
        let (fs, paths) = fs(&[
            (
                "/a.df",
                "ADD TABLE \"T\"\nADD FIELD \"f\" OF \"T\" AS integer\n",
            ),
            ("/b.df", "ADD FIELD \"f\" OF \"T\" AS integer\n"),
        ]);
        let (_, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(diags.iter().any(|d| d.code.0 == SCHEMA0011));
        assert!(!diags.iter().any(|d| d.code.0 == SCHEMA0012));
    }

    #[test]
    fn sequences_are_loaded_and_looked_up_case_insensitively() {
        let (fs, paths) = fs(&[(
            "/a.df",
            "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n  INCREMENT 1\n",
        )]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert!(diags.is_empty());
        assert_eq!(schema.sequence_count(), 1);
        assert_eq!(schema.len(), 0);
        assert_eq!(
            schema.sequence("CUST-SEQ").unwrap().display_name,
            "Cust-Seq"
        );
        assert!(schema.sequence("other").is_none());
        assert_eq!(schema.sequences().count(), 1);
    }

    #[test]
    fn sequence_only_df_is_a_loaded_schema() {
        let (fs, paths) = fs(&[("/a.df", "ADD SEQUENCE \"S\"\n")]);
        let (schema, _) = SchemaLoader::load_files(&paths, &fs);
        assert!(!schema.is_empty());
        assert_eq!(schema.revision().raw(), 1);
    }

    #[test]
    fn duplicate_sequence_warns_last_wins() {
        let (fs, paths) = fs(&[
            ("/a.df", "ADD SEQUENCE \"S\"\n  INITIAL 1\n"),
            ("/b.df", "ADD SEQUENCE \"s\"\n  INITIAL 2\n"),
        ]);
        let (schema, diags) = SchemaLoader::load_files(&paths, &fs);
        assert_eq!(schema.sequence_count(), 1);
        assert_eq!(schema.sequence("s").unwrap().initial, Some(2));
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, SCHEMA0010);
    }
}
