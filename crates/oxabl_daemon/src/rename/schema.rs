//! Rename of a database table or field across the `.df` files and the code
//! (`docs/design/rename.md`, "Database tables and fields").
//!
//! The code edit is the search of [`ReferenceQuery::RenameSchema`]: each unit
//! that reads the table gives its places and its reasons. This module adds what
//! no unit knows: whether the new name is a schema name and is free, whether
//! the new name makes a use that is written short ambiguous (the usage index),
//! the places that can name the object at run time (listed, not changed), and
//! the edit of the `.df` files (in place, or one `RENAME` directive appended to
//! the delta file of `[workspace.schema].delta`). A reason of any of them
//! refuses the rename, and nothing is edited.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_pipeline::schema_document::{
    GapSummary, SchemaObject, databases_of_schema_files, object_places, object_table, parse,
    request_objects,
};
use oxabl_pipeline::usage::{Conflict, ConflictKind, NewName, PlaceUsage, Window};
use oxabl_pipeline::{Span, Target};
use oxabl_schema::{
    DatabaseId, DfEdit, EditError, NameProblem, ObjectKind, ObjectName, ObjectRef, PrintDirective,
    Schema, SchemaNameKind, Table, TableId, Verb, check_schema_name, df_parse_problem, fold_atom,
    plan_edits, print_directive, untouched_names,
};

use super::{
    Ask, DfMode, DumpName, DynamicUse, Outcome, RenameEdits, RenameRefusal, SchemaChange,
    judge_schema, refusal_of_reasons,
};
use crate::SessionHost;
use crate::references::{ReferenceAnswer, ReferenceError, ReferenceQuery, answer_references};
use crate::usage::{Prepared, Ready, prepare_until};

/// The most places of dynamic use that a rename lists. The count is whole: the
/// places of the usage rows past the limit are counted and not listed.
const MAX_DYNAMIC: usize = 1_000;

/// The most places of one kind of reason that a refusal names.
const MAX_SHOWN: usize = 3;

fn is_df_file(path: &Path) -> bool {
    path.extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("df"))
}

fn is_schema_file(context: &Context, path: &Path) -> bool {
    let path = crate::canonical_path(path);
    context
        .pipeline
        .schema_files
        .iter()
        .any(|file| crate::canonical_path(file) == path)
}

/// The object in each database that the rename changes, and its two names.
struct Names<'a> {
    /// Not empty. With two or more databases, the table of each is `db.name`.
    objects: &'a [SchemaObject],
    old: &'a str,
    new: &'a str,
}

impl Names<'_> {
    fn object(&self) -> &SchemaObject {
        &self.objects[0]
    }

    /// The object as a `.df` writes it.
    fn bare(&self) -> SchemaObject {
        self.object().apart().1
    }
}

/// What a rename needs of the session.
struct Context {
    pipeline: Arc<oxabl_pipeline::PipelineConfig>,
    fs: Arc<dyn oxabl_workspace::FileSystem>,
}

fn context(host: &SessionHost, session_root: &Path) -> Option<Context> {
    host.with(|sessions| {
        let config = sessions.get(session_root)?.database().config();
        Some(Context {
            pipeline: Arc::clone(&config.pipeline),
            fs: Arc::clone(&config.fs),
        })
    })
}

/// The edits that rename `object` to the new name of `ask`, or every reason it
/// cannot be. With no new name it is a rename to the name it has.
///
/// Blocks until a workspace pass is current, so callers keep it off the LSP
/// thread. `prepareRename` does not call it (`rename_at`).
pub fn rename_schema_object(
    host: &SessionHost,
    session_root: &Path,
    object: &SchemaObject,
    ask: &Ask<'_>,
    cancel: &AtomicBool,
) -> Result<Outcome, ReferenceError> {
    let Some(context) = context(host, session_root) else {
        return Err(ReferenceError::Failed("no session".to_string()));
    };
    if is_df_file(ask.file) && !is_schema_file(&context, ask.file) {
        return Ok(Err(RenameRefusal::only(vec![format!(
            "{} is not a configured schema file: oxabl renames from a file that \
             [workspace.schema].files names, so that the file you point at is the one it edits",
            ask.file.display()
        )])));
    }
    let schema = &context.pipeline.schema;
    let asked = request_objects(&context.pipeline, Some(ask.file), object);
    let first = asked.first().unwrap_or(object);
    let Some(old) = declared_name(schema, first) else {
        return Ok(Err(RenameRefusal::only(vec![format!(
            "the schema has no {}: oxabl renames only a table or a field of the configured \
             schema files",
            describe(first)
        )])));
    };
    let new = ask.new_name.unwrap_or(&old);
    if ask.new_name.is_some() {
        let early = name_reasons(schema, &asked, (&old, new));
        if !early.is_empty() {
            return Ok(Err(RenameRefusal::only(early)));
        }
    }
    let mut reasons = match ask.new_name {
        // ABL takes a table or a field name in short.
        Some(_) => super::never_saved(host, session_root, (&old, old.len().min(3)), &[]),
        None => Vec::new(),
    };
    let texts = read_df_files(&context, ask.documents, &mut reasons);
    let files = df_files(&context, session_root, &mut reasons);
    // A file that cannot be read hides what it names, so the databases that
    // the rename changes are those of the request.
    let objects = if reasons.is_empty() {
        renamed_objects(schema, &asked, (&texts, &files))
    } else {
        asked.clone()
    };
    let names = Names {
        objects: &objects,
        old: &old,
        new,
    };
    if reasons.is_empty() {
        let missing = missing_objects(schema, &objects);
        if !missing.is_empty() {
            return Ok(Err(RenameRefusal::only(missing)));
        }
        if ask.new_name.is_some() {
            reasons.extend(name_reasons(schema, &objects, (&old, new)));
        }
    }
    let df = df_side((schema, &texts, &files), &names, &mut reasons);
    let code = code_side(host, session_root, &names, cancel)?;
    reasons.extend(code.reasons.iter().cloned());
    let usage = usage_judgement(host, session_root, &names, (&code.answer.locations, cancel))?;
    reasons.extend(usage.reasons.iter().cloned());
    if !reasons.is_empty() {
        let mut seen = std::collections::HashSet::new();
        reasons.retain(|reason| seen.insert(reason.clone()));
        let mut refused = refusal_of_reasons(reasons, &code.answer);
        refused.blocking_files.extend(code.blocking);
        refused.blocking_files.extend(usage.blocking);
        return Ok(Err(refused));
    }
    Ok(Ok(assemble(schema, &names, df, code, usage)))
}

/// What the search of the units says: the edits of the code, or the reasons.
struct CodeSide {
    answer: ReferenceAnswer,
    files: BTreeMap<PathBuf, Vec<Span>>,
    texts: HashMap<PathBuf, Arc<str>>,
    skipped: Vec<String>,
    reasons: Vec<String>,
    blocking: Vec<String>,
}

fn code_side(
    host: &SessionHost,
    session_root: &Path,
    names: &Names<'_>,
    cancel: &AtomicBool,
) -> Result<CodeSide, ReferenceError> {
    let query = ReferenceQuery::RenameSchema {
        objects: names.objects.to_vec(),
        new_name: names.new.to_string(),
    };
    let answer = answer_references(host, session_root, session_root, &query, cancel)?;
    let mut side = CodeSide {
        files: BTreeMap::new(),
        texts: HashMap::new(),
        skipped: Vec::new(),
        reasons: Vec::new(),
        blocking: Vec::new(),
        answer,
    };
    match judge_schema(&side.answer) {
        Ok(edits) => {
            let written = edits.files.keys().cloned().collect();
            let held = (host, session_root);
            side.reasons = super::files::linked_names(held, &mut side.answer, &written);
            side.files = edits.files;
            side.texts = edits.texts;
            side.skipped = edits.skipped;
        }
        Err(refused) => {
            side.reasons = refused.reasons;
            side.blocking = refused.blocking_files;
        }
    }
    Ok(side)
}

/// The rename, once nothing refuses it.
fn assemble(
    schema: &Schema,
    names: &Names<'_>,
    df: DfSide,
    code: CodeSide,
    usage: Usage,
) -> RenameEdits {
    let mut places: Vec<(PathBuf, Option<Span>, String)> = code
        .answer
        .dynamic
        .iter()
        .map(|found| {
            (
                found.place.path.clone(),
                found.place.span,
                found.what.clone(),
            )
        })
        .collect();
    let unlisted = usage.dynamic_total.saturating_sub(usage.dynamic.len());
    places.extend(usage.dynamic);
    let mut texts = code.answer.texts.clone();
    texts.extend(usage.texts);
    let (dynamic, dynamic_total) = describe_dynamic(places, &texts);
    let dynamic_total = dynamic_total + unlisted;
    let mut edited = code.texts;
    for (path, text) in &df.plan.texts {
        edited
            .entry(path.clone())
            .or_insert_with(|| Arc::clone(text));
    }
    let dump_name = dump_name_of(names, &df);
    let change = SchemaChange {
        df: df.plan.edits,
        mode: df.mode,
        dynamic,
        dynamic_total,
        untouched: df.plan.untouched,
        new_name: names.new.to_string(),
        dump_name,
        label_changes: names
            .objects
            .iter()
            .any(|object| label_changes(schema, object)),
    };
    RenameEdits {
        files: code.files,
        texts: edited,
        old_name: names.old.to_string(),
        skipped: code.skipped,
        schema: Some(change),
        moved: None,
        run_time: Vec::new(),
        run_time_calls: 0,
        run_time_strings: 0,
    }
}

/// What becomes of the dump name of a renamed table. A `RENAME` directive keeps
/// it. In place, an `ADD TABLE` that sets no `DUMP-NAME` has the table name for
/// it, so the dump name follows the rename.
fn dump_name_of(names: &Names<'_>, df: &DfSide) -> Option<DumpName> {
    if !matches!(names.object(), SchemaObject::Table { .. }) {
        return None;
    }
    if matches!(df.mode, DfMode::Delta(_)) || names.old == names.new {
        return Some(DumpName::Stays);
    }
    let object = names.bare();
    let sets_none = df.plan.named.iter().any(|&at| {
        let tree = parse(&df.plan.texts[at].1);
        object_places(&tree, &object)
            .iter()
            .filter(|place| place.declares)
            .filter_map(|place| {
                tree.directives().iter().find(|directive| {
                    directive.verb == Verb::Add
                        && directive.object == ObjectKind::Table
                        && directive.span.start <= place.span.start
                        && place.span.end <= directive.span.end
                })
            })
            .any(|directive| {
                !directive
                    .attributes
                    .iter()
                    .any(|attribute| attribute.name(&tree).eq_ignore_ascii_case("DUMP-NAME"))
            })
    });
    Some(if sets_none {
        DumpName::BecomesNewName
    } else {
        DumpName::Stays
    })
}

fn describe(object: &SchemaObject) -> String {
    match object {
        SchemaObject::Table { table } => format!("table `{table}`"),
        SchemaObject::Field { table, field } => format!("field `{field}` of `{table}`"),
        SchemaObject::Index { table, index } => format!("index `{index}` of `{table}`"),
        SchemaObject::Sequence { sequence } => format!("sequence `{sequence}`"),
    }
}

/// The name of `object` as the schema spells it. `None` for a name the schema
/// does not have, and for an index or a sequence, which a rename does not take.
fn declared_name(schema: &Schema, object: &SchemaObject) -> Option<String> {
    match object {
        SchemaObject::Table { table } => {
            find_table(schema, table).map(|found| found.display_name.clone())
        }
        SchemaObject::Field { table, field } => find_table(schema, table)?
            .field(field)
            .map(|found| found.display_name.clone()),
        SchemaObject::Index { .. } | SchemaObject::Sequence { .. } => None,
    }
}

/// The table that `name`, the table of a [`SchemaObject`], stands for.
fn find_table<'a>(schema: &'a Schema, name: &str) -> Option<&'a Table> {
    if schema.is_multi() {
        schema.get_by_id(object_table(schema, name)?)
    } else {
        schema.table(name)
    }
}

/// Why the new name cannot be the name of the object: not a schema name, a
/// word that ABL reserves, or the name of another table of its database (for a
/// table) or of another field of the table (for a field). A change of case
/// alone is a rename.
fn name_reasons(
    schema: &Schema,
    objects: &[SchemaObject],
    (old, new): (&str, &str),
) -> Vec<String> {
    let kind = match objects.first() {
        Some(SchemaObject::Table { .. }) => SchemaNameKind::Table,
        _ => SchemaNameKind::Field,
    };
    if let Err(problem) = check_schema_name(kind, new) {
        return vec![problem_text(problem, new)];
    }
    if new.eq_ignore_ascii_case(old) {
        return Vec::new();
    }
    let taken = objects.iter().filter_map(|object| match object {
        SchemaObject::Table { .. } => {
            let renamed = match object.apart().0 {
                Some(database) => format!("{database}.{new}"),
                None => new.to_string(),
            };
            find_table(schema, &renamed).map(|_| format!("`{new}` is already the name of a table"))
        }
        SchemaObject::Field { table, .. } => find_table(schema, table).and_then(|def| {
            def.field(new)
                .map(|_| format!("`{new}` is already the name of a field of `{table}`"))
        }),
        _ => None,
    });
    taken.collect()
}

fn problem_text(problem: NameProblem, new: &str) -> String {
    match problem {
        NameProblem::Empty => "the new name is empty".to_string(),
        NameProblem::TooLong { length, max } => {
            format!("`{new}` has {length} characters: a schema name has at most {max}")
        }
        NameProblem::FirstCharacter { character } => {
            format!("`{new}` is not a schema name: it cannot start with `{character}`")
        }
        NameProblem::Character { character, .. } => {
            format!("`{new}` is not a schema name: `{character}` cannot be in a name")
        }
        NameProblem::Reserved => format!(
            "`{new}` is reserved: it is an ABL keyword or a legal abbreviation of one, and no \
             table or field can have it"
        ),
    }
}

/// What the `.df` files say and how the rename changes them.
struct DfSide {
    mode: DfMode,
    plan: Plan,
}

/// The databases of each configured `.df` file, and the delta file of each
/// database, by the position of the file.
#[derive(Default)]
struct DfFiles {
    databases: Vec<Vec<DatabaseId>>,
    deltas: Vec<(DatabaseId, usize)>,
}

impl DfFiles {
    fn delta_of(&self, database: DatabaseId) -> Option<usize> {
        self.deltas
            .iter()
            .find(|(held, _)| *held == database)
            .map(|&(_, at)| at)
    }
}

/// The database that `object` is written with: the one database of single
/// mode when it names none.
fn database_of(schema: &Schema, object: &SchemaObject) -> Option<DatabaseId> {
    match object.apart().0 {
        Some(database) => schema.database_named(&fold_atom(database)),
        None => Some(DatabaseId::FIRST),
    }
}

/// The object in each database that the rename changes: the one asked for, and
/// each database that loads a file that the rename edits. A file that two
/// databases share holds an object of each, and one edit of it changes both.
fn renamed_objects(
    schema: &Schema,
    asked: &[SchemaObject],
    (texts, files): (&[(PathBuf, Arc<str>)], &DfFiles),
) -> Vec<SchemaObject> {
    let Some(first) = asked.first() else {
        return Vec::new();
    };
    if !schema.is_multi() {
        return asked.to_vec();
    }
    let bare = first.apart().1;
    let names_it: Vec<bool> = texts
        .iter()
        .map(|(_, text)| !object_places(&parse(text), &bare).is_empty())
        .collect();
    let mut changed: Vec<DatabaseId> = asked
        .iter()
        .filter_map(|object| database_of(schema, object))
        .collect();
    loop {
        let before = changed.len();
        for (at, databases) in files.databases.iter().enumerate() {
            let edited = databases.iter().any(|database| {
                changed.contains(database)
                    && (names_it.get(at) == Some(&true) || files.delta_of(*database) == Some(at))
            });
            if !edited {
                continue;
            }
            for database in databases {
                if !changed.contains(database) {
                    changed.push(*database);
                }
            }
        }
        if changed.len() == before {
            break;
        }
    }
    changed.sort_by_key(|database| database.index());
    changed
        .iter()
        .filter_map(|database| schema.databases().get(database.index()))
        .map(|database| bare.in_database(&database.display_name))
        .collect()
}

/// A reason for each database that the rename changes and that has no such
/// object.
fn missing_objects(schema: &Schema, objects: &[SchemaObject]) -> Vec<String> {
    objects
        .iter()
        .filter(|object| declared_name(schema, object).is_none())
        .map(|object| {
            format!(
                "the rename edits a schema file that the database of {} loads, and that database \
                 has no such {}: oxabl cannot rename it in one database only",
                describe(object),
                match object {
                    SchemaObject::Table { .. } => "table",
                    _ => "field",
                }
            )
        })
        .collect()
}

/// How the `.df` of each database that the rename changes is edited: in the
/// delta file of each, or in place when none has one.
fn df_mode(
    (schema, texts, files): (&Schema, &[(PathBuf, Arc<str>)], &DfFiles),
    objects: &[SchemaObject],
    reasons: &mut Vec<String>,
) -> DfMode {
    let databases: Vec<DatabaseId> = objects
        .iter()
        .filter_map(|object| database_of(schema, object))
        .collect();
    let mut deltas: Vec<usize> = databases
        .iter()
        .filter_map(|&database| files.delta_of(database))
        .collect();
    if deltas.is_empty() {
        return DfMode::InPlace;
    }
    let name = |database: DatabaseId| {
        let held = schema.databases().get(database.index());
        held.map_or("", |database| database.display_name.as_str())
    };
    if let Some(&without) = databases
        .iter()
        .find(|&&database| files.delta_of(database).is_none())
    {
        let with = databases
            .iter()
            .copied()
            .find(|&database| files.delta_of(database).is_some());
        reasons.push(format!(
            "`{}` has a delta file and `{}` has none, and a schema file that both load holds the \
             name: oxabl cannot change it with a `RENAME` directive for one and in place for \
             the other",
            with.map_or("", name),
            name(without)
        ));
        return DfMode::InPlace;
    }
    deltas.sort_unstable();
    deltas.dedup();
    DfMode::Delta(
        deltas
            .iter()
            .filter_map(|&at| texts.get(at))
            .map(|(path, _)| path.clone())
            .collect(),
    )
}

/// How the rename changes the configured `.df` files, and the edits.
fn df_side(
    (schema, texts, files): (&Schema, &[(PathBuf, Arc<str>)], &DfFiles),
    names: &Names<'_>,
    reasons: &mut Vec<String>,
) -> DfSide {
    if !reasons.is_empty() {
        return DfSide {
            mode: DfMode::InPlace,
            plan: Plan::default(),
        };
    }
    let mode = df_mode((schema, texts, files), names.objects, reasons);
    let plan = if reasons.is_empty() {
        plan_df((schema, texts, files), names, &mode, reasons)
    } else {
        Plan::default()
    };
    DfSide { mode, plan }
}

/// The text of each configured `.df` file, in load order. A file that cannot be
/// read, that an open document holds with other text, or that has a parse error
/// is a reason: the schema of the session is the saved one.
fn read_df_files(
    context: &Context,
    documents: &[(PathBuf, Arc<str>)],
    reasons: &mut Vec<String>,
) -> Vec<(PathBuf, Arc<str>)> {
    let mut texts = Vec::new();
    for file in &context.pipeline.schema_files {
        let Ok(text) = context.fs.read(file) else {
            reasons.push(format!("{} cannot be read", file.display()));
            continue;
        };
        let held = documents
            .iter()
            .find(|(path, _)| crate::canonical_path(path) == crate::canonical_path(file));
        if let Some((_, open)) = held
            && **open != *text
        {
            reasons.push(format!(
                "{} has changes that are not saved: the schema that oxabl reads is the saved \
                 one, so save the file and rename again",
                file.display()
            ));
        }
        if let Some(problem) = df_parse_problem(&text) {
            reasons.push(format!(
                "{} has a parse error ({problem}): its directives are not certain, so it is \
                 not edited",
                file.display()
            ));
        }
        texts.push((file.clone(), text));
    }
    texts
}

/// The databases of the configured `.df` files, and the delta file that
/// `[workspace.schema].delta` names for each database: the one delta of its
/// files. A database with two or more has none, as with one database a list of
/// two or more is no delta.
fn df_files(context: &Context, session_root: &Path, reasons: &mut Vec<String>) -> DfFiles {
    let pipeline = &context.pipeline;
    let mut out = DfFiles {
        databases: databases_of_schema_files(pipeline),
        deltas: Vec::new(),
    };
    // A configuration that cannot be read now may name a delta file: editing the
    // base files in place is the mode that the person chose not to use.
    let configured = match oxabl_workspace::WorkspaceConfig::from_path(session_root) {
        Ok(config) => config.workspace.schema.delta,
        Err(error) => {
            reasons.push(format!(
                "oxabl.toml cannot be read ({error}): the rename cannot tell whether \
                 [workspace.schema].delta names a delta file, so it edits nothing"
            ));
            return out;
        }
    };
    let Some(delta) = configured else {
        return out;
    };
    let listed: Vec<PathBuf> = if pipeline.schema.is_multi() {
        delta.paths().to_vec()
    } else {
        delta.single().map(Path::to_path_buf).into_iter().collect()
    };
    let canonical: Vec<PathBuf> = pipeline
        .schema_files
        .iter()
        .map(|file| crate::canonical_path(file))
        .collect();
    let mut places = Vec::new();
    for delta in &listed {
        let anchored = if delta.is_absolute() {
            delta.clone()
        } else {
            session_root.join(delta)
        };
        let anchored = crate::canonical_path(&anchored);
        match canonical.iter().position(|file| *file == anchored) {
            Some(at) => places.push(at),
            None => reasons.push(format!(
                "[workspace.schema].delta names {}, which is not one of the schema files: the \
                 delta file must be one of `files`",
                delta.display()
            )),
        }
    }
    places.sort_unstable();
    places.dedup();
    for at in 0..pipeline.schema.databases().len() {
        let mut own = places.iter().copied().filter(|&file| {
            let databases = out.databases.get(file);
            databases.is_some_and(|databases| databases.iter().any(|held| held.index() == at))
        });
        if let (Some(file), None) = (own.next(), own.next()) {
            let database = u8::try_from(at).ok().map(DatabaseId::new);
            out.deltas.extend(database.map(|database| (database, file)));
        }
    }
    out
}

/// The edits of the `.df` files.
#[derive(Default)]
struct Plan {
    edits: BTreeMap<PathBuf, Vec<(Span, String)>>,
    /// Text of the schema that names the object and that no edit changes, as
    /// `file:line: text`.
    untouched: Vec<String>,
    texts: Vec<(PathBuf, Arc<str>)>,
    /// The places in `texts` of the files of a changed database that name the
    /// object.
    named: Vec<usize>,
}

fn object_ref(object: &SchemaObject, name: &str) -> Option<ObjectRef> {
    match object {
        SchemaObject::Table { .. } => Some(ObjectRef::table(name)),
        SchemaObject::Field { table, .. } => Some(ObjectRef::field(table, name)),
        _ => None,
    }
}

fn line_of(text: &str, at: u32) -> usize {
    text.get(..at as usize)
        .map_or(0, |before| before.matches('\n').count() + 1)
}

/// Whether the span of an `untouched` place is the value of a `VALEXP`: an
/// expression that the schema evaluates, so a name in it that is not changed
/// breaks it. A message or a trigger name is text that the rename leaves.
fn in_expression(place: &oxabl_schema::Untouched) -> bool {
    place.reason == oxabl_schema::VALEXP_REASON
}

/// The edits of the `.df` for the rename.
fn plan_df(
    (schema, texts, files): (&Schema, &[(PathBuf, Arc<str>)], &DfFiles),
    names: &Names<'_>,
    mode: &DfMode,
    reasons: &mut Vec<String>,
) -> Plan {
    let mut plan = Plan::default();
    let object = names.bare();
    let changed: Vec<DatabaseId> = names
        .objects
        .iter()
        .filter_map(|object| database_of(schema, object))
        .collect();
    let holds_changed = |at: usize| {
        let databases = files.databases.get(at);
        databases.is_some_and(|held| held.iter().any(|database| changed.contains(database)))
    };
    for (at, (path, text)) in texts.iter().enumerate() {
        if !holds_changed(at) {
            let held = files.databases.get(at).map_or(&[][..], Vec::as_slice);
            other_database_file((path, text), names, (schema, held), reasons);
            continue;
        }
        if object_places(&parse(text), &object).is_empty() {
            // The file does not name the object, but an expression in it can.
            if let Some(old_ref) = object_ref(&object, names.old) {
                for place in untouched_names(&parse(text), &old_ref) {
                    left_alone(path, text, &place, names.old, (&mut plan, reasons));
                }
            }
            continue;
        }
        plan.named.push(at);
        plan_file((path, text), names, mode, (&mut plan, reasons));
    }
    if let DfMode::Delta(deltas) = mode {
        for delta in deltas {
            let Some(position) = texts.iter().position(|(path, _)| path == delta) else {
                continue;
            };
            let databases = &files.databases[position];
            let named: Vec<usize> = plan
                .named
                .iter()
                .copied()
                .filter(|&at| {
                    let held = &files.databases[at];
                    held.iter().any(|database| databases.contains(database))
                })
                .collect();
            plan_delta(texts, names, (position, &named), (&mut plan, reasons));
        }
    }
    plan.texts = texts.to_vec();
    plan
}

/// A file of a database that the rename does not change. A validation
/// expression in it runs with every database connected, so it refuses when it
/// can mean the renamed object: when it writes the database of one, or when its
/// own database has no object of the name.
fn other_database_file(
    (path, text): (&Path, &Arc<str>),
    names: &Names<'_>,
    (schema, held): (&Schema, &[DatabaseId]),
    reasons: &mut Vec<String>,
) {
    let object = names.bare();
    let Some(old_ref) = object_ref(&object, names.old) else {
        return;
    };
    let changed: Vec<DatabaseId> = names
        .objects
        .iter()
        .filter_map(|object| database_of(schema, object))
        .collect();
    let own = held.iter().all(|database| {
        let database = schema.databases().get(database.index());
        database.is_some_and(|database| {
            declared_name(schema, &object.in_database(&database.display_name)).is_some()
        })
    });
    for place in untouched_names(&parse(text), &old_ref) {
        if !in_expression(&place) {
            continue;
        }
        let expression = text
            .get(place.span.start as usize..place.span.end as usize)
            .unwrap_or_default()
            .trim();
        let qualified = writes_qualifier_of(schema, expression, &changed);
        if qualified || !own {
            reasons.push(format!(
                "{}:{} holds `{}` in a validation expression of another database that the rename \
                 does not change ({expression}): change it by hand first",
                path.display(),
                line_of(text, place.span.start),
                names.old
            ));
        }
    }
}

/// Whether `expression` writes a qualifier that names a database of `changed`:
/// a logical name, an alias or `DICTDB`, as ABL source reads them.
fn writes_qualifier_of(schema: &Schema, expression: &str, changed: &[DatabaseId]) -> bool {
    let part_of_name = |c: char| c.is_alphanumeric() || "_-#$%&.".contains(c);
    expression.split(|c| !part_of_name(c)).any(|word| {
        word.rsplit_once('.').is_some_and(|(qualifiers, _)| {
            qualifiers.split('.').any(|qualifier| {
                let database = schema.database_named(&fold_atom(qualifier));
                database.is_some_and(|database| changed.contains(&database))
            })
        })
    })
}

/// The edit of one file that names the object. In place it is the edit of the
/// engine; with a delta file it is only read for the text that the rename would
/// leave.
fn plan_file(
    (path, text): (&Path, &Arc<str>),
    names: &Names<'_>,
    mode: &DfMode,
    (plan, reasons): (&mut Plan, &mut Vec<String>),
) {
    let object = names.bare();
    let (Some(old_ref), Some(new_ref)) = (
        object_ref(&object, names.old),
        object_ref(&object, names.new),
    ) else {
        return;
    };
    let in_place = matches!(mode, DfMode::InPlace);
    let edit = DfEdit::Rename {
        object: old_ref,
        new_name: new_ref.name,
    };
    match plan_edits(&parse(text), &[edit]) {
        Ok(done) => {
            for place in &done.untouched {
                left_alone(path, text, place, names.old, (plan, reasons));
            }
            let edits: Vec<(Span, String)> = done
                .edits
                .into_iter()
                .map(|edit| (edit.span, edit.new_text))
                .collect();
            if in_place && names.new != names.old && !edits.is_empty() {
                plan.edits.insert(path.to_path_buf(), edits);
            }
        }
        Err(EditError::NotFound(_)) if in_place => reasons.push(format!(
            "{} names `{}` but has no `ADD` directive of it, so the rename cannot edit it in \
             place: set [workspace.schema].delta to a schema file that loads after it, and the \
             rename appends a `RENAME` directive there",
            path.display(),
            names.old
        )),
        Err(EditError::Ambiguous(_, count)) if in_place => reasons.push(format!(
            "{} has {count} `ADD` directives of `{}`: the rename cannot tell which to edit",
            path.display(),
            names.old
        )),
        Err(EditError::NotFound(_) | EditError::Ambiguous(..)) => {}
        Err(error) => reasons.push(format!(
            "{}: the edit of the schema file failed: {error:?}",
            path.display()
        )),
    }
}

/// A place of the schema that names the object and that the engine does not
/// edit: a `VALEXP` refuses, any other text is listed.
fn left_alone(
    path: &Path,
    text: &str,
    place: &oxabl_schema::Untouched,
    old: &str,
    (plan, reasons): (&mut Plan, &mut Vec<String>),
) {
    if place.reason.starts_with("the trailer count") {
        return;
    }
    let line = line_of(text, place.span.start);
    let held = text
        .get(place.span.start as usize..place.span.end as usize)
        .unwrap_or_default()
        .trim();
    if in_expression(place) {
        reasons.push(format!(
            "{}:{line} holds `{old}` in a validation expression that the rename does not \
             change ({held}): change it by hand first",
            path.display()
        ));
    } else {
        plan.untouched
            .push(format!("{}:{line}: {held}", path.display()));
    }
}

/// Append the `RENAME` directive to the delta file, before its trailer.
fn plan_delta(
    texts: &[(PathBuf, Arc<str>)],
    names: &Names<'_>,
    (position, named_at): (usize, &[usize]),
    (plan, reasons): (&mut Plan, &mut Vec<String>),
) {
    if names.old == names.new {
        return;
    }
    // pending OpenEdge confirmation (step DL12): whether a load takes a `RENAME`
    // to a name that differs only in case. A form that no run confirmed is not
    // written; in place the rename edits the `ADD` and needs no such directive.
    if names.old.eq_ignore_ascii_case(names.new) {
        reasons.push(format!(
            "`{}` to `{}` changes only the case of the name, and the delta file has no \
             confirmed directive for that: remove [workspace.schema].delta to edit the `ADD` \
             directives in place, or rename to another name",
            names.old, names.new
        ));
        return;
    }
    let delta = &texts[position].0;
    if let Some(later) = named_at.iter().find(|at| **at > position) {
        reasons.push(format!(
            "{} loads after the delta file {} and names `{}`: a `RENAME` there would come \
             before it. Put the delta file last in `files`",
            texts[*later].0.display(),
            delta.display(),
            names.old
        ));
        return;
    }
    let object = names.bare();
    let from = match &object {
        SchemaObject::Table { .. } => ObjectName::Table(names.old),
        SchemaObject::Field { table, .. } => ObjectName::Field {
            table,
            name: names.old,
        },
        _ => return,
    };
    let directive = print_directive(&PrintDirective::Rename {
        from,
        to: names.new,
    });
    let edit = DfEdit::AddDirective {
        after: None,
        directive,
    };
    match plan_edits(&parse(&texts[position].1), &[edit]) {
        Ok(done) => {
            let edits = done
                .edits
                .into_iter()
                .map(|edit| (edit.span, edit.new_text))
                .collect();
            plan.edits.insert(delta.clone(), edits);
        }
        Err(error) => reasons.push(format!(
            "{}: the `RENAME` directive cannot be added: {error:?}",
            delta.display()
        )),
    }
}

/// What the usage index of the last workspace pass says about the rename.
#[derive(Default)]
struct Usage {
    reasons: Vec<String>,
    /// Each file that has a gap that refuses the rename, as `path: reason`.
    blocking: Vec<String>,
    dynamic: Vec<(PathBuf, Option<Span>, String)>,
    /// How many places the pass has in all; `dynamic` holds the first.
    dynamic_total: usize,
    texts: HashMap<PathBuf, Arc<str>>,
}

/// The reasons that the usage rows give, and the places they list as dynamic:
/// a use that the new name makes ambiguous, a name that only the rows hold, and
/// any gap that is not a dynamic access. A dynamic query and a field named at
/// run time can name any table and any field, so each is a place that the
/// rename lists and does not change.
fn usage_judgement(
    host: &SessionHost,
    session_root: &Path,
    names: &Names<'_>,
    (placed, cancel): (&[Target], &AtomicBool),
) -> Result<Usage, ReferenceError> {
    let stop = || cancel.load(Ordering::Relaxed);
    let ready = match prepare_until(host, session_root, &stop) {
        Err(error) => return Err(ReferenceError::Failed(format!("{error:?}"))),
        Ok(Prepared::Stopped) => return Err(ReferenceError::Cancelled),
        Ok(Prepared::Unavailable(reason)) => {
            return Ok(Usage {
                reasons: vec![format!(
                    "the uses of the schema in code are not known ({reason}): ask again in a \
                     moment"
                )],
                ..Usage::default()
            });
        }
        Ok(Prepared::Ready(ready)) => ready,
    };
    let schema = &ready.workspace.config.schema;
    let mut usage = Usage::default();
    let mut ids = Vec::with_capacity(names.objects.len());
    for object in names.objects {
        let table = object.table().unwrap_or_default();
        let Some(id) = object_table(schema, table) else {
            usage.reasons.push(format!(
                "the last workspace pass read a schema without `{table}`: ask again in a moment"
            ));
            return Ok(usage);
        };
        ids.push(id);
    }
    for gap in GapSummary::refusing(&ready.index) {
        usage.reasons.push(gap_reason(&gap));
        usage.blocking.extend(
            gap.files
                .iter()
                .map(|file| format!("{}: {}", file.display(), gap.words)),
        );
    }
    (usage.dynamic, usage.dynamic_total) = dynamic_rows(&ready);
    if names.old != names.new {
        usage.reasons.extend(conflict_reasons(
            host,
            session_root,
            &ready,
            (names, &ids, placed),
        ));
    }
    let named = unplaced_names(&ready, names, &ids, placed);
    let paths: Vec<PathBuf> = named
        .iter()
        .take(MAX_SHOWN)
        .map(|row| row.path.clone())
        .chain(usage.dynamic.iter().map(|(path, ..)| path.clone()))
        .collect();
    usage.texts = crate::usage::read_texts(host, session_root, &paths);
    usage
        .reasons
        .extend(unplaced_reasons(&named, names.object(), &usage.texts));
    Ok(usage)
}

/// The reason that a gap gives: what it can hide, the first files that have it
/// and how many there are. The full list is the blocking files of the refusal.
fn gap_reason(gap: &oxabl_pipeline::schema_document::RefusingGap) -> String {
    let shown: Vec<String> = gap
        .files
        .iter()
        .take(MAX_SHOWN)
        .map(|file| file.display().to_string())
        .collect();
    let more = gap.files.len().saturating_sub(MAX_SHOWN);
    let rest = if more > 0 {
        format!(" and {more} more")
    } else {
        String::new()
    };
    format!(
        "{} ({} file(s): {}{rest})",
        gap.words,
        gap.files.len(),
        shown.join(", ")
    )
}

/// The dynamic accesses of the pass: a dynamic query or buffer, and a field
/// named at run time. Each can name any table. At most [`MAX_DYNAMIC`] places,
/// and how many the pass has in all.
fn dynamic_rows(ready: &Ready) -> (Vec<(PathBuf, Option<Span>, String)>, usize) {
    let page = ready.index.dynamic_gaps(MAX_DYNAMIC);
    let mut rows = Vec::new();
    for gap in page.rows {
        let words = match gap.reason.as_str() {
            "dynamic-field" => "a field is named at run time",
            _ => "a dynamic query or buffer can name any table",
        };
        let (path, span) = match gap.place {
            Some(place) => (
                place.path,
                Some(Span {
                    start: place.start,
                    end: place.end,
                }),
            ),
            None => (gap.root, None),
        };
        rows.push((path, span, words.to_string()));
    }
    (rows, page.total)
}

/// The uses that are ambiguous or mean another object under the new name.
/// `None` when a database would hold the new name twice.
fn new_name_conflicts(
    ready: &Ready,
    names: &Names<'_>,
    (ids, placed): (&[TableId], &[Target]),
) -> Option<Vec<Conflict>> {
    let schema = &ready.workspace.config.schema;
    Some(match names.object() {
        SchemaObject::Table { .. } if schema.is_multi() => {
            // Each use is looked up again in the schema after the rename.
            let renamed = schema.with_table_names(ids, names.new)?;
            let by_path = spans_by_path(placed);
            let edited = |place: &PlaceUsage| covered(&by_path, place);
            ready
                .index
                .rename_conflicts((schema, &renamed), (ids, names.new), &edited)
        }
        object => {
            let new: Vec<NewName> = match object {
                SchemaObject::Table { .. } => vec![NewName {
                    table: names.new.to_string(),
                    field: None,
                    sequence: false,
                }],
                _ => names
                    .objects
                    .iter()
                    .map(|object| NewName {
                        table: object.table().unwrap_or_default().to_string(),
                        field: Some(names.new.to_string()),
                        sequence: false,
                    })
                    .collect(),
            };
            ready
                .index
                .abbreviation_conflicts(schema, &new)
                .into_iter()
                // A use of the renamed object itself gets the whole new name.
                .filter(|conflict| !conflict.resolved.eq_ignore_ascii_case(names.old))
                .collect()
        }
    })
}

/// What `conflict` does to the use that it names.
fn conflict_meaning(conflict: &Conflict, without_files: &[&str], new: &str) -> String {
    match conflict.kind {
        ConflictKind::Ambiguous => "would be ambiguous: it starts both names".to_string(),
        ConflictKind::Rebinds => format!(
            "would mean the new name and no longer `{}`",
            conflict.resolved
        ),
        ConflictKind::Unsure => {
            let mut words = "may mean the new name: oxabl cannot tell which".to_string();
            for database in without_files {
                words.push_str(&format!(
                    " (`{database}` has no schema file and may hold `{}` or `{new}`)",
                    conflict.written
                ));
            }
            words
        }
        ConflictKind::Breaks => "would mean nothing".to_string(),
    }
}

/// The uses that the new name makes ambiguous or changes: the first few, and
/// the count.
fn conflict_reasons(
    host: &SessionHost,
    session_root: &Path,
    ready: &Ready,
    (names, ids, placed): (&Names<'_>, &[TableId], &[Target]),
) -> Vec<String> {
    let schema = &ready.workspace.config.schema;
    let Some(conflicts) = new_name_conflicts(ready, names, (ids, placed)) else {
        return vec![format!("`{}` is already the name of a table", names.new)];
    };
    let without_files: Vec<&str> = schema
        .databases()
        .iter()
        .filter(|database| !database.has_files)
        .map(|database| database.display_name.as_str())
        .collect();
    let paths: Vec<PathBuf> = conflicts
        .iter()
        .take(MAX_SHOWN)
        .map(|conflict| conflict.place.path.clone())
        .collect();
    let texts = crate::usage::read_texts(host, session_root, &paths);
    let mut reasons: Vec<String> = conflicts
        .iter()
        .take(MAX_SHOWN)
        .map(|conflict| {
            let line = texts
                .get(&conflict.place.path)
                .map_or(0, |text| line_of(text, conflict.place.start));
            let meaning = conflict_meaning(conflict, &without_files, names.new);
            format!(
                "{}:{line} writes `{}` for `{}`, which {meaning}",
                conflict.place.path.display(),
                conflict.written,
                conflict.resolved,
            )
        })
        .collect();
    if conflicts.len() > MAX_SHOWN {
        reasons.push(format!(
            "and {} more use(s) that `{}` makes ambiguous or changes",
            conflicts.len() - MAX_SHOWN,
            names.new
        ));
    }
    reasons
}

/// The places that the usage rows of the pass say write the name of the
/// object, as the rows keep them.
fn named_places(ready: &Ready, object: &SchemaObject, id: TableId) -> Vec<PlaceUsage> {
    let schema = &ready.workspace.config.schema;
    match object {
        SchemaObject::Table { .. } => ready.index.table_name_places(id),
        SchemaObject::Field { field, .. } => {
            let Some(position) = schema
                .get_by_id(id)
                .and_then(|def| def.fields.iter().position(|f| f.name == fold_atom(field)))
            else {
                return Vec::new();
            };
            let window = Window {
                offset: 0,
                limit: oxabl_pipeline::usage::MAX_NAME_PLACES,
            };
            ready
                .index
                .field_usage(schema, (id, position), window)
                .map(|usage| usage.rows.rows)
                .unwrap_or_default()
                .into_iter()
                .filter(|row| !row.whole_record && !row.written.is_empty())
                .map(|row| row.place)
                .collect()
        }
        _ => Vec::new(),
    }
}

/// The spans of `placed`, by the normal form of their file.
fn spans_by_path(placed: &[Target]) -> HashMap<PathBuf, Vec<Span>> {
    let mut by_path: HashMap<PathBuf, Vec<Span>> = HashMap::new();
    for target in placed {
        if let Some(span) = target.span {
            by_path
                .entry(oxabl_index::search::normalize_lexically(&target.path))
                .or_default()
                .push(span);
        }
    }
    by_path
}

/// Whether one of the spans of `by_path` holds `place`.
fn covered(by_path: &HashMap<PathBuf, Vec<Span>>, place: &PlaceUsage) -> bool {
    let spans = by_path.get(&oxabl_index::search::normalize_lexically(&place.path));
    spans.is_some_and(|spans| {
        spans
            .iter()
            .any(|span| span.start <= place.start && place.end <= span.end)
    })
}

/// The places of [`named_places`] that no edit of the search covers: the search
/// of a unit and the rows come from two analyses, and a name that only the rows
/// hold is a use that the rename would leave (an abbreviation of a table that
/// the model binds to a buffer, say).
fn unplaced_names(
    ready: &Ready,
    names: &Names<'_>,
    ids: &[TableId],
    placed: &[Target],
) -> Vec<PlaceUsage> {
    let by_path = spans_by_path(placed);
    names
        .objects
        .iter()
        .zip(ids)
        .flat_map(|(object, &id)| named_places(ready, object, id))
        .filter(|row| !row.path.as_os_str().is_empty())
        .filter(|row| !covered(&by_path, row))
        .collect()
}

/// One reason for each of the first few of `missing`, and the count of the rest.
fn unplaced_reasons(
    missing: &[PlaceUsage],
    object: &SchemaObject,
    texts: &HashMap<PathBuf, Arc<str>>,
) -> Vec<String> {
    let mut reasons: Vec<String> = missing
        .iter()
        .take(MAX_SHOWN)
        .map(|row| {
            let line = texts
                .get(&row.path)
                .map_or(0, |text| line_of(text, row.start));
            format!(
                "{}:{line} writes the name of the {} and the search of the rename does not \
                 place it: a rename would leave it",
                row.path.display(),
                describe(object)
            )
        })
        .collect();
    if missing.len() > MAX_SHOWN {
        reasons.push(format!(
            "and {} more place(s) that the search of the rename does not place",
            missing.len() - MAX_SHOWN
        ));
    }
    reasons
}

/// The places of dynamic use as lines: the first [`MAX_DYNAMIC`], sorted, each
/// once, and the count of them all.
fn describe_dynamic(
    mut places: Vec<(PathBuf, Option<Span>, String)>,
    texts: &HashMap<PathBuf, Arc<str>>,
) -> (Vec<DynamicUse>, usize) {
    places.sort_by(|a, b| {
        (&a.0, a.1.map(|span| span.start), &a.2).cmp(&(&b.0, b.1.map(|span| span.start), &b.2))
    });
    places.dedup();
    let total = places.len();
    let kept = places
        .into_iter()
        .take(MAX_DYNAMIC)
        .map(|(path, span, what)| {
            let line = span.and_then(|span| {
                texts
                    .get(&path)
                    .map(|text| u32::try_from(line_of(text, span.start)).unwrap_or(u32::MAX))
            });
            DynamicUse { path, line, what }
        })
        .collect();
    (kept, total)
}

/// Whether the schema field has no label of its own, so that a widget shows its
/// name as its label and shows the new name after the rename.
fn label_changes(schema: &Schema, object: &SchemaObject) -> bool {
    let SchemaObject::Field { table, field } = object else {
        return false;
    };
    find_table(schema, table)
        .and_then(|def| def.field(field))
        .is_some_and(|found| {
            found.label.as_deref().is_none_or(str::is_empty)
                && found.column_label.as_deref().is_none_or(str::is_empty)
        })
}
