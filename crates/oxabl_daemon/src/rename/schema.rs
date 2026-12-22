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

use oxabl_pipeline::schema_document::{GapSummary, SchemaObject, object_places, parse};
use oxabl_pipeline::usage::{ConflictKind, NewName, PlaceUsage, Window};
use oxabl_pipeline::{Span, Target};
use oxabl_schema::{
    DfEdit, EditError, NameProblem, ObjectKind, ObjectName, ObjectRef, PrintDirective, Schema,
    SchemaNameKind, TableId, Verb, check_schema_name, df_parse_problem, fold_atom, plan_edits,
    print_directive, untouched_names,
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

/// What a rename is about: the object, its name in the schema and the new name.
struct Names<'a> {
    object: &'a SchemaObject,
    old: &'a str,
    new: &'a str,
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
    let Some(old) = declared_name(schema, object) else {
        return Ok(Err(RenameRefusal::only(vec![format!(
            "the schema has no {}: oxabl renames only a table or a field of the configured \
             schema files",
            describe(object)
        )])));
    };
    let names = Names {
        object,
        old: &old,
        new: ask.new_name.unwrap_or(&old),
    };
    if ask.new_name.is_some() {
        let early = name_reasons(schema, &names);
        if !early.is_empty() {
            return Ok(Err(RenameRefusal::only(early)));
        }
    }
    let mut reasons = Vec::new();
    let df = df_side(
        &context,
        session_root,
        (&names, ask.documents),
        &mut reasons,
    );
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
        object: names.object.clone(),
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
        label_changes: label_changes(schema, names.object),
    };
    RenameEdits {
        files: code.files,
        texts: edited,
        old_name: names.old.to_string(),
        skipped: code.skipped,
        schema: Some(change),
    }
}

/// What becomes of the dump name of a renamed table. A `RENAME` directive keeps
/// it. In place, an `ADD TABLE` that sets no `DUMP-NAME` has the table name for
/// it, so the dump name follows the rename.
fn dump_name_of(names: &Names<'_>, df: &DfSide) -> Option<DumpName> {
    if !matches!(names.object, SchemaObject::Table { .. }) {
        return None;
    }
    if matches!(df.mode, DfMode::Delta(_)) || names.old == names.new {
        return Some(DumpName::Stays);
    }
    let sets_none = df.plan.texts.iter().any(|(_, text)| {
        let tree = parse(text);
        object_places(&tree, names.object)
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
            schema.table(table).map(|found| found.display_name.clone())
        }
        SchemaObject::Field { table, field } => schema
            .table(table)?
            .field(field)
            .map(|found| found.display_name.clone()),
        SchemaObject::Index { .. } | SchemaObject::Sequence { .. } => None,
    }
}

/// Why the new name cannot be the name of the object: not a schema name, a
/// word that ABL reserves, or the name of another table (for a table) or of
/// another field of the table (for a field). A change of case alone is a rename.
fn name_reasons(schema: &Schema, names: &Names<'_>) -> Vec<String> {
    let new = names.new;
    let kind = match names.object {
        SchemaObject::Table { .. } => SchemaNameKind::Table,
        _ => SchemaNameKind::Field,
    };
    if let Err(problem) = check_schema_name(kind, new) {
        return vec![problem_text(problem, new)];
    }
    if new.eq_ignore_ascii_case(names.old) {
        return Vec::new();
    }
    let taken = match names.object {
        SchemaObject::Table { .. } => schema
            .table(new)
            .map(|_| format!("`{new}` is already the name of a table")),
        SchemaObject::Field { table, .. } => schema.table(table).and_then(|def| {
            def.field(new)
                .map(|_| format!("`{new}` is already the name of a field of `{table}`"))
        }),
        _ => None,
    };
    taken.into_iter().collect()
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

/// The configured `.df` files, how the rename changes them, and the edits.
fn df_side(
    context: &Context,
    session_root: &Path,
    (names, documents): (&Names<'_>, &[(PathBuf, Arc<str>)]),
    reasons: &mut Vec<String>,
) -> DfSide {
    let texts = read_df_files(context, documents, reasons);
    let mode = df_mode(session_root, &context.pipeline.schema_files, reasons);
    let plan = if reasons.is_empty() {
        plan_df(&texts, names, &mode, reasons)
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

/// How the `.df` is changed: in the delta file that `[workspace.schema].delta`
/// names, or in place.
fn df_mode(session_root: &Path, files: &[PathBuf], reasons: &mut Vec<String>) -> DfMode {
    // A configuration that cannot be read now may name a delta file: editing the
    // base files in place is the mode that the person chose not to use.
    let configured = match oxabl_workspace::WorkspaceConfig::from_path(session_root) {
        Ok(config) => config.workspace.schema.delta,
        Err(error) => {
            reasons.push(format!(
                "oxabl.toml cannot be read ({error}): the rename cannot tell whether \
                 [workspace.schema].delta names a delta file, so it edits nothing"
            ));
            return DfMode::InPlace;
        }
    };
    let Some(delta) = configured.as_ref().and_then(|delta| delta.single()) else {
        return DfMode::InPlace;
    };
    let anchored = if delta.is_absolute() {
        delta.to_path_buf()
    } else {
        session_root.join(delta)
    };
    let canonical = crate::canonical_path(&anchored);
    match files
        .iter()
        .find(|file| crate::canonical_path(file) == canonical)
    {
        Some(file) => DfMode::Delta(file.clone()),
        None => {
            reasons.push(format!(
                "[workspace.schema].delta names {}, which is not one of the schema files: the \
                 delta file must be one of `files`",
                delta.display()
            ));
            DfMode::InPlace
        }
    }
}

/// The edits of the `.df` files.
#[derive(Default)]
struct Plan {
    edits: BTreeMap<PathBuf, Vec<(Span, String)>>,
    /// Text of the schema that names the object and that no edit changes, as
    /// `file:line: text`.
    untouched: Vec<String>,
    texts: Vec<(PathBuf, Arc<str>)>,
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
    texts: &[(PathBuf, Arc<str>)],
    names: &Names<'_>,
    mode: &DfMode,
    reasons: &mut Vec<String>,
) -> Plan {
    let mut plan = Plan::default();
    let mut named_at: Vec<usize> = Vec::new();
    for (at, (path, text)) in texts.iter().enumerate() {
        if object_places(&parse(text), names.object).is_empty() {
            // The file does not name the object, but an expression in it can.
            if let Some(old_ref) = object_ref(names.object, names.old) {
                for place in untouched_names(&parse(text), &old_ref) {
                    left_alone(path, text, &place, names.old, (&mut plan, reasons));
                }
            }
            continue;
        }
        named_at.push(at);
        plan_file((path, text), names, mode, (&mut plan, reasons));
    }
    if let DfMode::Delta(delta) = mode {
        plan_delta(texts, names, (delta, &named_at), (&mut plan, reasons));
    }
    plan.texts = texts.to_vec();
    plan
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
    let (Some(old_ref), Some(new_ref)) = (
        object_ref(names.object, names.old),
        object_ref(names.object, names.new),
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
    (delta, named_at): (&Path, &[usize]),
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
    let Some(position) = texts.iter().position(|(path, _)| path == delta) else {
        return;
    };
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
    let from = match names.object {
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
            plan.edits.insert(delta.to_path_buf(), edits);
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
    let table = names.object.table().unwrap_or_default();
    let mut usage = Usage::default();
    let Some(id) = schema.table_id(&fold_atom(table)) else {
        usage.reasons.push(format!(
            "the last workspace pass read a schema without `{table}`: ask again in a moment"
        ));
        return Ok(usage);
    };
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
        usage
            .reasons
            .extend(conflict_reasons(host, session_root, &ready, (names, table)));
    }
    let named = unplaced_names(&ready, names, id, placed);
    let paths: Vec<PathBuf> = named
        .iter()
        .take(MAX_SHOWN)
        .map(|row| row.path.clone())
        .chain(usage.dynamic.iter().map(|(path, ..)| path.clone()))
        .collect();
    usage.texts = crate::usage::read_texts(host, session_root, &paths);
    usage
        .reasons
        .extend(unplaced_reasons(&named, names.object, &usage.texts));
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

/// The uses that the new name makes ambiguous or changes
/// (`UsageIndex::abbreviation_conflicts`): the first few, and the count.
fn conflict_reasons(
    host: &SessionHost,
    session_root: &Path,
    ready: &Ready,
    (names, table): (&Names<'_>, &str),
) -> Vec<String> {
    let schema = &ready.workspace.config.schema;
    let new = match names.object {
        SchemaObject::Table { .. } => NewName {
            table: names.new.to_string(),
            field: None,
            sequence: false,
        },
        _ => NewName {
            table: table.to_string(),
            field: Some(names.new.to_string()),
            sequence: false,
        },
    };
    let conflicts: Vec<_> = ready
        .index
        .abbreviation_conflicts(schema, &[new])
        .into_iter()
        // A use of the renamed object itself gets the whole new name.
        .filter(|conflict| !conflict.resolved.eq_ignore_ascii_case(names.old))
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
            let meaning = match conflict.kind {
                ConflictKind::Ambiguous => "would be ambiguous: it starts both names".to_string(),
                ConflictKind::Rebinds => format!(
                    "would mean the new name and no longer `{}`",
                    conflict.resolved
                ),
                ConflictKind::Unsure => {
                    "may mean the new name: oxabl cannot tell which".to_string()
                }
                ConflictKind::Breaks => "would mean nothing".to_string(),
            };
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

/// The places of [`named_places`] that no edit of the search covers: the search
/// of a unit and the rows come from two analyses, and a name that only the rows
/// hold is a use that the rename would leave (an abbreviation of a table that
/// the model binds to a buffer, say).
fn unplaced_names(
    ready: &Ready,
    names: &Names<'_>,
    id: TableId,
    placed: &[Target],
) -> Vec<PlaceUsage> {
    let mut by_path: HashMap<PathBuf, Vec<Span>> = HashMap::new();
    for target in placed {
        if let Some(span) = target.span {
            by_path
                .entry(oxabl_index::search::normalize_lexically(&target.path))
                .or_default()
                .push(span);
        }
    }
    named_places(ready, names.object, id)
        .into_iter()
        .filter(|row| !row.path.as_os_str().is_empty())
        .filter(|row| {
            let spans = by_path.get(&oxabl_index::search::normalize_lexically(&row.path));
            !spans.is_some_and(|spans| {
                spans
                    .iter()
                    .any(|span| span.start <= row.start && row.end <= span.end)
            })
        })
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
    schema
        .table(table)
        .and_then(|def| def.field(field))
        .is_some_and(|found| {
            found.label.as_deref().is_none_or(str::is_empty)
                && found.column_label.as_deref().is_none_or(str::is_empty)
        })
}
