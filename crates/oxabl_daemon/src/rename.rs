//! Rename the name at a cursor across a workspace. See `docs/design/rename.md`.
//!
//! A rename edits each place that the references search finds, so it is safe
//! only when that list is complete. It is best effort for the files that oxabl
//! knows it cannot read (encrypted source, an include that is encrypted or
//! that no include path holds): it skips them and names them. Any other reason
//! the list can be short, any use that writes the name another way, and any
//! clash of the new name is a refusal that names the reason, and no edit is
//! made. The search is the one of find references ([`crate::references`]),
//! asked with the new name so that each unit checks the clashes in its own
//! scopes.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_pipeline::{HANDLE_GAP, OutlineKind, Span, check_new_name};

mod class;
mod files;
mod program;
mod run_time;
mod schema;

pub use schema::rename_schema_object;

use crate::SessionHost;
use crate::hierarchy::{Member, NoProgress, member_family};
use crate::references::{ReferenceAnswer, ReferenceError, ReferenceQuery, answer_references};

/// How many reasons a refusal lists. A workspace of many units can give the
/// same reason for each.
const MAX_REASONS: usize = 20;

/// What a rename edits: in each file, the byte spans that hold the old name.
#[derive(Debug, Clone, Default)]
pub struct RenameEdits {
    /// Sorted by path, and each list by start, with no overlap.
    pub files: BTreeMap<PathBuf, Vec<Span>>,
    /// The text of each file in `files`, as the spans measure it.
    pub texts: HashMap<PathBuf, Arc<str>>,
    /// The name as declared.
    pub old_name: String,
    /// The workspace files that oxabl knows it cannot read and that the
    /// search skipped, each as `path: reason`. A use of the name there is not
    /// changed.
    pub skipped: Vec<String>,
    /// For a database table or field: the edit of the `.df` files, and what the
    /// rename does not change.
    pub schema: Option<SchemaChange>,
    /// For a class or an interface: its file, and the name the file gets once
    /// the texts are changed.
    pub moved: Option<(PathBuf, PathBuf)>,
    /// The first places that can name the renamed thing at run time and that
    /// the rename does not change: a call with a computed name, or a string.
    pub run_time: Vec<DynamicUse>,
    pub run_time_calls: usize,
    pub run_time_strings: usize,
}

impl RenameEdits {
    /// The warning of the places of `run_time`: how many there are, and each
    /// of the first of them on a line of its own.
    pub fn run_time_warning(&self) -> Option<String> {
        let calls = format!("{} call(s) with a computed name", self.run_time_calls);
        let strings = format!("{} string(s)", self.run_time_strings);
        let what = match (self.run_time_calls, self.run_time_strings) {
            (0, 0) => return None,
            (0, _) => strings,
            (_, 0) => calls,
            _ => format!("{calls} and {strings}"),
        };
        let mut warning = format!(
            "{what} can reach `{}` at run time and are not changed:",
            self.old_name
        );
        for place in &self.run_time {
            let line = place.line.map_or(String::new(), |line| format!(":{line}"));
            let path = place.path.display();
            warning.push_str(&format!("\n  {path}{line}: {}", place.what));
        }
        let total = self.run_time_calls + self.run_time_strings;
        if total > self.run_time.len() {
            let more = total - self.run_time.len();
            warning.push_str(&format!("\n  and {more} more"));
        }
        Some(warning)
    }

    /// Every edit of the rename, by file: the places of `files` take `new_name`
    /// (an abbreviated use gets the whole name), and a `.df` file takes its
    /// own text.
    pub fn changes(&self, new_name: &str) -> BTreeMap<PathBuf, Vec<(Span, String)>> {
        let mut out: BTreeMap<PathBuf, Vec<(Span, String)>> = self
            .files
            .iter()
            .map(|(path, spans)| {
                let edits = spans
                    .iter()
                    .map(|span| (*span, new_name.to_string()))
                    .collect();
                (path.clone(), edits)
            })
            .collect();
        if let Some(schema) = &self.schema {
            for (path, edits) in &schema.df {
                out.insert(path.clone(), edits.clone());
            }
        }
        out
    }
}

/// How the `.df` files change.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DfMode {
    /// One `RENAME` directive, appended to each delta file of
    /// `[workspace.schema].delta` that a changed database has.
    Delta(Vec<PathBuf>),
    /// The `ADD` directives of each file that names the object.
    InPlace,
}

/// A place that can name a database table or field at run time. The rename
/// does not change it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynamicUse {
    pub path: PathBuf,
    /// The line, counted from 1, when the text of the file is known.
    pub line: Option<u32>,
    pub what: String,
}

/// What a table rename does to the dump name of the table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DumpName {
    /// It stays the old name: a `RENAME` directive does not change it, and an
    /// `ADD TABLE` that sets `DUMP-NAME` keeps its line.
    Stays,
    /// The `ADD TABLE` sets none, so the loader takes the table name for it and
    /// the dump name is the new name.
    BecomesNewName,
}

/// What a rename of a database table or field does besides the code.
#[derive(Debug, Clone)]
pub struct SchemaChange {
    /// The edits of the `.df` files: in each, the byte spans of the text that
    /// `texts` of the [`RenameEdits`] holds, and their new text.
    pub df: BTreeMap<PathBuf, Vec<(Span, String)>>,
    pub mode: DfMode,
    /// The places that can name the object at run time, at most 1,000, and how
    /// many there are.
    pub dynamic: Vec<DynamicUse>,
    pub dynamic_total: usize,
    /// Text of the schema that names the object and that the rename leaves: a
    /// validation message, a trigger procedure, an annotation. As
    /// `file:line: text`.
    pub untouched: Vec<String>,
    pub new_name: String,
    /// A table: what becomes of its dump name. `None` for a field.
    pub dump_name: Option<DumpName>,
    /// A field with no label of its own: a widget or a frame shows its name as
    /// its label, so it shows the new name.
    pub label_changes: bool,
}

impl SchemaChange {
    /// What the rename did to the `.df`, in words: the label of the editor
    /// edit and the first line of `oxabl rename`.
    pub fn summary(&self, old_name: &str) -> String {
        let new = &self.new_name;
        let mut text = match &self.mode {
            DfMode::Delta(files) => {
                let files: Vec<String> = files
                    .iter()
                    .map(|path| path.display().to_string())
                    .collect();
                format!(
                    "rename `{old_name}` to `{new}`: appended a RENAME directive to the delta \
                     file {}",
                    files.join(", ")
                )
            }
            DfMode::InPlace => {
                let files: Vec<String> = self
                    .df
                    .keys()
                    .map(|path| path.display().to_string())
                    .collect();
                format!(
                    "rename `{old_name}` to `{new}`: edited the ADD directives in place in {}",
                    files.join(", ")
                )
            }
        };
        match self.dump_name {
            Some(DumpName::Stays) => {
                text.push_str(&format!("; the dump name of the table stays `{old_name}`"));
            }
            Some(DumpName::BecomesNewName) => text.push_str(&format!(
                "; the `ADD TABLE` sets no dump name, so the dump name of the table becomes `{new}`"
            )),
            None => {}
        }
        if self.label_changes {
            text.push_str(&format!(
                "; the field has no label, so a widget shows `{new}` as its label"
            ));
        }
        text
    }

    /// The places of dynamic use as one text: the first three and the count.
    pub fn dynamic_summary(&self) -> Option<String> {
        if self.dynamic_total == 0 {
            return None;
        }
        let first: Vec<String> = self
            .dynamic
            .iter()
            .take(3)
            .map(|place| match place.line {
                Some(line) => format!("{}:{line}", place.path.display()),
                None => place.path.display().to_string(),
            })
            .collect();
        Some(format!(
            "{} place(s) can name it at run time and are not changed, such as {}",
            self.dynamic_total,
            first.join(", ")
        ))
    }
}

/// What a rename asks: the name at byte `offset` of `file`, and the new name.
#[derive(Debug, Clone, Copy)]
pub struct Ask<'a> {
    pub file: &'a Path,
    pub offset: u32,
    /// `None` asks only where the name is and whether it can be renamed.
    pub new_name: Option<&'a str>,
    /// The open `.df` documents, as the editor holds them. A rename of a
    /// database table or field refuses while one holds text that is not saved.
    pub documents: &'a [(PathBuf, Arc<str>)],
}

/// Why a rename was refused: the concise reasons shown to the user, and the
/// full list of workspace files that blocked the rename (each as `path: reason`),
/// for logging when the concise reason only names the first few.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RenameRefusal {
    pub reasons: Vec<String>,
    pub blocking_files: Vec<String>,
}

impl RenameRefusal {
    /// A refusal with no workspace-file blocker list.
    pub fn only(reasons: Vec<String>) -> Self {
        RenameRefusal {
            reasons,
            blocking_files: Vec::new(),
        }
    }
}

/// The file that a rename moves, and where to.
type Move = (PathBuf, PathBuf);

/// The session that a rename reads, and its workspace.
type Held<'a> = (&'a SessionHost, &'a Path);

/// The result of a rename request: the edits, or every reason for a refusal.
pub type Outcome = Result<RenameEdits, RenameRefusal>;

/// The edits that rename the name at byte `offset` of `file` to `new_name`, in
/// the unit `root` of the workspace at `session_root`. With no new name the
/// edits are those of a rename to the same name: they say where the name is and
/// whether it can be renamed.
///
/// Blocks until a workspace pass is current when other files can name it, so
/// callers keep it off the LSP thread. `Err` is a failure of the analysis. A
/// refusal is `Ok(Err(reasons))`.
pub fn rename_at(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    ask: &Ask<'_>,
    cancel: &AtomicBool,
) -> Result<Outcome, ReferenceError> {
    let new_name = ask.new_name;
    if let Some(Err(reason)) = new_name.map(check_new_name) {
        return Ok(Err(RenameRefusal::only(vec![reason])));
    }
    let query = ReferenceQuery::Rename {
        file: ask.file.to_path_buf(),
        offset: ask.offset,
        new_name: new_name.map(str::to_string),
    };
    let mut answer = answer_references(host, session_root, root, &query, cancel)?;
    if let Some(object) = answer.schema.take() {
        if new_name.is_none() {
            // The refusals come with the rename: they need the whole workspace.
            return Ok(Ok(schema_name_at(&object, answer)));
        }
        return rename_schema_object(host, session_root, &object, ask, cancel);
    }
    let member = answer.refusal.is_none()
        && match answer.rename_kind {
            Some(OutlineKind::Method | OutlineKind::Property | OutlineKind::Event) => answer.member,
            Some(OutlineKind::Variable) => answer.data_member,
            _ => false,
        };
    if member {
        // The member and the members it overrides, implements or is overridden
        // by are one name: renaming part of them breaks the rest.
        let family = family_answers(host, session_root, &answer, new_name, cancel)?;
        match family {
            Ok(others) => {
                for other in others {
                    absorb(&mut answer, other);
                }
            }
            Err(reasons) => return Ok(Err(RenameRefusal::only(reasons))),
        }
    }
    let held = (host, session_root);
    let resolved = answer.refusal.is_none();
    let (moved, renamed) = check_subject(held, &mut answer, (member, new_name), cancel)?;
    let run_time = match new_name {
        Some(new_name) => run_time::places(held, &mut answer, renamed, new_name, cancel)?,
        None => run_time::Places::default(),
    };
    if resolved && new_name.is_some() {
        check_places(held, &mut answer, moved.as_ref());
    }
    Ok(judge(&answer).map(|edits| RenameEdits {
        moved,
        run_time: run_time.first,
        run_time_calls: run_time.calls,
        run_time_strings: run_time.strings,
        ..edits
    }))
}

/// The reasons that the kind of the renamed thing adds, the file that the
/// rename moves, and what a computed call can reach.
fn check_subject(
    held: Held<'_>,
    answer: &mut ReferenceAnswer,
    (member, new_name): (bool, Option<&str>),
    cancel: &AtomicBool,
) -> Result<(Option<Move>, Option<run_time::Renamed>), ReferenceError> {
    use run_time::Renamed;
    let resolved = answer.refusal.is_none();
    if let Some(class) = answer.class.clone().filter(|_| resolved) {
        let (moved, statics) = class::check(held, answer, &class, new_name, cancel)?;
        return Ok((moved, Some(Renamed::Class { statics })));
    }
    if let Some(program) = answer.program.clone().filter(|_| resolved) {
        let moved = program::check(held, answer, &program, new_name, cancel)?;
        return Ok((moved, Some(Renamed::Program)));
    }
    let renamed = match answer.rename_kind {
        _ if member => Some(Renamed::Member),
        Some(OutlineKind::Procedure) if resolved => Some(Renamed::Procedure),
        Some(OutlineKind::Function) if resolved => Some(Renamed::Function),
        _ => None,
    };
    Ok((None, renamed))
}

/// The reasons that the places of a rename and the file that it moves give.
fn check_places(held: Held<'_>, answer: &mut ReferenceAnswer, moved: Option<&Move>) {
    let (host, session_root) = held;
    let listed: Vec<&Path> = answer
        .locations
        .iter()
        .map(|at| at.path.as_path())
        .collect();
    let name = answer.name.as_str();
    let unsaved = never_saved(host, session_root, (name, name.len()), &listed);
    answer.hidden.extend(unsaved);
    let written = answer
        .locations
        .iter()
        .chain(&answer.declarations)
        .map(|at| at.path.clone())
        .collect();
    let linked = files::linked_names(held, answer, &written);
    answer.hidden.extend(linked);
    let link = moved.and_then(|(from, _)| files::link_that_moves(from));
    answer.hidden.extend(link);
}

/// Why a buffer that no file holds stops a rename: the search reads the files
/// of the workspace, so it does not list the places of such a buffer. `shortest`
/// is the length of the shortest abbreviation of `name` that counts.
fn never_saved(
    host: &SessionHost,
    session_root: &Path,
    (name, shortest): (&str, usize),
    listed: &[&Path],
) -> Vec<String> {
    let overlay = host
        .with(|sessions| {
            sessions
                .get(session_root)
                .map(|session| session.buffer_overlay())
        })
        .unwrap_or_default();
    let breaks = |c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '-');
    let writes = |word: &str| {
        word.len() >= shortest
            && name
                .get(..word.len())
                .is_some_and(|start| start.eq_ignore_ascii_case(word))
    };
    let mut reasons: Vec<String> = overlay
        .iter()
        .filter(|(path, text)| {
            !path.exists() && !listed.contains(&path.as_path()) && text.split(breaks).any(writes)
        })
        .map(|(path, _)| {
            format!(
                "{} is open in the editor and is not on disk, and writes `{name}`: save it first",
                path.display()
            )
        })
        .collect();
    reasons.sort();
    reasons
}

/// What `prepareRename` of a database table or field needs: the name at the
/// cursor, as the unit wrote it.
fn schema_name_at(
    object: &oxabl_pipeline::schema_document::SchemaObject,
    answer: ReferenceAnswer,
) -> RenameEdits {
    use oxabl_pipeline::schema_document::SchemaObject;
    let old_name = match object.apart().1 {
        SchemaObject::Table { table } => table,
        SchemaObject::Field { field, .. } => field,
        SchemaObject::Index { index, .. } => index,
        SchemaObject::Sequence { sequence } => sequence,
    };
    let mut files: BTreeMap<PathBuf, Vec<Span>> = BTreeMap::new();
    for place in answer.locations {
        if let Some(span) = place.span {
            files.entry(place.path).or_default().push(span);
        }
    }
    RenameEdits {
        files,
        texts: answer.texts,
        old_name,
        ..RenameEdits::default()
    }
}

/// The answers of the other declarations of the member that `first` is about.
fn family_answers(
    host: &SessionHost,
    session_root: &Path,
    first: &ReferenceAnswer,
    new_name: Option<&str>,
    cancel: &AtomicBool,
) -> Result<Result<Vec<ReferenceAnswer>, Vec<String>>, ReferenceError> {
    let Some(declared) = first.declarations.first() else {
        return Ok(Err(vec![format!(
            "oxabl cannot place the declaration of `{}`",
            first.name
        )]));
    };
    if oxabl_workspace::is_include_fragment(&declared.path) {
        return Ok(Err(vec![format!(
            "`{}` is declared in an include file: oxabl does not follow the overrides of a \
             member of a class through an include",
            first.name
        )]));
    }
    let member = Member {
        class_path: &declared.path,
        name: &first.name,
        new_name,
    };
    let family = member_family(host, session_root, &member, cancel, &NoProgress)?;
    if !family.reasons.is_empty() {
        return Ok(Err(family.reasons));
    }
    let mut others = Vec::new();
    for target in family.declarations {
        if first.declarations.contains(&target) {
            continue;
        }
        let Some(span) = target.span else { continue };
        let query = ReferenceQuery::Rename {
            file: target.path.clone(),
            offset: span.start,
            new_name: new_name.map(str::to_string),
        };
        others.push(answer_references(
            host,
            session_root,
            &target.path,
            &query,
            cancel,
        )?);
    }
    Ok(Ok(others))
}

/// Add what `other` finds to `into`: one rename of the whole family.
fn absorb(into: &mut ReferenceAnswer, other: ReferenceAnswer) {
    into.refusal = into.refusal.take().or(other.refusal);
    into.resolved &= other.resolved;
    into.volatile |= other.volatile;
    into.locations.extend(other.locations);
    into.gaps.extend(other.gaps);
    into.hidden.extend(other.hidden);
    into.elsewhere.extend(other.elsewhere);
    into.bound_here.extend(other.bound_here);
    into.blocking_files.extend(other.blocking_files);
    into.skipped_files.extend(other.skipped_files);
    into.dynamic.extend(other.dynamic);
    for (path, text) in other.texts {
        into.texts.entry(path).or_insert(text);
    }
}

/// Turn an answer into edits, or into the reasons it cannot be.
fn judge(answer: &ReferenceAnswer) -> Outcome {
    if let Some(reason) = &answer.refusal {
        return Err(RenameRefusal::only(vec![reason.clone()]));
    }
    if !answer.resolved {
        return Err(RenameRefusal::only(vec![
            "oxabl finds no declaration of the name at the cursor".to_string(),
        ]));
    }
    let mut reasons: Vec<String> = Vec::new();
    if answer.volatile {
        reasons.push(
            "the workspace index is not ready or is out of date: ask again in a moment".to_string(),
        );
    }
    reasons.extend(answer.hidden.iter().cloned());
    // A gap about files that oxabl cannot read is no doubt: the files are
    // skipped and named.
    reasons.extend(
        answer
            .gaps
            .iter()
            .filter(|gap| !gap.unreadable)
            .filter(|gap| !(gap.standing && gap.reason == HANDLE_GAP))
            .map(|gap| gap.reason.clone()),
    );
    let mut files: BTreeMap<PathBuf, Vec<Span>> = BTreeMap::new();
    for target in &answer.locations {
        let Some(span) = target.span else {
            reasons.push(format!(
                "{} names `{}` as a whole file, not by a spelling that a rename can change",
                target.path.display(),
                answer.name
            ));
            continue;
        };
        files.entry(target.path.clone()).or_default().push(span);
    }
    reasons.extend(other_bindings(answer, &files));
    for (path, spans) in &mut files {
        spans.sort_by_key(|span| (span.start, span.end));
        spans.dedup();
        let Some(text) = answer.texts.get(path) else {
            reasons.push(format!("the text of {} could not be read", path.display()));
            continue;
        };
        if let Some(reason) = unclean(path, text, spans, &answer.name) {
            reasons.push(reason);
        }
    }
    if files.is_empty() {
        reasons.push("no place that names it was found".to_string());
    }
    let mut seen = std::collections::HashSet::new();
    reasons.retain(|reason| seen.insert(reason.clone()));
    if !reasons.is_empty() {
        return Err(refusal_of(answer, reasons));
    }
    let texts = files
        .keys()
        .filter_map(|path| Some((path.clone(), answer.texts.get(path)?.clone())))
        .collect();
    Ok(RenameEdits {
        files,
        texts,
        old_name: answer.name.clone(),
        skipped: unique(&answer.skipped_files),
        schema: None,
        moved: None,
        run_time: Vec::new(),
        run_time_calls: 0,
        run_time_strings: 0,
    })
}

/// The code edit of the rename of a database table or field: [`judge`], except
/// that a place may be written by an abbreviation (the edit writes the whole
/// new name there), and that a name with no use in code is still a rename of
/// the `.df`.
fn judge_schema(answer: &ReferenceAnswer) -> Outcome {
    if let Some(reason) = &answer.refusal {
        return Err(RenameRefusal::only(vec![reason.clone()]));
    }
    if !answer.resolved {
        return Err(RenameRefusal::only(vec![
            "oxabl finds no declaration of the name".to_string(),
        ]));
    }
    let mut reasons: Vec<String> = Vec::new();
    if answer.volatile {
        reasons.push(
            "the workspace index is not ready or is out of date: ask again in a moment".to_string(),
        );
    }
    reasons.extend(answer.hidden.iter().cloned());
    reasons.extend(
        answer
            .gaps
            .iter()
            .filter(|gap| !gap.unreadable)
            .filter(|gap| !(gap.standing && gap.reason == HANDLE_GAP))
            .map(|gap| gap.reason.clone()),
    );
    let mut files: BTreeMap<PathBuf, Vec<Span>> = BTreeMap::new();
    for target in &answer.locations {
        let Some(span) = target.span else {
            reasons.push(format!(
                "{} names `{}` as a whole file, not by a spelling that a rename can change",
                target.path.display(),
                answer.name
            ));
            continue;
        };
        files.entry(target.path.clone()).or_default().push(span);
    }
    reasons.extend(other_bindings(answer, &files));
    for (path, spans) in &mut files {
        spans.sort_by_key(|span| (span.start, span.end));
        spans.dedup();
        let Some(text) = answer.texts.get(path) else {
            reasons.push(format!("the text of {} could not be read", path.display()));
            continue;
        };
        if let Some(reason) = unclean_schema(path, text, spans, &answer.name) {
            reasons.push(reason);
        }
    }
    let mut seen = std::collections::HashSet::new();
    reasons.retain(|reason| seen.insert(reason.clone()));
    if !reasons.is_empty() {
        return Err(refusal_of(answer, reasons));
    }
    let texts = files
        .keys()
        .filter_map(|path| Some((path.clone(), answer.texts.get(path)?.clone())))
        .collect();
    Ok(RenameEdits {
        files,
        texts,
        old_name: answer.name.clone(),
        skipped: unique(&answer.skipped_files),
        schema: None,
        moved: None,
        run_time: Vec::new(),
        run_time_calls: 0,
        run_time_strings: 0,
    })
}

/// A refusal for `reasons` of the whole rename of a database object, with the
/// blocking files of `answer`.
fn refusal_of_reasons(reasons: Vec<String>, answer: &ReferenceAnswer) -> RenameRefusal {
    refusal_of(answer, reasons)
}

/// Why the spans of one file cannot all be replaced by the new name: a span
/// that is neither the name nor a start of it (an abbreviation of a table or a
/// field is written in full), text that a preprocessor name wrote, or two
/// spans that overlap.
fn unclean_schema(path: &Path, text: &str, spans: &[Span], old: &str) -> Option<String> {
    let mut end = 0;
    for span in spans {
        let held = text.get(span.start as usize..span.end as usize);
        let is_start = held.is_some_and(|held| {
            !held.is_empty()
                && old
                    .as_bytes()
                    .get(..held.len())
                    .is_some_and(|head| head.eq_ignore_ascii_case(held.as_bytes()))
        });
        if !is_start {
            let line = text
                .get(..span.start as usize)
                .map_or(0, |before| before.matches('\n').count() + 1);
            return Some(format!(
                "{}:{line} writes `{}` where the name is `{old}`: text that a preprocessor \
                 name writes cannot be renamed",
                path.display(),
                held.unwrap_or("?")
            ));
        }
        if span.start < end {
            return Some(format!("two places in {} overlap", path.display()));
        }
        end = span.end;
    }
    None
}

/// The refusal for `reasons`: at most [`MAX_REASONS`] of them, and each
/// blocking workspace file once.
fn refusal_of(answer: &ReferenceAnswer, mut reasons: Vec<String>) -> RenameRefusal {
    if reasons.len() > MAX_REASONS {
        let more = reasons.len() - MAX_REASONS;
        reasons.truncate(MAX_REASONS);
        reasons.push(format!("and {more} more reason(s)"));
    }
    RenameRefusal {
        reasons,
        blocking_files: unique(&answer.blocking_files),
    }
}

/// Each entry once, in its first place.
fn unique(entries: &[String]) -> Vec<String> {
    let mut seen = std::collections::HashSet::new();
    entries
        .iter()
        .filter(|entry| seen.insert(*entry))
        .cloned()
        .collect()
}

/// A place that the edit changes and that a unit binds to another declaration,
/// when no search of the rename binds it to the name in that unit: renaming it
/// for the other units would break that unit. One reason for each file, with
/// the count of units and the first of them, so a fan-out of many units that
/// include one file is one line.
fn other_bindings(answer: &ReferenceAnswer, files: &BTreeMap<PathBuf, Vec<Span>>) -> Vec<String> {
    let bound: std::collections::HashSet<(&Path, &Path, Option<Span>)> = answer
        .bound_here
        .iter()
        .map(|b| (b.unit.as_path(), b.place.path.as_path(), b.place.span))
        .collect();
    let mut by_file: BTreeMap<&Path, Vec<String>> = BTreeMap::new();
    for other in &answer.elsewhere {
        let Some(span) = other.place.span else {
            continue;
        };
        let edited = files.get(&other.place.path).is_some_and(|spans| {
            spans
                .iter()
                .any(|edit| edit.start < span.end && span.start < edit.end)
        });
        let key = (
            other.unit.as_path(),
            other.place.path.as_path(),
            other.place.span,
        );
        if edited && !bound.contains(&key) {
            let unit = other.unit.file_name().unwrap_or_default().to_string_lossy();
            let units = by_file.entry(other.place.path.as_path()).or_default();
            if !units.iter().any(|known| *known == *unit) {
                units.push(unit.into_owned());
            }
        }
    }
    by_file
        .into_iter()
        .map(|(path, units)| {
            let first: Vec<&str> = units.iter().take(3).map(String::as_str).collect();
            format!(
                "{} writes `{}` at a place that {} unit(s) bind to another declaration, such \
                 as {}: the rename would break them",
                path.display(),
                answer.name,
                units.len(),
                first.join(", ")
            )
        })
        .collect()
}

/// Why the spans of one file cannot all be replaced: a span that does not hold
/// the whole old name (an abbreviation, a qualified name, text that a
/// preprocessor name wrote), or two spans that overlap.
fn unclean(path: &Path, text: &str, spans: &[Span], old: &str) -> Option<String> {
    let mut end = 0;
    for span in spans {
        let held = text.get(span.start as usize..span.end as usize);
        if !held.is_some_and(|held| held.eq_ignore_ascii_case(old)) {
            let line = text
                .get(..span.start as usize)
                .map_or(0, |before| before.matches('\n').count() + 1);
            return Some(format!(
                "{}:{line} writes `{}` where the name is `{old}`: an abbreviation or text that a \
                 preprocessor name writes cannot be renamed",
                path.display(),
                held.unwrap_or("?")
            ));
        }
        if span.start < end {
            return Some(format!("two places in {} overlap", path.display()));
        }
        end = span.end;
    }
    None
}
