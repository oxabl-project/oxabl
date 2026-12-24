//! Find references and the call hierarchy.
//!
//! Both start from what go to definition finds at the cursor
//! ([`Navigation::referent_at`]): a reference is any name whose definition is
//! the same declaration, file or undeclared procedure. One compilation unit
//! answers for itself ([`Navigation::references`],
//! [`Navigation::incoming_calls`], [`Navigation::outgoing_calls`]). Which other
//! units can name the same thing comes from the workspace dependency graph
//! ([`Referent::search`]): the files that `RUN` a program, and the files that
//! name a class or, for a member, a class that can inherit it.
//!
//! An answer that can be short says why in its gaps. It is never shown as a
//! complete answer.

use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet, VecDeque};
use std::path::{Path, PathBuf};

use rustc_hash::FxHashSet;

use oxabl_analyze::ExpandedFile;
use oxabl_ast::Span;
use oxabl_common::VirtualSpan;
use oxabl_index::EdgeKind;
use oxabl_index::calls::{CallKind, CallSite, CallTarget, UnknownCall};
use oxabl_index::search;
use oxabl_lexer::Kind;
use oxabl_schema::{NotKnownReason, SequenceId, TableId};
use oxabl_semantic::{SequenceResolution, Site, SiteTarget, SymbolFlags, TableResolution};
use oxabl_workspace::is_include_fragment;

use crate::navigate::{Key, is_member_kind};
use crate::rename::without_comments;
use crate::schema_document::{SchemaObject, object_sequence, object_table};

mod builtin;
mod words;
use crate::{
    BlockingFile, GraphFileId, Navigation, OutlineKind, OutlineSymbol, ReverseGraph, Subject,
    Target, format_blocking_files,
};
use builtin::BuiltinReferent;

/// What a references or call hierarchy request is about: every declaration,
/// file or undeclared procedure the name at the cursor refers to.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Referent {
    pub(crate) keys: Vec<Key>,
    /// The name as declared, or the file name of a program.
    pub name: String,
    /// Where other files can name it. Empty when only the analysed unit can.
    pub reach: Vec<Reach>,
    /// What the unit that found it knows the search will miss.
    pub gaps: Vec<Gap>,
    /// Whether every use writes the name in full: a variable, a routine or a
    /// member, not a program path, a class name or a field or table name
    /// (which can be abbreviated).
    whole_name: bool,
    /// Set when the referent is a built-in type or member of the catalog. It has no key, no
    /// reach and no declaration: the workspace pass finds the files that use it.
    builtin: Option<BuiltinReferent>,
    /// Whether each unit that the search analyses judges every word that spells
    /// the name, as a rename of a class does. A reference that does not resolve
    /// in one of them is then no gap of the whole search.
    pub(crate) judged_by_word: bool,
}

/// Why an answer can miss something.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Gap {
    pub reason: String,
    /// True for a gap that every request in the workspace has (the state of
    /// the index, a limit of the analysis), false for one of this referent.
    pub standing: bool,
    /// True for a gap that is only about files that oxabl knows it cannot
    /// read ([`crate::BlockingFile::unreadable`]). Find references shows it as
    /// any other gap; a rename skips those files and names them.
    pub unreadable: bool,
    /// Set for a gap that one unit gives, so [`fold_gaps`] can join the gaps
    /// of many units into one.
    fold: Option<Fold>,
}

impl Gap {
    /// Whether this says that names spelled like the referent did not resolve.
    pub(crate) fn is_unresolved_name(&self) -> bool {
        self.fold
            .as_ref()
            .is_some_and(|fold| matches!(fold.kind, FoldKind::Unresolved(_)))
    }
}

/// What a unit gap says, and in which file, for [`fold_gaps`].
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Fold {
    kind: FoldKind,
    /// The name of the file, for the text.
    file: String,
    /// What tells the files apart: one file in several units is one.
    path: PathBuf,
    count: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum FoldKind {
    ParseErrors,
    Unmodelled(String),
    Unresolved(String),
    Unplaced(String),
    /// Places whose name several databases can mean.
    Uncertain(String),
    /// A reason of a rename that each unit gives, with the same words.
    InUnit(String),
}

impl Gap {
    /// A gap of this referent or answer.
    pub fn of_referent(reason: String) -> Gap {
        Gap {
            reason,
            standing: false,
            unreadable: false,
            fold: None,
        }
    }

    /// A gap that every request in the workspace has.
    pub fn standing(reason: String) -> Gap {
        Gap {
            reason,
            standing: true,
            unreadable: false,
            fold: None,
        }
    }

    /// A gap that every request in the workspace has, about files that oxabl
    /// knows it cannot read ([`Gap::unreadable`]).
    pub fn unreadable(reason: String) -> Gap {
        Gap {
            reason,
            standing: true,
            unreadable: true,
            fold: None,
        }
    }

    /// A reason that the unit `path` gives for a rename: units that give the
    /// same words are one reason that counts them.
    pub fn in_unit(reason: String, path: PathBuf) -> Gap {
        Gap::of_file(FoldKind::InUnit(reason), path, 1)
    }

    /// A gap of one file. `count` is how many names or places the file has.
    fn of_file(kind: FoldKind, path: PathBuf, count: usize) -> Gap {
        let fold = Fold {
            kind,
            file: file_name(&path),
            path,
            count,
        };
        Gap {
            reason: fold.reason(std::slice::from_ref(&fold.path)),
            standing: false,
            unreadable: false,
            fold: Some(fold),
        }
    }
}

impl Fold {
    /// The text for this gap when it covers `paths`; the first file is the
    /// example.
    fn reason(&self, paths: &[PathBuf]) -> String {
        let (file, count) = (&self.file, self.count);
        let files = paths.len();
        if let FoldKind::InUnit(reason) = &self.kind {
            if files == 1 {
                return format!("{reason} (in {file})");
            }
            let first: Vec<String> = paths.iter().take(3).map(|p| file_name(p)).collect();
            return format!("{reason} (in {files} units, such as {})", first.join(", "));
        }
        match (&self.kind, files) {
            (FoldKind::ParseErrors, 1) => {
                format!("{file} has parse errors: uses in the damaged statements can be missed")
            }
            (FoldKind::ParseErrors, _) => format!(
                "{files} file(s) have parse errors, such as {file}: uses in the damaged \
                 statements can be missed"
            ),
            (FoldKind::Unmodelled(name), 1) => format!(
                "`{name}` is named in a statement of {file} that oxabl does not model: uses \
                 there can be missed"
            ),
            (FoldKind::Unmodelled(name), _) => format!(
                "`{name}` is named in a statement that oxabl does not model in {files} \
                 file(s), such as {file}: uses there can be missed"
            ),
            (FoldKind::Unresolved(name), 1) => format!(
                "{count} name(s) `{name}` in {file} did not resolve, and any of them can mean it"
            ),
            (FoldKind::Unresolved(name), _) => format!(
                "{count} name(s) `{name}` in {files} file(s), such as {file}, did not \
                 resolve, and any of them can mean it"
            ),
            (FoldKind::Unplaced(name), 1) => format!(
                "{count} place(s) in {file} that name `{name}` come from text no file writes"
            ),
            (FoldKind::Unplaced(name), _) => format!(
                "{count} place(s) in {files} file(s), such as {file}, that name `{name}` \
                 come from text no file writes"
            ),
            (FoldKind::Uncertain(name), 1) => format!(
                "{count} place(s) in {file} can mean `{name}` of another database: they are \
                 not certain"
            ),
            (FoldKind::Uncertain(name), _) => format!(
                "{count} place(s) in {files} file(s), such as {file}, can mean `{name}` of \
                 another database: they are not certain"
            ),
            (FoldKind::InUnit(_), _) => String::new(),
        }
    }
}

/// Join the gaps that many units give for one thing into one gap that counts
/// the files and names one, so the text of an answer does not grow with the
/// number of files. Other gaps stay as they are.
pub fn fold_gaps(gaps: Vec<Gap>) -> Vec<Gap> {
    let mut out: Vec<Gap> = Vec::new();
    let mut folded: Vec<(usize, Fold, Vec<PathBuf>)> = Vec::new();
    for gap in gaps {
        let Some(fold) = &gap.fold else {
            out.push(gap);
            continue;
        };
        let unreadable = gap.unreadable;
        match folded
            .iter_mut()
            .find(|(at, held, _)| held.kind == fold.kind && out[*at].unreadable == unreadable)
        {
            Some((_, held, files)) => {
                if !files.contains(&fold.path) {
                    held.count += fold.count;
                    files.push(fold.path.clone());
                }
            }
            None => {
                folded.push((out.len(), fold.clone(), vec![fold.path.clone()]));
                out.push(gap);
            }
        }
    }
    for (at, fold, files) in folded {
        out[at] = Gap {
            reason: fold.reason(&files),
            standing: false,
            unreadable: out[at].unreadable,
            fold: None,
        };
    }
    out
}

/// The places of a unit that spell the referent's name and that the unit binds
/// to another declaration, and those that it binds to the referent (both only
/// when a rename asked for them).
fn bindings_of(
    memo: &mut ReferenceMemo,
    occurrences: &[Occurrence],
    root: &Path,
) -> (Vec<OtherBinding>, Vec<OtherBinding>) {
    let in_unit = |place: Target| OtherBinding {
        place,
        unit: root.to_path_buf(),
    };
    let elsewhere = std::mem::take(&mut memo.elsewhere)
        .into_iter()
        .map(in_unit)
        .collect();
    let bound_here = if memo.track_elsewhere {
        occurrences
            .iter()
            .map(|occurrence| in_unit(occurrence.place.clone()))
            .collect()
    } else {
        Vec::new()
    };
    (elsewhere, bound_here)
}

/// The standing gap of every routine: calls through a handle that a file gets
/// from elsewhere are not followed. A rename does not refuse on it, because it
/// refuses on the named calls of that kind that the index records
/// ([`oxabl_index::calls::DynamicCalls::unfollowed_names`]).
pub const HANDLE_GAP: &str = "a RUN ... IN a handle that a file gets from elsewhere (a parameter, a shared variable, SESSION) is not followed";

// What a count shows when a call that no search follows can reach the referent.
const HANDLE_SHORT: &str = "a call through a handle can call it";
const SUPER_SHORT: &str = "a super procedure can supply it";
const STRING_SHORT: &str = "a string that is its name can run it";
const EVENT_SHORT: &str = "a computed event or callback name can run it";
const DYNAMIC_FUNCTION_SHORT: &str = "a DYNAMIC-FUNCTION can call it";
const RUN_VALUE_SHORT: &str = "a RUN VALUE can run it";
const RCODE_SHORT: &str = "a RUN of r-code can run it";
const DYNAMIC_NEW_SHORT: &str = "a DYNAMIC-NEW can create it";
const DYNAMIC_INVOKE_CLASS_SHORT: &str = "a DYNAMIC-INVOKE can name it";
const DYNAMIC_INVOKE_SHORT: &str = "a DYNAMIC-INVOKE can call it";
const DYNAMIC_PROPERTY_SHORT: &str = "a DYNAMIC-PROPERTY can name it";
const SUBSCRIBE_SHORT: &str = "a class event Subscribe can call it";
const REFLECTION_SHORT: &str = "a class reflection call can reach it";
/// The count that each referent gets when a file of the workspace can hide a
/// call of it. A report of many referents says it once instead.
pub const UNKNOWN_FILE_SHORT: &str = "a file oxabl cannot read can reach it";

/// Whether a `RUN` of the workspace names r-code that can be the compiled
/// `program`. Only the stem is compared: the runtime finds r-code on the
/// PROPATH, which the search does not read.
fn runs_rcode(dynamic: &oxabl_index::calls::DynamicCalls, program: &Path) -> bool {
    program
        .file_stem()
        .and_then(|stem| stem.to_str())
        .is_some_and(|stem| dynamic.runs_rcode_of(stem))
}

/// Which other files can name a referent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reach {
    /// A program: the files that `RUN` it.
    Program(PathBuf),
    /// An internal procedure or user-defined function of a program: the files
    /// that `RUN` the program, through a handle it sets.
    Routine { program: PathBuf, procedure: bool },
    /// A class: the files that name it.
    Class(PathBuf),
    /// A member of a class: the files that name the class or a class that
    /// names it, which can inherit the member.
    Member { class: PathBuf },
    /// A declaration in an include file: each unit that expands the include,
    /// and for a routine or a member, the files that reach it there.
    Included { include: PathBuf, kind: OutlineKind },
    /// A database table or one of its fields: the files that read the table.
    Table(String),
    /// A database sequence: the files that read it by name, and the files that
    /// call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` with a computed
    /// name.
    Sequence(String),
}

/// One place that names a referent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Occurrence {
    /// The bytes of the name, in the file that writes it.
    pub place: Target,
    /// Whether this is a declaration of the referent rather than a use.
    pub declaration: bool,
    /// For a database table or field: whether the text names it by a proper
    /// prefix of its name (`customer.CustNa` for `CustName`). False for every
    /// other referent.
    pub abbreviated: bool,
    /// Whether the statement changes what the name stands for: an assignment
    /// target, a record it creates, changes or deletes.
    pub write: bool,
    /// With two or more databases: whether the name can also mean an object of
    /// another one, so the place is not certain.
    pub uncertain: bool,
    pub(crate) expanded: VirtualSpan,
}

/// Whether the last `.` segment of `text`, with no subscript, is a proper
/// prefix of `name`, ASCII case ignored.
pub(crate) fn is_abbreviation(text: &str, name: &str) -> bool {
    let text = text.trim();
    let text = text.split('[').next().unwrap_or(text);
    let written = text.rsplit('.').next().unwrap_or(text);
    written.len() < name.len()
        && !written.is_empty()
        && name
            .as_bytes()
            .get(..written.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(written.as_bytes()))
}

/// Where the last part of the dotted name `text` (`table.field`, `db.table`)
/// starts, and its length, when that part is `name` in full or a proper prefix
/// of it, ASCII case ignored. The parts before it are qualifiers, whatever they
/// spell. `None` for any other text, a call or a member access among them, and
/// for a `name` that is qualified itself (a class of a package).
fn last_segment(text: &str, name: &str) -> Option<(u32, u32)> {
    if name.contains('.') || text.contains([':', '(', '[', ' ']) {
        return None;
    }
    let at = text.rfind('.')? + 1;
    let written = &text[at..];
    let names_it =
        written.eq_ignore_ascii_case(name) || (!written.is_empty() && is_abbreviation(text, name));
    names_it.then(|| Some((u32::try_from(at).ok()?, u32::try_from(written.len()).ok()?)))?
}

/// Where an expression writes `name`. Outside parentheses and brackets a
/// member access ends in its member, so the last `:name` there is the one
/// (`o:name:name(o:name)`), else the first `name` there (`NEW name(o:name)`).
/// A name that stands only inside them is the first after a colon, or the first.
fn name_in(text: &str, name: &str) -> Option<usize> {
    let bytes = text.as_bytes();
    let word = |at: usize| {
        bytes.get(at).is_some_and(|b| {
            b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'#' | b'$' | b'%' | b'&')
        })
    };
    let (mut depth, mut quote) = (0u32, None);
    let (mut member, mut outer, mut inner_member, mut inner) = (None, None, None, None);
    for (at, byte) in bytes.iter().enumerate() {
        match (quote, byte) {
            (Some(open), _) if *byte == open => quote = None,
            (None, b'"' | b'\'') => quote = Some(*byte),
            (None, b'(' | b'[') => depth += 1,
            (None, b')' | b']') => depth = depth.saturating_sub(1),
            _ => {}
        }
        let whole = text
            .get(at..at + name.len())
            .is_some_and(|found| found.eq_ignore_ascii_case(name))
            && (at == 0 || !word(at - 1))
            && !word(at + name.len());
        if !whole {
            continue;
        }
        let after_colon = at > 0 && bytes[at - 1] == b':';
        if depth > 0 {
            inner.get_or_insert(at);
            if after_colon {
                inner_member.get_or_insert(at);
            }
        } else {
            outer.get_or_insert(at);
            if after_colon {
                member = Some(at);
            }
        }
    }
    member.or(outer).or(inner_member).or(inner)
}

/// The references one unit holds.
#[derive(Debug, Clone, Default)]
pub struct UnitReferences {
    pub occurrences: Vec<Occurrence>,
    /// What this unit's answer can miss.
    pub gaps: Vec<Gap>,
    /// Calls of a routine of the referent's name that go through a handle, a
    /// super procedure or an object whose class is not known. Any of them can
    /// call the referent.
    pub unresolved_calls: usize,
    /// For a rename: the places of this unit that spell the name and that the
    /// unit binds to another declaration. An include that two units share can
    /// be one of them in a unit that declares its own name.
    pub elsewhere: Vec<OtherBinding>,
    /// For a rename: the places of this unit that it binds to the referent.
    pub bound_here: Vec<OtherBinding>,
    /// For the rename of a database table or field: the places that can name
    /// it at run time. The rename does not change them.
    pub dynamic: Vec<DynamicUse>,
}

/// A place that can name a database table or field at run time, and why it can.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynamicUse {
    pub place: Target,
    pub what: String,
}

/// A place that is written like the referent and that its unit binds to
/// another declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OtherBinding {
    pub place: Target,
    /// The file of the unit.
    pub unit: PathBuf,
}

/// What an item of the call hierarchy is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CallItemKind {
    Program,
    Class,
    Procedure,
    Function,
    Method,
    Constructor,
    Destructor,
    Property,
    /// An `ON` trigger block.
    Trigger,
    /// A routine of a shared library (`PROCEDURE p EXTERNAL`).
    External,
    /// A call whose target oxabl does not know.
    Unresolved,
    /// A resolved target that is none of the above.
    Other,
}

/// One item of the call hierarchy: a routine, a program, or a call that does
/// not resolve.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallItem {
    pub name: String,
    pub kind: CallItemKind,
    pub detail: Option<String>,
    /// The file that writes the item.
    pub path: PathBuf,
    /// The whole item, in the bytes of `path`.
    pub span: Span,
    /// The name, in the bytes of `path`.
    pub selection: Span,
    /// The compilation unit analysed for the item's own calls: the program or
    /// class file, or for a routine written in an include, the unit it was
    /// found in.
    pub root: PathBuf,
    /// False for an internal procedure of a program whose text does not
    /// declare it. The item then stands at the start of the program.
    pub declared: bool,
    /// Why the item stands for a call oxabl cannot resolve. Such an item has
    /// no calls of its own.
    pub unresolved: Option<String>,
}

/// A caller of a call hierarchy item, and where it calls it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncomingCall {
    pub from: CallItem,
    /// In the bytes of `from.path`.
    pub spans: Vec<Span>,
}

/// A callee of a call hierarchy item, and where the item calls it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OutgoingCall {
    pub to: CallItem,
    /// In the bytes of the caller's file.
    pub spans: Vec<Span>,
}

/// The callers one unit holds.
#[derive(Debug, Clone, Default)]
pub struct UnitIncoming {
    pub calls: Vec<IncomingCall>,
    /// What this unit's answer can miss.
    pub gaps: Vec<Gap>,
    /// As [`UnitReferences::unresolved_calls`].
    pub unresolved_calls: usize,
}

/// The calls of one item.
#[derive(Debug, Clone, Default)]
pub struct Outgoing {
    pub calls: Vec<OutgoingCall>,
    /// The unit has more calls than
    /// [`MAX_SITES`](oxabl_index::calls::MAX_SITES): the rest are not listed.
    pub truncated: bool,
    /// What else the answer can miss.
    pub gaps: Vec<Gap>,
}

/// The other files that can name a referent, and why that list can be short.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Search {
    /// Root files to analyse, sorted, without the unit that asked.
    pub units: Vec<PathBuf>,
    /// Why the answer can miss a reference. Empty when it cannot.
    pub gaps: Vec<Gap>,
    /// Calls of the workspace that no search follows and that can reach the
    /// referent, as the short text a count of it shows. A count is not exact
    /// while this is not empty. Find references does not show them: it lists
    /// the places and does not claim a number.
    pub counts: Vec<String>,
    /// What can reach the referent and that no search follows, as a rename
    /// must count it: a rename that left such a place unchanged would break
    /// it. Wider than [`counts`](Self::counts) for a routine.
    pub hidden: Vec<String>,
    /// Workspace files that can hide a dependency edge of this search, in full,
    /// formatted as `<path>: <reason>` for logging when the concise summary is
    /// truncated. Files that oxabl knows it cannot read are in
    /// [`skipped`](Self::skipped) instead.
    pub blocking_files: Vec<String>,
    /// Workspace files that oxabl knows it cannot read and that can hide a
    /// dependency edge of this search, in full, formatted as `<path>:
    /// <reason>`. A rename skips them and names them.
    pub skipped: Vec<String>,
}

impl Referent {
    /// The referent of a table or a field of `schema`, for a search that
    /// starts in a `.df` document and not in a unit. It is the key that go to
    /// definition gives a use of the object in code, so a unit that binds a use
    /// to the declaration is a place of it. `None` for an index (no use in code
    /// resolves to a key of its own), for a name the schema does not have, and
    /// for a table of the built-in metaschema.
    #[must_use]
    pub fn of_schema(schema: &oxabl_schema::Schema, object: &SchemaObject) -> Option<Referent> {
        let (table, field) = match object {
            SchemaObject::Table { table } => (table, None),
            SchemaObject::Field { table, field } => (table, Some(field)),
            SchemaObject::Sequence { sequence } => {
                let id = object_sequence(schema, sequence)?;
                let (path, found) = schema.sequence_source_by_id(id)?;
                return Some(Referent {
                    keys: vec![Key::At(Target {
                        path: path.to_path_buf(),
                        span: Some(found.source.span),
                    })],
                    name: found.display_name.clone(),
                    reach: vec![Reach::Sequence(
                        schema.qualified_sequence_key(id).to_string(),
                    )],
                    gaps: Vec::new(),
                    whole_name: true,
                    builtin: None,
                    judged_by_word: false,
                });
            }
            SchemaObject::Index { .. } => return None,
        };
        let id = object_table(schema, table)?;
        let (path, def) = schema.table_source(id)?;
        let (name, span) = match field {
            None => (def.name.to_string(), def.source.span),
            Some(field) => {
                let found = def.field(field)?;
                (found.name.to_string(), found.source.span)
            }
        };
        Some(Referent {
            keys: vec![Key::At(Target {
                path: path.to_path_buf(),
                span: Some(span),
            })],
            name,
            reach: vec![Reach::Table(schema.qualified_key(id).to_string())],
            gaps: Vec::new(),
            whole_name: false,
            builtin: None,
            judged_by_word: false,
        })
    }

    /// [`of_schema`](Self::of_schema) for the objects of one name in the
    /// databases of one document: one referent that reaches the readers of
    /// each. `None` when no object gives one.
    #[must_use]
    pub fn of_schema_objects(
        schema: &oxabl_schema::Schema,
        objects: &[SchemaObject],
    ) -> Option<Referent> {
        let mut found = objects
            .iter()
            .filter_map(|object| Referent::of_schema(schema, object));
        let mut referent = found.next()?;
        for other in found {
            for key in other.keys {
                if !referent.keys.contains(&key) {
                    referent.keys.push(key);
                }
            }
            for reach in other.reach {
                if !referent.reach.contains(&reach) {
                    referent.reach.push(reach);
                }
            }
        }
        Some(referent)
    }

    /// The table or field of `schema` that the referent stands for: the
    /// inverse of [`of_schema`](Self::of_schema), in the first database that
    /// the referent reaches. `None` for any other referent.
    #[must_use]
    pub fn schema_object(&self, schema: &oxabl_schema::Schema) -> Option<SchemaObject> {
        let table = self.reach.iter().find_map(|reach| match reach {
            Reach::Table(table) => Some(table),
            _ => None,
        })?;
        let id = object_table(schema, table)?;
        let (path, def) = schema.table_source(id)?;
        let declared = self.keys.iter().find_map(|key| match key {
            Key::At(target) if target.path == path => target.span,
            _ => None,
        })?;
        let table = schema.qualified_name(id).to_string();
        if def.source.span == declared {
            return Some(SchemaObject::Table { table });
        }
        let field = def
            .fields
            .iter()
            .find(|field| field.source.span == declared)?;
        Some(SchemaObject::Field {
            table,
            field: field.display_name.clone(),
        })
    }

    /// Whether the referent is a member of a class (or of an interface): a
    /// method or a property that a class can override or implement.
    pub fn is_member(&self) -> bool {
        self.reach.iter().any(|reach| match reach {
            Reach::Member { .. } => true,
            Reach::Included { kind, .. } => is_member_kind(*kind),
            _ => false,
        })
    }

    /// Whether a class file declares the referent as a direct member, so not
    /// through an include.
    pub fn is_class_member(&self) -> bool {
        self.reach
            .iter()
            .any(|reach| matches!(reach, Reach::Member { .. }))
    }

    /// Whether only the analysed unit can name it.
    pub fn is_local(&self) -> bool {
        self.reach.is_empty() && self.builtin.is_none()
    }

    /// The declarations of the referent, each at its name.
    pub fn declarations(&self) -> Vec<Target> {
        self.keys
            .iter()
            .filter_map(|key| match key {
                Key::At(target) if target.span.is_some() => Some(target.clone()),
                _ => None,
            })
            .collect()
    }

    /// The units other than `origin` that can name the referent, by the
    /// workspace dependency graph, at most `limit` of them. The units that
    /// declare it come first, so a cut at `limit` keeps them.
    pub fn search(&self, graph: &ReverseGraph, origin: &Path, limit: usize) -> Search {
        self.search_in(graph, origin, None, limit)
    }

    /// [`search`](Self::search), displaying blocking workspace file paths
    /// relative to `workspace_root` when given.
    pub fn search_in(
        &self,
        graph: &ReverseGraph,
        origin: &Path,
        workspace_root: Option<&Path>,
        limit: usize,
    ) -> Search {
        let mut memo = SearchMemo::new(workspace_root);
        self.search_with(graph, origin, limit, &mut memo)
    }

    /// [`search_in`](Self::search_in) for one of many referents of one
    /// workspace: `memo` keeps what is the same of all of them.
    pub fn search_with(
        &self,
        graph: &ReverseGraph,
        origin: &Path,
        limit: usize,
        memo: &mut SearchMemo,
    ) -> Search {
        let origin = search::normalize_lexically(origin);
        let origin_id = graph.file_id(&origin);
        let mut own: Vec<PathBuf> = Vec::new();
        // Every unit that the search finds is a file of the graph, so the sets
        // and the final order are by id.
        let mut units: FxHashSet<GraphFileId> = FxHashSet::default();
        let mut unresolved: Vec<GraphFileId> = Vec::new();
        let mut add =
            |subject: &Subject, kinds: &[EdgeKind], units: &mut FxHashSet<GraphFileId>| {
                let mut found = Vec::new();
                for edge in graph.file_edges(subject) {
                    if kinds.contains(&edge.kind) && units.insert(edge.file) {
                        found.push(edge.file);
                    }
                }
                unresolved.extend(graph.unresolved_naming_files(subject, kinds));
                found
            };
        let mut handles = false;
        let dynamic = graph.dynamic_calls();
        let unknown_calls = graph.dynamic_calls_unknown();
        // A rename names a file that oxabl cannot read as skipped, and refuses
        // only on a file that it read and could not follow.
        let unsure_calls = graph.dynamic_calls_unsure();
        // What can reach the referent and that no search follows, once for each
        // text a count shows.
        let mut counts: Vec<String> = Vec::new();
        let mut note = |short: &str| {
            if !counts.iter().any(|known| known == short) {
                counts.push(short.to_string());
            }
        };
        let mut hidden: Vec<String> = Vec::new();
        let mut hide = |short: &str| {
            if !hidden.iter().any(|known| known == short) {
                hidden.push(short.to_string());
            }
        };
        let mut queue: VecDeque<Reach> = self.reach.iter().cloned().collect();
        let mut done: Vec<Reach> = Vec::new();
        while let Some(reach) = queue.pop_front() {
            if done.contains(&reach) {
                continue;
            }
            done.push(reach.clone());
            // The declaring file can name it too: a recursive call, a local one.
            if let Reach::Program(file)
            | Reach::Routine { program: file, .. }
            | Reach::Class(file)
            | Reach::Member { class: file } = &reach
            {
                let file = search::normalize_lexically(file);
                if !own.contains(&file) {
                    own.push(file);
                }
            }
            match reach {
                Reach::Program(program) => {
                    if dynamic.run_value {
                        note(RUN_VALUE_SHORT);
                    }
                    if runs_rcode(dynamic, &program) {
                        note(RCODE_SHORT);
                    }
                    if unknown_calls {
                        note(UNKNOWN_FILE_SHORT);
                    }
                    add(
                        &Subject::file(&program),
                        &[EdgeKind::ProgramReference],
                        &mut units,
                    );
                }
                Reach::Routine { program, procedure } => {
                    handles = true;
                    // Each call that no search follows and that can reach the
                    // name: the lens shows the short text. A rename refuses
                    // with the long one. A call with a computed name and a
                    // string have none: a rename only warns of them.
                    let mut reached_by: Vec<(&str, Option<String>)> = Vec::new();
                    let mut by = |short, long: &str| {
                        reached_by.push((short, Some(long.to_string())));
                    };
                    if runs_rcode(dynamic, &program) {
                        by(
                            RCODE_SHORT,
                            "a RUN of r-code can run the program, and a handle that it sets \
                             can call the routine",
                        );
                    }
                    if dynamic.unfollowed_names(&self.name) {
                        by(
                            HANDLE_SHORT,
                            "a call through a handle that oxabl cannot follow, or a super \
                             procedure, can call it (rule `unfollowed-handle-call`)",
                        );
                    }
                    if dynamic.supplied_by_super(&self.name, &program) {
                        by(
                            SUPER_SHORT,
                            "a program runs `RUN` of this name with no declaration or through \
                             the handle of another program, and the workspace adds a super \
                             procedure, which can supply the routine (rule `super-procedure`)",
                        );
                    }
                    // A string that is the name: a callback, an event statement
                    // (`SUBSCRIBE`, `PUBLISH`, `RUN-PROCEDURE`), a
                    // `DYNAMIC-FUNCTION` or a computed `RUN` reads it as a
                    // routine name.
                    if dynamic.string_names(&self.name) || dynamic.names_event_string(&self.name) {
                        reached_by.push((STRING_SHORT, None));
                    }
                    if dynamic.run_value {
                        reached_by.push((RUN_VALUE_SHORT, None));
                    }
                    // It calls functions only.
                    if !procedure && dynamic.dynamic_function_computed {
                        reached_by.push((DYNAMIC_FUNCTION_SHORT, None));
                    }
                    if dynamic.event_computed {
                        reached_by.push((EVENT_SHORT, None));
                    }
                    for (short, long) in reached_by {
                        note(short);
                        if let Some(long) = long {
                            hide(&long);
                        }
                    }
                    if unknown_calls {
                        note(UNKNOWN_FILE_SHORT);
                    }
                    if unsure_calls {
                        hide(UNKNOWN_FILE_SHORT);
                    }
                    add(
                        &Subject::file(&program),
                        &[EdgeKind::ProgramReference],
                        &mut units,
                    );
                }
                Reach::Class(class) => {
                    if dynamic.dynamic_new {
                        note(DYNAMIC_NEW_SHORT);
                    }
                    if dynamic.dynamic_invoke {
                        note(DYNAMIC_INVOKE_CLASS_SHORT);
                    }
                    if dynamic.dynamic_property {
                        note(DYNAMIC_PROPERTY_SHORT);
                    }
                    if dynamic.reflection {
                        note(REFLECTION_SHORT);
                    }
                    if unknown_calls {
                        note(UNKNOWN_FILE_SHORT);
                    }
                    add(
                        &Subject::file(&class),
                        &[EdgeKind::ClassReference],
                        &mut units,
                    );
                }
                Reach::Member { class } => {
                    if dynamic.subscribes(&self.name) {
                        note(SUBSCRIBE_SHORT);
                    }
                    if dynamic.dynamic_invoke {
                        note(DYNAMIC_INVOKE_SHORT);
                    }
                    if dynamic.dynamic_property {
                        note(DYNAMIC_PROPERTY_SHORT);
                    }
                    if dynamic.member_reflection {
                        note(REFLECTION_SHORT);
                    }
                    if unknown_calls {
                        note(UNKNOWN_FILE_SHORT);
                    }
                    // A class that names the class can inherit the member, and
                    // so can a class that names that one.
                    let mut seen = FxHashSet::default();
                    let root_class = search::normalize_lexically(&class);
                    seen.insert(root_class.clone());
                    let mut classes = VecDeque::from([root_class]);
                    while let Some(class) = classes.pop_front() {
                        let found = add(
                            &Subject::file(&class),
                            &[EdgeKind::ClassReference],
                            &mut units,
                        );
                        for file in found {
                            let file = graph.file_path(file);
                            if is_class_file(file) && seen.insert(file.to_path_buf()) {
                                classes.push_back(file.to_path_buf());
                            }
                        }
                    }
                }
                Reach::Included { include, kind } => {
                    let includers = add(
                        &Subject::file(&include),
                        &[EdgeKind::DirectInclude, EdgeKind::TransitiveInclude],
                        &mut units,
                    );
                    // A routine or member written in the include is the
                    // includer's own: search where the includer's are found.
                    for includer in includers {
                        let includer = graph.file_path(includer).to_path_buf();
                        let derived = match kind {
                            OutlineKind::Procedure | OutlineKind::Function
                                if !is_class_file(&includer) =>
                            {
                                Some(Reach::Routine {
                                    program: includer,
                                    procedure: kind == OutlineKind::Procedure,
                                })
                            }
                            kind if is_member_kind(kind) && is_class_file(&includer) => {
                                Some(Reach::Member { class: includer })
                            }
                            _ => None,
                        };
                        queue.extend(derived);
                    }
                }
                Reach::Table(table) => {
                    add(
                        &Subject::table(&table),
                        &[EdgeKind::SchemaTable],
                        &mut units,
                    );
                    // With two or more databases, the table of `db.table`: a
                    // name can mean more tables than an edge lists.
                    if table.contains('.') {
                        add(&Subject::any_table(), &[EdgeKind::SchemaTable], &mut units);
                    }
                }
                Reach::Sequence(sequence) => {
                    add(
                        &Subject::sequence(&sequence),
                        &[EdgeKind::SchemaSequence],
                        &mut units,
                    );
                    // A file that calls `DYNAMIC-NEXT-VALUE` is searched: a
                    // literal name there is a use, and a computed one is a gap
                    // that the unit reports (`computed_sequence_call`).
                    add(
                        &Subject::any_sequence(),
                        &[EdgeKind::SchemaSequence],
                        &mut units,
                    );
                }
            }
        }
        let mut ordered: Vec<PathBuf> = own
            .into_iter()
            .filter(|file| !is_include_fragment(file) && *file != origin)
            .collect();
        let first: FxHashSet<GraphFileId> = ordered
            .iter()
            .filter_map(|file| graph.file_id(file))
            .collect();
        let mut rest: Vec<GraphFileId> = units
            .into_iter()
            .filter(|unit| Some(*unit) != origin_id && !first.contains(unit))
            .collect();
        // The order of the ids is the order of the paths.
        rest.sort_unstable();
        if self.judged_by_word {
            let searched: FxHashSet<GraphFileId> = first
                .iter()
                .chain(rest.iter())
                .copied()
                .chain(origin_id)
                .collect();
            unresolved.retain(|file| !searched.contains(file));
        }
        let mut gaps = Vec::new();
        let found = ordered.len() + rest.len();
        ordered.truncate(limit);
        rest.truncate(limit - ordered.len());
        ordered.extend(rest.into_iter().map(|id| graph.file_path(id).to_path_buf()));
        if found > limit {
            gaps.push(Gap::of_referent(format!(
                "the search stopped after {limit} of the {found} files that can name `{}`",
                self.name
            )));
        }
        if handles {
            gaps.push(Gap::standing(HANDLE_GAP.to_string()));
        }
        // A derived reach (a routine of a program, a member of a class) is in
        // `done` too, so this holds only when every edge the search read is an
        // include edge.
        let include_only = !done.is_empty()
            && done
                .iter()
                .all(|reach| matches!(reach, Reach::Included { .. }));
        if !include_only && !unresolved.is_empty() {
            gaps.push(Gap::of_referent(format!(
                "{} reference(s) in other files that may name `{}` did not resolve",
                unresolved.len(),
                self.name
            )));
        }
        let blockers = memo.blockers[usize::from(include_only)].get_or_insert_with(|| {
            BlockerGaps::of(graph, include_only, memo.workspace_root.as_deref())
        });
        gaps.extend(blockers.gaps.iter().cloned());
        let (blocking_files, skipped) = if memo.without_file_lists {
            (Vec::new(), Vec::new())
        } else {
            (blockers.blocking_files.clone(), blockers.skipped.clone())
        };
        // A file that oxabl read and could not follow can reach a member.
        if self.is_member() && unsure_calls && counts.iter().any(|s| s == UNKNOWN_FILE_SHORT) {
            hide(UNKNOWN_FILE_SHORT);
        }
        Search {
            units: ordered,
            gaps,
            counts,
            hidden,
            blocking_files,
            skipped,
        }
    }
}

/// Whether oxabl knows that it cannot read a part of the unit: the rule of
/// [`BlockingFile::unreadable`] for a degraded file, on its expansion. An
/// include that it found and could not read, or an include written as a plain
/// name that no include path holds; never a name that a preprocessor value
/// computes or that does not close.
fn cannot_read_in_part(expanded: &ExpandedFile) -> bool {
    if !expanded.unreadable_includes().is_empty() {
        return true;
    }
    let unresolved = || {
        expanded
            .unresolved_includes()
            .iter()
            .chain(expanded.nested_unresolved_includes())
    };
    unresolved().next().is_some()
        && unresolved().all(|include| !include.unterminated && !include.computed)
}

/// In a unit that oxabl cannot read in full ([`cannot_read_in_part`]), mark
/// the gaps that can come from the text it could not read: a parse error, a
/// name that does not resolve, and `calls`, the calls through an object whose
/// class is not known, which become a gap of their own. The workspace pass
/// names the unit as such a file, and a rename skips it. A place that the
/// preprocessor writes and a statement that oxabl does not model are doubts
/// about text that it read. Gives the calls that are left for the answer to
/// count: `calls` for a unit that oxabl reads in full, else none.
fn mark_lost_text(
    expanded: &ExpandedFile,
    gaps: &mut Vec<Gap>,
    calls: usize,
    referent: &Referent,
    root: &Path,
) -> usize {
    if !cannot_read_in_part(expanded) {
        return calls;
    }
    let name = &referent.name;
    for gap in gaps.iter_mut() {
        let from_lost_text = gap.fold.as_ref().is_some_and(|fold| {
            matches!(fold.kind, FoldKind::ParseErrors | FoldKind::Unresolved(_))
        });
        gap.unreadable |= from_lost_text;
    }
    if calls > 0 {
        gaps.push(Gap {
            reason: format!(
                "{calls} call(s) of a routine named `{name}` in {} go through a handle, a \
                 super procedure or an object whose class oxabl does not know, and can call it",
                file_name(root)
            ),
            standing: false,
            unreadable: true,
            fold: None,
        });
    }
    0
}

/// What [`Referent::search_with`] says of every referent of a workspace: the
/// files that can hide a use. Writing the lists costs a pass over all of them,
/// so a caller with many referents keeps one memo. One memo belongs to one
/// graph.
pub struct SearchMemo {
    /// Paths in the lists are relative to it.
    workspace_root: Option<PathBuf>,
    /// For a search that reads more than include edges, and for one that reads
    /// include edges only.
    blockers: [Option<BlockerGaps>; 2],
    without_file_lists: bool,
}

impl SearchMemo {
    fn new(workspace_root: Option<&Path>) -> Self {
        SearchMemo {
            workspace_root: workspace_root.map(Path::to_path_buf),
            blockers: [None, None],
            without_file_lists: false,
        }
    }

    /// Leave [`Search::blocking_files`] and [`Search::skipped`] empty: a caller
    /// that names no file does not pay to copy the lists for each referent.
    pub fn without_file_lists(workspace_root: Option<&Path>) -> Self {
        SearchMemo {
            without_file_lists: true,
            ..SearchMemo::new(workspace_root)
        }
    }
}

/// The gaps of the workspace graph, the formatted list of the blocking files
/// for logging, and the list of the files among them that oxabl knows it cannot
/// read.
///
/// When the search asked only which units include include files (no program,
/// routine, class, member or table edges), only files that can hide an include
/// edge count (`ReverseGraph::include_blockers`). Other searches count the
/// whole workspace. The files that oxabl cannot read are one gap of their own
/// ([`Gap::unreadable`]).
struct BlockerGaps {
    gaps: Vec<Gap>,
    blocking_files: Vec<String>,
    skipped: Vec<String>,
}

impl BlockerGaps {
    fn of(graph: &ReverseGraph, include_only: bool, workspace_root: Option<&Path>) -> Self {
        let mut gaps = Vec::new();
        let mut blocking_files = Vec::new();
        let (unreadable, unanalysed, degraded) = if include_only {
            let (unreadable, unsure) = split_unreadable(graph.include_blockers());
            if !unsure.is_empty() {
                let header = format!(
                    "{} file(s) of the workspace can hide an includer",
                    unsure.len()
                );
                let (summary, full) = format_blocking_files(&header, &unsure, workspace_root);
                gaps.push(Gap::standing(summary));
                blocking_files.extend(full);
            }
            (unreadable, Vec::new(), Vec::new())
        } else {
            let (mut unreadable, unanalysed) = split_unreadable(graph.unanalysed_blockers());
            let (more, degraded) = split_unreadable(graph.degraded_blockers());
            unreadable.extend(more);
            unreadable.sort();
            (unreadable, unanalysed, degraded)
        };
        if !unanalysed.is_empty() {
            let header = format!(
                "{} file(s) of the workspace could not be analysed",
                unanalysed.len()
            );
            let (summary, full) = format_blocking_files(&header, &unanalysed, workspace_root);
            gaps.push(Gap::standing(summary));
            blocking_files.extend(full);
        }
        if !degraded.is_empty() {
            let header = format!(
                "{} file(s) of the workspace have an incomplete dependency set",
                degraded.len()
            );
            let (summary, full) = format_blocking_files(&header, &degraded, workspace_root);
            gaps.push(Gap::standing(summary));
            blocking_files.extend(full);
        }
        let mut skipped = Vec::new();
        if !unreadable.is_empty() {
            let header = format!(
                "{} file(s) of the workspace cannot be read in full",
                unreadable.len()
            );
            let (summary, full) = format_blocking_files(&header, &unreadable, workspace_root);
            gaps.push(Gap::unreadable(summary));
            skipped = full;
        }
        BlockerGaps {
            gaps,
            blocking_files,
            skipped,
        }
    }
}

/// The blocking files that oxabl knows it cannot read, and the others, each
/// in its order.
fn split_unreadable(blockers: Vec<BlockingFile>) -> (Vec<BlockingFile>, Vec<BlockingFile>) {
    blockers.into_iter().partition(|blocker| blocker.unreadable)
}

/// The root files that include `include`, at any depth, by the graph of the
/// workspace pass.
pub fn includers_of(graph: &ReverseGraph, include: &Path) -> Vec<PathBuf> {
    let subject = Subject::file(include);
    let mut found: Vec<PathBuf> = graph
        .file_edges(&subject)
        .iter()
        .filter(|edge| {
            matches!(
                edge.kind,
                EdgeKind::DirectInclude | EdgeKind::TransitiveInclude
            )
        })
        .map(|edge| graph.file_path(edge.file).to_path_buf())
        .collect();
    found.sort();
    found.dedup();
    found
}

/// What a unit resolves for [`Navigation::references_with`], kept for the
/// other referents searched in the same unit: the targets of each site, and
/// the place of each declaration. It belongs to one unit.
#[derive(Debug, Default)]
pub struct ReferenceMemo {
    /// By site, once resolved.
    pub(crate) site_keys: Vec<Option<Option<Vec<Key>>>>,
    /// Where names are written in the text of the unit.
    words: words::UnitWords,
    /// What the symbols that an unmodelled statement touches are named by,
    /// once asked for.
    unmodelled_keys: Option<HashSet<Key>>,
    /// By site, the last letter of its text ([`last_letter`]).
    last_letters: Vec<u8>,
    /// The sites that a built-in type or member resolves, once asked for.
    builtin_sites: Option<Vec<Site>>,
    /// The place of each declared symbol that has one, with its name.
    declared: Option<Vec<(Target, VirtualSpan)>>,
    /// [`Navigation::unsettled_fields`], once a name that follows a dot asked.
    unsettled: Option<HashMap<u32, (Vec<Key>, bool)>>,
    /// Set by a rename: [`Navigation::occurrences`] keeps the places that it
    /// finds written like the referent and bound to another declaration.
    pub(crate) track_elsewhere: bool,
    elsewhere: Vec<Target>,
}

/// The last byte of `text` in lower case, or 0 when it is no visible ASCII
/// character: two texts that end in different letters are not one name.
fn last_letter(text: &str) -> u8 {
    text.as_bytes()
        .last()
        .filter(|byte| byte.is_ascii_graphic())
        .map_or(0, u8::to_ascii_lowercase)
}

/// Whether two texts with these [`last_letter`]s can end in the same letter.
fn may_end_alike(a: u8, b: u8) -> bool {
    a == b || a == 0 || b == 0
}

/// What makes two call items one: the file, the name's bytes, the folded name
/// and the kind.
pub type ItemKey = (PathBuf, u32, u32, String, CallItemKind);

impl CallItem {
    /// Whether two items name one thing.
    fn same(&self, other: &CallItem) -> bool {
        self.key() == other.key()
    }

    /// The identity of the item, for grouping calls.
    pub fn key(&self) -> ItemKey {
        (
            self.path.clone(),
            self.selection.start,
            self.selection.end,
            self.name.to_ascii_lowercase(),
            self.kind,
        )
    }
}

/// Sort spans by position and drop repeats.
pub fn dedupe_spans(spans: &mut Vec<Span>) {
    spans.sort_unstable_by_key(|span| (span.start, span.end));
    spans.dedup();
}

impl Navigation<'_, '_> {
    /// What the name at byte `offset` of `file` refers to, for references and
    /// incoming calls. `None` when it names nothing, or names an include file.
    pub fn referent_at(&self, file: &Path, offset: u32) -> Option<Referent> {
        self.referent(self.keys_at(file, offset))
    }

    /// The referent a call hierarchy item stands for. `None` for an item of a
    /// call that does not resolve.
    pub fn referent_of(&self, item: &CallItem) -> Option<Referent> {
        if item.unresolved.is_some() {
            return None;
        }
        let path = search::normalize_lexically(&item.path);
        let key = match item.kind {
            CallItemKind::Program => Key::At(Target { path, span: None }),
            // The class as a whole: the places that name it.
            CallItemKind::Class if item.selection.end == 0 => {
                let span = self.class_span(&path);
                Key::At(Target { path, span })
            }
            CallItemKind::Procedure if !item.declared => Key::Undeclared {
                program: path,
                procedure: item.name.to_ascii_lowercase(),
            },
            _ => Key::At(Target {
                path,
                span: Some(item.selection),
            }),
        };
        self.referent(vec![key])
    }

    /// The program of this unit as a whole, for the places that run it. `None`
    /// for an include, or when the unit has no item.
    pub fn program_referent(&self) -> Option<Referent> {
        self.unit_item().and_then(|item| self.referent_of(&item))
    }

    fn referent(&self, keys: Vec<Key>) -> Option<Referent> {
        let mut kept = Vec::new();
        let mut name = None;
        let mut reach = Vec::new();
        let mut gaps = Vec::new();
        let mut whole_name = true;
        for key in keys {
            whole_name &= match &key {
                Key::TableField { .. } | Key::At(Target { span: None, .. }) => false,
                Key::Undeclared { .. } | Key::Member { .. } => true,
                Key::At(Target {
                    path,
                    span: Some(span),
                }) => self.written_whole(path, *span),
            };
            let (named, reached) = match &key {
                Key::TableField { table, name, .. } => {
                    if let Some(span) = table.span
                        && let Some(shared) = self.shared_declared_at(&table.path, span)
                    {
                        gaps.push(Gap::of_referent(format!(
                            "`{name}` is a field of the shared temp-table `{shared}`: other \
                             programs that define it SHARED are not searched"
                        )));
                    }
                    // A temp-table of an include is each includer's own.
                    let reach = is_include_fragment(&table.path).then(|| Reach::Included {
                        include: table.path.clone(),
                        kind: OutlineKind::Field,
                    });
                    (name.clone(), reach.into_iter().collect())
                }
                Key::Undeclared { program, procedure } => (
                    procedure.clone(),
                    vec![Reach::Routine {
                        program: program.clone(),
                        procedure: true,
                    }],
                ),
                Key::Member { class, name } => {
                    gaps.push(Gap::of_referent(format!(
                        "the declaration of `{name}` is not placed, and its uses in {} can \
                         be missed: neither the class nor its expansion shows it",
                        file_name(class)
                    )));
                    (
                        name.clone(),
                        vec![Reach::Member {
                            class: class.clone(),
                        }],
                    )
                }
                Key::At(Target { path, span: None }) => {
                    if is_include_fragment(path) {
                        continue;
                    }
                    if is_class_file(path) {
                        let stem = path
                            .file_stem()
                            .map(|stem| stem.to_string_lossy().into_owned())
                            .unwrap_or_default();
                        (stem, vec![Reach::Class(path.clone())])
                    } else {
                        (file_name(path), vec![Reach::Program(path.clone())])
                    }
                }
                Key::At(Target {
                    path,
                    span: Some(span),
                }) => {
                    if let Some(shared) = self.shared_declared_at(path, *span) {
                        gaps.push(Gap::of_referent(format!(
                            "`{shared}` is shared: other programs that define it SHARED are \
                             not searched"
                        )));
                    } else if let Some((field, table)) = self.shared_table_field_at(path, *span) {
                        gaps.push(Gap::of_referent(format!(
                            "`{field}` is a field of the shared temp-table `{table}`: other \
                             programs that define it SHARED are not searched"
                        )));
                    }
                    self.classify(path, *span)
                }
            };
            name.get_or_insert(named);
            for reached in reached {
                if !reach.contains(&reached) {
                    reach.push(reached);
                }
            }
            kept.push(key);
        }
        Some(Referent {
            keys: (!kept.is_empty()).then_some(kept)?,
            name: name?,
            reach,
            gaps,
            whole_name,
            builtin: None,
            judged_by_word: false,
        })
    }

    /// Whether every use of the declaration at `span` of `path` writes its
    /// name in full. A field, a table, a buffer and a temp-table can be named
    /// by an abbreviation, a class by its unqualified name; so can anything
    /// the outline does not show.
    fn written_whole(&self, path: &Path, span: Span) -> bool {
        if self.schema_declared_at(path, span).is_some() {
            return false;
        }
        let outline = self.outline_of(path);
        let Some((symbol, _)) = outline
            .as_deref()
            .and_then(|symbols| find_selected(symbols, span))
        else {
            return false;
        };
        !matches!(
            symbol.kind,
            OutlineKind::Field
                | OutlineKind::TempTable
                | OutlineKind::Buffer
                | OutlineKind::Class
                | OutlineKind::Interface
                | OutlineKind::Enum
        )
    }

    /// The name of a shared variable, buffer, temp-table or other shared
    /// object this unit declares at `span` of `path`.
    fn shared_declared_at(&self, path: &Path, span: Span) -> Option<String> {
        let wanted = Target {
            path: path.to_path_buf(),
            span: Some(span),
        };
        let shared = SymbolFlags::SHARED | SymbolFlags::NEW_SHARED | SymbolFlags::NEW_GLOBAL_SHARED;
        self.model.semantic.symbols.iter().find_map(|(_, symbol)| {
            (symbol.declaration != oxabl_ast::NodeId::DUMMY
                && symbol.flags.intersects(shared)
                && self.place(symbol.name_span).as_ref() == Some(&wanted))
            .then(|| self.text(symbol.name_span).unwrap_or_default().to_string())
        })
    }

    /// The name of the field declared at `span` of `path` and of its
    /// temp-table, when this unit declares that temp-table shared.
    fn shared_table_field_at(&self, path: &Path, span: Span) -> Option<(String, String)> {
        let outline = self.outline_of(path)?;
        let (field, table) = field_and_table(&outline, span)?;
        let shared = SymbolFlags::SHARED | SymbolFlags::NEW_SHARED | SymbolFlags::NEW_GLOBAL_SHARED;
        self.model
            .semantic
            .symbols
            .iter()
            .any(|(_, symbol)| {
                symbol.declaration != oxabl_ast::NodeId::DUMMY
                    && symbol.kind == oxabl_semantic::SymbolKind::TempTable
                    && symbol.flags.intersects(shared)
                    && self
                        .text(symbol.name_span)
                        .is_some_and(|name| name.eq_ignore_ascii_case(&table.name))
            })
            .then(|| (field.name.clone(), table.name.clone()))
    }

    /// The database tables whose `.df` declares the table or a field at `span`
    /// of `path`, and the name declared there. A file that two databases share
    /// declares one table in each.
    fn schema_declared_at(&self, path: &Path, span: Span) -> Option<(Vec<String>, String)> {
        let schema = &self.run.config().schema;
        let mut tables = Vec::new();
        let mut name = None;
        for (id, table) in schema.tables() {
            let Some((source, _)) = schema.table_source(id) else {
                continue;
            };
            if search::normalize_lexically(source) != path {
                continue;
            }
            let declared = if table.source.span == span {
                &table.name
            } else if let Some(field) = table.fields.iter().find(|field| field.source.span == span)
            {
                &field.name
            } else {
                continue;
            };
            name.get_or_insert_with(|| declared.to_string());
            tables.push(schema.qualified_key(id).to_string());
        }
        Some((tables, name?))
    }

    /// The database sequences that a `.df` declares at `span` of `path`: their
    /// qualified names, and the name declared there.
    fn sequence_declared_at(&self, path: &Path, span: Span) -> Option<(Vec<String>, String)> {
        let schema = &self.run.config().schema;
        let mut sequences = Vec::new();
        let mut name = None;
        for (at, sequence) in schema.sequences().enumerate() {
            let id = SequenceId::new(u32::try_from(at).ok()?);
            let declared = sequence.source.span == span
                && schema
                    .sequence_source_by_id(id)
                    .is_some_and(|(source, _)| search::normalize_lexically(source) == path);
            if declared {
                name.get_or_insert_with(|| sequence.display_name.clone());
                sequences.push(schema.qualified_sequence_key(id).to_string());
            }
        }
        Some((sequences, name?))
    }

    /// The name declared at `span` of `path`, and which other files can name
    /// it.
    fn classify(&self, path: &Path, span: Span) -> (String, Vec<Reach>) {
        if let Some((sequences, name)) = self.sequence_declared_at(path, span) {
            return (name, sequences.into_iter().map(Reach::Sequence).collect());
        }
        if let Some((tables, name)) = self.schema_declared_at(path, span) {
            return (name, tables.into_iter().map(Reach::Table).collect());
        }
        let outline = self.outline_of(path);
        let symbol = outline
            .as_deref()
            .and_then(|symbols| find_selected(symbols, span));
        let name = match symbol {
            Some((symbol, _)) => symbol.name.clone(),
            None => self
                .run
                .file_system()
                .read(path)
                .ok()
                .and_then(|text| {
                    text.get(span.start as usize..span.end as usize)
                        .map(str::to_string)
                })
                .unwrap_or_default(),
        };
        let Some((symbol, parent)) = symbol else {
            return (name, Vec::new());
        };
        // A member is a direct child of its class; a variable of a method is not.
        let in_class = matches!(
            parent,
            Some(OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum)
        );
        let reach = if is_include_fragment(path) {
            // Only what an includer can reach by name: not a routine's own
            // variables.
            (parent.is_none() || in_class).then(|| Reach::Included {
                include: path.to_path_buf(),
                kind: symbol.kind,
            })
        } else {
            match symbol.kind {
                OutlineKind::Procedure | OutlineKind::Function
                    if parent.is_none() && !is_class_file(path) =>
                {
                    Some(Reach::Routine {
                        program: path.to_path_buf(),
                        procedure: symbol.kind == OutlineKind::Procedure,
                    })
                }
                OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum
                    if is_class_file(path) =>
                {
                    Some(Reach::Class(path.to_path_buf()))
                }
                kind if in_class && is_member_kind(kind) && is_class_file(path) => {
                    Some(Reach::Member {
                        class: path.to_path_buf(),
                    })
                }
                _ => None,
            }
        };
        (name, reach.into_iter().collect())
    }

    /// Every place in this unit that names `referent`: the uses, and the
    /// declarations this unit holds.
    pub fn references(&self, referent: &Referent) -> UnitReferences {
        self.references_with(referent, &mut ReferenceMemo::default())
    }

    /// [`references`](Self::references), with what the unit resolves kept in
    /// `memo` for the next referent of the same unit. The answer is the same.
    pub fn references_with(&self, referent: &Referent, memo: &mut ReferenceMemo) -> UnitReferences {
        self.references_counting(referent, memo, false)
    }

    /// [`references_with`](Self::references_with). With `resolved_elsewhere`, a
    /// call of the referent's name that go to definition resolves to another
    /// declaration is not counted as one that can call the referent: a rename
    /// of a member with its overrides adds the references of each of them.
    pub(crate) fn references_counting(
        &self,
        referent: &Referent,
        memo: &mut ReferenceMemo,
        resolved_elsewhere: bool,
    ) -> UnitReferences {
        let (occurrences, unplaced, unresolved_names) = self.occurrences(referent, memo);
        let elsewhere = if resolved_elsewhere && !referent.is_builtin() {
            self.resolved_spans(referent, memo)
        } else {
            Vec::new()
        };
        let unresolved_calls = self.unresolved_calls(referent, &occurrences, &elsewhere, memo);
        let mut gaps = Vec::new();
        let root = self.root_path().unwrap_or_default();
        if unplaced > 0 {
            gaps.push(Gap::of_file(
                FoldKind::Unplaced(referent.name.clone()),
                root.clone(),
                unplaced,
            ));
        }
        if unresolved_names > 0 {
            gaps.push(Gap::of_file(
                FoldKind::Unresolved(referent.name.clone()),
                root.clone(),
                unresolved_names,
            ));
        }
        let uncertain = occurrences.iter().filter(|found| found.uncertain).count();
        if uncertain > 0 {
            gaps.push(Gap::of_file(
                FoldKind::Uncertain(referent.name.clone()),
                root.clone(),
                uncertain,
            ));
        }
        if let Some(gap) = self.recovered_gap() {
            gaps.push(gap);
        }
        let unmodelled = self.named_in_unmodelled_text(referent, memo).or_else(|| {
            self.named_by_unmodelled_statement(referent, memo)
                .then(|| root.clone())
        });
        if let Some(file) = unmodelled {
            gaps.push(Gap::of_file(
                FoldKind::Unmodelled(referent.name.clone()),
                file,
                1,
            ));
        }
        gaps.extend(self.sequence_gap(referent, &root));
        let unresolved_calls =
            mark_lost_text(self.expanded, &mut gaps, unresolved_calls, referent, &root);
        if referent.reach.iter().any(through_handles) && self.calls().truncated {
            gaps.push(Gap::of_referent(format!(
                "{} has more than {} calls: a call through a handle after that is not \
                 resolved",
                file_name(&root),
                oxabl_index::calls::MAX_SITES
            )));
        }
        let (elsewhere, bound_here) = bindings_of(memo, &occurrences, &root);
        UnitReferences {
            occurrences,
            gaps,
            unresolved_calls,
            elsewhere,
            bound_here,
            dynamic: Vec::new(),
        }
    }

    /// The gap of a sequence referent in a unit that calls `DYNAMIC-NEXT-VALUE`
    /// or `DYNAMIC-CURRENT-VALUE` with a computed name.
    fn sequence_gap(&self, referent: &Referent, root: &Path) -> Option<Gap> {
        let sequence = referent
            .reach
            .iter()
            .any(|reach| matches!(reach, Reach::Sequence(_)));
        (sequence && self.computed_sequence_call()).then(|| {
            Gap::in_unit(
                format!(
                    "a call of DYNAMIC-NEXT-VALUE or DYNAMIC-CURRENT-VALUE has a computed \
                     sequence name, which can read `{}`",
                    referent.name
                ),
                root.to_path_buf(),
            )
        })
    }

    /// Whether the unit calls `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`
    /// with an operand that is not one string literal: the name is computed, so
    /// the call can read any sequence. A literal operand is a use of the
    /// sequence it names, which the sites hold.
    fn computed_sequence_call(&self) -> bool {
        let tokens = self.parsed().tokens;
        let text = &self.expanded.text;
        let word = |at: usize| {
            tokens
                .get(at)
                .and_then(|token| text.get(token.start as usize..token.end as usize))
        };
        (0..tokens.len()).any(|at| {
            let dynamic = word(at).is_some_and(|name| {
                name.eq_ignore_ascii_case("dynamic-next-value")
                    || name.eq_ignore_ascii_case("dynamic-current-value")
            });
            if !dynamic {
                return false;
            }
            let literal = tokens.get(at + 2).map(|token| token.kind) == Some(Kind::StringLiteral)
                && matches!(
                    tokens.get(at + 3).map(|token| token.kind),
                    Some(Kind::Comma | Kind::RightParen)
                );
            !(tokens.get(at + 1).map(|token| token.kind) == Some(Kind::LeftParen) && literal)
        })
    }

    /// The gap of a unit whose parse had errors: the sites of a damaged
    /// statement are not known.
    fn recovered_gap(&self) -> Option<Gap> {
        self.model
            .recovered
            .map(|at| Gap::of_file(FoldKind::ParseErrors, self.file_of_text(at), 1))
    }

    /// Whether a statement form that oxabl recognizes but does not model names
    /// the referent: its names are not sites, so the search misses them.
    fn named_by_unmodelled_statement(&self, referent: &Referent, memo: &mut ReferenceMemo) -> bool {
        if let Some(builtin) = &referent.builtin {
            return self.builtin_named_by_unmodelled_statement(builtin);
        }
        let touched = memo.unmodelled_keys.get_or_insert_with(|| {
            oxabl_common::test_tally::count(oxabl_common::test_tally::TOUCHED_WALK);
            let symbols = &self.model.semantic.symbols;
            symbols
                .iter()
                .filter(|(_, symbol)| {
                    symbol
                        .flags
                        .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
                })
                .flat_map(|(id, _)| self.symbol_keys(id))
                .collect()
        });
        referent.keys.iter().any(|key| touched.contains(key))
    }

    /// The file that wrote `span` of the expanded text: an include, or the
    /// unit when no file did.
    fn file_of_text(&self, span: VirtualSpan) -> PathBuf {
        self.place_or_site(span)
            .map(|place| place.path)
            .or_else(|| self.root_path())
            .unwrap_or_default()
    }

    /// The file whose skipped text (not modelled by the parser) holds the name
    /// of the referent: the uses in it are not sites. For a referent that is
    /// not always written whole (a field, a table, a buffer), a word that is a
    /// prefix of the name, three letters or more, counts: a field can be
    /// abbreviated.
    fn named_in_unmodelled_text(
        &self,
        referent: &Referent,
        memo: &mut ReferenceMemo,
    ) -> Option<PathBuf> {
        let spans = self.model.semantic.symbols.unmodelled_spans();
        if spans.is_empty() {
            return None;
        }
        let texts = spans.iter().map(|span| self.text(*span));
        let first = memo
            .words
            .first_skipped(texts, &referent.name, !referent.whole_name)?;
        Some(self.file_of_text(spans[first]))
    }

    /// The occurrences of `referent`, how many sites named it in text that
    /// has no place in a file, and how many names spelled like it did not
    /// resolve.
    fn occurrences(
        &self,
        referent: &Referent,
        memo: &mut ReferenceMemo,
    ) -> (Vec<Occurrence>, usize, usize) {
        if let Some(builtin) = &referent.builtin {
            return self.builtin_occurrences(referent, builtin);
        }
        let keys = &referent.keys;
        let symbols = &self.model.semantic.symbols;
        let table_reach = referent
            .reach
            .iter()
            .any(|reach| matches!(reach, Reach::Table(_)));
        if memo.last_letters.len() != symbols.sites().len() {
            memo.site_keys = vec![None; symbols.sites().len()];
            memo.last_letters = symbols
                .sites()
                .iter()
                .map(|site| self.text(site.span).map_or(0, last_letter))
                .collect();
        }
        let name_ends = last_letter(&referent.name);
        let mut found: Vec<Occurrence> = Vec::new();
        let mut unplaced = 0;
        // Names spelled like the referent, by the place they name: whether
        // some site there resolved. A qualified name (`tt.field`) can have a
        // resolved site and an unresolved one for one place.
        let mut spelled: HashMap<(u32, u32), bool> = HashMap::new();
        // The places of the sites whose answer is not certain.
        let mut doubted: HashSet<(u32, u32)> = HashSet::new();
        // A site whose text does not hold the name cannot name a referent
        // that is always written whole: no resolution needed.
        let written = (referent.whole_name && !referent.name.is_empty())
            .then(|| memo.words.written(&self.expanded.text, &referent.name));
        let sites = symbols.sites();
        let holding = written
            .as_ref()
            .map(|written| self.site_index().holding_any(&written.at, written.length));
        let every = if holding.is_none() {
            0..sites.len()
        } else {
            0..0
        };
        for at in holding.into_iter().flatten().chain(every) {
            oxabl_common::test_tally::count(oxabl_common::test_tally::SITE_VISIT);
            let site = &sites[at];
            if memo.site_keys[at].is_none() {
                memo.site_keys[at] = Some(match self.of_databases(site.span, memo) {
                    Some((keys, _)) => Some(keys),
                    None => self.site_keys(&site.target, site.span),
                });
            }
            let resolved = matches!(&memo.site_keys[at], Some(Some(keys)) if !keys.is_empty());
            // A resolved site of any kind marks its place; only a reference
            // that did not resolve can leave one unresolved. A built-in name
            // has no key, and it is resolved: it is another referent.
            let known = || resolved || self.resolves_to_builtin(&site.target);
            // Most sites spell another name, and the last letter shows it.
            let spells = may_end_alike(memo.last_letters[at], name_ends)
                && self.spells(site.span, &referent.name);
            if spells && (known() || matches!(site.target, SiteTarget::Reference(_))) {
                let span = self.narrow(site.span, &referent.name);
                *spelled.entry((span.start, span.end)).or_default() |= known();
            }
            let qualifiers = self.qualifiers_named(site.span, &referent.name);
            if !qualifiers.is_empty() && known() {
                for place in qualifiers {
                    spelled.insert(place, true);
                }
            }
            if !resolved {
                continue;
            }
            let Some(Some(named)) = &memo.site_keys[at] else {
                continue;
            };
            if !named.iter().any(|key| keys.contains(key)) {
                if memo.track_elsewhere && spells {
                    let span = self.narrow(site.span, &referent.name);
                    memo.elsewhere.extend(self.place_or_site(span));
                }
                continue;
            }
            let span = if referent
                .reach
                .iter()
                .any(|reach| matches!(reach, Reach::Program(_)))
            {
                // A program is named by its path, which no narrowing keeps.
                site.span
            } else {
                self.narrow(site.span, &referent.name)
            };
            if self
                .of_databases(site.span, memo)
                .is_some_and(|(_, certain)| !certain)
            {
                doubted.insert((span.start, span.end));
            }
            match self.place_or_site(span) {
                Some(place) => {
                    let declaration = keys.contains(&Key::At(place.clone()));
                    let abbreviated = table_reach
                        && !declaration
                        && self
                            .text(span)
                            .is_some_and(|text| is_abbreviation(text, &referent.name));
                    found.push(Occurrence {
                        place,
                        declaration,
                        abbreviated,
                        write: table_reach && !declaration && site.write,
                        uncertain: doubted.contains(&(span.start, span.end)),
                        expanded: span,
                    });
                }
                None => unplaced += 1,
            }
        }
        self.add_declarations(keys, memo, &mut found);
        if table_reach {
            unplaced += self.add_unsettled_tables(referent, &mut found);
        }
        found.sort_by(|a, b| {
            let key =
                |o: &Occurrence| (o.place.path.clone(), o.place.span.map(|s| (s.start, s.end)));
            key(a).cmp(&key(b)).then(b.declaration.cmp(&a.declaration))
        });
        // One place of an include can be certain in one expansion and not in another.
        found.dedup_by(|later, kept| {
            let same = later.place == kept.place;
            kept.uncertain |= same && later.uncertain;
            same
        });
        let unresolved = spelled.values().filter(|resolved| !**resolved).count();
        (found, unplaced, unresolved)
    }

    /// Add to `found` each declaration of the unit that `keys` holds.
    fn add_declarations(
        &self,
        keys: &[Key],
        memo: &mut ReferenceMemo,
        found: &mut Vec<Occurrence>,
    ) {
        let declared = memo.declared.get_or_insert_with(|| {
            self.model
                .semantic
                .symbols
                .iter()
                .filter(|(_, symbol)| symbol.declaration != oxabl_ast::NodeId::DUMMY)
                .filter_map(|(_, symbol)| {
                    self.place(symbol.name_span)
                        .map(|place| (place, symbol.name_span))
                })
                .collect()
        });
        for (place, name_span) in declared.iter() {
            if keys
                .iter()
                .any(|key| matches!(key, Key::At(target) if target == place))
            {
                found.push(Occurrence {
                    place: place.clone(),
                    declaration: true,
                    abbreviated: false,
                    write: false,
                    uncertain: false,
                    expanded: *name_span,
                });
            }
        }
    }

    /// The declarations that the name at `span` can mean where the databases
    /// decide it (a sequence, or a field of a record that is not certain), and
    /// whether that is certain. `None` for any other name.
    fn of_databases(
        &self,
        span: VirtualSpan,
        memo: &mut ReferenceMemo,
    ) -> Option<(Vec<Key>, bool)> {
        self.sequence_of_databases(span).or_else(|| {
            let before = VirtualSpan::new(span.start.checked_sub(1)?, span.start);
            if self.text(before)? != "." {
                return None;
            }
            let for_rename = memo.track_elsewhere;
            let unsettled = memo
                .unsettled
                .get_or_insert_with(|| self.unsettled_fields(for_rename));
            unsettled.get(&span.start).cloned()
        })
    }

    /// Add to `found` the table names that can mean `referent` and that no site
    /// holds, as places that are not certain. Returns how many have no place.
    fn add_unsettled_tables(&self, referent: &Referent, found: &mut Vec<Occurrence>) -> usize {
        let mut unplaced = 0;
        for span in self.unsettled_tables(referent) {
            match self.place_or_site(span) {
                Some(place) => found.push(Occurrence {
                    abbreviated: self
                        .text(span)
                        .is_some_and(|text| is_abbreviation(text, &referent.name)),
                    place,
                    declaration: false,
                    write: false,
                    uncertain: true,
                    expanded: span,
                }),
                None => unplaced += 1,
            }
        }
        unplaced
    }

    /// With two or more databases, the declarations that the sequence name at
    /// `span` can mean, and whether that is certain: two databases can hold one
    /// name, so the name alone does not say which. `None` with one database and
    /// for a span that is no sequence name.
    fn sequence_of_databases(&self, span: VirtualSpan) -> Option<(Vec<Key>, bool)> {
        let schema = &self.run.config().schema;
        if !schema.is_multi() {
            return None;
        }
        let span = Span {
            start: span.start,
            end: span.end,
        };
        let (resolution, _) = self.model.semantic.sequence_resolutions().get(&span)?;
        let (ids, certain): (&[SequenceId], bool) = match resolution {
            SequenceResolution::One(id) => (std::slice::from_ref(id), true),
            SequenceResolution::Uncertain { best, .. } => (std::slice::from_ref(best), false),
            SequenceResolution::Ambiguous { candidates, .. } => (candidates, false),
            SequenceResolution::NotKnown { .. } => (&[], false),
        };
        let keys = ids.iter().filter_map(|&id| {
            let (path, sequence) = schema.sequence_source_by_id(id)?;
            Some(Key::At(Target {
                path: path.to_path_buf(),
                span: Some(sequence.source.span),
            }))
        });
        Some((keys.collect(), certain))
    }

    /// With two or more databases, the fields read through a record name that
    /// is not certain: by where the field name starts, the declaration that
    /// the known databases give and whether a rename may edit it. It may when
    /// only a database with no file leaves the record name open and the name
    /// is the whole name of its table: a table of that name there would make
    /// the compiler refuse the use, so the field part cannot move.
    fn unsettled_fields(&self, for_rename: bool) -> HashMap<u32, (Vec<Key>, bool)> {
        let schema = &self.run.config().schema;
        if !schema.is_multi() {
            return HashMap::new();
        }
        oxabl_common::test_tally::count(oxabl_common::test_tally::UNSETTLED_WALK);
        let semantic = &self.model.semantic;
        let records: HashMap<u32, (TableId, bool)> = semantic
            .table_resolutions()
            .iter()
            .filter_map(|(span, (resolution, _))| {
                let TableResolution::Uncertain { best, reason } = resolution else {
                    return None;
                };
                let written = self.text(VirtualSpan::new(span.start, span.end))?;
                let name = written.rsplit('.').next().unwrap_or(written);
                let table = schema.get_by_id(*best)?;
                let certain = for_rename
                    && *reason == NotKnownReason::NoFile
                    && table.display_name.eq_ignore_ascii_case(name);
                // A field name starts after a dot that touches the record.
                let dot = self.text(VirtualSpan::new(span.end, span.end + 1))?;
                (dot == ".").then_some((span.end + 1, (*best, certain)))
            })
            .collect();
        if records.is_empty() {
            return HashMap::new();
        }
        let sites = semantic.symbols.sites().iter();
        sites
            .filter_map(|site| {
                let &(table, certain) = records.get(&site.span.start)?;
                let targets = self.field_target(table, self.text(site.span)?);
                let keys: Vec<Key> = targets.into_iter().map(Key::At).collect();
                (!keys.is_empty()).then_some((site.span.start, (keys, certain)))
            })
            .collect()
    }

    /// With two or more databases, the names of a table that the model binds
    /// to no table and that can mean the table of `referent`: a name that the
    /// compiler refuses as ambiguous, and one whose answer is not certain. No
    /// site holds them.
    fn unsettled_tables(&self, referent: &Referent) -> Vec<VirtualSpan> {
        let schema = &self.run.config().schema;
        if !schema.is_multi() {
            return Vec::new();
        }
        let semantic = &self.model.semantic;
        let answers = semantic
            .table_resolutions()
            .iter()
            .chain(semantic.operand_resolutions());
        let listed = answers.filter_map(|(span, (resolution, _))| {
            let candidates: &[TableId] = match resolution {
                TableResolution::Ambiguous { candidates, .. } => candidates,
                TableResolution::Uncertain { best, .. } => std::slice::from_ref(best),
                TableResolution::One(_) | TableResolution::NotKnown { .. } => return None,
            };
            let names_it = candidates.iter().any(|&id| {
                schema.table_source(id).is_some_and(|(path, table)| {
                    referent.keys.contains(&Key::At(Target {
                        path: path.to_path_buf(),
                        span: Some(table.source.span),
                    }))
                })
            });
            names_it.then(|| self.narrow(VirtualSpan::new(span.start, span.end), &referent.name))
        });
        listed.collect()
    }

    /// The places in this unit that spell the referent's name and that go to
    /// definition resolves to something, in the form of an occurrence.
    fn resolved_spans(&self, referent: &Referent, memo: &mut ReferenceMemo) -> Vec<(u32, u32)> {
        let symbols = &self.model.semantic.symbols;
        let mut spans = Vec::new();
        let name_ends = last_letter(&referent.name);
        for (at, site) in symbols.sites().iter().enumerate() {
            let ends = memo.last_letters.get(at).copied().unwrap_or(0);
            if !may_end_alike(ends, name_ends) || !self.spells(site.span, &referent.name) {
                continue;
            }
            let named = memo
                .site_keys
                .get_mut(at)
                .map(|slot| slot.get_or_insert_with(|| self.site_keys(&site.target, site.span)));
            let keyed =
                named.is_some_and(|keys| keys.as_ref().is_some_and(|keys| !keys.is_empty()));
            if keyed || self.resolves_to_builtin(&site.target) {
                let span = self.narrow(site.span, &referent.name);
                spans.push((span.start, span.end));
            }
        }
        spans
    }

    /// Whether the text at `span` is `name`, or a qualified name that ends in
    /// it (`x.name`, `x:name`), ignoring case.
    fn spells(&self, span: VirtualSpan, name: &str) -> bool {
        let Some(text) = self.text(span) else {
            return false;
        };
        let text = text.trim();
        let Some(at) = text.len().checked_sub(name.len()) else {
            return false;
        };
        if name.is_empty() || !text.is_char_boundary(at) {
            return false;
        }
        let (head, tail) = text.split_at(at);
        tail.eq_ignore_ascii_case(name) && (head.is_empty() || head.ends_with(['.', ':']))
    }

    /// The qualifiers of the dotted name at `span` that are written like
    /// `name`, as expanded offsets. In a name that resolved they are
    /// understood, although no lookup of their own answers for a database name.
    fn qualifiers_named(&self, span: VirtualSpan, name: &str) -> Vec<(u32, u32)> {
        let Some(text) = self.text(span) else {
            return Vec::new();
        };
        if text.contains([':', '(', '[', ' ']) {
            return Vec::new();
        }
        let mut at = span.start;
        let mut places = Vec::new();
        for part in text.split('.') {
            let Ok(len) = u32::try_from(part.len()) else {
                break;
            };
            let end = at.saturating_add(len);
            if end < span.end && part.eq_ignore_ascii_case(name) {
                places.push((at, end));
            }
            at = end + 1;
        }
        places
    }

    /// A span of the expanded text in the file that wrote it, or for text a
    /// `{&name}` substitution spliced in, the reference in the root that brought
    /// it in.
    pub(crate) fn place_or_site(&self, span: VirtualSpan) -> Option<Target> {
        if let Some(place) = self.place(span) {
            return Some(place);
        }
        let site = self.expanded.resolve_include_site(Span {
            start: span.start,
            end: span.end,
        })?;
        Some(Target {
            path: self.root_path()?,
            span: Some(site),
        })
    }

    /// The name `name` within a site that is a call, a member access or a
    /// qualified name (`fn(x)`, `obj:Method(x)`, `table.field`), so a
    /// reference shows the name and not the whole expression. Any other site
    /// is kept whole.
    fn narrow(&self, span: VirtualSpan, name: &str) -> VirtualSpan {
        let Some(text) = self.text(span) else {
            return span;
        };
        if name.is_empty() || !text.contains([':', '(', '.']) {
            return span;
        }
        // `NEW /* app.Cart */ app.Cart()`: a comment names nothing.
        let text = &*without_comments(text);
        let part = |at: u32, len: u32| VirtualSpan {
            start: span.start.saturating_add(at),
            end: span.start.saturating_add(at).saturating_add(len),
        };
        if let Some((at, len)) = last_segment(text, name) {
            return part(at, len);
        }
        name_in(text, name).map_or(span, |at| part(at as u32, name.len() as u32))
    }

    /// The calls in this unit of a routine named like `referent` whose target
    /// is not known and that no occurrence covers.
    fn unresolved_calls(
        &self,
        referent: &Referent,
        occurrences: &[Occurrence],
        elsewhere: &[(u32, u32)],
        memo: &mut ReferenceMemo,
    ) -> usize {
        let reasons: &[UnknownCall] = if !referent.builtin_members().is_empty()
            || referent.reach.iter().any(|reach| {
                matches!(reach, Reach::Member { .. })
                    || matches!(reach, Reach::Included { kind, .. } if is_member_kind(*kind))
            }) {
            &[UnknownCall::Method]
        } else if referent.reach.iter().any(through_handles) {
            &[UnknownCall::Handle, UnknownCall::Super]
        } else {
            return 0;
        };
        let mut covered: Vec<(u32, u32)> = occurrences
            .iter()
            .map(|occurrence| (occurrence.expanded.start, occurrence.expanded.end))
            .chain(elsewhere.iter().copied())
            .collect();
        if reasons == [UnknownCall::Method] {
            covered.extend(self.resolved_to_other_symbol(referent, memo));
        }
        covered.sort_unstable();
        self.calls()
            .sites
            .iter()
            .filter(|site| match &site.target {
                CallTarget::Unknown {
                    name: Some(name),
                    reason,
                } => {
                    reasons.contains(reason)
                        && name
                            .trim_matches(['"', '\''])
                            .eq_ignore_ascii_case(&referent.name)
                }
                _ => false,
            })
            .filter(|site| {
                let from = covered.partition_point(|(start, _)| *start < site.at.start);
                !covered[from..]
                    .iter()
                    .take_while(|(start, _)| *start < site.at.end)
                    .any(|(_, end)| *end <= site.at.end)
            })
            .count()
    }

    /// The call hierarchy items at byte `offset` of `file`: the routines or
    /// programs the name there refers to, or else the routine that holds the
    /// offset, or else the analysed program or class itself.
    pub fn prepare_call_hierarchy(&self, file: &Path, offset: u32) -> Vec<CallItem> {
        let file = search::normalize_lexically(file);
        let mut items: Vec<CallItem> = Vec::new();
        for key in self.keys_at(&file, offset) {
            if let Some(item) = self.item_for(&key)
                && item.unresolved.is_none()
                && !items.iter().any(|known| known.same(&item))
            {
                items.push(item);
            }
        }
        if !items.is_empty() {
            return items;
        }
        let at = self.expanded_at(&file, offset).or_else(|| {
            offset
                .checked_sub(1)
                .and_then(|at| self.expanded_at(&file, at))
        });
        if let Some(virt) = at
            && let Some(routine) = self.enclosing(virt)
        {
            return self.routine_item(routine).into_iter().collect();
        }
        if self.root_path().as_deref() == Some(file.as_path()) {
            return self.unit_item().into_iter().collect();
        }
        Vec::new()
    }

    /// The callers in this unit of the thing `referent` names.
    pub fn incoming_calls(&self, referent: &Referent) -> UnitIncoming {
        let references = self.references(referent);
        let mut calls: Vec<IncomingCall> = Vec::new();
        let mut grouped: HashMap<ItemKey, usize> = HashMap::new();
        for occurrence in references.occurrences {
            if occurrence.declaration {
                continue;
            }
            let caller = match self.enclosing(occurrence.expanded.start) {
                Some(routine) => self.routine_item(routine),
                None => self.unit_item(),
            };
            let Some(caller) = caller else { continue };
            let Some(span) = self.span_in(&caller.path, occurrence.expanded) else {
                continue;
            };
            match grouped.entry(caller.key()) {
                Entry::Occupied(at) => calls[*at.get()].spans.push(span),
                Entry::Vacant(at) => {
                    at.insert(calls.len());
                    calls.push(IncomingCall {
                        from: caller,
                        spans: vec![span],
                    });
                }
            }
        }
        for call in &mut calls {
            dedupe_spans(&mut call.spans);
        }
        UnitIncoming {
            calls,
            gaps: references.gaps,
            unresolved_calls: references.unresolved_calls,
        }
    }

    /// The calls `item` makes. `Err` when this unit no longer declares it.
    pub fn outgoing_calls(&self, item: &CallItem) -> Result<Outgoing, String> {
        if item.unresolved.is_some() {
            return Ok(Outgoing::default());
        }
        if !item.declared {
            return Ok(Outgoing {
                gaps: vec![Gap::of_referent(format!(
                    "a super procedure of {} supplies `{}`: its calls are not known",
                    file_name(&item.path),
                    item.name
                ))],
                ..Outgoing::default()
            });
        }
        let root = self.root_path();
        let whole_unit = matches!(item.kind, CallItemKind::Program | CallItemKind::Class)
            && root.as_deref() == Some(search::normalize_lexically(&item.path).as_path());
        let routine = if whole_unit {
            None
        } else {
            let wanted = Target {
                path: search::normalize_lexically(&item.path),
                span: Some(item.selection),
            };
            let found = self.routines().iter().find(|routine| {
                self.place(virtual_span(routine.selection_span)).as_ref() == Some(&wanted)
            });
            match found {
                Some(routine) => Some(routine),
                None => {
                    return Err(format!(
                        "{} no longer declares `{}` there",
                        item.path.display(),
                        item.name
                    ));
                }
            }
        };
        let caller_path = search::normalize_lexically(&item.path);
        let calls = self.calls();
        let mut out: Vec<OutgoingCall> = Vec::new();
        let mut grouped: HashMap<ItemKey, usize> = HashMap::new();
        let mut items: HashMap<KeyId, CallItem> = HashMap::new();
        let mut unplaced = 0;
        for site in &calls.sites {
            oxabl_common::test_tally::count(oxabl_common::test_tally::OUTGOING_STEP);
            let enclosing = self.enclosing(site.at.start);
            if enclosing.map(|r| r.span) != routine.map(|r| r.span) {
                continue;
            }
            let (keys, shown) = self.call_keys(site);
            let mut callees: Vec<CallItem> = Vec::new();
            for key in &keys {
                oxabl_common::test_tally::count(oxabl_common::test_tally::OUTGOING_STEP);
                // Many calls name one callee: build its item once.
                let item = items
                    .entry(key_id(key))
                    .or_insert_with(|| self.item_for(key).unwrap_or_else(|| self.other_item(key)))
                    .clone();
                if !callees.iter().any(|known| known.same(&item)) {
                    callees.push(item);
                }
            }
            if callees.len() > 1 {
                let count = callees.len();
                for callee in &mut callees {
                    callee.detail = Some(format!(
                        "one of {count} targets the name can mean{}",
                        callee
                            .detail
                            .as_deref()
                            .map(|detail| format!(", {detail}"))
                            .unwrap_or_default()
                    ));
                }
            }
            if callees.is_empty() {
                callees.extend(self.unresolved_item(site));
            }
            let Some(span) = self.span_in(&caller_path, shown) else {
                unplaced += 1;
                continue;
            };
            for callee in callees {
                match grouped.entry(callee.key()) {
                    Entry::Occupied(at) => out[*at.get()].spans.push(span),
                    Entry::Vacant(at) => {
                        at.insert(out.len());
                        out.push(OutgoingCall {
                            to: callee,
                            spans: vec![span],
                        });
                    }
                }
            }
        }
        for call in &mut out {
            dedupe_spans(&mut call.spans);
        }
        let mut gaps: Vec<Gap> = self.recovered_gap().into_iter().collect();
        if unplaced > 0 {
            gaps.push(Gap::of_referent(format!(
                "{unplaced} call(s) of `{}` could not be placed in {}",
                item.name,
                file_name(&item.path)
            )));
        }
        Ok(Outgoing {
            calls: out,
            truncated: calls.truncated,
            gaps,
        })
    }

    /// What a call site calls, by the resolution go to definition uses, and
    /// the part of the expanded text to show for it.
    fn call_keys(&self, site: &CallSite) -> (Vec<Key>, VirtualSpan) {
        let whole = virtual_span(site.at);
        match &site.target {
            CallTarget::Unknown {
                reason:
                    UnknownCall::Dynamic
                    | UnknownCall::Event
                    | UnknownCall::Super
                    | UnknownCall::Unexpanded,
                ..
            }
            | CallTarget::Library(_) => return (Vec::new(), whole),
            _ => {}
        }
        match site.kind {
            CallKind::Run | CallKind::Persistent | CallKind::Remote => {
                let sites = self.model.semantic.symbols.sites();
                let runs = self.run_sites.get_or_init(|| {
                    let mut runs: Vec<usize> = (0..sites.len())
                        .filter(|at| matches!(sites[*at].target, SiteTarget::Run(_)))
                        .collect();
                    runs.sort_by_key(|at| sites[*at].span.start);
                    runs
                });
                let from = runs.partition_point(|at| sites[*at].span.start < site.at.start);
                let named = runs[from..]
                    .iter()
                    .map(|at| &sites[*at])
                    .inspect(|_| {
                        oxabl_common::test_tally::count(oxabl_common::test_tally::OUTGOING_STEP);
                    })
                    .take_while(|named| named.span.start < site.at.end)
                    .find(|named| named.span.end <= site.at.end);
                match named {
                    Some(named) => (
                        self.site_keys(&named.target, named.span)
                            .unwrap_or_default(),
                        named.span,
                    ),
                    None => (Vec::new(), whole),
                }
            }
            CallKind::Call => (self.keys_in_expanded(site.at.start), whole),
            CallKind::Publish => (Vec::new(), whole),
        }
    }

    /// The callee item for a key. `None` for a key that is no routine or
    /// program.
    fn item_for(&self, key: &Key) -> Option<CallItem> {
        match key {
            Key::TableField { .. } => None,
            Key::Undeclared { program, procedure } => Some(CallItem {
                name: procedure.clone(),
                kind: CallItemKind::Procedure,
                detail: Some(format!(
                    "not declared in {}: a super procedure of it can supply it",
                    file_name(program)
                )),
                path: program.clone(),
                span: Span { start: 0, end: 0 },
                selection: Span { start: 0, end: 0 },
                root: program.clone(),
                declared: false,
                unresolved: None,
            }),
            Key::At(Target { path, span: None }) => {
                if is_include_fragment(path) {
                    return None;
                }
                self.file_item(path)
            }
            Key::Member { class, name } => Some(CallItem {
                name: name.clone(),
                kind: CallItemKind::Method,
                detail: Some(format!(
                    "in {}, where its outline does not show it",
                    file_name(class)
                )),
                path: class.clone(),
                span: Span { start: 0, end: 0 },
                selection: Span { start: 0, end: 0 },
                root: class.clone(),
                declared: false,
                unresolved: None,
            }),
            Key::At(Target {
                path,
                span: Some(span),
            }) => {
                let outline = self.outline_of(path)?;
                let (symbol, _) = find_selected(&outline, *span)?;
                let kind = routine_kind(symbol.kind)?;
                let root = if is_include_fragment(path) {
                    self.root_path()?
                } else {
                    path.clone()
                };
                Some(CallItem {
                    name: symbol.name.clone(),
                    kind,
                    detail: symbol.detail.clone(),
                    path: path.clone(),
                    span: symbol.span,
                    selection: symbol.selection_span,
                    root,
                    declared: true,
                    unresolved: None,
                })
            }
        }
    }

    /// An item for a resolved callee that is no routine the outline shows.
    fn other_item(&self, key: &Key) -> CallItem {
        let target = key.clone().into_target();
        let span = target.span.unwrap_or(Span { start: 0, end: 0 });
        let name = self
            .run
            .file_system()
            .read(&target.path)
            .ok()
            .and_then(|text| {
                text.get(span.start as usize..span.end as usize)
                    .map(str::to_string)
            })
            .filter(|name| !name.is_empty())
            .unwrap_or_else(|| file_name(&target.path));
        CallItem {
            name,
            kind: CallItemKind::Other,
            detail: Some(file_name(&target.path)),
            root: target.path.clone(),
            path: target.path,
            span,
            selection: span,
            declared: true,
            unresolved: None,
        }
    }

    /// An item for a program or class file as a whole.
    fn file_item(&self, path: &Path) -> Option<CallItem> {
        let text = self.run.file_system().read(path).ok()?;
        Some(CallItem {
            name: file_name(path),
            kind: if is_class_file(path) {
                CallItemKind::Class
            } else {
                CallItemKind::Program
            },
            detail: path
                .parent()
                .map(|parent| parent.to_string_lossy().into_owned()),
            path: path.to_path_buf(),
            span: Span {
                start: 0,
                end: text.len() as u32,
            },
            selection: Span { start: 0, end: 0 },
            root: path.to_path_buf(),
            declared: true,
            unresolved: None,
        })
    }

    /// The analysed root as an item: the caller for code outside every routine.
    fn unit_item(&self) -> Option<CallItem> {
        let root = self.root_path()?;
        if is_include_fragment(&root) {
            return None;
        }
        self.file_item(&root)
    }

    /// The item for a routine of the expanded unit.
    fn routine_item(&self, routine: &OutlineSymbol) -> Option<CallItem> {
        let selection = self.place(virtual_span(routine.selection_span))?;
        let selection_span = selection.span?;
        let span = self
            .place(virtual_span(routine.span))
            .filter(|whole| whole.path == selection.path)
            .and_then(|whole| whole.span)
            .unwrap_or(selection_span);
        let root = self.root_path()?;
        Some(CallItem {
            name: routine.name.clone(),
            kind: routine_kind(routine.kind)?,
            detail: routine.detail.clone(),
            root: if is_include_fragment(&selection.path) {
                root
            } else {
                selection.path.clone()
            },
            path: selection.path,
            span,
            selection: selection_span,
            declared: true,
            unresolved: None,
        })
    }

    /// An item for a call whose target is not known.
    fn unresolved_item(&self, site: &CallSite) -> Option<CallItem> {
        let place = self.place(virtual_span(site.at))?;
        let span = place.span?;
        let (name, kind, why) = match &site.target {
            CallTarget::Library(name) => (
                name.clone(),
                CallItemKind::External,
                "a routine of a shared library".to_string(),
            ),
            CallTarget::Unknown { name, reason } => (
                name.clone().unwrap_or_else(|| self.call_text(site)),
                CallItemKind::Unresolved,
                unknown_reason(*reason).to_string(),
            ),
            CallTarget::Program(name) => (
                name.clone(),
                CallItemKind::Unresolved,
                "no file on the include path supplies it".to_string(),
            ),
            CallTarget::InProgram { procedure, .. } => (
                procedure.clone(),
                CallItemKind::Unresolved,
                "the program its handle runs is not found".to_string(),
            ),
            CallTarget::Procedure(name) | CallTarget::Function(name) | CallTarget::Method(name) => {
                (
                    name.clone(),
                    CallItemKind::Unresolved,
                    "its declaration did not resolve".to_string(),
                )
            }
        };
        Some(CallItem {
            name,
            kind,
            detail: Some(format!("unresolved: {why}")),
            root: self.root_path()?,
            path: place.path,
            span,
            selection: span,
            declared: true,
            unresolved: Some(why),
        })
    }

    /// A short text for a call that has no name: its first line.
    fn call_text(&self, site: &CallSite) -> String {
        let text = &self.expanded.text;
        let start = site.at.start as usize;
        let mut end = (site.at.end as usize).min(text.len());
        // A call site of an expression is its keyword; take its arguments too.
        if text.get(end..).is_some_and(|rest| rest.starts_with('(')) {
            let mut depth = 0i32;
            for (at, byte) in text.as_bytes()[end..].iter().enumerate().take(200) {
                match byte {
                    b'(' => depth += 1,
                    b')' => {
                        depth -= 1;
                        if depth == 0 {
                            end += at + 1;
                            break;
                        }
                    }
                    _ => {}
                }
            }
        }
        let line = text
            .get(start..end)
            .unwrap_or_default()
            .lines()
            .next()
            .unwrap_or_default()
            .trim()
            .trim_end_matches('.');
        let words: Vec<&str> = line.split_whitespace().collect();
        let mut shown = words.join(" ");
        if shown.chars().count() > 60 {
            shown = shown.chars().take(59).collect::<String>() + "…";
        }
        shown
    }

    /// The routines of the expanded unit, outlined once.
    pub(crate) fn routines(&self) -> &[OutlineSymbol] {
        &self.routine_tree().0
    }

    /// The routines sorted by start, and the parent of each.
    fn routine_tree(&self) -> &(Vec<OutlineSymbol>, Vec<Option<usize>>) {
        self.routines.get_or_init(|| {
            let mut routines = Vec::new();
            let parsed = self.parsed();
            let outline = crate::outline::outline_of_parsed(
                &self.expanded.text,
                parsed.tokens,
                parsed.program,
            )
            .unwrap_or_default();
            let mut stack: Vec<&OutlineSymbol> = outline.iter().collect();
            while let Some(symbol) = stack.pop() {
                if routine_kind(symbol.kind).is_some() {
                    let mut kept = symbol.clone();
                    kept.children = Vec::new();
                    routines.push(kept);
                }
                stack.extend(symbol.children.iter());
            }
            routines
                .sort_by_key(|routine| (routine.span.start, std::cmp::Reverse(routine.span.end)));
            let mut parents = Vec::with_capacity(routines.len());
            let mut open: Vec<usize> = Vec::new();
            for (at, routine) in routines.iter().enumerate() {
                while let Some(&last) = open.last()
                    && routines[last].span.end <= routine.span.start
                {
                    open.pop();
                }
                parents.push(open.last().copied());
                open.push(at);
            }
            (routines, parents)
        })
    }

    /// The innermost routine of the expanded unit that holds `virt`. Routines
    /// nest, so it is the last routine that starts at or before `virt`, or
    /// one that holds it.
    fn enclosing(&self, virt: u32) -> Option<&OutlineSymbol> {
        let (routines, parents) = self.routine_tree();
        let mut at = routines
            .partition_point(|routine| routine.span.start <= virt)
            .checked_sub(1);
        while let Some(index) = at {
            oxabl_common::test_tally::count(oxabl_common::test_tally::OUTGOING_STEP);
            let routine = &routines[index];
            if virt < routine.span.end {
                return Some(routine);
            }
            at = parents[index];
        }
        None
    }

    /// The bytes of `file` that show the expanded span `virt`: the span
    /// itself when `file` writes it, else the `{...}` reference in `file`
    /// through which it arrived.
    fn span_in(&self, file: &Path, virt: VirtualSpan) -> Option<Span> {
        let place = self.place_or_site(virt)?;
        if place.path == file {
            return place.span;
        }
        let expansions = self.expanded.include_expansions();
        let mut at = expansions
            .iter()
            .enumerate()
            .filter(|(_, expansion)| {
                expansion.expanded.start <= virt.start && virt.start < expansion.expanded.end
            })
            .min_by_key(|(_, expansion)| expansion.expanded.end - expansion.expanded.start)
            .map(|(at, _)| at);
        while let Some(index) = at {
            let expansion = expansions.get(index)?;
            let parent = match expansion.parent {
                None => self.root_path()?,
                Some(parent) => search::normalize_lexically(expansions.get(parent)?.path),
            };
            if parent == file {
                return expansion.site;
            }
            at = expansion.parent;
        }
        None
    }
}

/// The call hierarchy kind of an outline kind, for the kinds that run code.
fn routine_kind(kind: OutlineKind) -> Option<CallItemKind> {
    Some(match kind {
        OutlineKind::Procedure => CallItemKind::Procedure,
        OutlineKind::Function => CallItemKind::Function,
        OutlineKind::Method => CallItemKind::Method,
        OutlineKind::Constructor => CallItemKind::Constructor,
        OutlineKind::Destructor => CallItemKind::Destructor,
        OutlineKind::Property => CallItemKind::Property,
        OutlineKind::Trigger => CallItemKind::Trigger,
        _ => return None,
    })
}

/// The symbol whose name is at `span`, at any depth, and the kind of the
/// symbol that holds it.
pub(crate) fn find_selected(
    symbols: &[OutlineSymbol],
    span: Span,
) -> Option<(&OutlineSymbol, Option<OutlineKind>)> {
    let mut stack: Vec<(&OutlineSymbol, Option<OutlineKind>)> =
        symbols.iter().map(|s| (s, None)).collect();
    while let Some((symbol, parent)) = stack.pop() {
        if symbol.selection_span == span {
            return Some((symbol, parent));
        }
        stack.extend(
            symbol
                .children
                .iter()
                .map(|child| (child, Some(symbol.kind))),
        );
    }
    None
}

/// A [`Key`] as a value a map can hold.
type KeyId = (u8, PathBuf, Option<(u32, u32)>, String);

fn key_id(key: &Key) -> KeyId {
    match key {
        Key::At(target) => (
            0,
            target.path.clone(),
            target.span.map(|span| (span.start, span.end)),
            String::new(),
        ),
        Key::Undeclared { program, procedure } => (1, program.clone(), None, procedure.clone()),
        Key::Member { class, name } => (2, class.clone(), None, name.clone()),
        Key::TableField { table, name, .. } => (
            3,
            table.path.clone(),
            table.span.map(|span| (span.start, span.end)),
            name.clone(),
        ),
    }
}

/// The field whose name is at `span`, and the temp-table that holds it.
fn field_and_table(
    symbols: &[OutlineSymbol],
    span: Span,
) -> Option<(&OutlineSymbol, &OutlineSymbol)> {
    let mut stack: Vec<&OutlineSymbol> = symbols.iter().collect();
    while let Some(symbol) = stack.pop() {
        if symbol.kind == OutlineKind::TempTable
            && let Some(field) = symbol
                .children
                .iter()
                .find(|child| child.kind == OutlineKind::Field && child.selection_span == span)
        {
            return Some((field, symbol));
        }
        stack.extend(symbol.children.iter());
    }
    None
}

/// Whether `text` holds `name`, ignoring ASCII case.
fn contains_folded(text: &str, name: &str) -> bool {
    let (text, name) = (text.as_bytes(), name.as_bytes());
    let Some((&first, rest)) = name.split_first() else {
        return true;
    };
    if text.len() < name.len() {
        return false;
    }
    // Only a byte that folds to the first byte of the name can start it.
    let last = text.len() - name.len();
    memchr::memchr2_iter(
        first.to_ascii_lowercase(),
        first.to_ascii_uppercase(),
        &text[..=last],
    )
    .any(|at| text[at + 1..at + name.len()].eq_ignore_ascii_case(rest))
}

/// Where a name is written in a text, in any case. It is found once, so that
/// each of the many spans of the text that may hold it costs a binary search.
struct Written {
    /// The start of each place, in order.
    at: Vec<u32>,
    length: u32,
}

impl Written {
    fn of(text: &str, name: &str) -> Written {
        let (text, name) = (text.as_bytes(), name.as_bytes());
        let mut written = Written {
            at: Vec::new(),
            length: u32::try_from(name.len()).unwrap_or(u32::MAX),
        };
        let Some((&first, rest)) = name.split_first() else {
            return written;
        };
        let Some(last) = text.len().checked_sub(name.len()) else {
            return written;
        };
        written.at = memchr::memchr2_iter(
            first.to_ascii_lowercase(),
            first.to_ascii_uppercase(),
            &text[..=last],
        )
        .filter(|&at| text[at + 1..at + name.len()].eq_ignore_ascii_case(rest))
        .filter_map(|at| u32::try_from(at).ok())
        .collect();
        written
    }
}

/// Whether `text` has a word, outside string literals, that is `name` or,
/// with `abbreviated` and when `name` is one word, an abbreviation of it. A
/// name with a character that no word holds (a program path) is looked for as
/// text.
fn holds_name(text: &str, name: &str, abbreviated: bool) -> bool {
    if !name.chars().all(words::is_word_char) {
        return contains_folded(text, name);
    }
    code_outside_strings(text).any(|code| {
        code.split(|c: char| !words::is_word_char(c)).any(|word| {
            word.eq_ignore_ascii_case(name)
                || (abbreviated
                    && word.len() >= 3
                    && name
                        .as_bytes()
                        .get(..word.len())
                        .is_some_and(|head| head.eq_ignore_ascii_case(word.as_bytes())))
        })
    })
}

/// The parts of `text` outside string literals (`"..."`, `'...'`, with `~` as
/// the escape). A quote with no closing quote opens no literal, so a stray
/// quote hides nothing.
fn code_outside_strings(text: &str) -> impl Iterator<Item = &str> {
    let bytes = text.as_bytes();
    let mut parts = Vec::new();
    let (mut start, mut at) = (0, 0);
    while at < bytes.len() {
        let quote = bytes[at];
        if quote != b'"' && quote != b'\'' {
            at += 1;
            continue;
        }
        let mut end = at + 1;
        while end < bytes.len() && bytes[end] != quote {
            end += if bytes[end] == b'~' { 2 } else { 1 };
        }
        if end >= bytes.len() {
            at += 1;
            continue;
        }
        parts.push(&text[start..at]);
        start = end + 1;
        at = start;
    }
    parts.push(&text[start..]);
    parts.into_iter()
}

/// Whether other files reach the referent through a handle.
fn through_handles(reach: &Reach) -> bool {
    matches!(reach, Reach::Routine { .. })
        || matches!(
            reach,
            Reach::Included {
                kind: OutlineKind::Procedure | OutlineKind::Function,
                ..
            }
        )
}

fn unknown_reason(reason: UnknownCall) -> &'static str {
    match reason {
        UnknownCall::Dynamic => "the target is computed at run time",
        UnknownCall::Handle => "it runs through a handle that oxabl cannot follow",
        UnknownCall::Super => "a super procedure supplies it at run time",
        UnknownCall::Event => "PUBLISH: the subscribers are known at run time",
        UnknownCall::Method => "a method of an object whose class oxabl does not know",
        UnknownCall::Unexpanded => "the name holds text the preprocessor did not expand",
        UnknownCall::NotFound => "no file on the include path supplies it",
        UnknownCall::Unusable => "the file that supplies it cannot be used",
        UnknownCall::Ambiguous => "several files supply it",
        UnknownCall::NoRoutine => "the program does not declare it",
    }
}

pub(crate) fn is_class_file(path: &Path) -> bool {
    path.extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("cls"))
}

pub(crate) fn file_name(path: &Path) -> String {
    path.file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default()
}

pub(crate) fn virtual_span(span: Span) -> VirtualSpan {
    VirtualSpan {
        start: span.start,
        end: span.end,
    }
}
