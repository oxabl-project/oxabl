//! Rename the name at a cursor across a workspace. See `docs/design/rename.md`.
//!
//! A rename edits each place that the references search finds, so it is safe
//! only when that list is complete. It fails closed: any reason the list can be
//! short, any use that writes the name another way, and any clash of the new
//! name is a refusal that names the reason, and no edit is made. The search is
//! the one of find references ([`crate::references`]), asked with the new name
//! so that each unit checks the clashes in its own scopes.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_pipeline::{HANDLE_GAP, OutlineKind, Span, check_new_name};

use crate::SessionHost;
use crate::hierarchy::{Member, NoProgress, member_family};
use crate::references::{ReferenceAnswer, ReferenceError, ReferenceQuery, answer_references};

/// What a rename edits: in each file, the byte spans that hold the old name.
#[derive(Debug, Clone, Default)]
pub struct RenameEdits {
    /// Sorted by path, and each list by start, with no overlap.
    pub files: BTreeMap<PathBuf, Vec<Span>>,
    /// The text of each file in `files`, as the spans measure it.
    pub texts: HashMap<PathBuf, Arc<str>>,
    /// The name as declared.
    pub old_name: String,
}

/// What a rename asks: the name at byte `offset` of `file`, and the new name.
#[derive(Debug, Clone, Copy)]
pub struct Ask<'a> {
    pub file: &'a Path,
    pub offset: u32,
    /// `None` asks only where the name is and whether it can be renamed.
    pub new_name: Option<&'a str>,
}

/// The result of a rename request: the edits, or every reason for a refusal.
pub type Outcome = Result<RenameEdits, Vec<String>>;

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
        return Ok(Err(vec![reason]));
    }
    let query = ReferenceQuery::Rename {
        file: ask.file.to_path_buf(),
        offset: ask.offset,
        new_name: new_name.map(str::to_string),
    };
    let mut answer = answer_references(host, session_root, root, &query, cancel)?;
    let member = answer.refusal.is_none()
        && answer.member
        && matches!(
            answer.rename_kind,
            Some(OutlineKind::Method | OutlineKind::Property)
        );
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
            Err(reasons) => return Ok(Err(reasons)),
        }
    }
    Ok(judge(&answer))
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
    for (path, text) in other.texts {
        into.texts.entry(path).or_insert(text);
    }
}

/// Turn an answer into edits, or into the reasons it cannot be.
fn judge(answer: &ReferenceAnswer) -> Outcome {
    if let Some(reason) = &answer.refusal {
        return Err(vec![reason.clone()]);
    }
    if !answer.resolved {
        return Err(vec![
            "oxabl finds no declaration of the name at the cursor".to_string(),
        ]);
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
    reasons.dedup();
    if !reasons.is_empty() {
        return Err(reasons);
    }
    let texts = files
        .keys()
        .filter_map(|path| Some((path.clone(), answer.texts.get(path)?.clone())))
        .collect();
    Ok(RenameEdits {
        files,
        texts,
        old_name: answer.name.clone(),
    })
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
