//! What can name the renamed thing at run time: the calls with a computed name
//! and the strings. The rename cannot edit them, so it warns of them.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_index::calls::{ComputedForm, computed_calls, name_strings};
use oxabl_pipeline::Span;
use oxabl_workspace::FileSystem;

use super::files::{current, line_of, source_files};
use super::{DynamicUse, Held};
use crate::references::{ReferenceAnswer, ReferenceError};

/// How many places the warning lists. The counts are whole.
const MAX_PLACES: usize = 10;

/// What a rename renames, as far as a computed call can reach it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Renamed {
    Program,
    Procedure,
    Function,
    Member,
    /// A class or an interface, and whether it has a public static member.
    Class {
        statics: bool,
    },
}

impl Renamed {
    fn reached_by(self, form: ComputedForm) -> bool {
        match self {
            Renamed::Program => {
                matches!(form, ComputedForm::RunValue | ComputedForm::CreateCall)
            }
            Renamed::Procedure => matches!(
                form,
                ComputedForm::RunValue | ComputedForm::CreateCall | ComputedForm::Event(_)
            ),
            Renamed::Function => matches!(
                form,
                ComputedForm::DynamicFunction | ComputedForm::CreateCall
            ),
            Renamed::Member => matches!(
                form,
                ComputedForm::Member { name: true, .. }
                    | ComputedForm::CreateCall
                    | ComputedForm::Reflection
                    | ComputedForm::Subscribe
                    | ComputedForm::Event(_)
            ),
            Renamed::Class { statics } => match form {
                ComputedForm::DynamicNew | ComputedForm::GetClass => true,
                ComputedForm::Member { object, .. } => object && statics,
                _ => false,
            },
        }
    }
}

/// The places that the rename leaves and that can name its subject at run time.
#[derive(Debug, Default)]
pub(super) struct Places {
    /// The first of them, in the order of their files and lines.
    pub first: Vec<DynamicUse>,
    pub calls: usize,
    pub strings: usize,
}

/// One place by file and offset, so that a file that two units include gives it
/// once.
type Found = BTreeMap<(PathBuf, u32), String>;

/// The computed calls of the workspace that can reach `renamed`, the strings of
/// `answer` and the strings that are the name of a routine or a member.
pub(super) fn places(
    held: Held<'_>,
    answer: &mut ReferenceAnswer,
    renamed: Option<Renamed>,
    new_name: &str,
    cancel: &AtomicBool,
) -> Result<Places, ReferenceError> {
    let mut strings = Found::new();
    for held in &answer.dynamic {
        if let Some(span) = held
            .place
            .span
            .filter(|span| !edited(answer, &held.place.path, *span))
        {
            let at = (held.place.path.clone(), span.start);
            strings.entry(at).or_insert_with(|| held.what.clone());
        }
    }
    let mut calls = Found::new();
    let mut lines: BTreeMap<(PathBuf, u32), usize> = BTreeMap::new();
    let mut call_count = 0;
    // Without a current workspace pass only the strings of the units are known.
    let pass = renamed.and_then(|renamed| Some((renamed, current(held, answer)?)));
    if let Some((renamed, (workspace, open, fs))) = pass {
        let names = read_by_name(&workspace, answer, renamed, new_name);
        for file in source_files(&workspace, &open) {
            if cancel.load(Ordering::Relaxed) {
                return Err(ReferenceError::Cancelled);
            }
            // A file that oxabl cannot read is one the search names as skipped.
            let Ok(text) = fs.read(&file) else { continue };
            for call in computed_calls(&text) {
                if !renamed.reached_by(call.form) {
                    continue;
                }
                call_count += 1;
                if calls.len() < MAX_PLACES {
                    let at = (file.clone(), call.at.start);
                    lines.insert(at.clone(), line_of(&text, call.at.start));
                    calls.insert(at, format!("{} with a computed name", call.form.word()));
                }
            }
            for (name, what) in &names {
                for span in name_strings(&text, name) {
                    if !edited(answer, &file, span) {
                        let at = (file.clone(), span.start);
                        lines.insert(at.clone(), line_of(&text, span.start));
                        strings.entry(at).or_insert_with(|| what.clone());
                    }
                }
            }
        }
    }
    let string_count = strings.len();
    calls.extend(strings.into_iter().take(MAX_PLACES));
    let first = calls.into_iter().take(MAX_PLACES);
    let first = first.map(|(at, what)| {
        let line = lines.get(&at).copied().or_else(|| {
            let text = answer.texts.get(&at.0)?;
            Some(line_of(text, at.1))
        });
        DynamicUse {
            path: at.0,
            line: line.and_then(|line| u32::try_from(line).ok()),
            what,
        }
    });
    Ok(Places {
        first: first.collect(),
        calls: call_count,
        strings: string_count,
    })
}

/// Whether the rename edits a part of `span`: such a string is not left.
fn edited(answer: &ReferenceAnswer, file: &Path, span: Span) -> bool {
    answer.locations.iter().any(|place| {
        place.path == file
            && place
                .span
                .is_some_and(|other| other.start < span.end && span.start < other.end)
    })
}

/// The names that a string anywhere in the workspace can be read as, each with
/// what its places say: the name of a routine or of a member, and the new name
/// of a routine, which a callback or a `RUN VALUE` would then run.
fn read_by_name(
    workspace: &crate::session::WorkspaceSnapshot,
    answer: &ReferenceAnswer,
    renamed: Renamed,
    new_name: &str,
) -> Vec<(String, String)> {
    let old = &answer.name;
    let dynamic = workspace.graph.dynamic_calls();
    let routine = matches!(renamed, Renamed::Procedure | Renamed::Function);
    let read = match renamed {
        Renamed::Member => dynamic.member_read_by_string(old),
        _ => routine,
    };
    let mut names = Vec::new();
    if read {
        names.push((old.clone(), format!("a string holds `{old}`")));
    }
    if routine && !new_name.eq_ignore_ascii_case(old) {
        let what = format!(
            "a string holds the new name `{new_name}`, which can then run the renamed routine"
        );
        names.push((new_name.to_string(), what));
    }
    names
}
