//! The calls with a computed name that can reach what a rename renames. The
//! rename cannot edit them, so it warns of them.

use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_index::calls::{ComputedForm, computed_calls};
use oxabl_workspace::FileSystem;

use super::files::{current, line_of, source_files};
use super::{DynamicUse, Held};
use crate::references::{ReferenceAnswer, ReferenceError};

/// How many places the warning lists. The count is whole.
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

/// The first places of the computed calls of the workspace that can reach
/// `renamed`, and how many there are.
pub(super) fn places(
    held: Held<'_>,
    answer: &mut ReferenceAnswer,
    renamed: Renamed,
    cancel: &AtomicBool,
) -> Result<(Vec<DynamicUse>, usize), ReferenceError> {
    let (mut places, mut total) = (Vec::new(), 0);
    let Some((workspace, open, fs)) = current(held, answer) else {
        return Ok((places, total));
    };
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
            total += 1;
            if places.len() < MAX_PLACES {
                places.push(DynamicUse {
                    path: file.clone(),
                    line: u32::try_from(line_of(&text, call.at.start)).ok(),
                    what: format!("{} with a computed name", call.form.word()),
                });
            }
        }
    }
    Ok((places, total))
}
