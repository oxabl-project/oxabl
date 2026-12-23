//! What the workspace says about the rename of a class or an interface, beside
//! the references search: the file, the PROPATH, the strings of every file, the
//! hierarchy and the configuration. See
//! `docs/design/rename.md`, "Classes and interfaces".

use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_common::canonical_path;
use oxabl_pipeline::{
    ClassNames, ClassSubject, ClassText, DynamicUse, Span, Target, class_text, holds_word,
    in_definition,
};
use oxabl_workspace::FileSystem;

use super::Move;
use super::files::{case_twin, current, line_of, source_files};
use crate::SessionHost;
use crate::hierarchy::class_facts;
use crate::pass::OverlayFileSystem;
use crate::references::{ReferenceAnswer, ReferenceError};
use crate::session::WorkspaceSnapshot;

/// Cut each place to the last part of the name it writes: a rename changes no
/// package.
fn trim_locations(answer: &mut ReferenceAnswer) {
    for target in &mut answer.locations {
        let (Some(span), Some(text)) = (target.span, answer.texts.get(&target.path)) else {
            continue;
        };
        let Some(held) = text.get(span.start as usize..span.end as usize) else {
            continue;
        };
        if let Some(at) = held.rfind('.') {
            target.span = Some(Span {
                start: span.start + u32::try_from(at + 1).unwrap_or(0),
                end: span.end,
            });
        }
    }
}

/// What the workspace checks of a class rename read.
struct Check<'a> {
    workspace: WorkspaceSnapshot,
    fs: OverlayFileSystem,
    class: &'a ClassSubject,
    names: ClassNames<'a>,
    reasons: Vec<String>,
}

impl Check<'_> {
    /// Where the class goes, and why it cannot go there.
    fn file(&mut self, new_name: Option<&str>) -> Option<Move> {
        let path = &self.class.file;
        let stem = path.file_stem().map(|stem| stem.to_string_lossy());
        if stem.is_none_or(|stem| !stem.eq_ignore_ascii_case(self.names.simple)) {
            self.reasons.push(format!(
                "{} declares `{}`: the file and the class have different names",
                path.display(),
                self.class.qualified
            ));
        }
        let new = new_name.filter(|new| *new != self.names.simple)?;
        let extension = path.extension()?.to_string_lossy();
        let target = path.with_file_name(format!("{new}.{extension}"));
        if target.exists() || self.fs.read(&target).is_ok() {
            let case = if new.eq_ignore_ascii_case(self.names.simple) {
                ": the file system does not tell upper and lower case apart"
            } else {
                ""
            };
            self.reasons
                .push(format!("{} exists{case}", target.display()));
        }
        self.reasons.extend(case_twin(&target, path));
        Some((path.clone(), target))
    }

    /// The same class, or one of the new name, at another place of the include
    /// directories.
    fn propath(&mut self, moved: Option<&Move>) {
        let own = canonical_path(&self.class.file).ok();
        let built = self.class.file.with_extension("r");
        let built = canonical_path(&built).ok();
        let package: PathBuf = {
            let mut parts: Vec<&str> = self.class.qualified.split('.').collect();
            parts.pop();
            parts.iter().collect()
        };
        for root in self.workspace.graph.include_roots() {
            let directory = root.join(&package);
            for extension in ["cls", "r"] {
                let old = directory.join(format!("{}.{extension}", self.names.simple));
                if old.exists()
                    && canonical_path(&old).ok().is_none_or(|found| {
                        Some(&found) != own.as_ref() && Some(&found) != built.as_ref()
                    })
                {
                    self.reasons.push(format!(
                        "`{}` is also at {}, below an include directory: a program can compile \
                         against that one",
                        self.class.qualified,
                        old.display()
                    ));
                }
                let Some((_, target)) = moved else { continue };
                let new = directory.join(target.file_stem().unwrap_or_default());
                let new = new.with_extension(extension);
                let same =
                    |a: &Path, b: &Path| a == b || canonical_path(a).ok() == canonical_path(b).ok();
                if new != *target {
                    self.reasons.extend(case_twin(&new, &self.class.file));
                }
                if new.exists() && !same(&new, target) && !same(&new, &self.class.file) {
                    self.reasons.push(format!(
                        "{} is below an include directory: the new name would be that of two \
                         classes",
                        new.display()
                    ));
                }
            }
        }
    }

    /// An `oxabl.toml` that names the class, which the rename does not change.
    fn configuration(&mut self) {
        let Some(root) = &self.workspace.config.config_root else {
            return;
        };
        let path = root.join("oxabl.toml");
        let Ok(text) = self.fs.read(&path) else {
            self.reasons
                .push(format!("{} could not be read", path.display()));
            return;
        };
        let named = text.lines().position(|line| {
            let line = line.split('#').next().unwrap_or_default();
            let file = format!("{}.cls", self.names.simple);
            holds_word(line, self.names.qualified) && self.names.packaged()
                || holds_word(line, &file)
                || holds_word(line, &self.names.qualified.replace('.', "/"))
                    && self.names.packaged()
        });
        if let Some(at) = named {
            self.reasons.push(format!(
                "{}:{} names the class or its file, which a rename does not change",
                path.display(),
                at + 1
            ));
        }
    }

    /// The strings and the unread uses of every file.
    fn texts(
        &mut self,
        answer: &mut ReferenceAnswer,
        files: &[PathBuf],
        cancel: &AtomicBool,
    ) -> Result<(), ReferenceError> {
        for file in files {
            if cancel.load(Ordering::Relaxed) {
                return Err(ReferenceError::Cancelled);
            }
            // A file that oxabl cannot read is one the search names as skipped.
            let Ok(text) = self.fs.read(file) else {
                continue;
            };
            let found = class_text(&text, &self.names);
            self.strings(answer, (file, &text), &found.strings);
            let unread = !answer.searched.contains(file);
            let new = self.other_edits(answer, (file, &text), found, unread);
            if !new.is_empty() {
                answer
                    .texts
                    .entry(file.clone())
                    .or_insert_with(|| Arc::clone(&text));
                answer.locations.extend(new.into_iter().map(|span| Target {
                    path: file.clone(),
                    span: Some(span),
                }));
            }
        }
        Ok(())
    }

    /// The strings of one file that can mean the class and do not change: the
    /// rename warns of them. One that a preprocessor definition holds stops it.
    fn strings(
        &mut self,
        answer: &mut ReferenceAnswer,
        (file, text): (&Path, &Arc<str>),
        strings: &[Span],
    ) {
        let name = &self.class.qualified;
        for span in strings {
            if in_definition(text, span.start) {
                self.reasons.push(format!(
                    "{}:{} holds `{name}` in a string of a preprocessor definition: a \
                     `{{&...}}` that expands it writes the name where a rename cannot change it",
                    file.display(),
                    line_of(text, span.start)
                ));
                continue;
            }
            answer
                .texts
                .entry(file.to_path_buf())
                .or_insert_with(|| Arc::clone(text));
            answer.dynamic.push(DynamicUse {
                place: Target {
                    path: file.to_path_buf(),
                    span: Some(*span),
                },
                what: format!("a string can mean `{name}`"),
            });
        }
    }

    /// The places of one file that change and that the search does not list:
    /// the strings that are the name, and in a file that the search does not
    /// analyse the `USING` statements.
    fn other_edits(
        &mut self,
        answer: &ReferenceAnswer,
        (file, text): (&Path, &str),
        found: ClassText,
        unread: bool,
    ) -> Vec<Span> {
        let name = &self.class.qualified;
        let at = |offset: u32| format!("{}:{}", file.display(), line_of(text, offset));
        let covered = |span: &Span| {
            answer.locations.iter().any(|place| {
                place.path == file
                    && place
                        .span
                        .is_some_and(|other| other.start < span.end && span.start < other.end)
            })
        };
        let mut new: Vec<Span> = found
            .edits
            .into_iter()
            .filter(|span| !covered(span))
            .collect();
        if !unread {
            return new;
        }
        if let Some(offset) = found.glued_using {
            self.reasons.push(format!(
                "{} has a `USING` that a preprocessor name writes in part, which can name \
                 `{name}`",
                at(offset)
            ));
        }
        // A `USING` of the full name can only name the class. It is not a
        // dependency, so the search does not analyse its file.
        let simple = u32::try_from(self.names.simple.len()).unwrap_or(0);
        for (span, using) in found.written.iter().filter(|(span, _)| !covered(span)) {
            if !*using {
                self.reasons.push(format!(
                    "{} writes `{name}` and the search does not read it as a use of the class",
                    at(span.start)
                ));
                break;
            }
            new.push(Span {
                start: span.end - simple,
                end: span.end,
            });
        }
        new
    }
}

/// Make `answer` the answer of the rename of the class `class`: cut each place
/// to the last part of the name, add the strings that change and add to
/// `answer.hidden` why the rename is not safe. Gives the move of the file, for
/// a rename to a different name, and whether the class or a superclass has a
/// public static member.
pub(super) fn check(
    (host, session_root): (&SessionHost, &Path),
    answer: &mut ReferenceAnswer,
    class: &ClassSubject,
    new_name: Option<&str>,
    cancel: &AtomicBool,
) -> Result<(Option<Move>, bool), ReferenceError> {
    trim_locations(answer);
    let facts = class_facts(host, session_root, &class.file, cancel)?;
    let Some((workspace, open, fs)) = current((host, session_root), answer) else {
        return Ok((None, false));
    };
    let simple = class
        .qualified
        .rsplit_once('.')
        .map_or(class.qualified.as_str(), |(_, name)| name);
    let mut check = Check {
        workspace,
        fs,
        class,
        names: ClassNames {
            qualified: &class.qualified,
            simple,
        },
        reasons: facts.reasons.clone(),
    };
    let moved = check.file(new_name);
    check.propath(moved.as_ref());
    check.configuration();
    if let Some(serialized) = &facts.serializable {
        check.reasons.push(format!(
            "`{serialized}` is SERIALIZABLE: the name of `{}` is part of the serialized form of \
             its objects, and data that holds the old name can fail to read",
            class.qualified
        ));
    }
    let files = source_files(&check.workspace, &open);
    check.texts(answer, &files, cancel)?;
    answer.hidden.extend(check.reasons);
    Ok((moved, facts.statics))
}
