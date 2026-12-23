//! What the workspace says about the rename of a program, beside the references
//! search: the file, the PROPATH and each place of each file that can mean the
//! program. See `docs/design/rename.md`, "Programs".

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_common::canonical_path;
use oxabl_pipeline::{DynamicUse, ProgramText, Span, Target, in_definition, in_name};
use oxabl_workspace::FileSystem;

use super::Move;
use super::files::{case_twin, current, line_of, source_files};
use crate::SessionHost;
use crate::references::{ReferenceAnswer, ReferenceError};

/// A place that writes the stem of a program, with the path around it.
struct Written<'a> {
    /// Where the path starts.
    start: usize,
    /// The stem.
    stem: Span,
    /// The path and the extension.
    text: &'a str,
    directories: Vec<&'a str>,
    /// A preprocessor reference writes what comes before the path.
    glued: bool,
    extension: Option<&'a str>,
}

/// Each place of `text` that writes `stem` as the last part of a path.
fn written<'a>(text: &'a str, stem: &str) -> impl Iterator<Item = Written<'a>> {
    let bytes = text.as_bytes();
    let needle = stem.as_bytes();
    let starts =
        (0..bytes.len().saturating_sub(needle.len().saturating_sub(1))).filter(move |at| {
            !needle.is_empty()
                && bytes[*at..at + needle.len()].eq_ignore_ascii_case(needle)
                && at.checked_sub(1).is_none_or(|before| {
                    // `table.name` is not a path.
                    !in_name(bytes[before]) && bytes[before] != b'.'
                })
                && bytes.get(at + needle.len()).is_none_or(|b| !in_name(*b))
        });
    starts.filter_map(move |at| written_at(text, at, needle.len()))
}

fn written_at(text: &str, at: usize, length: usize) -> Option<Written<'_>> {
    let bytes = text.as_bytes();
    let in_path = |b: u8| in_name(b) || matches!(b, b'.' | b'/' | b'\\');
    let start = bytes[..at]
        .iter()
        .rposition(|b| !in_path(*b))
        .map_or(0, |before| before + 1);
    let after = at + length;
    let dot = bytes.get(after) == Some(&b'.');
    let extension_length = if dot {
        bytes[after + 1..]
            .iter()
            .take_while(|b| in_name(**b))
            .count()
    } else {
        0
    };
    let extension = (extension_length > 0)
        .then(|| text.get(after + 1..after + 1 + extension_length))
        .flatten();
    let end = after + extension.map_or(0, |extension| extension.len() + 1);
    let mut directories: Vec<&str> = text.get(start..at)?.split(['/', '\\']).collect();
    // The part after the last separator, which is empty.
    directories.pop();
    Some(Written {
        start,
        stem: Span {
            start: u32::try_from(at).ok()?,
            end: u32::try_from(after).ok()?,
        },
        text: text.get(start..end)?,
        directories,
        glued: start.checked_sub(1).is_some_and(|b| bytes[b] == b'}'),
        extension,
    })
}

fn context_of<'a>(text: &ProgramText<'a>, offset: u32) -> Context<'a> {
    text.string_at(offset)
        .map_or(Context::Code, Context::String)
}

/// Where a place is, which says what a name with no extension means there.
#[derive(Clone, Copy)]
enum Context<'a> {
    /// The content of a string.
    String(&'a str),
    Code,
}

/// The program, as the paths of a workspace can write it.
struct Program {
    file: PathBuf,
    stem: String,
    extension: String,
    roots: Vec<PathBuf>,
    /// The files of the workspace, in lower case.
    known: BTreeSet<String>,
}

fn lower(path: &Path) -> String {
    path.to_string_lossy().to_ascii_lowercase()
}

impl Program {
    /// The paths of the program below the include directories, with `/`.
    fn relative(&self) -> Vec<String> {
        let below = self
            .roots
            .iter()
            .filter_map(|root| self.file.strip_prefix(root).ok());
        below
            .map(|path| {
                let parts: Vec<_> = path.iter().map(|part| part.to_string_lossy()).collect();
                parts.join("/")
            })
            .collect()
    }

    /// How many directories a relative path of the program can have.
    fn depth(&self) -> usize {
        let depths = self.relative();
        let depths = depths.iter().map(|path| path.matches('/').count());
        depths.max().unwrap_or(0)
    }

    /// How many directories of the program `place` writes, when its path can
    /// mean the file `stem` beside the program.
    fn matched(&self, place: &Written<'_>, stem: &str) -> Option<usize> {
        let mut directories = place.directories.as_slice();
        let mut open = place.glued;
        if place.glued && directories.first().is_some_and(|first| !first.is_empty()) {
            directories = &directories[1..];
        }
        // What stands before an empty, a `.` or a `..` part is not known.
        let unknown = |part: &&str| matches!(*part, "" | "." | "..");
        if let Some(at) = directories.iter().rposition(unknown) {
            directories = &directories[at + 1..];
            open = true;
        }
        let depth = self.depth();
        if directories.len() > depth && !open {
            return None;
        }
        let own: Vec<String> = self.file.parent()?.iter().map(lower_part).collect();
        let pairs = directories.iter().rev().zip(own.iter().rev()).take(depth);
        let mut count = 0;
        for (written, own) in pairs {
            if !written.eq_ignore_ascii_case(own) {
                return None;
            }
            count += 1;
        }
        if !open && self.means_another(directories, stem) {
            return None;
        }
        Some(count)
    }

    /// Whether the path `directories/stem` is another file below an include
    /// directory, and not the program or the file that it becomes.
    fn means_another(&self, directories: &[&str], stem: &str) -> bool {
        let file = format!("{stem}.{}", self.extension);
        let target = lower(&self.file.with_file_name(&file));
        let candidates = self.roots.iter().map(|root| {
            let mut path = root.clone();
            path.extend(directories);
            path.push(&file);
            lower(&path)
        });
        let mut another = false;
        for candidate in candidates {
            if candidate == target {
                return false;
            }
            another |= self.known.contains(&candidate);
        }
        another
    }

    /// Whether `place` can mean the file `stem` beside the program.
    fn meant_by(&self, text: &str, place: &Written<'_>, stem: &str, context: Context<'_>) -> bool {
        let ours = |extension: &str| {
            extension.eq_ignore_ascii_case(&self.extension) || extension.eq_ignore_ascii_case("r")
        };
        if place.extension.is_some_and(|extension| !ours(extension)) {
            return false;
        }
        let Some(matched) = self.matched(place, stem) else {
            return false;
        };
        if place.extension.is_some() || matched > 0 {
            return true;
        }
        match context {
            // With a separator it is a path. `*` is the wildcard of MATCHES.
            Context::String(content) => {
                !place.directories.is_empty()
                    || content.split(',').any(|item| {
                        let item = item.trim().trim_matches('*');
                        item.eq_ignore_ascii_case(place.text)
                    })
            }
            Context::Code => {
                let before = text.get(..place.start).unwrap_or_default().trim_end();
                let word = before
                    .rsplit(char::is_whitespace)
                    .next()
                    .unwrap_or_default();
                before.ends_with('{')
                    || (!place.directories.is_empty()
                        && ["RUN", "COMPILE"]
                            .iter()
                            .any(|verb| word.eq_ignore_ascii_case(verb)))
            }
        }
    }
}

fn lower_part(part: &std::ffi::OsStr) -> String {
    part.to_string_lossy().to_ascii_lowercase()
}

/// Whether the path `place` in `file` is in a string that only the runtime
/// reads, which the rename warns of. A `.df` file names a trigger procedure,
/// a `RUN "x.p"` is a plain statement and a preprocessor definition is code.
fn read_at_run_time(
    file: &Path,
    read: &ProgramText<'_>,
    place: &Written<'_>,
    context: Context<'_>,
) -> bool {
    let schema = file
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("df"));
    matches!(context, Context::String(_))
        && !schema
        && !read.runs(place.start, place.stem.start)
        && !in_definition(read.code(), place.stem.start)
}

fn warn(answer: &mut ReferenceAnswer, file: &Path, text: &Arc<str>, at: Span, what: String) {
    answer
        .texts
        .entry(file.to_path_buf())
        .or_insert_with(|| Arc::clone(text));
    answer.dynamic.push(DynamicUse {
        place: Target {
            path: file.to_path_buf(),
            span: Some(at),
        },
        what,
    });
}

/// Cut each place to the stem of the path it writes.
fn trim_locations(answer: &mut ReferenceAnswer, stem: &str) {
    for target in &mut answer.locations {
        let (Some(span), Some(text)) = (target.span, answer.texts.get(&target.path)) else {
            continue;
        };
        let Some(held) = text.get(span.start as usize..span.end as usize) else {
            continue;
        };
        if let Some(found) = written(held, stem).last() {
            target.span = Some(Span {
                start: span.start + found.stem.start,
                end: span.start + found.stem.end,
            });
        }
    }
}

/// What the workspace checks of a program rename read.
struct Check {
    program: Program,
    /// The new stem, when it is another name.
    new: Option<String>,
    reasons: Vec<String>,
    /// Whether a `RUN` with no path and no extension gets the new name.
    bare: bool,
    /// The first file that declares a routine of the new name.
    routine: Option<PathBuf>,
}

impl Check {
    fn name(&self) -> String {
        let relative = self.program.relative();
        relative
            .first()
            .cloned()
            .unwrap_or_else(|| self.program.file.display().to_string())
    }

    /// Where the program goes, and why it cannot go there.
    fn file(&mut self, fs: &dyn FileSystem, new_name: Option<&str>) -> Option<Move> {
        let path = self.program.file.clone();
        if self.program.extension.eq_ignore_ascii_case("w") {
            let control = path.with_extension("wrx");
            if control.exists() {
                self.reasons.push(format!(
                    "{} holds the control data of the window, which a rename does not move",
                    control.display()
                ));
            }
        }
        let new = new_name.filter(|new| *new != self.program.stem)?;
        let target = path.with_file_name(format!("{new}.{}", path.extension()?.to_string_lossy()));
        if target.exists() || fs.read(&target).is_ok() {
            let case = if new.eq_ignore_ascii_case(&self.program.stem) {
                ": the file system does not tell upper and lower case apart"
            } else {
                ""
            };
            self.reasons
                .push(format!("{} exists{case}", target.display()));
        }
        self.reasons.extend(case_twin(&target, &path));
        Some((path, target))
    }

    /// The same program, or one of the new name, at another place of the
    /// include directories.
    fn propath(&mut self, target: Option<&Path>) {
        let program = &self.program;
        let same = |a: &Path, b: &Path| canonical_path(a).ok() == canonical_path(b).ok();
        let built = program.file.with_extension("r");
        for relative in program.relative() {
            for root in &program.roots {
                for extension in ["p", "w", "r"] {
                    let old = root.join(&relative).with_extension(extension);
                    if old.exists() && !same(&old, &program.file) && !same(&old, &built) {
                        self.reasons.push(format!(
                            "`{relative}` is also at {}, below an include directory: a RUN can \
                             run that one",
                            old.display()
                        ));
                    }
                    let Some(target) = target else { continue };
                    let new = root.join(&relative);
                    let new = new.with_file_name(target.file_name().unwrap_or_default());
                    let new = new.with_extension(extension);
                    if new != target {
                        self.reasons.extend(case_twin(&new, &program.file));
                    }
                    if new.exists() && !same(&new, target) && !same(&new, &program.file) {
                        self.reasons.push(format!(
                            "{} is below an include directory: the new name would be that of two \
                             programs",
                            new.display()
                        ));
                    }
                }
            }
        }
    }

    /// Whether `place` is the name of a `RUN` that writes the path of the
    /// program below an include directory. The search does not list a program
    /// that runs itself, and `propath` refuses a second program at that path.
    fn runs_itself(&self, text: &ProgramText<'_>, place: &Written<'_>) -> bool {
        let path = place.text.replace('\\', "/");
        let mut own = self.program.relative().into_iter();
        text.runs(place.start, place.stem.start)
            && own.any(|relative| relative.eq_ignore_ascii_case(&path))
    }

    /// Whether `place` is in the string of a `RUN VALUE` that writes the path
    /// of the program below an include directory, and nothing else.
    fn runs_value(&self, text: &ProgramText<'_>, place: &Written<'_>) -> bool {
        let Some(content) = text.string_at(place.stem.start) else {
            return false;
        };
        let content = content.replace('\\', "/");
        let mut own = self.program.relative().into_iter();
        text.runs_value(place.stem.start)
            && own.any(|relative| relative.eq_ignore_ascii_case(&content))
    }

    /// The places of one source or `.df` file: gives the places to edit that the
    /// search does not list.
    fn source(&mut self, answer: &mut ReferenceAnswer, file: &Path, text: &Arc<str>) -> Vec<Span> {
        let read = ProgramText::new(text);
        let code = read.code();
        let at = |offset: u32| format!("{}:{}", file.display(), line_of(text, offset));
        let listed = |answer: &ReferenceAnswer, span: Span| {
            answer.locations.iter().any(|place| {
                place.path == file
                    && place
                        .span
                        .is_some_and(|other| other.start < span.end && span.start < other.end)
            })
        };
        let mut edits = Vec::new();
        for place in written(code, &self.program.stem) {
            let context = context_of(&read, place.stem.start);
            let bare = place.directories.is_empty() && place.extension.is_none();
            if listed(answer, place.stem) {
                self.bare |= bare;
                continue;
            }
            if !self
                .program
                .meant_by(code, &place, &self.program.stem, context)
            {
                continue;
            }
            let before = code.get(..place.start).unwrap_or_default().trim_end();
            let include = matches!(context, Context::Code)
                && before.ends_with('{')
                && !place.glued
                && place.extension.is_some_and(|extension| {
                    extension.eq_ignore_ascii_case(&self.program.extension)
                });
            let runs_itself = file == self.program.file && self.runs_itself(&read, &place);
            if include || runs_itself || self.runs_value(&read, &place) {
                edits.push(place.stem);
            } else if read_at_run_time(file, &read, &place, context) {
                let what = format!(
                    "a string holds `{}`, which can mean `{}`",
                    place.text,
                    self.name()
                );
                warn(answer, file, text, place.stem, what);
            } else {
                self.reasons.push(format!(
                    "{} writes `{}`, which can mean `{}`, in a place that a rename does not \
                     change",
                    at(place.stem.start),
                    place.text,
                    self.name()
                ));
            }
        }
        self.taken(answer, file, text, &read);
        edits
    }

    /// The places of one file that write the new name already.
    fn taken(
        &mut self,
        answer: &mut ReferenceAnswer,
        file: &Path,
        text: &Arc<str>,
        read: &ProgramText<'_>,
    ) {
        let Some(new) = self.new.clone() else { return };
        if new.eq_ignore_ascii_case(&self.program.stem) {
            return;
        }
        if self.routine.is_none() && read.declares_routine(&new) {
            self.routine = Some(file.to_path_buf());
        }
        let code = read.code();
        for place in written(code, &new) {
            let context = context_of(read, place.stem.start);
            if !self.program.meant_by(code, &place, &new, context) {
                continue;
            }
            if read_at_run_time(file, read, &place, context) {
                let what = format!(
                    "a string holds `{}`, which would run the renamed program",
                    place.text
                );
                warn(answer, file, text, place.stem, what);
            } else {
                self.reasons.push(format!(
                    "{}:{} writes `{}`, which would run the renamed program",
                    file.display(),
                    line_of(text, place.stem.start),
                    place.text
                ));
                break;
            }
        }
    }

    /// The paths of `oxabl.toml` to edit, and why another mention of the
    /// program stops the rename.
    fn configuration(&mut self, config_root: &Path, file: &Path, text: &str) -> Vec<Span> {
        let own = self.program.file.strip_prefix(config_root).ok();
        let own = own.map(|path| {
            let parts: Vec<_> = path.iter().map(|part| part.to_string_lossy()).collect();
            parts.join("/")
        });
        let mut edits = Vec::new();
        let mut offset = 0;
        for (number, line) in text.split_inclusive('\n').enumerate() {
            let code = line.split('#').next().unwrap_or_default();
            for place in written(code, &self.program.stem) {
                let quoted = place
                    .start
                    .checked_sub(1)
                    .and_then(|before| code.get(before..))
                    .and_then(|rest| {
                        let quote = rest.chars().next().filter(|c| matches!(c, '"' | '\''))?;
                        rest.get(1..)?.split(quote).next()
                    });
                if quoted.is_some_and(|quoted| {
                    own.as_deref()
                        .is_some_and(|own| own.eq_ignore_ascii_case(quoted))
                }) {
                    let start = u32::try_from(offset).unwrap_or(0);
                    edits.push(Span {
                        start: start + place.stem.start,
                        end: start + place.stem.end,
                    });
                } else if self.program.meant_by(
                    code,
                    &place,
                    &self.program.stem,
                    Context::String(place.text),
                ) {
                    self.reasons.push(format!(
                        "{}:{} writes `{}`, which can mean `{}`: a rename changes only the exact \
                         path of the program",
                        file.display(),
                        number + 1,
                        place.text,
                        self.name()
                    ));
                }
            }
            offset += line.len();
        }
        edits
    }
}

fn add_places(answer: &mut ReferenceAnswer, file: &Path, text: &Arc<str>, places: Vec<Span>) {
    if places.is_empty() {
        return;
    }
    answer
        .texts
        .entry(file.to_path_buf())
        .or_insert_with(|| Arc::clone(text));
    answer
        .locations
        .extend(places.into_iter().map(|span| Target {
            path: file.to_path_buf(),
            span: Some(span),
        }));
}

/// Make `answer` the answer of the rename of the program `file`: cut each place
/// to the stem, add the other places that change and add to `answer.hidden`
/// why the rename is not safe. Gives the move of the file, for a rename to a
/// different name.
pub(super) fn check(
    held: (&SessionHost, &Path),
    answer: &mut ReferenceAnswer,
    file: &Path,
    new_name: Option<&str>,
    cancel: &AtomicBool,
) -> Result<Option<Move>, ReferenceError> {
    let part = |part: Option<&std::ffi::OsStr>| {
        part.map(|part| part.to_string_lossy().into_owned())
            .unwrap_or_default()
    };
    let stem = part(file.file_stem());
    trim_locations(answer, &stem);
    answer.name.clone_from(&stem);
    let Some((workspace, open, fs)) = current(held, answer) else {
        return Ok(None);
    };
    let config_root = workspace.config.config_root.clone();
    let mut roots = workspace.graph.include_roots().to_vec();
    if roots.is_empty() {
        roots.extend(config_root.clone());
    }
    let mut files = source_files(&workspace, &open);
    let schema = workspace.config.schema_files.iter().cloned();
    let tracked = workspace.graph.tracked_files().into_iter();
    let dumps = tracked.filter(|path| {
        path.extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("df"))
    });
    files.extend(schema.chain(dumps));
    files.sort();
    files.dedup();
    let mut check = Check {
        program: Program {
            file: file.to_path_buf(),
            stem: stem.clone(),
            extension: part(file.extension()),
            roots,
            known: files.iter().map(|path| lower(path)).collect(),
        },
        new: new_name.filter(|new| *new != stem).map(str::to_string),
        reasons: Vec::new(),
        bare: false,
        routine: None,
    };
    let moved = check.file(&fs, new_name);
    check.propath(moved.as_ref().map(|(_, target)| target.as_path()));
    for path in &files {
        if cancel.load(Ordering::Relaxed) {
            return Err(ReferenceError::Cancelled);
        }
        // A file that oxabl cannot read is one the search names as skipped.
        let Ok(text) = fs.read(path) else { continue };
        let edits = check.source(answer, path, &text);
        add_places(answer, path, &text, edits);
    }
    if let Some(root) = &config_root {
        let path = root.join("oxabl.toml");
        match fs.read(&path) {
            Ok(text) => {
                let edits = check.configuration(root, &path, &text);
                add_places(answer, &path, &text, edits);
            }
            Err(_) => check
                .reasons
                .push(format!("{} could not be read", path.display())),
        }
    }
    if let (true, Some(file), Some(new)) = (check.bare, &check.routine, &check.new) {
        check.reasons.push(format!(
            "a RUN with no extension gets the name `{new}`, and {} declares a routine `{new}`, \
             which that RUN would run",
            file.display()
        ));
    }
    answer.hidden.extend(check.reasons);
    Ok(moved)
}
