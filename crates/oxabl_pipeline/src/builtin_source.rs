//! The class sources of the built-in `OpenEdge.*` and `Ccs.*` types.
//!
//! An OpenEdge installation ships these types as ABL source, inside procedure libraries. A
//! person extracts the libraries once into the folder that `[workspace.sources].dlc` (or
//! `OXABL_DLC_SOURCES`) names (`docs/design/builtin-classes.md`, "Class sources"). This module
//! reads one plain `.cls` file for one type, at `<dlc>/<package path>.cls`, and nothing else: it
//! never lists or walks the folder, and a `Progress.*` type has no source.
//!
//! The source gives locations and doc comments only. The members of a type come from the shipped
//! catalog, so a member that the catalog has and the file does not show has no location.

use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_index::search::normalize_lexically;
use oxabl_semantic::builtin::BuiltinMemberKind;
use oxabl_workspace::FileSystem;

use crate::navigate::Target;
use crate::outline::{OutlineKind, OutlineSymbol, outline};

/// The packages that an installation ships as source.
const SHIPPED_PACKAGES: [&str; 2] = ["OpenEdge.", "Ccs."];

/// The largest class file read, and parsed. The sources of the installation are far smaller.
const MAX_BYTES: usize = 4 << 20;

/// The file of the built-in type `type_name` under the folder `dlc`: `<dlc>/<package path>.cls`.
/// `None` for a type that has no source (a `Progress.*` type), and for a name that is not made
/// of plain name parts.
pub fn class_path(dlc: &Path, type_name: &str) -> Option<PathBuf> {
    let shipped = SHIPPED_PACKAGES.iter().any(|package| {
        type_name
            .get(..package.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(package))
    });
    if !shipped {
        return None;
    }
    let plain = |part: &str| {
        !part.is_empty()
            && part
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'-'))
    };
    let parts: Vec<&str> = type_name.split('.').collect();
    if !parts.iter().all(|part| plain(part)) {
        return None;
    }
    let mut path = dlc.to_path_buf();
    for part in &parts[..parts.len() - 1] {
        path.push(part);
    }
    path.push(format!("{}.cls", parts[parts.len() - 1]));
    Some(path)
}

/// Whether the file at `path` may be read: a path on disk must be a regular file of at most
/// `MAX_BYTES`, so a pipe or a device cannot block the reader, and a huge file is never read.
/// Nothing on disk is left to the file system of the run, which may hold the text in memory;
/// any other failure to look is a no (fail closed).
fn may_read(path: &Path) -> bool {
    match std::fs::metadata(path) {
        Ok(meta) => meta.is_file() && meta.len() <= MAX_BYTES as u64,
        Err(error) => error.kind() == io::ErrorKind::NotFound,
    }
}

/// The class file of one built-in type, outlined once.
#[derive(Debug)]
pub struct ClassSource {
    path: PathBuf,
    text: Arc<str>,
    symbols: Vec<OutlineSymbol>,
}

impl ClassSource {
    /// Read the source of `type_name` from `dlc` through `fs`. `None` when the type has no
    /// source, the file is not there, or it does not declare the type.
    pub fn read(fs: &dyn FileSystem, dlc: &Path, type_name: &str) -> Option<ClassSource> {
        ClassSource::read_with(dlc, type_name, |path| fs.read(path).ok())
    }

    /// [`ClassSource::read`] with the reader of the caller (a file system over open buffers).
    /// The one rule of what may be read is here: the reader is called only for a path that
    /// passes `may_read`.
    pub fn read_with(
        dlc: &Path,
        type_name: &str,
        read: impl FnOnce(&Path) -> Option<Arc<str>>,
    ) -> Option<ClassSource> {
        let path = class_path(dlc, type_name)?;
        if !may_read(&path) {
            return None;
        }
        ClassSource::parse(&path, read(&path)?, type_name)
    }

    /// The source of `type_name` that `text` holds, read from `path`. `None` when `text` does
    /// not declare that type or is too large.
    pub fn parse(path: &Path, text: Arc<str>, type_name: &str) -> Option<ClassSource> {
        if text.len() > MAX_BYTES {
            return None;
        }
        let symbols = outline(&text).ok()?;
        let source = ClassSource {
            path: normalize_lexically(path),
            text,
            symbols,
        };
        let class = source.class()?;
        class.name.eq_ignore_ascii_case(type_name).then_some(source)
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    /// The text the spans of the targets measure.
    pub fn text(&self) -> &Arc<str> {
        &self.text
    }

    fn class(&self) -> Option<&OutlineSymbol> {
        self.symbols.iter().find(|symbol| {
            matches!(
                symbol.kind,
                OutlineKind::Class | OutlineKind::Interface | OutlineKind::Enum
            )
        })
    }

    fn target(&self, span: Span) -> Target {
        Target {
            path: self.path.clone(),
            span: Some(span),
        }
    }

    /// The whole declaration of the type and the bytes of its name.
    pub fn type_spans(&self) -> Option<(Span, Span)> {
        self.class().map(|class| (class.span, class.selection_span))
    }

    /// The name of the type in its header.
    pub fn type_target(&self) -> Option<Target> {
        self.class().map(|class| self.target(class.selection_span))
    }

    /// The members of the type that the file declares with this `name` and `kind`, in file order:
    /// one for each overload of a method. A constructor has the name of the type, so only its
    /// kind counts. Empty when the file shows none.
    fn members<'s>(
        &'s self,
        name: &'s str,
        kind: BuiltinMemberKind,
    ) -> impl Iterator<Item = &'s OutlineSymbol> {
        let wanted = outline_kind(kind);
        self.class()
            .into_iter()
            .flat_map(|class| class.children.iter())
            .filter(move |member| {
                member.kind == wanted
                    && (kind == BuiltinMemberKind::Constructor
                        || member.name.eq_ignore_ascii_case(name))
            })
    }

    /// Where the file declares the member `name` of this `kind`.
    pub fn member_targets(&self, name: &str, kind: BuiltinMemberKind) -> Vec<Target> {
        self.members(name, kind)
            .map(|member| self.target(member.selection_span))
            .collect()
    }

    /// The doc comment of each declaration of the member `name` of this `kind` that has one,
    /// in file order.
    pub fn member_docs(&self, name: &str, kind: BuiltinMemberKind) -> Vec<String> {
        self.members(name, kind)
            .filter_map(|member| doc_comment(&self.text, member.span.start as usize))
            .collect()
    }
}

fn outline_kind(kind: BuiltinMemberKind) -> OutlineKind {
    match kind {
        BuiltinMemberKind::Constructor => OutlineKind::Constructor,
        BuiltinMemberKind::Method => OutlineKind::Method,
        BuiltinMemberKind::Property => OutlineKind::Property,
        BuiltinMemberKind::Event => OutlineKind::Event,
        BuiltinMemberKind::Variable => OutlineKind::Variable,
        BuiltinMemberKind::EnumValue => OutlineKind::EnumMember,
    }
}

/// The doc comment that stands directly above the declaration that starts at byte `start` of
/// `text`: a block comment, or a run of `//` lines, with no blank line between it and the
/// declaration. Annotation lines (`@name`) may stand between them. The comment marks, the lines
/// of dashes and the common indent are removed. `None` when there is none, or it is empty.
fn doc_comment(text: &str, start: usize) -> Option<String> {
    let head = text.get(..start)?;
    let mut lines: Vec<&str> = head.split('\n').collect();
    // The text before the declaration on its own line must be blank.
    if !lines.pop()?.trim().is_empty() {
        return None;
    }
    // An annotation line is no comment: the last line of a block comment may start with `@tag`.
    while lines.last().is_some_and(|line| {
        let line = line.trim();
        line.starts_with('@') && !line.ends_with("*/")
    }) {
        lines.pop();
    }
    let last = lines.last()?.trim();
    let comment: Vec<&str> = if last.ends_with("*/") {
        let from = lines
            .iter()
            .rposition(|line| line.trim().starts_with("/*"))?;
        let own = &lines[from..];
        // A closing mark before the last line means the block above is another comment.
        if own[..own.len() - 1].iter().any(|line| line.contains("*/")) {
            return None;
        }
        own.to_vec()
    } else if last.starts_with("//") {
        let from = lines
            .iter()
            .rposition(|line| !line.trim().starts_with("//"))
            .map_or(0, |at| at + 1);
        lines[from..].to_vec()
    } else {
        return None;
    };
    clean(&comment)
}

/// The text of the comment `lines`, without its marks, its rules of dashes and its indent.
fn clean(lines: &[&str]) -> Option<String> {
    let line_comments = lines[0].trim_start().starts_with("//");
    let last = lines.len() - 1;
    let mut rows: Vec<String> = lines
        .iter()
        .enumerate()
        .map(|(at, line)| {
            let mut row = line.trim_end();
            if line_comments {
                let body = row.trim_start().strip_prefix("//").unwrap_or(row);
                return body.strip_prefix(' ').unwrap_or(body).to_string();
            }
            if at == 0 {
                row = row.trim_start().strip_prefix("/*").unwrap_or(row);
            }
            if at == last {
                row = row.strip_suffix("*/").unwrap_or(row).trim_end();
            }
            row.to_string()
        })
        .collect();
    // The first line of a block follows its opening mark, so only the others give the indent.
    let skip = usize::from(!line_comments);
    let starred = rows
        .iter()
        .skip(skip)
        .filter(|row| !is_rule(row))
        .all(|row| row.trim_start().starts_with('*'));
    for (at, row) in rows.iter_mut().enumerate() {
        if is_rule(row) {
            row.clear();
        } else if starred && at >= skip {
            let body = row.trim_start().trim_start_matches('*');
            *row = body.strip_prefix(' ').unwrap_or(body).to_string();
        }
    }
    let indent = rows
        .iter()
        .skip(skip)
        .filter(|row| !row.trim().is_empty())
        .map(|row| row.chars().take_while(|c| c.is_whitespace()).count())
        .min()
        .unwrap_or(0);
    let mut out: Vec<String> = Vec::with_capacity(rows.len());
    for (at, row) in rows.iter().enumerate() {
        let text = if at < skip {
            row.trim().to_string()
        } else {
            row.chars()
                .skip(indent)
                .collect::<String>()
                .trim_end()
                .to_string()
        };
        if text.is_empty() && out.last().is_none_or(String::is_empty) {
            continue;
        }
        out.push(text);
    }
    while out.last().is_some_and(String::is_empty) {
        out.pop();
    }
    (!out.is_empty()).then(|| out.join("\n"))
}

/// Whether `row` is blank or a rule of dashes, equals signs or stars.
fn is_rule(row: &str) -> bool {
    row.trim()
        .chars()
        .all(|c| matches!(c, '-' | '=' | '*' | '_'))
}

#[cfg(test)]
mod tests {
    use std::sync::atomic::{AtomicUsize, Ordering};

    use oxabl_workspace::RealFileSystem;

    use super::*;

    /// The real file system, with a count of the reads that reach it.
    struct Counting(AtomicUsize);

    impl FileSystem for Counting {
        fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
            self.0.fetch_add(1, Ordering::SeqCst);
            RealFileSystem.read(path)
        }

        fn exists(&self, path: &Path) -> bool {
            RealFileSystem.exists(path)
        }
    }

    const SMALL: &str = "CLASS OpenEdge.Core.Small:\nEND CLASS.\n";

    /// A folder with the file of `OpenEdge.Core.<name>` holding `text`, and its path.
    fn folder_with(name: &str, text: &str) -> (tempfile::TempDir, PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        let file = class_path(dir.path(), &format!("OpenEdge.Core.{name}")).unwrap();
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        std::fs::write(&file, text).unwrap();
        (dir, file)
    }

    #[test]
    fn a_class_file_over_the_limit_is_not_read_at_all() {
        let mut big = String::from("CLASS OpenEdge.Core.Big:\nEND CLASS.\n");
        big.push_str(&"/* padding */\n".repeat(MAX_BYTES / 14 + 1));
        assert!(big.len() > MAX_BYTES);
        let (dir, _) = folder_with("Big", &big);
        let fs = Counting(AtomicUsize::new(0));
        assert!(ClassSource::read(&fs, dir.path(), "OpenEdge.Core.Big").is_none());
        assert_eq!(
            fs.0.load(Ordering::SeqCst),
            0,
            "the file was read before its size was checked"
        );

        // A file under the limit is read, once.
        let (dir, _) = folder_with("Small", SMALL);
        assert!(ClassSource::read(&fs, dir.path(), "OpenEdge.Core.Small").is_some());
        assert_eq!(fs.0.load(Ordering::SeqCst), 1);
    }

    #[cfg(unix)]
    #[test]
    fn a_pipe_in_place_of_a_class_file_gives_no_source_and_does_not_block() {
        use std::process::Command;
        use std::sync::mpsc;
        use std::time::Duration;

        let (dir, file) = folder_with("Piped", SMALL);
        std::fs::remove_file(&file).unwrap();
        let made = Command::new("mkfifo").arg(&file).status().expect("mkfifo");
        assert!(made.success());
        // A read of the pipe blocks until a writer opens it, so it runs on a thread that the
        // test abandons when the code under test hangs.
        let (sender, receiver) = mpsc::channel();
        let root = dir.path().to_path_buf();
        std::thread::spawn(move || {
            let fs = Counting(AtomicUsize::new(0));
            let found = ClassSource::read(&fs, &root, "OpenEdge.Core.Piped").is_some();
            let _ = sender.send((found, fs.0.load(Ordering::SeqCst)));
        });
        let answer = receiver.recv_timeout(Duration::from_secs(10));
        assert_eq!(
            answer,
            Ok((false, 0)),
            "a pipe must give no source and must not be opened"
        );
    }

    #[test]
    fn the_path_of_a_shipped_type_is_its_package_path() {
        let dlc = Path::new("/d");
        assert_eq!(
            class_path(dlc, "OpenEdge.Core.String"),
            Some(PathBuf::from("/d/OpenEdge/Core/String.cls"))
        );
        assert_eq!(
            class_path(dlc, "Ccs.Common.IManager"),
            Some(PathBuf::from("/d/Ccs/Common/IManager.cls"))
        );
    }

    #[test]
    fn a_type_with_no_source_or_a_name_that_is_no_path_has_none() {
        let dlc = Path::new("/d");
        assert_eq!(class_path(dlc, "Progress.Lang.Object"), None);
        assert_eq!(class_path(dlc, "OpenEdge"), None);
        assert_eq!(class_path(dlc, "OpenEdge..Core"), None);
        assert_eq!(class_path(dlc, "OpenEdge.Core.../x"), None);
        assert_eq!(class_path(dlc, "OpenEdge.Core.A/B"), None);
        assert_eq!(class_path(dlc, "OpenEdge.Core.A\\B"), None);
    }

    /// The doc comment above the first `METHOD` of `text`.
    fn doc(text: &str) -> Option<String> {
        doc_comment(text, text.find("METHOD").unwrap())
    }

    #[test]
    fn a_block_comment_directly_above_is_the_doc_comment() {
        let text = "CLASS a.B:\n    /* Gives the text.\n\n       @return CHARACTER The text */\n    METHOD PUBLIC VOID M():\n";
        assert_eq!(
            doc(text).as_deref(),
            Some("Gives the text.\n\n@return CHARACTER The text")
        );
    }

    #[test]
    fn a_banner_loses_its_rules_and_its_marks() {
        let text = "    /*-----------------\n      Purpose: Does it.\n      Notes:   None.\n    -----------------*/\n    METHOD PUBLIC VOID M():\n";
        assert_eq!(
            doc(text).as_deref(),
            Some("Purpose: Does it.\nNotes:   None.")
        );
    }

    #[test]
    fn a_run_of_line_comments_and_annotation_lines_are_read() {
        let text = "    // First line.\n    //  Indented line.\n    @Test.\n    @Other(x).\n    METHOD PUBLIC VOID M():\n";
        assert_eq!(doc(text).as_deref(), Some("First line.\n Indented line."));
    }

    #[test]
    fn a_tag_on_the_last_line_of_a_block_is_part_of_the_comment() {
        let text =
            "    /* Gives it.\n       @return CHARACTER The text */\n    METHOD PUBLIC VOID M():\n";
        assert_eq!(
            doc(text).as_deref(),
            Some("Gives it.\n@return CHARACTER The text")
        );
    }

    #[test]
    fn stars_at_the_start_of_lines_are_marks() {
        let text = "    /**\n     * One.\n     * Two.\n     */\n    METHOD PUBLIC VOID M():\n";
        assert_eq!(doc(text).as_deref(), Some("One.\nTwo."));
    }

    #[test]
    fn a_comment_that_is_not_directly_above_is_no_doc_comment() {
        // A blank line, code, a trailing comment of the line above, and a comment that is not at
        // the start of its line.
        assert_eq!(doc("/* A. */\n\nMETHOD PUBLIC VOID M():\n"), None);
        assert_eq!(doc("x = 1.\nMETHOD PUBLIC VOID M():\n"), None);
        assert_eq!(doc("x = 1. /* A. */\nMETHOD PUBLIC VOID M():\n"), None);
        assert_eq!(doc("/* A. */ METHOD PUBLIC VOID M():\n"), None);
        assert_eq!(
            doc("/* A. */\n/* B. */\nMETHOD PUBLIC VOID M():\n").as_deref(),
            Some("B.")
        );
        assert_eq!(doc("METHOD PUBLIC VOID M():\n"), None);
    }

    #[test]
    fn a_comment_of_marks_only_is_empty() {
        assert_eq!(doc("/*----*/\nMETHOD PUBLIC VOID M():\n"), None);
        assert_eq!(doc("//\nMETHOD PUBLIC VOID M():\n"), None);
    }
}
