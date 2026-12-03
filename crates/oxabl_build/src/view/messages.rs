//! The messages of a view compile, with the files they name mapped back to
//! the files of the workspace.

use crate::paths::windows;
use crate::worker::compile::CompilerMessage;

/// How serious a message is.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

impl Severity {
    pub fn name(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
        }
    }
}

/// One message of the compiler.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Message {
    pub severity: Severity,
    /// `0` when the compiler gives no number.
    pub number: u32,
    /// The file the message is in, root-relative when it is in the workspace.
    pub file: String,
    /// From 1; `0` when the compiler gives no position.
    pub line: u32,
    /// From 1; `0` when the compiler gives no position.
    pub column: u32,
    pub text: String,
}

/// Where the files of a view compile are, to name them as the workspace does.
pub(super) struct Naming<'a> {
    /// The workspace file that was compiled, root-relative.
    pub unit: &'a str,
    /// The compile name of the unit, which the copy of a buffer is named by.
    pub name: &'a str,
    /// The directory that holds the text of an unsaved buffer, as the worker
    /// names it, without a leading `./`; empty when the file was compiled as
    /// it is.
    pub shadow: &'a str,
    pub host_root: &'a str,
    pub worker_root: &'a str,
    /// The worker runs on Windows: it writes `\` and `.\` in the names it
    /// gives.
    pub windows: bool,
}

impl Naming<'_> {
    /// The root-relative name of `file`, or the file as it is when it sits
    /// outside the workspace. A file in the shadow directory is the unit. A
    /// name from a Windows worker gets forward slashes, as a unit path has.
    pub(super) fn file(&self, file: &str) -> String {
        if file.is_empty() {
            return self.unit.to_string();
        }
        let named = windows::worker_name(file, self.windows);
        let mut file: &str = &named;
        for root in [self.worker_root, self.host_root] {
            if let Some(rest) = below_root(file, root) {
                file = rest;
                break;
            }
        }
        let file = file.strip_prefix("./").unwrap_or(file);
        if !self.shadow.is_empty() && windows::below(file, self.shadow).is_some() {
            return self.unit.to_string();
        }
        file.to_string()
    }
}

/// The part of `file` below the directory `root`. A Windows root matches by
/// case and by either separator.
fn below_root<'a>(file: &'a str, root: &str) -> Option<&'a str> {
    if windows::is_windows_path(root) {
        return windows::below(file, root);
    }
    file.strip_prefix(root.trim_end_matches('/'))
        .and_then(|rest| rest.strip_prefix('/'))
}

impl Naming<'_> {
    /// The names of the copy of the buffer: its path as the worker, the host
    /// and a relative path name it, longest first. A Windows worker also
    /// writes each of them with `\`.
    fn copies(&self) -> Vec<String> {
        let tail = format!("{}/{}", self.shadow, self.name);
        let host = self.host_root.trim_end_matches('/');
        let worker = self.worker_root.trim_end_matches('/');
        let forms = [
            format!("{worker}/{tail}"),
            format!("{host}/{tail}"),
            format!("./{tail}"),
            tail,
        ];
        forms
            .into_iter()
            .flat_map(|copy| {
                let back = self.windows.then(|| copy.replace('/', "\\"));
                std::iter::once(copy).chain(back)
            })
            .collect()
    }

    /// `output` with each name of the copy of the buffer replaced by the
    /// unit: the XREF, the preprocessed text and a message name the file that
    /// was compiled, and the copy is not that file. The unit is never padded
    /// here: the text may hold the name inside quotes or an attribute.
    pub(super) fn text(&self, output: &str) -> String {
        if self.shadow.is_empty() {
            return output.to_string();
        }
        self.copies().iter().fold(output.to_string(), |text, copy| {
            text.replace(copy, self.unit)
        })
    }

    /// The same for a listing. The name column of the page header keeps its
    /// width, so the header reads as the header of a compile of the file in
    /// place; no other line is padded.
    pub(super) fn listing(&self, output: &str) -> String {
        if self.shadow.is_empty() {
            return output.to_string();
        }
        let copies = self.copies();
        output
            .split_inclusive('\n')
            .map(|line| match line.contains(PAGE_HEADER) {
                true => self.header(line, &copies),
                false => self.text(line),
            })
            .collect()
    }

    /// A page header line with the name of the copy replaced by the unit
    /// padded to the name column.
    fn header(&self, line: &str, copies: &[String]) -> String {
        let Some((at, copy)) = copies
            .iter()
            .find_map(|copy| line.find(copy.as_str()).map(|at| (at, copy)))
        else {
            return line.to_string();
        };
        let rest = line[at + copy.len()..].trim_start_matches(' ');
        let pad = NAME_COLUMN.saturating_sub(self.unit.chars().count()).max(1);
        format!("{}{}{}{rest}", &line[..at], self.unit, " ".repeat(pad))
    }
}

/// The text that marks the page header of a listing.
const PAGE_HEADER: &str = "PROGRESS(R) Page ";

/// The width of the name column of the page header, as OpenEdge 12.8 writes
/// it.
const NAME_COLUMN: usize = 38;

fn number(text: &str) -> u32 {
    text.parse().unwrap_or(0)
}

/// The messages of one compile.
pub(super) fn map(messages: &[CompilerMessage], naming: &Naming<'_>) -> Vec<Message> {
    messages
        .iter()
        .map(|message| Message {
            severity: match message.kind.as_str() {
                "error" => Severity::Error,
                _ => Severity::Warning,
            },
            number: number(&message.number),
            file: naming.file(&message.file),
            line: number(&message.row),
            column: number(&message.column),
            text: naming.text(&message.text),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn naming() -> Naming<'static> {
        Naming {
            unit: "src/a.p",
            name: "a.p",
            shadow: ".oxabl/build/view/ID/shadow",
            host_root: "/w",
            worker_root: "/c",
            windows: false,
        }
    }

    /// OpenEdge puts the name of the copy into the text of a message, as in
    /// `** ./.oxabl/build/view/<id>/shadow/a.p Could not understand line 2.`.
    #[test]
    fn the_name_of_the_copy_in_a_message_text_is_the_unit() {
        let text = "** ./.oxabl/build/view/ID/shadow/a.p Could not understand line 2. (196)";
        assert_eq!(
            naming().text(text),
            "** src/a.p Could not understand line 2. (196)"
        );
        assert_eq!(naming().text("no name here"), "no name here");
        // The name is never padded inside text.
        assert_eq!(
            naming().text("File-name=\"./.oxabl/build/view/ID/shadow/a.p\""),
            "File-name=\"src/a.p\""
        );
    }

    /// A Windows worker on the root `C:\w`, with the state in the root.
    fn windows_naming() -> Naming<'static> {
        Naming {
            unit: "src/a.p",
            name: "a.p",
            shadow: ".oxabl/build/view/ID/shadow",
            host_root: r"C:\w",
            worker_root: "C:/w",
            windows: true,
        }
    }

    /// The Windows AVM writes `.\` and `\` in the names it gives: the copy of
    /// the buffer is still the unit, and every other name has the slashes of
    /// a unit path.
    #[test]
    fn a_name_from_a_windows_worker_is_the_unit_or_a_path_with_slashes() {
        let naming = windows_naming();
        for copy in [
            r".\.oxabl\build\view\ID\shadow\a.p",
            r".oxabl\build\view\ID\shadow\a.p",
            r"C:\w\.oxabl\build\view\ID\shadow\a.p",
            r"c:\W\.oxabl\build\view\ID\shadow\a.p",
            "C:/w/./.oxabl/build/view/ID/shadow/a.p",
        ] {
            assert_eq!(naming.file(copy), "src/a.p", "{copy}");
        }
        assert_eq!(naming.file(r"src\view_bad.i"), "src/view_bad.i");
        assert_eq!(naming.file(r".\src\view_bad.i"), "src/view_bad.i");
        assert_eq!(naming.file(r"C:\w\src\view_bad.i"), "src/view_bad.i");
        assert_eq!(
            naming.file(r"C:\Progress\OpenEdge\src\x.i"),
            "C:/Progress/OpenEdge/src/x.i"
        );
        let text = r"** .\.oxabl\build\view\ID\shadow\a.p Could not understand line 2. (196)";
        assert_eq!(
            naming.text(text),
            "** src/a.p Could not understand line 2. (196)"
        );
        let text = r"** C:\w\.oxabl\build\view\ID\shadow\a.p Could not understand line 2. (196)";
        assert_eq!(
            naming.text(text),
            "** src/a.p Could not understand line 2. (196)"
        );
    }

    /// A backslash is a file name character on Unix, so a name from a Unix
    /// worker keeps it.
    #[test]
    fn a_name_from_a_unix_worker_keeps_its_backslashes() {
        assert_eq!(naming().file(r"src\odd.i"), r"src\odd.i");
        assert_eq!(
            naming().text(r".oxabl\build\view\ID\shadow\a.p"),
            r".oxabl\build\view\ID\shadow\a.p"
        );
    }

    #[test]
    fn only_the_page_header_of_a_listing_is_padded() {
        let listing = "./.oxabl/build/view/ID/shadow/a.p01/01/2026 00:00:00   PROGRESS(R) Page 1   \n\n\
                       {} Line Blk\n      1     MESSAGE \"./.oxabl/build/view/ID/shadow/a.p\".\n";
        let shown = naming().listing(listing);
        let header = shown.lines().next().unwrap();
        assert_eq!(
            header,
            format!(
                "{:<38}01/01/2026 00:00:00   PROGRESS(R) Page 1   ",
                "src/a.p"
            )
        );
        assert!(
            shown.contains("MESSAGE \"src/a.p\"."),
            "a name in the body is exact: {shown}"
        );
    }

    #[test]
    fn a_long_unit_keeps_one_space_before_the_stamp() {
        let long = Naming {
            unit: "src/a/very/long/directory/name/that/goes/on/and/on.p",
            ..naming()
        };
        let shown =
            long.listing("./.oxabl/build/view/ID/shadow/a.p01/01/2026   PROGRESS(R) Page 1   \n");
        assert!(
            shown.starts_with("src/a/very/long/directory/name/that/goes/on/and/on.p 01/01/2026"),
            "{shown}"
        );
    }
}
