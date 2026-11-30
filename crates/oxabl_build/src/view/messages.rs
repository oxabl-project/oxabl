//! The messages of a view compile, with the files they name mapped back to
//! the files of the workspace.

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
    /// The directory that holds the text of an unsaved buffer, as the worker
    /// names it, without a leading `./`; empty when the file was compiled as
    /// it is.
    pub shadow: &'a str,
    pub host_root: &'a str,
    pub worker_root: &'a str,
}

impl Naming<'_> {
    /// The root-relative name of `file`, or the file as it is when it sits
    /// outside the workspace. A file in the shadow directory is the unit.
    pub(super) fn file(&self, file: &str) -> String {
        if file.is_empty() {
            return self.unit.to_string();
        }
        let mut file = file;
        for root in [self.worker_root, self.host_root] {
            let root = root.trim_end_matches('/');
            if let Some(rest) = file
                .strip_prefix(root)
                .and_then(|rest| rest.strip_prefix('/'))
            {
                file = rest;
                break;
            }
        }
        let file = file.strip_prefix("./").unwrap_or(file);
        if !self.shadow.is_empty()
            && file
                .strip_prefix(self.shadow)
                .is_some_and(|rest| rest.starts_with('/'))
        {
            return self.unit.to_string();
        }
        file.to_string()
    }
}

impl Naming<'_> {
    /// `output` with each name of the shadow copy of `name` replaced by the
    /// unit: the header of a listing and the rows of an XREF name the file
    /// that was compiled, and the copy of a buffer is not that file.
    pub(super) fn text(&self, output: &str, name: &str) -> String {
        if self.shadow.is_empty() {
            return output.to_string();
        }
        let tail = format!("{}/{name}", self.shadow);
        let host = self.host_root.trim_end_matches('/');
        let worker = self.worker_root.trim_end_matches('/');
        [
            format!("{worker}/{tail}"),
            format!("{host}/{tail}"),
            format!("./{tail}"),
            tail,
        ]
        .iter()
        .fold(output.to_string(), |text, copy| {
            text.replace(copy.as_str(), self.unit)
        })
    }
}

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
            text: message.text.clone(),
        })
        .collect()
}
