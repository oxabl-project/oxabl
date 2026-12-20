//! Compile views: one file compiled through a worker to show its listing, its
//! debug list, its XREF, its preprocessed text or only the messages of the
//! compiler (check syntax). A view makes no r-code and stores nothing in a
//! cache. `docs/design/compile-views.md` has the design.

mod links;
mod messages;
mod place;
mod run;
mod stream;

pub use links::Link;
pub use messages::{Message, Severity};
pub use run::{Request, Text, View, ViewWorker, compile_view};

/// What a view shows.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ViewKind {
    Listing,
    DebugList,
    Xref,
    XrefXml,
    Preprocess,
    /// The messages of the compiler and no output file.
    CheckSyntax,
}

impl ViewKind {
    /// The name the worker protocol and the command line use.
    pub fn name(self) -> &'static str {
        match self {
            ViewKind::Listing => "listing",
            ViewKind::DebugList => "debug-list",
            ViewKind::Xref => "xref",
            ViewKind::XrefXml => "xref-xml",
            ViewKind::Preprocess => "preprocess",
            ViewKind::CheckSyntax => "syntax",
        }
    }

    /// The kind the worker compiles. Check syntax asks for a listing and
    /// reads no output: a compile with no output phrase is a bare `COMPILE`,
    /// which OpenEdge aborts with error 468 when the r-code of the source
    /// exists. `LISTING` runs the full compiler and writes no r-code.
    pub fn worker_name(self) -> &'static str {
        match self {
            ViewKind::CheckSyntax => ViewKind::Listing.name(),
            other => other.name(),
        }
    }

    /// The kind that `name` stands for.
    pub fn parse(name: &str) -> Option<ViewKind> {
        [
            ViewKind::Listing,
            ViewKind::DebugList,
            ViewKind::Xref,
            ViewKind::XrefXml,
            ViewKind::Preprocess,
            ViewKind::CheckSyntax,
        ]
        .into_iter()
        .find(|kind| kind.name() == name)
    }
}

impl View {
    /// The view as one JSON document, for `oxabl build --view --json`.
    pub fn to_json(&self) -> serde_json::Value {
        serde_json::json!({
            "unit": self.unit,
            "view": self.kind.name(),
            "ok": self.ok,
            "output": self.output,
            "messages": self.messages.iter().map(|message| serde_json::json!({
                "severity": message.severity.name(),
                "number": message.number,
                "file": message.file,
                "line": message.line,
                "column": message.column,
                "text": message.text,
            })).collect::<Vec<_>>(),
            "links": self.links.iter().map(|link| serde_json::json!({
                "output_line": link.output_line,
                "file": link.file,
                "line": link.line,
            })).collect::<Vec<_>>(),
            "notes": self.notes,
        })
    }
}
