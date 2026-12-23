//! What one compile reads and reports.

use std::collections::HashSet;

/// One file the compiler opened, with the SHA-256 of its bytes.
#[derive(Clone)]
pub struct Read {
    pub shown: String,
    pub sha256: String,
    /// Whether the cross-reference names the file. As measured, it names no
    /// class r-code that a compile binds.
    pub listed: bool,
}

/// One compiler message.
pub struct Message {
    pub kind: &'static str,
    pub number: u32,
    pub file: String,
    pub row: usize,
    pub column: usize,
    pub text: String,
}

impl Message {
    /// The file and the text of the message as the AVM of this system sends
    /// them. The Windows AVM writes `\` for each `/` of a name it gives, so
    /// the copy of a buffer below `./.oxabl/...` is `.\.oxabl\...`.
    pub fn sent(&self) -> (String, String) {
        if !cfg!(windows) || self.file.is_empty() {
            return (self.file.clone(), self.text.clone());
        }
        let file = self.file.replace('/', "\\");
        (file.clone(), self.text.replace(&self.file, &file))
    }
}

/// The result of compiling one unit.
pub struct Outcome {
    pub ok: bool,
    pub messages: Vec<Message>,
    pub reads: Vec<Read>,
    /// Each reference the XREF names: its type and identifier, as written.
    pub references: Vec<(&'static str, String)>,
    /// Bytes that the text XREF ends with, from `FAKE-XREF-RAW`.
    pub xref_raw: Vec<u8>,
    /// The text of the unit itself.
    pub source: String,
    /// What the unit and its includes print when it runs (`FAKE-SAY`).
    pub says: Vec<String>,
    /// The hash of each file of a `FAKE-READ`, which binary r-code holds.
    pub bound: Vec<String>,
    /// The classes the unit and its includes name, which the runtime loads.
    pub uses: Vec<String>,
    pub slow: bool,
    /// Report success and write no outputs.
    pub no_output: bool,
    seen: HashSet<String>,
}

impl Outcome {
    pub fn new() -> Outcome {
        Outcome {
            ok: true,
            messages: Vec::new(),
            reads: Vec::new(),
            references: Vec::new(),
            xref_raw: Vec::new(),
            source: String::new(),
            says: Vec::new(),
            bound: Vec::new(),
            uses: Vec::new(),
            slow: false,
            no_output: false,
            seen: HashSet::new(),
        }
    }

    /// Whether a file of that name was read already.
    pub fn has_read(&self, shown: &str) -> bool {
        self.seen.contains(shown)
    }

    /// Records the read of a `FAKE-READ` file, which the r-code holds.
    pub fn bind(&mut self, shown: &str, sha256: String) {
        self.bound.push(sha256.clone());
        self.record(Read {
            shown: shown.to_string(),
            sha256,
            listed: true,
        });
    }

    pub fn record(&mut self, read: Read) {
        if self.seen.insert(read.shown.clone()) {
            self.reads.push(read);
        }
    }

    pub fn fail(&mut self, file: &str, row: usize, number: u32, text: &str) {
        self.ok = false;
        self.messages.push(Message {
            kind: "error",
            number,
            file: file.to_string(),
            row,
            column: 1,
            text: text.to_string(),
        });
    }

    pub fn warn(&mut self, file: &str, row: usize, text: &str) {
        self.messages.push(Message {
            kind: "warning",
            number: 2345,
            file: file.to_string(),
            row,
            column: 1,
            text: text.to_string(),
        });
    }

    /// A warning that has a number and no file, row or column, like the
    /// compiler's warning 214.
    pub fn warn_without_position(&mut self, text: &str) {
        self.messages.push(Message {
            kind: "warning",
            number: 214,
            file: String::new(),
            row: 0,
            column: 0,
            text: text.to_string(),
        });
    }

    /// Takes over what a class compiled on the side read and said. What the
    /// class prints and uses stays the class's own.
    pub fn merge(&mut self, other: Outcome) {
        self.ok &= other.ok;
        self.messages.extend(other.messages);
        for read in other.reads {
            self.record(read);
        }
        self.references.extend(other.references);
        self.xref_raw.extend(other.xref_raw);
    }
}
