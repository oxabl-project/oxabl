//! `oxabl build --view` and `oxabl build --check-syntax`: compile one file on a
//! worker and show what the compiler made of it.

use std::io::{Read, Write};
use std::path::Path;
use std::process::ExitCode;

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::view::{Message, Request, Severity, Text, View, ViewKind, compile_view};
use oxabl_build::worker::Cancel;

use crate::build_probe;

/// What the command line asked of a view.
pub struct Options<'a> {
    pub kind: ViewKind,
    pub file: &'a Path,
    /// Read the text of the file from standard input.
    pub stdin: bool,
    pub json: bool,
}

fn fail(error: &BuildError) -> ExitCode {
    if !matches!(error, BuildError::Cancelled) {
        eprintln!("error: {error}");
    }
    ExitCode::from(error.exit_code())
}

/// `<severity> <number> <file>[:<line>:<column>]: <text>`, as the text report
/// of a build writes a message.
pub(crate) fn render(message: &Message) -> String {
    let place = match message.line {
        0 => String::new(),
        line => format!(":{line}:{}", message.column),
    };
    format!(
        "{} {} {}{place}: {}",
        message.severity.name(),
        message.number,
        message.file,
        message.text
    )
}

/// The bytes of standard input, unchanged: the compiler reads them in its
/// stream code page, as it reads a file.
fn read_stdin() -> Result<Vec<u8>, BuildError> {
    let mut bytes = Vec::new();
    std::io::stdin()
        .read_to_end(&mut bytes)
        .map_err(|error| BuildError::Usage(format!("cannot read standard input: {error}")))?;
    Ok(bytes)
}

/// Prints the answer of `view`: the JSON document, or the view on standard
/// output and the messages on standard error.
fn print(view: &View, json: bool) -> std::io::Result<()> {
    let mut out = std::io::stdout().lock();
    if json {
        writeln!(out, "{}", view.to_json())?;
        return out.flush();
    }
    for note in &view.notes {
        eprintln!("warning: {note}");
    }
    for message in &view.messages {
        eprintln!("{}", render(message));
    }
    match (&view.output, view.kind) {
        (Some(text), _) => out.write_all(text.as_bytes())?,
        (None, ViewKind::CheckSyntax) => {
            let errors = view
                .messages
                .iter()
                .filter(|message| message.severity == Severity::Error)
                .count();
            writeln!(
                out,
                "{}: {errors} errors, {} warnings",
                view.unit,
                view.messages.len() - errors
            )?;
        }
        (None, _) => eprintln!("warning: the compiler wrote no output for {}", view.unit),
    }
    out.flush()
}

pub fn run(workspace: &BuildWorkspace, options: Options<'_>) -> ExitCode {
    let cancel = Cancel::new();
    build_probe::install_signal_handler(&cancel);
    let text = match options.stdin {
        true => match read_stdin() {
            Ok(text) => Some(text),
            Err(error) => return fail(&error),
        },
        false => None,
    };
    let request = Request {
        file: options.file,
        text: text.as_deref().map(Text::Bytes),
        kind: options.kind,
        cancel,
    };
    match compile_view(workspace, &request) {
        Ok(view) => match print(&view, options.json) {
            Ok(()) => ExitCode::from(u8::from(!view.ok)),
            Err(error) => fail(&BuildError::Infrastructure(format!(
                "cannot write the view: {error}"
            ))),
        },
        Err(error) => fail(&error),
    }
}
