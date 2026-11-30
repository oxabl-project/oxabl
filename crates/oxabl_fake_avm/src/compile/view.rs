//! `VIEW` requests: one compile that makes a listing, a debug list, an XREF,
//! the preprocessed text or only messages, and never r-code.

use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::time::Instant;

use super::outcome::Outcome;
use super::resolve;
use super::visit::Context;
use super::{Compiler, output, text};
use crate::faults::Faults;
use crate::frame::{self, emit};
use crate::log;

/// How deep the preprocessed text follows includes.
const EXPAND_DEPTH: usize = 8;

/// The place of the first line of `source` that holds `needle`, from 1.
fn line_of(source: &str, needle: &str) -> usize {
    source
        .lines()
        .position(|line| line.contains(needle))
        .map_or(1, |at| at + 1)
}

/// The source with each line that is only an include reference replaced by
/// the text of the file, as `PREPROCESS` writes it.
fn expand(source: &str, propath: &[String], dlc: &Path, depth: usize) -> String {
    let mut text = String::new();
    for line in source.lines() {
        let inner = line
            .trim()
            .strip_prefix('{')
            .and_then(|rest| rest.strip_suffix('}'));
        let name = inner.and_then(|inner| inner.split_whitespace().next());
        let included = name
            .filter(|_| depth < EXPAND_DEPTH)
            .and_then(|name| resolve::find(propath, name.trim_matches('"'), dlc))
            .and_then(|found| std::fs::read_to_string(found.real).ok());
        match included {
            Some(body) => text.push_str(&expand(&body, propath, dlc, depth + 1)),
            None => {
                text.push_str(line);
                text.push('\n');
            }
        }
    }
    text
}

fn numbered(source: &str) -> String {
    source
        .lines()
        .enumerate()
        .map(|(at, line)| format!("{:>5}  {line}\n", at + 1))
        .collect()
}

/// The text of the view `kind`, or `None` for check syntax.
fn render(kind: &str, name: &str, out: &Outcome, ctx: &Context<'_>) -> Option<Vec<u8>> {
    let shown = out.reads.first().map_or(name, |read| read.shown.as_str());
    let at = |identifier: &str| line_of(&out.source, identifier);
    match kind {
        "listing" => Some(
            format!(
                "{shown}  01/01/2026 00:00:00  PROGRESS(R) Page 1\n\n{}",
                numbered(&out.source)
            )
            .into_bytes(),
        ),
        "debug-list" => Some(numbered(&expand(&out.source, ctx.propath, ctx.dlc, 0)).into_bytes()),
        "preprocess" => Some(expand(&out.source, ctx.propath, ctx.dlc, 0).into_bytes()),
        "xref" => Some(output::xref_text(name, out, &at)),
        "xref-xml" => Some(output::xref_xml(out, Some(&at)).into_bytes()),
        _ => None,
    }
}

impl Compiler {
    /// `VIEW <req> <propath> <options> <stage> <kind> <unit>`, answered with
    /// `MSG`, `DONE` and `END`.
    pub fn view(
        &mut self,
        out: &mut impl Write,
        line: &frame::Line,
        faults: &Faults,
        dlc: &Path,
    ) -> io::Result<()> {
        let req = text(line, 0);
        let propath = self
            .propaths
            .get(&text(line, 1))
            .cloned()
            .unwrap_or_default();
        let stage = PathBuf::from(text(line, 3));
        let kind = text(line, 4);
        let name = text(line, 5);
        if self.current.as_ref() != Some(&propath) {
            self.classes.clear();
            self.current = Some(propath.clone());
        }
        let started = Instant::now();
        log::append(faults.log.as_deref(), &format!("view {kind} {name}"));
        let context = Context {
            propath: &propath,
            stage: &stage,
            xref: "none",
            debug_list: false,
            listing: false,
            dlc,
            faults,
            save_strays: false,
            request: std::slice::from_ref(&name),
        };
        let result = match resolve::find(&propath, &name, dlc) {
            Some(found) => self.compile_found(&context, &name, &found),
            None => {
                let mut result = Outcome::new();
                result.fail(&name, 0, 293, &format!("Cannot find or open file {name}"));
                result
            }
        };
        self.compiled += 1;
        if result.ok
            && !result.no_output
            && let Some(bytes) = render(&kind, &name, &result, &context)
        {
            let path = output::xref_path(stage.join("out").join(&kind).join(format!("{name}.out")));
            output::put(&path, bytes)?;
        }
        send(out, &req, &name, &result, started)
    }
}

fn send(
    out: &mut impl Write,
    req: &str,
    name: &str,
    result: &Outcome,
    started: Instant,
) -> io::Result<()> {
    for message in &result.messages {
        emit(
            out,
            "MSG",
            &[
                req.as_bytes(),
                name.as_bytes(),
                message.kind.as_bytes(),
                message.number.to_string().as_bytes(),
                message.file.as_bytes(),
                message.row.to_string().as_bytes(),
                message.column.to_string().as_bytes(),
                message.text.as_bytes(),
            ],
        )?;
    }
    let status: &[u8] = if result.ok { b"ok" } else { b"fail" };
    let ms = started.elapsed().as_millis().to_string();
    let messages = result.messages.len().to_string();
    emit(
        out,
        "DONE",
        &[
            req.as_bytes(),
            name.as_bytes(),
            status,
            ms.as_bytes(),
            messages.as_bytes(),
        ],
    )?;
    emit(out, "END", &[req.as_bytes()])
}
