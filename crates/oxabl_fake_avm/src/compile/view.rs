//! `VIEW` requests: one compile that makes a listing, a debug list, an XREF,
//! the preprocessed text or only messages, and never r-code.

use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::time::Instant;

use super::outcome::{Message, Outcome};
use super::render::{self, Walk};
use super::resolve;
use super::visit::Context;
use super::{Compiler, output, text};
use crate::faults::Faults;
use crate::frame::{self, emit};
use crate::log;

/// The text of the view `kind`, or `None` for check syntax.
fn render(kind: &str, name: &str, out: &Outcome, ctx: &Context<'_>) -> Option<Vec<u8>> {
    let shown = out.reads.first().map_or(name, |read| read.shown.as_str());
    let walk = Walk::of(shown, &out.source, (ctx.propath, ctx.dlc), ctx.latin1);
    let text = match kind {
        "listing" => render::listing(shown, &walk),
        "debug-list" => render::debug_list(&walk),
        "preprocess" => render::preprocessed(&walk),
        "xref" => render::xref_text(name, shown, &walk),
        "xref-xml" => render::xref_xml(name, shown, &walk),
        _ => return None,
    };
    Some(match ctx.latin1 {
        true => text
            .chars()
            .map(|c| u8::try_from(u32::from(c)).unwrap_or(b'?'))
            .collect(),
        false => text.into_bytes(),
    })
}

/// The r-code file that a bare `COMPILE` without `SAVE` would leave beside
/// the source, when it exists.
fn rcode_beside(found: &resolve::Found) -> Option<PathBuf> {
    let rcode = found.real.with_extension("r");
    rcode.is_file().then_some(rcode)
}

/// The r-code path as OpenEdge names it in error 468: relative to the working
/// directory, with a leading `./`.
fn rcode_name(found: &resolve::Found) -> String {
    let rcode = Path::new(&found.shown).with_extension("r");
    match rcode.is_absolute() {
        true => rcode.to_string_lossy().into_owned(),
        false => format!("./{}", rcode.display()),
    }
}

/// Error 468 of a compile with no `SAVE` and no output phrase: OpenEdge
/// aborts when the r-code of the source exists, because the compile must not
/// leave a stale file that a `RUN` would use. It writes no r-code.
fn bare_compile(name: &str, found: &resolve::Found) -> Option<Outcome> {
    rcode_beside(found)?;
    let mut result = Outcome::new();
    result.ok = false;
    result.messages.push(Message {
        kind: "error",
        number: 468,
        file: name.to_string(),
        row: 0,
        column: 0,
        text: format!(
            "Compile aborted. SAVE not specified and r-code file exists: {}. (468)",
            rcode_name(found)
        ),
    });
    Some(result)
}

impl Compiler {
    /// What the real view part does with its viewer program: it writes
    /// `<stage>/gen/v-<options>-<kind>.p` for the first view of a shape in the
    /// session, and runs that path of the stage of the request for the later
    /// ones without writing it again. When the file is gone, OpenEdge stops
    /// the worker with error 293 and no reply.
    fn viewer_program(&mut self, options: &str, kind: &str, stage: &Path) -> io::Result<()> {
        let shape = format!("{options}-{kind}");
        let file = stage.join("gen").join(format!("v-{shape}.p"));
        if self.viewers.insert(shape) {
            return output::put(&file, Vec::new());
        }
        if !file.is_file() {
            eprintln!("** \"{}\" was not found. (293)", file.display());
            std::process::exit(0);
        }
        Ok(())
    }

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
        self.viewer_program(&text(line, 2), &kind, &stage)?;
        if self.current.as_ref() != Some(&propath) {
            self.classes.clear();
            self.current = Some(propath.clone());
        }
        let started = Instant::now();
        log::append(faults.log.as_deref(), &format!("view {kind} {name}"));
        log::append(
            faults.xref_log.as_deref(),
            &format!(
                "view {name} {kind} {}",
                propath.first().map_or("", String::as_str)
            ),
        );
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
            latin1: self.latin1,
            binary: None,
            warmed: &Default::default(),
        };
        let result = match resolve::find(&propath, &name, dlc) {
            Some(found) => match kind.as_str() {
                "syntax" => bare_compile(&name, &found)
                    .unwrap_or_else(|| self.compile_found(&context, &name, &found)),
                _ => self.compile_found(&context, &name, &found),
            },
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
        let (file, text) = message.sent();
        emit(
            out,
            "MSG",
            &[
                req.as_bytes(),
                name.as_bytes(),
                message.kind.as_bytes(),
                message.number.to_string().as_bytes(),
                file.as_bytes(),
                message.row.to_string().as_bytes(),
                message.column.to_string().as_bytes(),
                text.as_bytes(),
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
