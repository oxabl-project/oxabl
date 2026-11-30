//! `VIEW` requests: one compile that makes a listing, a debug list, an XREF,
//! the preprocessed text or only messages, and never r-code.

use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::time::Instant;

use super::outcome::Outcome;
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
