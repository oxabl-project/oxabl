//! The files a compile writes into the stage.

use std::io;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use super::outcome::Outcome;
use super::visit::Context;

pub fn stem(name: &str) -> &str {
    match name.rsplit_once('.') {
        Some((stem, extension)) if !extension.contains('/') => stem,
        _ => name,
    }
}

pub fn put(path: &Path, text: impl AsRef<[u8]>) -> io::Result<()> {
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent)?;
    }
    std::fs::write(path, text)
}

fn nanoseconds() -> u128 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |elapsed| elapsed.as_nanos())
}

/// The text of an r-code file: the unit, each file it read with its hash,
/// what it prints and the classes it uses when it runs, and the time, which
/// makes two compiles of one source differ like real r-code.
pub fn rcode(name: &str, out: &Outcome) -> String {
    let mut text = format!("oxabl-fake-r 1\nunit {name}\n");
    for read in &out.reads {
        text.push_str(&format!("read {} {}\n", read.shown, read.sha256));
    }
    for say in &out.says {
        text.push_str(&format!("say {say}\n"));
    }
    for class in &out.uses {
        text.push_str(&format!("uses {class}\n"));
    }
    text.push_str(&format!("compiled-at {}\n", nanoseconds()));
    text
}

/// `line_of` gives each reference its place in the unit (`File-num`, `Line-num`);
/// the XML of a build has no place.
pub(super) fn xref_xml(out: &Outcome, line_of: Option<&dyn Fn(&str) -> usize>) -> String {
    let mut text = String::from("<?xml version=\"1.0\"?>\n<Cross-reference>\n");
    for (index, read) in out.reads.iter().filter(|read| read.listed).enumerate() {
        text.push_str(&format!(
            "<Source File-num=\"{}\" File-name=\"{}\"/>\n",
            index + 1,
            read.shown
        ));
    }
    for (kind, identifier) in &out.references {
        let place = line_of.map_or(String::new(), |line_of| {
            format!("File-num=\"1\" Line-num=\"{}\" ", line_of(identifier))
        });
        text.push_str(&format!(
            "<Reference {place}Reference-type=\"{kind}\" Object-identifier=\"{}\"/>\n",
            escape(identifier)
        ));
    }
    text.push_str("</Cross-reference>\n");
    text
}

/// Escapes an attribute value as OpenEdge 12.8 does: `>` stays as it is.
fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('"', "&quot;")
}

/// A field of a text XREF row: in quotes, with doubled quotes, when it holds a
/// space or a quote.
fn field(text: &str) -> String {
    match text.contains([' ', '"']) {
        true => format!("\"{}\"", text.replace('"', "\"\"")),
        false => text.to_string(),
    }
}

/// A text XREF like the real one: a `COMPILE` row, an `INCLUDE` or `NEW` row
/// for each reference, and a row in each other file that was read, which makes
/// the second column list the files the compiler opened.
pub(super) fn xref_text(name: &str, out: &Outcome, line_of: &dyn Fn(&str) -> usize) -> Vec<u8> {
    let unit = out.reads.first().map_or(name, |read| read.shown.as_str());
    let unit = field(unit);
    let mut text = format!("{unit} {unit} 1 COMPILE {}\n", field(name));
    for (kind, identifier) in &out.references {
        text.push_str(&format!(
            "{unit} {unit} {} {kind} {}\n",
            line_of(identifier),
            field(identifier)
        ));
    }
    for read in out.reads.iter().skip(1).filter(|read| read.listed) {
        text.push_str(&format!(
            "{unit} {} 1 STRING \"x\" 1 NONE UNTRANSLATABLE\n",
            field(&read.shown)
        ));
    }
    let mut text = text.into_bytes();
    text.extend_from_slice(&out.xref_raw);
    text
}

/// Where the compiler opens an XREF file: like the real one, it removes a
/// leading `.` from a relative name, so `.s/x` lands in `s/x` and `./.s/x` and
/// absolute names are kept.
pub(super) fn xref_path(path: PathBuf) -> PathBuf {
    let text = path.to_string_lossy();
    match text.strip_prefix('.') {
        Some(rest) if !rest.starts_with('/') && !text.starts_with("..") => PathBuf::from(rest),
        _ => path,
    }
}

/// Writes the outputs of a compiled unit under the stage.
pub fn write(ctx: &Context<'_>, name: &str, out: &Outcome) -> io::Result<()> {
    put(
        &ctx.stage.join("r").join(format!("{}.r", stem(name))),
        rcode(name, out),
    )?;
    match ctx.xref {
        "xref-xml" => put(
            &xref_path(ctx.stage.join("xref").join(format!("{name}.xref.xml"))),
            xref_xml(out, None),
        )?,
        "xref" => put(
            &xref_path(ctx.stage.join("xref").join(format!("{name}.xref"))),
            xref_text(name, out, &|_| 1),
        )?,
        "private" if ctx.faults.no_private_xref => {}
        "private" => put(
            &xref_path(ctx.stage.join("verify").join(format!("{name}.xref"))),
            xref_text(name, out, &|_| 1),
        )?,
        _ => {}
    }
    if ctx.debug_list {
        put(
            &ctx.stage.join("dbg").join(format!("{name}.dbg")),
            &out.source,
        )?;
    }
    if ctx.listing {
        put(
            &ctx.stage.join("lst").join(format!("{name}.lst")),
            &out.source,
        )?;
    }
    Ok(())
}

/// The r-code a compile also saves for a class it compiled on the side.
pub fn write_stray(ctx: &Context<'_>, relative: &str) -> io::Result<()> {
    put(
        &ctx.stage.join("r").join(format!("{relative}.r")),
        "oxabl-fake-r 1\nstray\n",
    )
}
