//! The files a compile writes into the stage.

use std::cell::Cell;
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

/// The compile time of an r-code file. `FAKE_AVM_COMPILED_AT=<nanoseconds>` fixes it, so that
/// two runs write the same bytes.
fn nanoseconds() -> u128 {
    if let Some(fixed) = std::env::var("FAKE_AVM_COMPILED_AT")
        .ok()
        .and_then(|value| value.parse().ok())
    {
        return fixed;
    }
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

/// The r-code header, then what real r-code would differ by: the unit, its
/// text, what it says and uses, the files it bound and `environment`. A
/// class that the unit only names does not change it, as a class signature
/// promises.
fn binary_rcode(
    name: &str,
    out: &Outcome,
    environment: &[u8],
    warmed: &Cell<bool>,
) -> io::Result<Vec<u8>> {
    let mut bytes = vec![0x09, 0xd3, 0xce, 0x56];
    let time = nanoseconds();
    // The low four bytes, as in the compile time of real r-code.
    bytes.extend_from_slice(&time.to_le_bytes()[..4]);
    for text in [name, &out.source]
        .into_iter()
        .chain(out.says.iter().map(String::as_str))
        .chain(out.uses.iter().map(String::as_str))
        .chain(out.bound.iter().map(String::as_str))
    {
        bytes.extend_from_slice(text.as_bytes());
        bytes.push(0);
    }
    bytes.extend_from_slice(environment);
    // As a generic type, which only the first compile that meets it writes.
    if out.source.contains("FAKE-RCODE-HISTORY") && !warmed.replace(true) {
        bytes.extend_from_slice(b"first in this process\0");
    }
    if out.source.contains("FAKE-RCODE-VARIES") {
        bytes.extend_from_slice(format!("{time:040}").as_bytes());
    }
    if let Some((_, rest)) = out.source.split_once("FAKE-RCODE-ADDRESS ") {
        let queue = rest.split_whitespace().next().unwrap_or_default();
        bytes.extend_from_slice(&next_address(Path::new(queue))?.to_le_bytes());
    }
    Ok(bytes)
}

/// The memory address that the r-code of the next compile holds: the first
/// line of `queue`, which is removed while another one follows.
fn next_address(queue: &Path) -> io::Result<u64> {
    let text = std::fs::read_to_string(queue)?;
    let (first, rest) = text.split_once('\n').unwrap_or((&text, ""));
    if !rest.is_empty() {
        std::fs::write(queue, rest)?;
    }
    first
        .parse()
        .map_err(|_| io::Error::other(format!("`{first}` is not an address")))
}

fn xref_xml(out: &Outcome) -> String {
    let mut text = String::from("<?xml version=\"1.0\"?>\n<Cross-reference>\n");
    for (index, read) in out.reads.iter().filter(|read| read.listed).enumerate() {
        text.push_str(&format!(
            "<Source File-num=\"{}\" File-name=\"{}\"/>\n",
            index + 1,
            read.shown
        ));
    }
    for (kind, identifier) in &out.references {
        text.push_str(&format!(
            "<Reference Reference-type=\"{kind}\" Object-identifier=\"{}\"/>\n",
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
fn xref_text(name: &str, out: &Outcome) -> Vec<u8> {
    let unit = out.reads.first().map_or(name, |read| read.shown.as_str());
    let unit = field(unit);
    let mut text = format!("{unit} {unit} 1 COMPILE {}\n", field(name));
    for (kind, identifier) in &out.references {
        text.push_str(&format!("{unit} {unit} 1 {kind} {}\n", field(identifier)));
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
        match ctx.binary {
            Some(environment) => binary_rcode(name, out, environment, ctx.warmed)?,
            None => rcode(name, out).into_bytes(),
        },
    )?;
    match ctx.xref {
        "xref-xml" => put(
            &xref_path(ctx.stage.join("xref").join(format!("{name}.xref.xml"))),
            xref_xml(out),
        )?,
        "xref" => put(
            &xref_path(ctx.stage.join("xref").join(format!("{name}.xref"))),
            xref_text(name, out),
        )?,
        "private" if ctx.faults.no_private_xref => {}
        "private" => put(
            &xref_path(ctx.stage.join("verify").join(format!("{name}.xref"))),
            xref_text(name, out),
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
