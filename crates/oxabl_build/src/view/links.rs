//! The lines of an XREF that name a place in a source file, so a viewer can
//! jump from the XREF to the source.

use super::messages::Naming;

/// A line of the output that names a source line.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Link {
    /// The line of the output, from 0.
    pub output_line: u32,
    /// The source file, mapped as a message names it.
    pub file: String,
    /// The line of the source file, from 1.
    pub line: u32,
}

/// The links of a text XREF: each row names its source file and line. The row
/// parser is the one `oxabl_effects` reads the compiler's XREF with.
pub(super) fn text_links(text: &str, naming: &Naming<'_>) -> Vec<Link> {
    text.lines()
        .enumerate()
        .filter_map(|(at, line)| {
            let row = oxabl_effects::xref::parse(line).into_iter().next()?;
            Some(Link {
                output_line: u32::try_from(at).unwrap_or(u32::MAX),
                file: naming.file(&row.source),
                line: row.line,
            })
        })
        .collect()
}

/// The value of the attribute `name` of one tag, without a decoder for the
/// entities: a file name with `&amp;` keeps it.
fn attribute<'a>(tag: &'a str, name: &str) -> Option<&'a str> {
    let key = format!("{name}=\"");
    let start = tag.find(&key)? + key.len();
    let length = tag[start..].find('"')?;
    Some(&tag[start..start + length])
}

/// The links of an XML XREF: a `Reference` tag names a file by its number
/// (`File-num`, listed by the `Source` tags) and a line (`Line-num`).
pub(super) fn xml_links(text: &str, naming: &Naming<'_>) -> Vec<Link> {
    let mut sources: Vec<(&str, &str)> = Vec::new();
    let mut links = Vec::new();
    for (at, line) in text.lines().enumerate() {
        let line = line.trim_start();
        if line.starts_with("<Source ") {
            if let (Some(number), Some(name)) =
                (attribute(line, "File-num"), attribute(line, "File-name"))
            {
                sources.push((number, name));
            }
        } else if line.starts_with("<Reference ")
            && let (Some(number), Some(row)) =
                (attribute(line, "File-num"), attribute(line, "Line-num"))
            && let Ok(row) = row.parse()
            && let Some((_, name)) = sources.iter().find(|(known, _)| *known == number)
        {
            links.push(Link {
                output_line: u32::try_from(at).unwrap_or(u32::MAX),
                file: naming.file(name),
                line: row,
            });
        }
    }
    links
}
