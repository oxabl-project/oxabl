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

/// The links of an XML XREF: each `Reference` names its source file and its
/// line. The reader is the one `oxabl_effects` reads the compiler's XREF-XML
/// with.
pub(super) fn xml_links(text: &str, naming: &Naming<'_>) -> Vec<Link> {
    let Ok(references) = oxabl_effects::xref_xml::references(text) else {
        return Vec::new();
    };
    references
        .into_iter()
        .map(|reference| Link {
            output_line: u32::try_from(text[..reference.offset].matches('\n').count())
                .unwrap_or(u32::MAX),
            file: naming.file(&reference.file),
            line: reference.line,
        })
        .collect()
}
