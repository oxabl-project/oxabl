//! The lines of an XREF that name a place in a source file, so a viewer can
//! jump from the XREF to the source.

use super::messages::Naming;
use oxabl_common::test_tally;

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
    // The references come in document order: one pass counts the line breaks
    // between them.
    let (mut line_at, mut output_line) = (0, 0u32);
    references
        .into_iter()
        .map(|reference| {
            let offset = reference.offset.max(line_at);
            let between = &text[line_at..offset];
            test_tally::count_by(test_tally::XREF_LINK_BYTE, between.len());
            let breaks = between.bytes().filter(|b| *b == b'\n').count();
            output_line = output_line.saturating_add(u32::try_from(breaks).unwrap_or(u32::MAX));
            line_at = offset;
            Link {
                output_line,
                file: naming.file(&reference.file),
                line: reference.line,
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn naming() -> Naming<'static> {
        Naming {
            unit: "src/a.p",
            name: "a.p",
            shadow: "",
            host_root: "/w",
            worker_root: "/c",
            windows: false,
        }
    }

    /// The links of a large XML XREF come in one pass, which reads no byte
    /// twice, and each one names the line of its `Reference` element.
    #[test]
    fn the_links_of_a_large_xml_xref_come_in_one_pass() {
        const REFERENCES: usize = 30_000;
        let mut xml = String::from("<?xml version=\"1.0\"?>\n<Cross-reference>\n");
        xml.push_str("  <Source File-name=\"src/a.p\">\n    <File-num>1</File-num>\n");
        for at in 0..REFERENCES {
            xml.push_str(&format!(
                "    <Reference Reference-type=\"STRING\" Object-identifier=\"x\">\n      <File-num>1</File-num>\n      <Line-num>{}</Line-num>\n      <Detail/>\n    </Reference>\n",
                at + 1
            ));
        }
        xml.push_str("  </Source>\n</Cross-reference>\n");

        let label = "the links of a large XML XREF";
        let links = test_tally::within(|| label.to_string(), || xml_links(&xml, &naming()));

        assert_eq!(links.len(), REFERENCES);
        for (at, link) in links.iter().enumerate() {
            if at % 1000 == 0 {
                let line = xml.lines().nth(link.output_line as usize).unwrap();
                assert!(line.starts_with("    <Reference "), "{line}");
            }
            assert_eq!(link.line as usize, at + 1);
        }
        let read: usize = test_tally::counts()
            .expect("a test build counts")
            .iter()
            .filter(|(l, event, _)| l == label && *event == test_tally::XREF_LINK_BYTE)
            .map(|(_, _, n)| n)
            .sum();
        assert!(
            (1..=xml.len()).contains(&read),
            "{read} bytes read of {}",
            xml.len()
        );
    }
}
