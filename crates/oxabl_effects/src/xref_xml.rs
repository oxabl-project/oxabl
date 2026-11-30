//! The compiler's `COMPILE ... XREF-XML` output: the files it opened.
//!
//! [`source_files`] returns the `File-name` of every `Source` element, in
//! order, as the compiler resolved each name. Nothing else of the document is
//! read.

/// The error of a document that is not a cross-reference.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotXref(pub String);

impl std::fmt::Display for NotXref {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for NotXref {}

fn unescape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find('&') {
        out.push_str(&rest[..at]);
        rest = &rest[at..];
        let Some(end) = rest.find(';') else { break };
        let entity = &rest[1..end];
        let decoded = match entity {
            "amp" => Some('&'),
            "lt" => Some('<'),
            "gt" => Some('>'),
            "quot" => Some('"'),
            "apos" => Some('\''),
            _ => entity
                .strip_prefix("#x")
                .and_then(|hex| u32::from_str_radix(hex, 16).ok())
                .or_else(|| entity.strip_prefix('#').and_then(|dec| dec.parse().ok()))
                .and_then(char::from_u32),
        };
        match decoded {
            Some(c) => out.push(c),
            None => out.push_str(&rest[..=end]),
        }
        rest = &rest[end + 1..];
    }
    out.push_str(rest);
    out
}

/// The value of attribute `name` in the start tag `tag` (the text between `<`
/// and `>`).
fn attribute(tag: &str, name: &str) -> Option<String> {
    let mut rest = tag;
    while let Some(at) = rest.find(name) {
        let before = rest[..at].chars().next_back();
        let after = &rest[at + name.len()..];
        rest = after;
        if before.is_some_and(|c| !c.is_whitespace()) {
            continue;
        }
        let value = after.trim_start().strip_prefix('=')?.trim_start();
        let quote = value.chars().next().filter(|c| *c == '"' || *c == '\'')?;
        let body = &value[1..];
        let end = body.find(quote)?;
        return Some(unescape(&body[..end]));
    }
    None
}

/// The offset of the `>` that ends the start tag `tag`. The compiler escapes
/// `<` in an attribute value but not `>` (`&lt;>` for `<>`), so a `>` inside
/// quotes does not end the tag.
pub fn tag_end(tag: &str) -> Option<usize> {
    let mut quote = None;
    for (at, c) in tag.char_indices() {
        match (quote, c) {
            (None, '"' | '\'') => quote = Some(c),
            (Some(open), _) if c == open => quote = None,
            (None, '>') => return Some(at),
            _ => {}
        }
    }
    None
}

/// The `File-name` of each `Source` element of an `XREF-XML` document. A
/// document with no `Cross-reference` root, or a `Source` element with no
/// `File-name`, is an error: nothing is guessed about what the compiler read.
pub fn source_files(xml: &str) -> Result<Vec<String>, NotXref> {
    if !xml.contains("<Cross-reference") {
        return Err(NotXref("no Cross-reference element".to_string()));
    }
    let mut files = Vec::new();
    let mut rest = xml;
    while let Some(at) = rest.find("<Source") {
        let tag_start = &rest[at + "<Source".len()..];
        rest = tag_start;
        if !tag_start.starts_with(|c: char| c.is_whitespace() || c == '/' || c == '>') {
            continue;
        }
        let Some(end) = tag_end(tag_start) else {
            return Err(NotXref("a Source element is not closed".to_string()));
        };
        let tag = &tag_start[..end];
        match attribute(tag, "File-name") {
            Some(name) if !name.is_empty() => files.push(name),
            _ => return Err(NotXref("a Source element has no File-name".to_string())),
        }
        rest = &tag_start[end..];
    }
    Ok(files)
}

/// One `Reference` element of an `XREF-XML` document, placed in a source
/// file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Reference {
    /// The `File-name` of the `Source` that holds the file number of the
    /// reference.
    pub file: String,
    /// The `Line-num` of the reference, from 1.
    pub line: u32,
    /// The byte offset of the `<Reference` start tag in the document.
    pub offset: usize,
}

/// A `Source` element: its file name and, once read, its `File-num`.
struct SourceFile {
    name: String,
    number: Option<String>,
}

/// A `Reference` element that is not closed yet.
struct Open {
    offset: usize,
    source: Option<usize>,
    number: Option<String>,
    line: Option<u32>,
}

fn closed(open: Open, sources: &[SourceFile]) -> Option<Reference> {
    let line = open.line?;
    let by_number = open.number.as_ref().and_then(|number| {
        sources
            .iter()
            .find(|source| source.number.as_ref() == Some(number))
    });
    let source = by_number.or_else(|| open.source.map(|at| &sources[at]))?;
    Some(Reference {
        file: source.name.clone(),
        line,
        offset: open.offset,
    })
}

/// The name of a tag: the text after `<` up to white space, `/` or `>`. An end
/// tag keeps its `/`.
fn tag_name(tag: &str) -> &str {
    let body = tag.strip_prefix('/').unwrap_or(tag);
    let end = body
        .find(|c: char| c.is_whitespace() || c == '/' || c == '>')
        .unwrap_or(body.len());
    &tag[..tag.len() - body.len() + end]
}

/// The references of an `XREF-XML` document that have a line, in order. As
/// OpenEdge 12.8 writes it, a `Source` element has the `File-name` attribute
/// and a `File-num` child element, and each `Reference` inside it has
/// `File-num` and `Line-num` child elements; the document has a default
/// namespace. A reference with no `Line-num` is left out. A document with no
/// `Cross-reference` root is an error.
pub fn references(xml: &str) -> Result<Vec<Reference>, NotXref> {
    if !xml.contains("<Cross-reference") {
        return Err(NotXref("no Cross-reference element".to_string()));
    }
    let mut sources: Vec<SourceFile> = Vec::new();
    let mut current: Option<usize> = None;
    let mut open: Option<Open> = None;
    let mut found = Vec::new();
    let mut at = 0;
    while let Some(relative) = xml[at..].find('<') {
        let start = at + relative;
        let rest = &xml[start + 1..];
        let Some(end) = tag_end(rest) else {
            return Err(NotXref("a tag is not closed".to_string()));
        };
        let tag = &rest[..end];
        let text_start = start + 1 + end + 1;
        let text_end = xml[text_start..]
            .find('<')
            .map_or(xml.len(), |next| text_start + next);
        let text = xml[text_start..text_end].trim();
        match tag_name(tag) {
            "Source" => {
                let name = attribute(tag, "File-name")
                    .filter(|name| !name.is_empty())
                    .ok_or_else(|| NotXref("a Source element has no File-name".to_string()))?;
                sources.push(SourceFile { name, number: None });
                current = Some(sources.len() - 1);
            }
            "/Source" => current = None,
            "Reference" if !tag.ends_with('/') => {
                open = Some(Open {
                    offset: start,
                    source: current,
                    number: None,
                    line: None,
                });
            }
            "/Reference" => {
                found.extend(open.take().and_then(|open| closed(open, &sources)));
            }
            "File-num" => match (&mut open, current) {
                (Some(reference), _) => reference.number = Some(text.to_string()),
                (None, Some(source)) => sources[source].number = Some(text.to_string()),
                (None, None) => {}
            },
            "Line-num" => {
                if let Some(reference) = &mut open {
                    reference.line = text.parse().ok();
                }
            }
            _ => {}
        }
        at = text_start;
    }
    Ok(found)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The shape OpenEdge 12.8 writes: a default namespace, `File-name` on
    /// `Source`, and `File-num` and `Line-num` as child elements.
    const REAL: &str = "<?xml version=\"1.0\"?>\n<Cross-reference xmlns=\"uri:schemas-progress-com:XREFD:0005\">\n  <Source xmlns=\"uri:schemas-progress-com:XREFD:0005\" File-name=\"src/a.p\">\n    <Source-guid>g</Source-guid>\n    <File-num>1</File-num>\n    <Reference Reference-type=\"INCLUDE\" Object-identifier=\"b.i\">\n      <Source-guid>g</Source-guid>\n      <File-num>1</File-num>\n      <Ref-seq>1</Ref-seq>\n      <Line-num>2</Line-num>\n      <Detail/>\n    </Reference>\n  </Source>\n  <Source xmlns=\"uri:schemas-progress-com:XREFD:0005\" File-name=\"src/b.i\">\n    <Source-guid>g</Source-guid>\n    <File-num>2</File-num>\n    <Reference Reference-type=\"STRING\" Object-identifier=\"y\">\n      <File-num>2</File-num>\n      <Ref-seq>2</Ref-seq>\n      <Line-num>7</Line-num>\n      <String-ref>\n        <Ref-seq>2</Ref-seq>\n      </String-ref>\n    </Reference>\n    <Reference Reference-type=\"X\" Object-identifier=\"z\"/>\n  </Source>\n</Cross-reference>\n";

    #[test]
    fn reads_the_references_of_the_shape_the_compiler_writes() {
        let found = references(REAL).unwrap();
        let places: Vec<(&str, u32)> = found.iter().map(|r| (r.file.as_str(), r.line)).collect();
        assert_eq!(places, [("src/a.p", 2), ("src/b.i", 7)]);
        assert!(REAL[found[0].offset..].starts_with("<Reference Reference-type=\"INCLUDE\""));
        assert!(REAL[found[1].offset..].starts_with("<Reference Reference-type=\"STRING\""));
    }

    #[test]
    fn a_document_that_is_not_a_cross_reference_is_an_error() {
        assert!(references("<a/>").is_err());
        assert!(references("<Cross-reference><Source>").is_err());
    }
}
