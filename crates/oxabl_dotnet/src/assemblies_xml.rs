//! The `assemblies.xml` file of an OpenEdge project: the list of .NET
//! assemblies the project references.
//!
//! The reader is a small scanner for the one shape the file has: a
//! `<references>` element of `<assembly name="..."/>` elements. It is not a
//! general XML parser. It skips the prolog, comments, CDATA and processing
//! instructions, decodes the five predefined entities and numeric character
//! references, and refuses a file over [`MAX_XML_BYTES`].

use std::path::{Path, PathBuf};

use crate::error::CatalogError;

/// The largest `assemblies.xml` that is read.
pub const MAX_XML_BYTES: usize = 4 * 1024 * 1024;
/// The most `<assembly>` entries that are read.
pub const MAX_REFERENCES: usize = 4096;
/// The most attributes of one element that are read.
const MAX_ATTRIBUTES: usize = 32;

const _: () = assert!(MAX_REFERENCES <= 1 << 16);

/// One `<assembly>` entry.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssemblyReference {
    /// The simple name, before the first comma of the `name` attribute.
    pub name: String,
    pub version: Option<String>,
    pub culture: Option<String>,
    pub public_key_token: Option<String>,
}

/// Parse the text of an `assemblies.xml` file.
pub fn parse_assemblies_xml(text: &str) -> Result<Vec<AssemblyReference>, CatalogError> {
    if text.len() > MAX_XML_BYTES {
        return Err(CatalogError::Xml(format!(
            "file is larger than {MAX_XML_BYTES} bytes"
        )));
    }
    let mut references = Vec::new();
    let mut saw_root = false;
    let mut rest = text.strip_prefix('\u{feff}').unwrap_or(text);
    while let Some(open) = rest.find('<') {
        rest = rest.get(open..).unwrap_or("");
        let (tag, after) = next_tag(rest)?;
        rest = after;
        let Tag::Element { name, attributes } = tag else {
            continue;
        };
        if name.eq_ignore_ascii_case("references") {
            saw_root = true;
        } else if name.eq_ignore_ascii_case("assembly") {
            if !saw_root {
                return Err(CatalogError::Xml(
                    "<assembly> outside <references>".to_string(),
                ));
            }
            if references.len() >= MAX_REFERENCES {
                return Err(CatalogError::Limit("assembly references"));
            }
            references.push(reference_of(&attributes)?);
        }
    }
    if !saw_root {
        return Err(CatalogError::Xml("no <references> element".to_string()));
    }
    Ok(references)
}

/// Read and parse the file at `path`.
pub fn read_assemblies_xml(path: &Path) -> Result<Vec<AssemblyReference>, CatalogError> {
    let io = |source| CatalogError::Io {
        path: path.to_path_buf(),
        source,
    };
    let len = std::fs::metadata(path).map_err(io)?.len();
    if len > u64::try_from(MAX_XML_BYTES).unwrap_or(u64::MAX) {
        return Err(CatalogError::TooLarge {
            path: path.to_path_buf(),
            limit_bytes: u64::try_from(MAX_XML_BYTES).unwrap_or(u64::MAX),
        });
    }
    let bytes = std::fs::read(path).map_err(io)?;
    let text = String::from_utf8_lossy(&bytes);
    parse_assemblies_xml(&text)
}

enum Tag<'a> {
    /// A start tag or an empty-element tag, with its attributes.
    Element {
        name: &'a str,
        attributes: Vec<(&'a str, String)>,
    },
    /// An end tag, a comment, a processing instruction, CDATA or a doctype.
    Other,
}

/// The tag at the start of `text` (which starts with `<`), and what follows it.
fn next_tag(text: &str) -> Result<(Tag<'_>, &str), CatalogError> {
    let skip = |end: &str| -> Result<(Tag<'_>, &str), CatalogError> {
        let at = text
            .find(end)
            .ok_or_else(|| CatalogError::Xml(format!("missing `{end}`")))?;
        Ok((Tag::Other, text.get(at + end.len()..).unwrap_or("")))
    };
    if text.starts_with("<!--") {
        return skip("-->");
    }
    if text.starts_with("<![CDATA[") {
        return skip("]]>");
    }
    if text.starts_with("<?") {
        return skip("?>");
    }
    if text.starts_with("<!") || text.starts_with("</") {
        return skip(">");
    }
    let close = tag_end(text)?;
    let inner = text.get(1..close).unwrap_or("");
    let after = text.get(close + 1..).unwrap_or("");
    let inner = inner.strip_suffix('/').unwrap_or(inner);
    let name_end = inner
        .find(|c: char| c.is_whitespace())
        .unwrap_or(inner.len());
    let name = inner.get(..name_end).unwrap_or("");
    let name = name.rsplit(':').next().unwrap_or(name);
    let attributes = read_attributes(inner.get(name_end..).unwrap_or(""))?;
    Ok((Tag::Element { name, attributes }, after))
}

/// The index of the `>` that ends the tag at the start of `text`, skipping a
/// `>` inside a quoted attribute value.
fn tag_end(text: &str) -> Result<usize, CatalogError> {
    let mut quote: Option<char> = None;
    for (at, ch) in text.char_indices() {
        match (quote, ch) {
            (None, '"' | '\'') => quote = Some(ch),
            (Some(open), c) if c == open => quote = None,
            (None, '>') => return Ok(at),
            _ => {}
        }
    }
    Err(CatalogError::Xml("a tag is not closed".to_string()))
}

fn read_attributes(mut text: &str) -> Result<Vec<(&str, String)>, CatalogError> {
    let mut attributes = Vec::new();
    loop {
        text = text.trim_start();
        if text.is_empty() {
            return Ok(attributes);
        }
        if attributes.len() >= MAX_ATTRIBUTES {
            return Err(CatalogError::Limit("attributes of one element"));
        }
        let eq = text
            .find('=')
            .ok_or_else(|| CatalogError::Xml("attribute without a value".to_string()))?;
        let key = text.get(..eq).unwrap_or("").trim();
        let value_text = text.get(eq + 1..).unwrap_or("").trim_start();
        let quote = value_text
            .chars()
            .next()
            .filter(|c| *c == '"' || *c == '\'')
            .ok_or_else(|| CatalogError::Xml("attribute value is not quoted".to_string()))?;
        let body = value_text.get(1..).unwrap_or("");
        let end = body
            .find(quote)
            .ok_or_else(|| CatalogError::Xml("attribute value is not closed".to_string()))?;
        let key = key.rsplit(':').next().unwrap_or(key);
        attributes.push((key, decode_entities(body.get(..end).unwrap_or(""))));
        text = body.get(end + 1..).unwrap_or("");
    }
}

fn decode_entities(raw: &str) -> String {
    let mut out = String::with_capacity(raw.len());
    let mut rest = raw;
    while let Some(amp) = rest.find('&') {
        out.push_str(rest.get(..amp).unwrap_or(""));
        let tail = rest.get(amp..).unwrap_or("");
        let decoded = tail
            .find(';')
            .filter(|end| *end <= 10)
            .and_then(|end| entity(tail.get(1..end)?).map(|c| (c, end)));
        match decoded {
            Some((ch, end)) => {
                out.push(ch);
                rest = tail.get(end + 1..).unwrap_or("");
            }
            None => {
                out.push('&');
                rest = tail.get(1..).unwrap_or("");
            }
        }
    }
    out.push_str(rest);
    out
}

fn entity(name: &str) -> Option<char> {
    match name {
        "amp" => Some('&'),
        "lt" => Some('<'),
        "gt" => Some('>'),
        "quot" => Some('"'),
        "apos" => Some('\''),
        _ => {
            let digits = name.strip_prefix('#')?;
            let code = match digits.strip_prefix(['x', 'X']) {
                Some(hex) => u32::from_str_radix(hex, 16).ok()?,
                None => digits.parse().ok()?,
            };
            char::from_u32(code)
        }
    }
}

/// The reference an `<assembly>` element describes. The `name` attribute may
/// carry the display form (`Name, Version=1.0.0.0, Culture=neutral,
/// PublicKeyToken=...`); separate attributes fill what it leaves out.
fn reference_of(attributes: &[(&str, String)]) -> Result<AssemblyReference, CatalogError> {
    let attribute = |wanted: &str| {
        attributes
            .iter()
            .find(|(key, _)| key.eq_ignore_ascii_case(wanted))
            .map(|(_, value)| value.trim().to_string())
            .filter(|value| !value.is_empty())
    };
    let full = attribute("name")
        .ok_or_else(|| CatalogError::Xml("<assembly> has no name attribute".to_string()))?;
    let mut parts = full.split(',').map(str::trim);
    let name = parts.next().unwrap_or("").to_string();
    if name.is_empty() {
        return Err(CatalogError::Xml(
            "<assembly> has an empty name".to_string(),
        ));
    }
    let mut reference = AssemblyReference {
        name,
        version: attribute("version"),
        culture: attribute("culture"),
        public_key_token: attribute("publickeytoken"),
    };
    for part in parts {
        let Some((key, value)) = part.split_once('=') else {
            continue;
        };
        let slot = match key.trim().to_ascii_lowercase().as_str() {
            "version" => &mut reference.version,
            "culture" => &mut reference.culture,
            "publickeytoken" => &mut reference.public_key_token,
            _ => continue,
        };
        slot.get_or_insert_with(|| value.trim().to_string());
    }
    Ok(reference)
}

/// The directories that hold the .NET Framework reference assemblies on a
/// Windows machine, given the Windows directory and the 32-bit Program Files
/// directory, most specific first.
pub fn windows_framework_dirs(system_root: &Path, program_files_x86: &Path) -> Vec<PathBuf> {
    let net = system_root.join("Microsoft.NET");
    let reference = program_files_x86
        .join("Reference Assemblies")
        .join("Microsoft")
        .join("Framework")
        .join(".NETFramework");
    let mut dirs = vec![
        net.join("Framework64").join("v4.0.30319"),
        net.join("Framework").join("v4.0.30319"),
    ];
    for version in [
        "v4.8", "v4.7.2", "v4.7.1", "v4.7", "v4.6.2", "v4.6.1", "v4.6", "v4.5.2",
    ] {
        dirs.push(reference.join(version));
    }
    dirs
}

/// The directories of the global assembly cache for `name`: for each cache
/// (`GAC_MSIL`, `GAC_64`, `GAC_32`) every version directory, newest name last.
pub fn windows_gac_dirs(system_root: &Path, name: &str) -> Vec<PathBuf> {
    let mut found = Vec::new();
    for cache in ["GAC_MSIL", "GAC_64", "GAC_32"] {
        let base = system_root
            .join("Microsoft.NET")
            .join("assembly")
            .join(cache)
            .join(name);
        let Ok(entries) = std::fs::read_dir(&base) else {
            continue;
        };
        let mut versions: Vec<PathBuf> = entries
            .filter_map(Result::ok)
            .filter(|entry| entry.file_type().is_ok_and(|kind| kind.is_dir()))
            .map(|entry| entry.path())
            .collect();
        versions.sort();
        // The newest version is searched first.
        found.extend(versions.into_iter().rev());
    }
    found
}

#[cfg(test)]
mod tests {
    use super::*;

    const SAMPLE: &str = r#"<?xml version="1.0" encoding="UTF-8" standalone="no"?>
<references>
  <!-- the framework -->
  <assembly name="System.Windows.Forms, Version=4.0.0.0, Culture=neutral, PublicKeyToken=b77a5c561934e089"/>
  <assembly name="MyCompany.Controls"/>
</references>
"#;

    #[test]
    fn parses_the_documented_example() {
        let references = parse_assemblies_xml(SAMPLE).unwrap();
        assert_eq!(references.len(), 2);
        assert_eq!(references[0].name, "System.Windows.Forms");
        assert_eq!(references[0].version.as_deref(), Some("4.0.0.0"));
        assert_eq!(references[0].culture.as_deref(), Some("neutral"));
        assert_eq!(
            references[0].public_key_token.as_deref(),
            Some("b77a5c561934e089")
        );
        assert_eq!(references[1].name, "MyCompany.Controls");
        assert_eq!(references[1].version, None);
    }

    #[test]
    fn reads_separate_attributes_and_other_quotes() {
        let xml = "<references><assembly name='Infragistics4.Win' version='12.2.20122.2037' \
                   publicKeyToken='7dd5c3163f2cd0cb' culture=\"neutral\" processorArchitecture=\"msil\"></assembly></references>";
        let references = parse_assemblies_xml(xml).unwrap();
        assert_eq!(references[0].name, "Infragistics4.Win");
        assert_eq!(references[0].version.as_deref(), Some("12.2.20122.2037"));
        assert_eq!(
            references[0].public_key_token.as_deref(),
            Some("7dd5c3163f2cd0cb")
        );
    }

    #[test]
    fn decodes_entities_and_a_gt_inside_a_value() {
        let xml = r#"<references><assembly name="A&amp;B&#x43;&#68;> x"/></references>"#;
        assert_eq!(parse_assemblies_xml(xml).unwrap()[0].name, "A&BCD> x");
    }

    #[test]
    fn an_empty_references_element_is_an_empty_list() {
        assert!(parse_assemblies_xml("<references/>").unwrap().is_empty());
        assert!(
            parse_assemblies_xml("<references></references>")
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn a_prefixed_root_and_a_byte_order_mark_are_read() {
        let xml =
            "\u{feff}<r:references xmlns:r=\"urn:x\"><r:assembly r:name=\"Foo\"/></r:references>";
        assert_eq!(parse_assemblies_xml(xml).unwrap()[0].name, "Foo");
    }

    #[test]
    fn malformed_files_are_errors() {
        let bad = [
            "",
            "not xml",
            "<other/>",
            "<assembly name=\"A\"/>",
            "<references><assembly name=\"A\"",
            "<references><assembly name=A/></references>",
            "<references><assembly/></references>",
            "<references><assembly name=\" , Version=1\"/></references>",
            "<references><!-- never closed",
            "<references><assembly name=\"A/></references>",
        ];
        for text in bad {
            assert!(parse_assemblies_xml(text).is_err(), "{text:?}");
        }
    }

    #[test]
    fn limits_are_enforced() {
        let mut xml = String::from("<references>");
        for n in 0..=MAX_REFERENCES {
            xml.push_str(&format!("<assembly name=\"A{n}\"/>"));
        }
        xml.push_str("</references>");
        assert!(matches!(
            parse_assemblies_xml(&xml),
            Err(CatalogError::Limit(_))
        ));
        let huge = " ".repeat(MAX_XML_BYTES + 1);
        assert!(parse_assemblies_xml(&huge).is_err());
    }

    #[test]
    fn windows_directories_are_built_from_the_given_roots() {
        let dirs = windows_framework_dirs(Path::new("/w"), Path::new("/pf"));
        assert_eq!(
            dirs[0],
            Path::new("/w/Microsoft.NET/Framework64/v4.0.30319")
        );
        assert!(dirs.iter().any(|d| d.ends_with(".NETFramework/v4.8")));
    }

    #[test]
    fn gac_directories_list_the_newest_version_first() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir
            .path()
            .join("Microsoft.NET")
            .join("assembly")
            .join("GAC_MSIL")
            .join("Foo");
        std::fs::create_dir_all(base.join("v4.0_1.0.0.0__aaaa")).unwrap();
        std::fs::create_dir_all(base.join("v4.0_2.0.0.0__aaaa")).unwrap();
        let dirs = windows_gac_dirs(dir.path(), "Foo");
        assert_eq!(dirs.len(), 2);
        assert!(dirs[0].ends_with("v4.0_2.0.0.0__aaaa"));
        assert!(windows_gac_dirs(dir.path(), "Missing").is_empty());
    }
}
