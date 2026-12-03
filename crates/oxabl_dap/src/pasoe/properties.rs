//! A bounded reader of an `openedge.properties` file. The file is untrusted text: every limit is
//! stated, and a line that the reader does not understand is named, never guessed.
//!
//! The grammar that the reader knows is the one that the file shows: `[section]` headers, `key=value`
//! lines, blank lines and comment lines (`#` or `%` first). A value is the text after the first `=`
//! with the white space at both ends removed. It has no escapes and no continuation line: a value
//! that ends with a backslash is a line that the reader does not understand. A byte order mark at
//! the start of the file is skipped. A section name is matched exactly: a name that differs only
//! in case is an error, as a key is.

/// The largest file that is read.
pub const FILE_BYTES_MAX: u64 = 1 << 20;
/// The most lines of a file.
pub const LINES_MAX: usize = 20_000;
/// The longest line, in bytes.
pub const LINE_BYTES_MAX: usize = 16 * 1024;
/// The longest section name or key, in bytes.
pub const NAME_BYTES_MAX: usize = 256;

/// One `key=value` line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Entry {
    pub key: String,
    pub value: String,
    /// The line number in the file, from 1.
    pub line: u32,
}

/// One `[name]` block and its entries, in file order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Section {
    pub name: String,
    pub line: u32,
    pub entries: Vec<Entry>,
}

/// A line that the reader does not understand, with the section it is in (an index into
/// `Properties::sections`, or none before the first header).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Note {
    pub line: u32,
    pub text: String,
    pub section: Option<usize>,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct Properties {
    pub sections: Vec<Section>,
    pub notes: Vec<Note>,
}

/// Reads the text of a file.
///
/// # Errors
///
/// The text that names the limit that the file passes, or a NUL byte.
pub fn parse(text: &str) -> Result<Properties, String> {
    if text.contains('\0') {
        return Err("the file has a NUL byte".to_string());
    }
    let text = text.strip_prefix('\u{feff}').unwrap_or(text);
    let mut properties = Properties::default();
    for (index, raw) in text.lines().enumerate() {
        let line = u32::try_from(index + 1).map_err(|_| "the file has too many lines")?;
        if index >= LINES_MAX {
            return Err(format!("the file has more than {LINES_MAX} lines"));
        }
        if raw.len() > LINE_BYTES_MAX {
            return Err(format!("line {line} is longer than {LINE_BYTES_MAX} bytes"));
        }
        read_line(&mut properties, line, raw.trim());
    }
    Ok(properties)
}

fn read_line(properties: &mut Properties, line: u32, text: &str) {
    if text.is_empty() || text.starts_with('#') || text.starts_with('%') {
        return;
    }
    if let Some(inner) = text.strip_prefix('[') {
        match inner.strip_suffix(']') {
            Some(name) if valid_name(name.trim()) => properties.sections.push(Section {
                name: name.trim().to_string(),
                line,
                entries: Vec::new(),
            }),
            _ => note(properties, line, text),
        }
        return;
    }
    let Some((key, value)) = text.split_once('=') else {
        note(properties, line, text);
        return;
    };
    let (key, value) = (key.trim(), value.trim());
    if !valid_name(key) || value.ends_with('\\') {
        note(properties, line, text);
        return;
    }
    match properties.sections.last_mut() {
        Some(section) => section.entries.push(Entry {
            key: key.to_string(),
            value: value.to_string(),
            line,
        }),
        None => note(properties, line, text),
    }
}

// A name is a section name or a key: printable characters, no `=` and no brackets.
fn valid_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= NAME_BYTES_MAX
        && !name
            .chars()
            .any(|c| c.is_control() || c.is_whitespace() || matches!(c, '=' | '[' | ']'))
}

fn note(properties: &mut Properties, line: u32, text: &str) {
    let section = properties.sections.len().checked_sub(1);
    let shown: String = text.chars().take(60).collect();
    properties.notes.push(Note {
        line,
        text: shown,
        section,
    });
}

impl Properties {
    /// The section with this name. Two sections of one name are an error: the reader does not
    /// pick one. A section whose name differs from the wanted one only in case is an error too:
    /// the file's spelling is not guessed, and the section that the reader falls back to would be
    /// a wrong one.
    ///
    /// # Errors
    ///
    /// The text that names the lines.
    pub fn section(&self, name: &str) -> Result<Option<(usize, &Section)>, String> {
        let mut found: Option<(usize, &Section)> = None;
        for (index, section) in self.sections.iter().enumerate() {
            if section.name != name && section.name.eq_ignore_ascii_case(name) {
                return Err(format!(
                    "line {}: the section [{}] is not understood (the section is spelled [{name}])",
                    section.line, section.name
                ));
            }
            if section.name != name {
                continue;
            }
            if let Some((_, first)) = found {
                return Err(format!(
                    "the section [{name}] is in the file twice (lines {} and {})",
                    first.line, section.line
                ));
            }
            found = Some((index, section));
        }
        Ok(found)
    }
}

impl Section {
    /// The entry with this exact key. Two entries of one key are an error. A key that differs
    /// from the wanted one only in case is an error too: the file's spelling is not guessed.
    ///
    /// # Errors
    ///
    /// The text that names the lines.
    pub fn get(&self, key: &str) -> Result<Option<&Entry>, String> {
        let mut found: Option<&Entry> = None;
        for entry in &self.entries {
            if entry.key != key && entry.key.eq_ignore_ascii_case(key) {
                return Err(format!(
                    "line {}: the key {} in [{}] is not understood (the key is spelled {key})",
                    entry.line, entry.key, self.name
                ));
            }
            if entry.key != key {
                continue;
            }
            if let Some(first) = found {
                return Err(format!(
                    "the key {key} is in [{}] twice (lines {} and {})",
                    self.name, first.line, entry.line
                ));
            }
            found = Some(entry);
        }
        Ok(found)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sections_entries_comments_and_blank_lines() {
        let text =
            "%% from a tool\n\n[AppServer]\n    applications=a,b\n# note\n[a]\n  k = v = w \n";
        let properties = parse(text).unwrap();
        assert!(properties.notes.is_empty(), "{:?}", properties.notes);
        assert_eq!(properties.sections.len(), 2);
        assert_eq!(properties.sections[0].entries[0].value, "a,b");
        assert_eq!(properties.sections[1].entries[0].key, "k");
        assert_eq!(properties.sections[1].entries[0].value, "v = w");
        assert_eq!(properties.sections[1].entries[0].line, 7);
    }

    #[test]
    fn a_line_that_is_not_understood_is_named_with_its_section() {
        let text = "stray=1\n[a]\njust words\nk=v\\\n[unclosed\nx y=1\n";
        let properties = parse(text).unwrap();
        let lines: Vec<(u32, Option<usize>)> = properties
            .notes
            .iter()
            .map(|note| (note.line, note.section))
            .collect();
        assert_eq!(
            lines,
            [
                (1, None),
                (3, Some(0)),
                (4, Some(0)),
                (5, Some(0)),
                (6, Some(0))
            ]
        );
        assert!(properties.sections[0].entries.is_empty());
    }

    #[test]
    fn the_limits_are_errors() {
        assert!(parse("a\0b").unwrap_err().contains("NUL"));
        let long = format!("k={}", "x".repeat(LINE_BYTES_MAX));
        assert!(parse(&long).unwrap_err().contains("line 1"));
        let many = "\n".repeat(LINES_MAX + 1);
        assert!(parse(&many).unwrap_err().contains("lines"));
    }

    #[test]
    fn a_byte_order_mark_is_skipped_and_a_section_in_another_case_is_an_error() {
        let properties = parse("\u{feff}[AppServer]\napplications=a\n[Agent.A]\nk=v\n").unwrap();
        assert!(properties.notes.is_empty(), "{:?}", properties.notes);
        assert_eq!(properties.sections[0].name, "AppServer");
        let error = properties.section("Agent.a").unwrap_err();
        assert!(
            error.contains("line 3") && error.contains("[Agent.A]"),
            "{error}"
        );
        assert!(properties.section("Agent.A").unwrap().is_some());
    }

    #[test]
    fn a_repeated_section_or_key_and_a_key_in_another_case_are_errors() {
        let properties = parse("[a]\nk=1\nk=2\n[a]\n[b]\nPROPATH=x\n").unwrap();
        assert!(
            properties
                .section("a")
                .unwrap_err()
                .contains("lines 1 and 4")
        );
        assert!(properties.section("b").unwrap().is_some());
        assert!(properties.section("c").unwrap().is_none());
        let first = &properties.sections[0];
        assert!(first.get("k").unwrap_err().contains("lines 2 and 3"));
        let second = &properties.sections[2];
        assert!(second.get("propath").unwrap_err().contains("PROPATH"));
        assert_eq!(second.get("PROPATH").unwrap().unwrap().value, "x");
    }
}
