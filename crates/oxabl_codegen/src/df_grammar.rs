//! Generates the VS Code TextMate grammar of `.df` files from a template and
//! the keyword lists of the schema parser.
//!
//! This crate cannot depend on `oxabl_schema` (that crate depends on the
//! lexer that this tool writes, so a broken lexer would stop the generator).
//! It reads `crates/oxabl_schema/src/grammar.rs` as text instead. The reader
//! is strict: a list it cannot find, an empty list, or a line in a list that
//! it does not understand is an error, so a change of the parser's lists never
//! gives a grammar with a silent gap.
//!
//! The template has two placeholders inside strings. `{{df:directives}}`
//! becomes an alternation of the directive keywords and `{{df:attributes}}`
//! one of the attribute keywords of every kind of object, each longest first,
//! for use inside a `(?i)` pattern.

use serde_json::Value;
use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

/// The list of directive keywords.
const DIRECTIVES_LIST: &str = "DIRECTIVE_KEYWORDS";
/// The lists of attribute specs, one for each kind of object.
const ATTRIBUTE_LISTS: [&str; 4] = [
    "TABLE_ATTRIBUTES",
    "FIELD_ATTRIBUTES",
    "INDEX_ATTRIBUTES",
    "SEQUENCE_ATTRIBUTES",
];

/// The words that the template's placeholders stand for.
#[derive(Debug, PartialEq, Eq)]
pub struct DfWords {
    /// Directive keywords, upper case, longest first.
    pub directives: Vec<String>,
    /// The attribute keywords of all kinds of object, upper case, no
    /// duplicate, longest first.
    pub attributes: Vec<String>,
}

/// Whether `word` is an upper-case keyword: letters, digits and `-`, starting
/// with a letter.
fn is_keyword(word: &str) -> bool {
    let mut chars = word.chars();
    matches!(chars.next(), Some(c) if c.is_ascii_uppercase())
        && chars.all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || c == '-')
}

/// The lines of the item `name` of `source`, between its `= &[` line and its
/// `];` line, each with its 1-based line number in `source`.
fn list_lines<'a>(source: &'a str, name: &str) -> Result<Vec<(usize, &'a str)>, String> {
    let marker = format!("const {name}:");
    let mut lines = source.lines().enumerate();
    let Some((start, head)) = lines.find(|(_, line)| line.contains(&marker)) else {
        return Err(format!("{name}: no `const {name}:` in grammar.rs"));
    };
    let Some((_, after)) = head.split_once("= &[") else {
        return Err(format!(
            "grammar.rs:{}: {name}: the line has no `= &[`",
            start + 1
        ));
    };
    // A list on one line: `= &["ADD", "UPDATE"];`.
    if let Some((inner, _)) = after.split_once("];") {
        return Ok(vec![(start + 1, inner)]);
    }
    if !after.trim().is_empty() {
        return Err(format!(
            "grammar.rs:{}: {name}: text after `= &[` that is not a whole list",
            start + 1
        ));
    }
    let mut body = Vec::new();
    for (index, line) in lines {
        if line.trim() == "];" {
            return Ok(body);
        }
        body.push((index + 1, line));
    }
    Err(format!("{name}: the list does not end with `];`"))
}

/// The quoted words of a one-line list of strings.
fn quoted_words(name: &str, line_number: usize, inner: &str) -> Result<Vec<String>, String> {
    let mut words = Vec::new();
    let items: Vec<&str> = inner.split(',').map(str::trim).collect();
    for (position, item) in items.iter().enumerate() {
        if item.is_empty() && position + 1 == items.len() {
            continue;
        }
        let word = item
            .strip_prefix('"')
            .and_then(|rest| rest.strip_suffix('"'))
            .filter(|word| is_keyword(word))
            .ok_or_else(|| {
                format!("grammar.rs:{line_number}: {name}: `{item}` is not a quoted keyword")
            })?;
        words.push(word.to_owned());
    }
    Ok(words)
}

/// The keywords of the directive list.
fn directives(source: &str) -> Result<Vec<String>, String> {
    let mut words = Vec::new();
    for (number, inner) in list_lines(source, DIRECTIVES_LIST)? {
        words.extend(quoted_words(DIRECTIVES_LIST, number, inner)?);
    }
    if words.is_empty() {
        return Err(format!("{DIRECTIVES_LIST}: the list is empty"));
    }
    Ok(words)
}

/// The keywords of one attribute list: a line is `read("NAME"),` or
/// `unread("NAME"),`.
fn attributes(source: &str, name: &str) -> Result<Vec<String>, String> {
    let mut words = Vec::new();
    for (number, line) in list_lines(source, name)? {
        let item = line.trim();
        let word = item
            .strip_suffix("),")
            .and_then(|rest| {
                rest.strip_prefix("unread(\"")
                    .or_else(|| rest.strip_prefix("read(\""))
            })
            .and_then(|rest| rest.strip_suffix('"'))
            .filter(|word| is_keyword(word))
            .ok_or_else(|| {
                format!("grammar.rs:{number}: {name}: `{item}` is not `read(\"NAME\"),` or `unread(\"NAME\"),`")
            })?;
        words.push(word.to_owned());
    }
    if words.is_empty() {
        return Err(format!("{name}: the list is empty"));
    }
    Ok(words)
}

/// Longest first, then alphabetical: the longer keyword must be tried before a
/// keyword that is its prefix.
fn longest_first(words: BTreeSet<String>) -> Vec<String> {
    let mut words: Vec<String> = words.into_iter().collect();
    words.sort_by(|a, b| b.len().cmp(&a.len()).then_with(|| a.cmp(b)));
    words
}

/// Reads the keyword lists from the text of `grammar.rs`.
pub fn extract(source: &str) -> Result<DfWords, String> {
    let directives = longest_first(directives(source)?.into_iter().collect());
    let mut all = BTreeSet::new();
    for list in ATTRIBUTE_LISTS {
        all.extend(attributes(source, list)?);
    }
    Ok(DfWords {
        directives,
        attributes: longest_first(all),
    })
}

fn alternation(words: &[String]) -> String {
    words.join("|")
}

impl DfWords {
    fn fill(&self, text: &str) -> Result<String, String> {
        let mut out = String::new();
        let mut rest = text;
        while let Some(start) = rest.find("{{") {
            out.push_str(&rest[..start]);
            let after = &rest[start + 2..];
            let end = after
                .find("}}")
                .ok_or_else(|| format!("unclosed `{{{{` in {text:?}"))?;
            match &after[..end] {
                "df:directives" => out.push_str(&alternation(&self.directives)),
                "df:attributes" => out.push_str(&alternation(&self.attributes)),
                other => return Err(format!("unknown placeholder {{{{{other}}}}}")),
            }
            rest = &after[end + 2..];
        }
        out.push_str(rest);
        Ok(out)
    }

    fn fill_value(&self, value: &mut Value) -> Result<(), String> {
        match value {
            Value::String(text) => *text = self.fill(text)?,
            Value::Array(items) => {
                for item in items {
                    self.fill_value(item)?;
                }
            }
            Value::Object(map) => {
                for item in map.values_mut() {
                    self.fill_value(item)?;
                }
            }
            _ => {}
        }
        Ok(())
    }
}

/// Fills `template_text` with `words` and returns the grammar JSON.
pub fn fill_template(template_text: &str, words: &DfWords) -> Result<String, String> {
    let mut grammar: Value =
        serde_json::from_str(template_text).map_err(|e| format!("cannot parse template: {e}"))?;
    words.fill_value(&mut grammar)?;
    let mut json = serde_json::to_string_pretty(&grammar).map_err(|e| e.to_string())?;
    json.push('\n');
    Ok(json)
}

/// Reads the template and `grammar.rs` and returns the grammar JSON.
pub fn generate(template: &Path, grammar_rs: &Path) -> Result<String, String> {
    let source = fs::read_to_string(grammar_rs)
        .map_err(|e| format!("cannot read {}: {e}", grammar_rs.display()))?;
    let words = extract(&source)?;
    eprintln!(
        "  df: {} directive keywords, {} attribute keywords",
        words.directives.len(),
        words.attributes.len()
    );
    let text = fs::read_to_string(template)
        .map_err(|e| format!("cannot read {}: {e}", template.display()))?;
    fill_template(&text, &words)
}

#[cfg(test)]
mod tests {
    use super::*;

    const SOURCE: &str = r#"
pub(crate) const DIRECTIVE_KEYWORDS: &[&str] = &["ADD", "UPDATE", "DROP"];

pub(crate) const TABLE_ATTRIBUTES: &[AttributeSpec] = &[
    read("AREA"),
    read("LABEL"),
    unread("CAN-READ"),
];
pub(crate) const FIELD_ATTRIBUTES: &[AttributeSpec] = &[
    read("LABEL"),
    read("LABEL-SA"),
    read("MAX-WIDTH"),
];
pub(crate) const INDEX_ATTRIBUTES: &[AttributeSpec] = &[
    read("UNIQUE"),
];
pub(crate) const SEQUENCE_ATTRIBUTES: &[AttributeSpec] = &[
    read("MIN-VAL"),
];
"#;

    #[test]
    fn the_lists_are_read_and_joined_longest_first() {
        let words = extract(SOURCE).expect("the lists are well formed");
        assert_eq!(words.directives, ["UPDATE", "DROP", "ADD"]);
        assert_eq!(
            words.attributes,
            [
                "MAX-WIDTH",
                "CAN-READ",
                "LABEL-SA",
                "MIN-VAL",
                "UNIQUE",
                "LABEL",
                "AREA"
            ]
        );
    }

    #[test]
    fn a_line_in_a_list_that_does_not_match_is_an_error_that_names_it() {
        let broken = SOURCE.replace("read(\"LABEL-SA\"),", "read(\"LABEL-SA\", 1),");
        let error = extract(&broken).expect_err("the line is malformed");
        assert!(error.contains("FIELD_ATTRIBUTES"), "{error}");
        assert!(error.contains("read(\"LABEL-SA\", 1),"), "{error}");
        assert!(error.contains("grammar.rs:11"), "{error}");
    }

    #[test]
    fn a_directive_item_that_is_not_a_quoted_keyword_is_an_error() {
        let broken = SOURCE.replace("\"UPDATE\"", "UPDATE");
        let error = extract(&broken).expect_err("the item is not quoted");
        assert!(error.contains("DIRECTIVE_KEYWORDS"), "{error}");
        assert!(error.contains("`UPDATE`"), "{error}");
    }

    #[test]
    fn a_missing_empty_or_unended_list_is_an_error() {
        let missing = SOURCE.replace("SEQUENCE_ATTRIBUTES", "OTHER_ATTRIBUTES");
        let error = extract(&missing).expect_err("a list is missing");
        assert!(error.contains("SEQUENCE_ATTRIBUTES"), "{error}");

        let empty = SOURCE.replace("    read(\"MIN-VAL\"),\n", "");
        let error = extract(&empty).expect_err("a list is empty");
        assert!(error.contains("SEQUENCE_ATTRIBUTES"), "{error}");
        assert!(error.contains("empty"), "{error}");

        let empty = SOURCE.replace("&[\"ADD\", \"UPDATE\", \"DROP\"]", "&[]");
        let error = extract(&empty).expect_err("the directive list is empty");
        assert!(error.contains("DIRECTIVE_KEYWORDS"), "{error}");

        let unended = SOURCE.replace("    read(\"MIN-VAL\"),\n];\n", "    read(\"MIN-VAL\"),\n");
        let error = extract(&unended).expect_err("the last list has no end");
        assert!(error.contains("`];`"), "{error}");
    }

    #[test]
    fn the_template_is_filled_in_every_string() {
        let words = extract(SOURCE).expect("the lists are well formed");
        let template = r#"{"a": ["(?i)^({{df:directives}})", {"b": "({{df:attributes}})$"}]}"#;
        let json = fill_template(template, &words).expect("the template is filled");
        assert!(json.contains("(?i)^(UPDATE|DROP|ADD)"), "{json}");
        assert!(json.contains("(MAX-WIDTH|CAN-READ|LABEL-SA|"), "{json}");
        let error = fill_template(r#"{"a": "{{df:other}}"}"#, &words).expect_err("unknown name");
        assert!(error.contains("df:other"), "{error}");
        let error = fill_template(r#"{"a": "{{df:directives"}"#, &words).expect_err("unclosed");
        assert!(error.contains("unclosed"), "{error}");
    }

    #[test]
    fn the_real_lists_of_the_schema_parser_are_read() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_schema/src/grammar.rs");
        let source = fs::read_to_string(&path).expect("grammar.rs is in the workspace");
        let words = extract(&source).expect("the real lists are well formed");
        for keyword in ["ADD", "UPDATE", "CHANGE", "DROP", "RENAME"] {
            assert!(words.directives.iter().any(|w| w == keyword), "{keyword}");
        }
        for keyword in [
            "MAX-WIDTH",
            "TABLE-TRIGGER",
            "FIELD-TRIGGER",
            "INDEX-FIELD",
            "LOB-AREA",
            "CYCLE-ON-LIMIT",
            "BUFFER-POOL",
        ] {
            assert!(words.attributes.iter().any(|w| w == keyword), "{keyword}");
        }
    }
}
