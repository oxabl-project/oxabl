//! The file that confirms or rejects the relations the tools infer between
//! database tables (`oxabl-relations.toml`, beside `oxabl.toml`).
//!
//! This module reads the text only. The caller checks each entry against the
//! schema.

use serde::Deserialize;

/// The name of the file, in the directory that holds `oxabl.toml`.
pub const RELATIONS_FILE: &str = "oxabl-relations.toml";

/// One `[[confirm]]` or `[[reject]]` entry: a relation from table `from` to
/// table `to`, with the pairs of fields (a field of `from`, a field of `to`).
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RelationEntry {
    pub from: String,
    pub to: String,
    pub fields: Vec<(String, String)>,
}

/// The entries of the file.
///
/// A list or key the reader does not know is an error, so a misspelled list
/// is never read as an empty one.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RelationsFile {
    #[serde(default)]
    pub confirm: Vec<RelationEntry>,
    #[serde(default)]
    pub reject: Vec<RelationEntry>,
}

/// Read the text of the file. An error is the parser's message; the caller
/// then uses no entry of the file.
pub fn parse_relations_file(text: &str) -> Result<RelationsFile, String> {
    toml::from_str(text).map_err(|error| error.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_lists_are_read() {
        let file = parse_relations_file(
            "[[confirm]]\nfrom = \"a\"\nto = \"b\"\nfields = [[\"x\", \"y\"]]\n\n\
             [[reject]]\nfrom = \"c\"\nto = \"d\"\nfields = [[\"p\", \"q\"], [\"r\", \"s\"]]\n",
        )
        .unwrap();
        assert_eq!(file.confirm.len(), 1);
        assert_eq!(file.confirm[0].fields, vec![("x".into(), "y".into())]);
        assert_eq!(file.reject[0].fields.len(), 2);
    }

    #[test]
    fn a_malformed_entry_is_an_error() {
        assert!(parse_relations_file("[[confirm]]\nfrom = \"a\"\n").is_err());
        assert!(parse_relations_file("[[confirm]]\nfrom = ").is_err());
    }

    #[test]
    fn an_unknown_list_or_key_is_an_error() {
        assert!(parse_relations_file("[[rejected]]\nfrom = \"a\"\n").is_err());
        let text = "[[reject]]\nfrom = \"a\"\nto = \"b\"\nfields = [[\"x\", \"y\"]]\n";
        assert!(parse_relations_file(text).is_ok());
        assert!(parse_relations_file(&format!("{text}note = \"n\"\n")).is_err());
    }

    #[test]
    fn an_empty_file_has_no_entry() {
        assert_eq!(parse_relations_file("").unwrap(), RelationsFile::default());
    }
}
