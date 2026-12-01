//! Rename: what one unit says about renaming the name at a cursor.
//!
//! A rename edits every place that the references search finds, so it is safe
//! only when that list is complete. This module holds the parts that need one
//! analysed unit: the kinds of name that may be renamed
//! ([`Navigation::rename_subject`]), and the reasons a unit gives to refuse a
//! new name ([`Navigation::rename_references`]). Each reason is a [`Gap`], so a
//! caller that refuses on any gap refuses on these too. The search across the
//! workspace is in `oxabl_daemon::rename`. See `docs/design/rename.md`.

use oxabl_lexer::Kind;
use oxabl_semantic::NamespaceId;

use crate::navigate::Key;
use crate::references::{file_name as file_name_of, find_selected};
use crate::{Gap, Navigation, OutlineKind, Reach, ReferenceMemo, Referent, UnitReferences};

/// What a rename is about: the referent, and the kind of its declaration.
#[derive(Debug, Clone)]
pub struct RenameSubject {
    pub referent: Referent,
    pub kind: OutlineKind,
}

/// Why `name` cannot be a new name, or `Ok` when it can.
///
/// A name is accepted when the lexer reads it as one identifier: that keeps out
/// every keyword, reserved or not, and every text that is more than one name.
pub fn check_new_name(name: &str) -> Result<(), String> {
    if name.is_empty() {
        return Err("the new name is empty".to_string());
    }
    let mut chars = name.chars();
    let first = chars.next().unwrap_or(' ');
    if !first.is_alphabetic() {
        return Err(format!(
            "`{name}` is not a valid ABL name: a name starts with a letter"
        ));
    }
    if let Some(bad) = name
        .chars()
        .find(|c| !(c.is_alphanumeric() || matches!(c, '#' | '$' | '%' | '&' | '-' | '_')))
    {
        return Err(format!(
            "`{name}` is not a valid ABL name: `{bad}` cannot be in a name"
        ));
    }
    let tokens = oxabl_lexer::tokenize(name);
    let words: Vec<_> = tokens.iter().filter(|t| t.kind != Kind::Eof).collect();
    match words.as_slice() {
        [token] if token.kind == Kind::Identifier && token.end as usize == name.len() => Ok(()),
        _ => Err(format!(
            "`{name}` is an ABL keyword or reads as more than one name: choose a name that is \
             not a keyword"
        )),
    }
}

/// Why a name that other files reach this way cannot be renamed, if it cannot.
fn refused_reach(reach: &Reach, name: &str) -> Option<String> {
    match reach {
        Reach::Table(_) => Some(format!(
            "`{name}` is a database table or field: its name comes from the schema"
        )),
        Reach::Program(_) => Some(format!(
            "`{name}` is a program: renaming it means renaming its file, which a rename does not do"
        )),
        Reach::Class(_) => Some(format!(
            "`{name}` is a class: renaming it means renaming its file and each USING and \
             qualified name, which a rename does not do"
        )),
        Reach::Routine { .. } | Reach::Member { .. } | Reach::Included { .. } => None,
    }
}

/// Whether `text` holds `name` as a whole word, ignoring ASCII case. A word
/// ends at a character that cannot be in a name.
fn holds_word(text: &str, name: &str) -> bool {
    let word =
        |b: u8| b.is_ascii_alphanumeric() || matches!(b, b'#' | b'$' | b'%' | b'&' | b'-' | b'_');
    let (haystack, needle) = (text.as_bytes(), name.as_bytes());
    if needle.is_empty() || haystack.len() < needle.len() {
        return false;
    }
    (0..=haystack.len() - needle.len()).any(|at| {
        haystack[at..at + needle.len()].eq_ignore_ascii_case(needle)
            && (at == 0 || !word(haystack[at - 1]))
            && haystack.get(at + needle.len()).is_none_or(|b| !word(*b))
    })
}

impl Navigation<'_, '_> {
    /// What the name at byte `offset` of `file` is, when it can be renamed.
    /// `Err` says why it cannot, in words for the person who asked.
    pub fn rename_subject(
        &self,
        file: &std::path::Path,
        offset: u32,
    ) -> Result<RenameSubject, String> {
        let Some(referent) = self.referent_at(file, offset) else {
            return Err(
                "oxabl finds no declaration of the name at the cursor: only a name that \
                        a file of the workspace declares can be renamed"
                    .to_string(),
            );
        };
        let kind = self.rename_kind(&referent)?;
        Ok(RenameSubject { referent, kind })
    }

    /// The kind of the declaration of `referent`, when a rename supports it.
    pub fn rename_kind(&self, referent: &Referent) -> Result<OutlineKind, String> {
        let name = &referent.name;
        for reach in &referent.reach {
            if let Some(reason) = refused_reach(reach, name) {
                return Err(reason);
            }
        }
        let mut kind = None;
        for key in &referent.keys {
            kind = Some(self.declared_kind(key, name)?);
        }
        let kind = kind.ok_or_else(|| format!("oxabl finds no declaration of `{name}`"))?;
        match kind {
            OutlineKind::Variable
            | OutlineKind::Parameter
            | OutlineKind::TempTable
            | OutlineKind::Field
            | OutlineKind::Buffer
            | OutlineKind::Dataset
            | OutlineKind::DataSource
            | OutlineKind::Query
            | OutlineKind::Stream
            | OutlineKind::Frame
            | OutlineKind::Procedure
            | OutlineKind::Function
            | OutlineKind::Method
            | OutlineKind::Property
            | OutlineKind::Event => Ok(kind),
            other => Err(format!(
                "`{name}` is a {other:?}: a rename of that kind is not supported"
            )),
        }
    }

    /// The outline kind of the declaration that `key` stands for.
    fn declared_kind(&self, key: &Key, name: &str) -> Result<OutlineKind, String> {
        match key {
            Key::TableField { .. } => Err(format!(
                "`{name}` is a field that a temp-table copies from a database table with LIKE: \
                 it keeps the name of that field"
            )),
            Key::Undeclared { .. } => Err(format!(
                "no file of the workspace declares `{name}`: a super procedure can supply it"
            )),
            Key::Member { .. } => Err(format!("oxabl cannot place the declaration of `{name}`")),
            Key::At(target) => {
                let Some(span) = target.span else {
                    return Err(format!("`{name}` is a file, not a declaration"));
                };
                let outline = self.outline_of(&target.path);
                let found = outline
                    .as_deref()
                    .and_then(|symbols| find_selected(symbols, span));
                found.map(|(symbol, _)| symbol.kind).ok_or_else(|| {
                    format!(
                        "oxabl cannot place the declaration of `{name}` in {}: an include or a \
                         preprocessor name can write it",
                        file_name_of(&target.path)
                    )
                })
            }
        }
    }

    /// The references of `subject` in this unit, and as gaps what makes
    /// `new_name` unsafe here: a declared name that the new name would hide or
    /// join, a schema name it would clash with, and a string that holds the old
    /// name, which the compiler can read as a name at run time.
    pub fn rename_references(
        &self,
        subject: &RenameSubject,
        new_name: &str,
        memo: &mut ReferenceMemo,
    ) -> UnitReferences {
        let mut found = self.references_counting(&subject.referent, memo, true);
        let old = &subject.referent.name;
        let root = self.root_path().unwrap_or_default();
        let unit = file_name_of(&root);
        if !new_name.eq_ignore_ascii_case(old) {
            if let Some(reason) = self.collision(&found, new_name, &unit) {
                found.gaps.push(Gap::of_referent(reason));
            }
            if let Some(reason) = self.schema_clash(new_name) {
                found.gaps.push(Gap::of_referent(reason));
            }
        }
        if self.string_holds(old) {
            found.gaps.push(Gap::of_referent(format!(
                "a string in {unit} holds `{old}`: the compiler can read a string as a name at \
                 run time (`BUFFER-FIELD(\"...\")`, `RUN VALUE(\"...\")`, a query string)"
            )));
        }
        found
    }

    /// A name declared in the scope of an occurrence that `new_name` would
    /// hide, or be hidden by. Each occurrence is looked up from its innermost
    /// scope, in every namespace.
    fn collision(&self, found: &UnitReferences, new_name: &str, unit: &str) -> Option<String> {
        let tree = &self.model.semantic.scope_tree;
        for occurrence in &found.occurrences {
            let scope = tree.innermost_at(occurrence.expanded.start);
            for namespace in NamespaceId::ALL {
                if tree.resolve_name(scope, namespace, new_name).is_some() {
                    return Some(format!(
                        "`{new_name}` is already declared where `{}` is used in {unit}: the \
                         new name would hide it or be hidden",
                        self.text(occurrence.expanded).unwrap_or_default().trim()
                    ));
                }
            }
        }
        None
    }

    /// A database table or field that has the new name: an unqualified use
    /// would be ambiguous.
    fn schema_clash(&self, new_name: &str) -> Option<String> {
        let schema = &self.run.config().schema;
        if schema.table(new_name).is_some() {
            return Some(format!("`{new_name}` is the name of a database table"));
        }
        schema
            .tables()
            .any(|(_, table)| table.field(new_name).is_some())
            .then(|| format!("`{new_name}` is the name of a field of a database table"))
    }

    /// Whether a string literal of the expanded text holds `name` as a word.
    fn string_holds(&self, name: &str) -> bool {
        let text = &self.expanded.text;
        self.parsed()
            .tokens
            .iter()
            .filter(|token| token.kind == Kind::StringLiteral)
            .any(|token| {
                token
                    .text(text)
                    .is_some_and(|content| holds_word(content, name))
            })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_plain_identifier_is_a_name() {
        for name in ["iTotal", "x", "my-var", "cust_name2", "a#b", "Total$"] {
            assert_eq!(check_new_name(name), Ok(()), "{name}");
        }
    }

    #[test]
    fn what_is_not_one_identifier_is_refused() {
        for name in [
            "",
            "1abc",
            "a b",
            "a.b",
            "a:b",
            "-x",
            "x+y",
            "DEFINE",
            "def",
            "if",
            "END",
            "a\"b",
            "a,b",
            "{&x}",
            "é\u{301}!",
            "FOR",
        ] {
            assert!(check_new_name(name).is_err(), "{name:?} must be refused");
        }
    }

    #[test]
    fn a_word_is_found_between_non_name_characters() {
        assert!(holds_word("FOR EACH t WHERE name = 1", "NAME"));
        assert!(holds_word("name", "name"));
        assert!(holds_word("t.name,x", "name"));
        assert!(!holds_word("username", "name"));
        assert!(!holds_word("name-of", "name"));
        assert!(!holds_word("", "name"));
    }
}
