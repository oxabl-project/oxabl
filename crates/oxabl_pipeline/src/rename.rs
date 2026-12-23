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
use oxabl_schema::fold_atom;
use oxabl_semantic::NamespaceId;
use oxabl_semantic::{IndexAnswer, IndexName};
use std::path::PathBuf;

mod class;
mod include;
mod label;
mod scan;
mod schema;
mod text;

pub use class::ClassSubject;
pub use scan::in_definition;
pub(crate) use text::without_comments;
pub use text::{ClassNames, ClassText, ProgramText, class_text};

use oxabl_index::calls::is_named_by;

use crate::navigate::Key;
use crate::references::{file_name as file_name_of, find_selected};
use crate::schema_document::SchemaObject;
use crate::{
    DynamicUse, Gap, Navigation, Occurrence, OutlineKind, Reach, ReferenceMemo, Referent,
    UnitReferences,
};

/// What a rename is about: the referent, and the kind of its declaration.
#[derive(Debug, Clone)]
pub struct RenameSubject {
    pub referent: Referent,
    /// For a database table or field, the closest kind of the unit's model
    /// (`TempTable`, `Field`); `schema` says what it really is.
    pub kind: OutlineKind,
    /// The table or field of the schema, for a rename that changes the `.df`
    /// too (`docs/design/rename.md`, "Database tables and fields").
    pub schema: Option<SchemaObject>,
    /// The class or interface, for a rename that moves its file too. The name
    /// of the referent is then the last part of its name.
    pub class: Option<ClassSubject>,
    /// The file of a program, when the rename is of one.
    pub program: Option<PathBuf>,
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
        Reach::Table(_) => None,
        Reach::Sequence(_) => Some(format!(
            "`{name}` is a database sequence: renaming it is not supported"
        )),
        Reach::Program(_)
        | Reach::Class(_)
        | Reach::Routine { .. }
        | Reach::Member { .. }
        | Reach::Included { .. } => None,
    }
}

/// The programs that `referent` is. Empty when it is something else too.
fn programs_of(referent: &Referent) -> Vec<&std::path::Path> {
    let programs = referent.reach.iter().map(|reach| match reach {
        Reach::Program(file) => Some(file.as_path()),
        _ => None,
    });
    let programs: Option<Vec<_>> = programs.collect();
    programs.unwrap_or_default()
}

/// Whether `byte` can be in an ABL name.
pub fn in_name(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || matches!(byte, b'#' | b'$' | b'%' | b'&' | b'-' | b'_')
}

/// Whether `text` holds `name` as a whole word, ignoring ASCII case. A word
/// ends at a character that cannot be in a name.
pub fn holds_word(text: &str, name: &str) -> bool {
    let (haystack, needle) = (text.as_bytes(), name.as_bytes());
    if needle.is_empty() || haystack.len() < needle.len() {
        return false;
    }
    (0..=haystack.len() - needle.len()).any(|at| {
        haystack[at..at + needle.len()].eq_ignore_ascii_case(needle)
            && (at == 0 || !in_name(haystack[at - 1]))
            && haystack.get(at + needle.len()).is_none_or(|b| !in_name(*b))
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
        let referent = self.constructed_class(file, offset);
        let referent = referent.or_else(|| self.referent_at(file, offset));
        let referent = referent.or_else(|| {
            // A function prototype is not a declaration of the model: its
            // name stands for the function that the file defines.
            let (path, at) = self.definition_of_prototype(file, offset)?;
            self.referent_at(&path, at)
        });
        let Some(mut referent) = referent else {
            return Err(
                "oxabl finds no declaration of the name at the cursor: only a name that \
                        a file of the workspace declares can be renamed"
                    .to_string(),
            );
        };
        if let Some(object) = referent.schema_object(&self.run.config().schema) {
            let kind = match object {
                SchemaObject::Table { .. } => OutlineKind::TempTable,
                _ => OutlineKind::Field,
            };
            return Ok(RenameSubject {
                referent,
                kind,
                schema: Some(object),
                class: None,
                program: None,
            });
        }
        let kind = self.rename_kind(&referent)?;
        let class = self.class_subject(&mut referent, kind);
        let program = programs_of(&referent)
            .first()
            .map(|file| file.to_path_buf());
        // The daemon reads each place that can mean a program.
        referent.judged_by_word |= program.is_some();
        Ok(RenameSubject {
            referent,
            kind,
            schema: None,
            class,
            program,
        })
    }

    /// The class of `referent`, whose name is cut to the part that a rename
    /// changes.
    fn class_subject(&self, referent: &mut Referent, kind: OutlineKind) -> Option<ClassSubject> {
        if !matches!(kind, OutlineKind::Class | OutlineKind::Interface) {
            return None;
        }
        let file = referent.declarations().into_iter().next()?.path;
        let qualified = referent.name.clone();
        referent.judged_by_word = true;
        if let Some((_, name)) = qualified.rsplit_once('.') {
            referent.name = name.to_string();
        }
        Some(ClassSubject {
            qualified,
            file,
            kind,
        })
    }

    /// The kind of the declaration of `referent`, when a rename supports it.
    pub fn rename_kind(&self, referent: &Referent) -> Result<OutlineKind, String> {
        let name = &referent.name;
        for reach in &referent.reach {
            if let Some(reason) = refused_reach(reach, name) {
                return Err(reason);
            }
        }
        match programs_of(referent).as_slice() {
            [] => {}
            // The outline has no kind for a file.
            [_] => return Ok(OutlineKind::Procedure),
            [first, second, ..] => {
                return Err(format!(
                    "`{name}` can be {} or {}: a rename needs one program",
                    first.display(),
                    second.display()
                ));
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
            | OutlineKind::Event
            | OutlineKind::Class
            | OutlineKind::Interface => Ok(kind),
            OutlineKind::Enum => Err(format!("`{name}` is an enum: renaming it is not supported")),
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
    /// join, a name that the unit writes already, a schema name it would clash
    /// with, and text that can mean the old name at run time or that the
    /// search does not read. Each reason is the same text for every unit that
    /// gives it, so a fan-out of many units is one reason that counts them.
    pub fn rename_references(
        &self,
        subject: &RenameSubject,
        new_name: &str,
        memo: &mut ReferenceMemo,
    ) -> UnitReferences {
        memo.track_elsewhere = true;
        let mut found = self.references_counting(&subject.referent, memo, true);
        if subject.program.is_some() {
            // The names of a program are paths: no rule about a declared name
            // applies, and `oxabl_daemon::rename::program` reads each file.
            found.gaps.retain(|gap| !gap.is_unresolved_name());
            return found;
        }
        let mut reasons = Vec::new();
        if let Some(class) = &subject.class {
            // The words are read one by one, which says where each one is.
            found.gaps.retain(|gap| !gap.is_unresolved_name());
            reasons.extend(self.class_places(class, &subject.referent.name, &mut found));
        }
        if subject.kind == OutlineKind::Function {
            self.add_function_prototypes(&subject.referent.name, &mut found);
        }
        let root = self.root_path().unwrap_or_default();
        if !new_name.eq_ignore_ascii_case(&subject.referent.name) {
            reasons.extend(self.new_name_reasons(subject, new_name, &found));
            let class = subject.class.as_ref();
            reasons.extend(class.and_then(|class| self.another_type(class, new_name, &found)));
        }
        reasons.extend(self.old_name_reasons(subject));
        found.dynamic.extend(self.run_time_strings(subject));
        if let Some((include, times)) = self.repeated_include(&found) {
            reasons.push(format!(
                "the include {include} is expanded {times} times and has a place of the name: \
                 each expansion can bind the name to another declaration"
            ));
        }
        found.gaps.extend(
            reasons
                .into_iter()
                .map(|reason| Gap::in_unit(reason, root.clone())),
        );
        found
    }

    /// Why `new_name` is unsafe in this unit.
    fn new_name_reasons(
        &self,
        subject: &RenameSubject,
        new_name: &str,
        found: &UnitReferences,
    ) -> Vec<String> {
        let mut reasons = Vec::new();
        reasons.extend(self.collision(found, new_name));
        reasons.extend(self.schema_clash(new_name));
        let written = if self.writes_identifier(new_name) {
            Some("the unit".to_string())
        } else {
            self.inactive_holding(new_name)
        };
        if let Some(file) = written {
            reasons.push(format!(
                "`{new_name}` is written in {file}: it can be a field, a member that a \
                 superclass declares, an abbreviation of a field or a program to run, and \
                 the rename would change what that writing means"
            ));
        }
        let routine = matches!(subject.kind, OutlineKind::Procedure | OutlineKind::Function);
        if routine && self.is_program(new_name) {
            reasons.push(format!(
                "`{new_name}` is the name of a program of the workspace: a `RUN {new_name}` \
                 would run the routine and no longer the program"
            ));
        }
        if subject.kind == OutlineKind::Field
            && let Some(other) = self.sibling_field(&subject.referent.name, new_name)
        {
            reasons.push(format!(
                "`{new_name}` and the field `{other}` of the same temp-table start with one \
                 another: a field written as an abbreviation of one is also one of the other"
            ));
        }
        reasons
    }

    /// Why the old name is unsafe to change in this unit: text that can mean
    /// it and that the search does not read or no rename can change.
    fn old_name_reasons(&self, subject: &RenameSubject) -> Vec<String> {
        let old = &subject.referent.name;
        let mut reasons = Vec::new();
        if let Some(file) = self.inactive_holding(old) {
            reasons.push(format!(
                "`{old}` is written in a branch of {file} that the preprocessor does not \
                 compile now: another set of preprocessor values compiles it"
            ));
        }
        if self.like_names(old) {
            reasons.push(format!("a LIKE names `{old}`: a rename does not change it"));
        }
        if subject.kind == OutlineKind::Field {
            if let Some(written) = self.abbreviation_of(old) {
                reasons.push(format!(
                    "`{written}` looks like an abbreviation of the field `{old}`: the search \
                     does not resolve an abbreviation"
                ));
            }
            if let Some(form) = self.copies_by_name() {
                reasons.push(format!(
                    "`{form}` matches fields by name: renaming `{old}` would change what it \
                     copies or compares"
                ));
            }
        }
        let table = matches!(
            subject.kind,
            OutlineKind::TempTable
                | OutlineKind::Field
                | OutlineKind::Buffer
                | OutlineKind::Dataset
        );
        if table && let Some(form) = self.leaves_unit() {
            reasons.push(format!(
                "`{old}` leaves the unit (`{form}`): other code reads the names of a \
                 temp-table and its fields at run time"
            ));
        }
        reasons
    }

    /// Add the prototypes (`FORWARD` and the like) of the function that this
    /// unit defines: the model keeps the name of the definition only.
    fn add_function_prototypes(&self, name: &str, found: &mut UnitReferences) {
        if !found.occurrences.iter().any(|o| o.declaration) {
            return;
        }
        for span in self.function_names(name) {
            let Some(place) = self.place_or_site(span) else {
                continue;
            };
            if !found.occurrences.iter().any(|o| o.place == place) {
                found.occurrences.push(Occurrence {
                    place,
                    declaration: true,
                    abbreviated: false,
                    write: false,
                    uncertain: false,
                    expanded: span,
                });
            }
        }
        found.occurrences.sort_by(|a, b| {
            let key =
                |o: &Occurrence| (o.place.path.clone(), o.place.span.map(|s| (s.start, s.end)));
            key(a).cmp(&key(b))
        });
    }

    /// Whether a program of the workspace is named `name`.
    fn is_program(&self, name: &str) -> bool {
        self.run.with_run_index(|index| {
            matches!(
                index.program(&IndexName::new(name)),
                IndexAnswer::Found(_) | IndexAnswer::Unusable
            )
        })
    }

    /// A name declared in the scope of an occurrence that `new_name` would
    /// hide, or be hidden by. Each occurrence is looked up from its innermost
    /// scope, in every namespace.
    fn collision(&self, found: &UnitReferences, new_name: &str) -> Option<String> {
        let tree = &self.model.semantic.scope_tree;
        for occurrence in &found.occurrences {
            let scope = tree.innermost_at(occurrence.expanded.start);
            for namespace in NamespaceId::ALL {
                if tree.resolve_name(scope, namespace, new_name).is_some() {
                    return Some(format!(
                        "`{new_name}` is already declared where `{}` is used: the new name \
                         would hide it or be hidden",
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
        if !schema.tables_named(&fold_atom(new_name)).is_empty() {
            return Some(format!("`{new_name}` is the name of a database table"));
        }
        schema
            .tables()
            .any(|(_, table)| table.field(new_name).is_some())
            .then(|| format!("`{new_name}` is the name of a field of a database table"))
    }

    /// The strings of the unit that can name `subject` at run time, which a
    /// rename warns of. A query string, `BUFFER-FIELD` or `CREATE BUFFER` reads
    /// the name of data or of a function as a word of a longer text. A
    /// procedure or a member is read by a string that is its name. Nothing
    /// reads the name of another kind. A class has its own rules, in every
    /// file (`docs/design/rename.md`, "Strings").
    fn run_time_strings(&self, subject: &RenameSubject) -> Vec<DynamicUse> {
        if subject.class.is_some() {
            return Vec::new();
        }
        let name = &subject.referent.name;
        match subject.kind {
            OutlineKind::TempTable
            | OutlineKind::Field
            | OutlineKind::Buffer
            | OutlineKind::Function => self.string_places(name, holds_word),
            OutlineKind::Procedure
            | OutlineKind::Method
            | OutlineKind::Property
            | OutlineKind::Event => self.string_places(name, is_named_by),
            _ if subject.referent.is_class_member() => self.string_places(name, is_named_by),
            _ => Vec::new(),
        }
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
