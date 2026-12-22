//! Rename of a database table or field: what one unit says.
//!
//! The name of a database object is written in the `.df` and in the code of
//! every unit that reads its table. A unit gives the places that write it, an
//! abbreviated use among them (the edit writes the whole new name there), and
//! the reasons the new name is unsafe in it. What a rename of a variable or a
//! temp-table also asks (an abbreviation that the search does not resolve, a
//! name that leaves the unit, a default label) is not asked here: the search
//! resolves an abbreviation, and a database object keeps its label in the
//! schema. Text that can name the object at run time is not a reason: it is
//! listed ([`DynamicUse`]) and left as it is. See `docs/design/rename.md`.

use oxabl_common::VirtualSpan;
use oxabl_lexer::{Kind, Token};
use oxabl_schema::fold_atom;

use super::holds_word;
use super::scan::after_attribute_colon;
use crate::navigate::Key;
use crate::schema_document::SchemaObject;
use crate::{
    DynamicUse, Gap, Navigation, Occurrence, ReferenceMemo, Referent, RenameSubject, UnitReferences,
};

impl Navigation<'_, '_> {
    /// The references of the database object of `subject` in this unit, the
    /// places that can name it at run time, and as gaps what makes `new_name`
    /// unsafe here: a declared name that it would hide or join, a name that
    /// the unit writes already, a statement that matches fields by name, and a
    /// field that a temp-table copies. Each reason is the same text for every
    /// unit that gives it.
    pub fn schema_rename_references(
        &self,
        subject: &RenameSubject,
        new_name: &str,
        memo: &mut ReferenceMemo,
    ) -> UnitReferences {
        memo.track_elsewhere = true;
        let mut found = self.references_counting(&subject.referent, memo, true);
        let root = self.root_path().unwrap_or_default();
        let old = &subject.referent.name;
        let field = matches!(subject.schema, Some(SchemaObject::Field { .. }));
        let mut reasons = Vec::new();
        if !new_name.eq_ignore_ascii_case(old) {
            reasons.extend(self.collision(&found, new_name));
            if self.writes_identifier(new_name) {
                reasons.push(format!(
                    "`{new_name}` is written in the unit: it can be a field, a variable or an \
                     abbreviation, and the rename would change what that writing means"
                ));
            }
        }
        if field && let Some(form) = self.copies_by_name() {
            reasons.push(format!(
                "`{form}` matches fields by name: renaming `{old}` would change what it \
                 copies or compares"
            ));
        }
        if field && let Some(text) = self.like_copy_use(&subject.referent, memo) {
            reasons.push(format!(
                "a temp-table or buffer that is LIKE the table has a use of its copy of \
                 `{old}` (`{text}`): the copy takes the new name from the schema, and the \
                 search does not change a use of the copy"
            ));
        }
        if let Some(written) = self.uncovered_abbreviation(old, field, &found.occurrences) {
            reasons.push(format!(
                "`{written}` looks like an abbreviation of `{old}` that the search finds no \
                 use in: a rename would leave it, and the compiler would refuse it"
            ));
        }
        found.gaps.extend(
            reasons
                .into_iter()
                .map(|reason| Gap::in_unit(reason, root.clone())),
        );
        found.dynamic = self.string_places(old);
        found
    }

    /// Whether `word` is, in full, the name of a table or of a field of the
    /// schema: a name that stands for that object and is no abbreviation of
    /// another one.
    fn is_schema_name(&self, word: &str) -> bool {
        let schema = &self.run.config().schema;
        !schema.tables_named(&fold_atom(word)).is_empty()
            || schema
                .tables()
                .any(|(_, table)| table.field(word).is_some())
    }

    /// Whether `word`, which ends at `end` in or with the first of `tokens`, is a
    /// database that a dot joins to a name, and so no short form of the object
    /// that is renamed: before a field, a table of that database, or a use that
    /// the search found. A keyword splits a dotted name into tokens.
    fn qualifies_database(
        &self,
        tokens: &[Token],
        (word, end): (&str, u32),
        field: bool,
        covered: &dyn Fn(u32, u32) -> bool,
    ) -> bool {
        let schema = &self.run.config().schema;
        let Some(database) = schema.database_named(&fold_atom(word)) else {
            return false;
        };
        let after = end + 1;
        let next = tokens
            .iter()
            .find(|token| token.start <= after && after < token.end)
            .and_then(|token| self.word_of(token).get((after - token.start) as usize..))
            .and_then(|rest| rest.split('.').next());
        let Some(next) = next.filter(|_| self.text(VirtualSpan::new(end, after)) == Some("."))
        else {
            return false;
        };
        // A field is the last part of a dotted name.
        field
            || covered(after, after + 1)
            || schema
                .tables_named(&fold_atom(next))
                .iter()
                .any(|&id| schema.database_of(id) == database)
    }

    /// A name of the expanded text that is a proper start of `old` and that no
    /// occurrence covers: an abbreviation that the search did not resolve (an
    /// unqualified field of a `WHERE`, say). A segment of a qualified name counts
    /// (`custom.CustName`), the last one for a field and each one for a table.
    /// A name that a declaration binds where it is written is no abbreviation.
    fn uncovered_abbreviation(
        &self,
        old: &str,
        field: bool,
        occurrences: &[Occurrence],
    ) -> Option<String> {
        let tokens = self.parsed().tokens;
        let covered = |start: u32, end: u32| {
            occurrences
                .iter()
                .any(|o| o.expanded.start < end && start < o.expanded.end)
        };
        tokens.iter().enumerate().find_map(|(at, token)| {
            if token.kind != Kind::Identifier || after_attribute_colon(tokens, at) {
                return None;
            }
            let full = self.word_of(token);
            let last = full.split('.').count() - 1;
            let mut offset = 0usize;
            for (position, word) in full.split('.').enumerate() {
                let here = offset;
                offset += word.len() + 1;
                let proper_start = !word.is_empty()
                    && word.len() < old.len()
                    && old.as_bytes()[..word.len()].eq_ignore_ascii_case(word.as_bytes());
                if !proper_start || (field && position != last) {
                    continue;
                }
                let start = token.start + u32::try_from(here).ok()?;
                let end = start + u32::try_from(word.len()).ok()?;
                let qualifier =
                    self.qualifies_database(&tokens[at..], (word, end), field, &covered);
                if !qualifier
                    && !covered(start, end)
                    && !self.declared_at(start, word)
                    && !self.is_schema_name(word)
                {
                    return Some(full.to_string());
                }
            }
            None
        })
    }

    /// The text of the first use in the expanded text of a field that a
    /// temp-table or a buffer copies from the database field of `referent`
    /// with `LIKE`. The copy keeps a name of its own that goes with the
    /// schema's, and no search finds a use of it.
    fn like_copy_use(&self, referent: &Referent, memo: &mut ReferenceMemo) -> Option<String> {
        let symbols = &self.model.semantic.symbols;
        if memo.site_keys.len() != symbols.sites().len() {
            memo.site_keys = vec![None; symbols.sites().len()];
        }
        for (at, site) in symbols.sites().iter().enumerate() {
            let named =
                memo.site_keys[at].get_or_insert_with(|| self.site_keys(&site.target, site.span));
            let copies = named.as_ref().is_some_and(|keys| {
                keys.iter().any(|key| match key {
                    Key::TableField {
                        schema: Some(schema),
                        ..
                    } => referent.keys.contains(&Key::At(schema.clone())),
                    _ => false,
                })
            });
            if copies {
                return Some(self.text(site.span).unwrap_or_default().trim().to_string());
            }
        }
        None
    }

    /// The places of the string literals of the expanded text that hold `name`
    /// as a whole word, each with the reason it is listed: the compiler can read
    /// a string as a table or field name at run time (`BUFFER-FIELD("name")`,
    /// a query string).
    fn string_places(&self, name: &str) -> Vec<DynamicUse> {
        let text = &self.expanded.text;
        self.parsed()
            .tokens
            .iter()
            .filter(|token| token.kind == Kind::StringLiteral)
            .filter(|token| {
                token
                    .text(text)
                    .is_some_and(|content| holds_word(content, name))
            })
            .filter_map(|token| {
                let span = VirtualSpan {
                    start: token.start,
                    end: token.end,
                };
                let place = self.place_or_site(span)?;
                Some(DynamicUse {
                    place,
                    what: format!("a string holds `{name}`"),
                })
            })
            .collect()
    }
}
