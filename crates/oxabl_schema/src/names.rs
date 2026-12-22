//! Schema identifier rules.
//!
//! The Data Dictionary names tables, fields, indexes and sequences. These
//! rules check the part a `.df` writes between quotes, before a load is asked
//! to apply a directive.

/// Longest schema name the Data Dictionary accepts.
pub const SCHEMA_NAME_LENGTH_MAX: u32 = 32;

/// The kind of object a name identifies. A table, field, index or sequence
/// name is refused when it is an ABL reserved word or a legal abbreviation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SchemaNameKind {
    Table,
    Field,
    Index,
    Sequence,
}

/// Why a schema name is not valid.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum NameProblem {
    Empty,
    TooLong { length: u32, max: u32 },
    FirstCharacter { character: char },
    Character { offset: u32, character: char },
    Reserved,
}

/// Check one schema name.
///
/// The Data Dictionary accepts a leading underscore. Every object kind refuses
/// an ABL reserved word and every legal abbreviation of one.
pub fn check_schema_name(_kind: SchemaNameKind, name: &str) -> Result<(), NameProblem> {
    check_name(name)
}

/// The rules of [`check_schema_name`], which are the same for every kind.
pub(crate) fn check_name(name: &str) -> Result<(), NameProblem> {
    if name.is_empty() {
        return Err(NameProblem::Empty);
    }
    let length = u32::try_from(name.chars().count()).unwrap_or(u32::MAX);
    if length > SCHEMA_NAME_LENGTH_MAX {
        return Err(NameProblem::TooLong {
            length,
            max: SCHEMA_NAME_LENGTH_MAX,
        });
    }
    let mut chars = name.char_indices();
    let Some((_, first)) = chars.next() else {
        return Err(NameProblem::Empty);
    };
    if !(first.is_ascii_alphabetic() || first == '_') {
        return Err(NameProblem::FirstCharacter { character: first });
    }
    for (offset, character) in chars {
        let allowed = character.is_ascii_alphanumeric()
            || matches!(character, '#' | '$' | '%' | '&' | '-' | '_');
        if !allowed {
            let offset = u32::try_from(offset).unwrap_or(u32::MAX);
            return Err(NameProblem::Character { offset, character });
        }
    }
    if oxabl_lexer::is_reserved_keyword(name) {
        return Err(NameProblem::Reserved);
    }
    Ok(())
}
