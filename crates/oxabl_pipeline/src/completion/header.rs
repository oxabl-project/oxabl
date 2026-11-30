//! The header of a class file: its kind, its declared name, `ABSTRACT` and
//! `FINAL`, read from the first tokens of the text.

use oxabl_lexer::{Kind, Lexer, Token};
use oxabl_semantic::ClassKind;

use super::context::{is_directive, is_word_byte};

/// The most tokens the scan reads before it gives up: the header is among the
/// first statements of a file.
const MAX_TOKENS: usize = 2_000;

/// The most tokens of a header that are read for its modifiers.
const HEADER_TOKENS: usize = 64;

/// What the first statements of a class file say.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClassHeader {
    /// A `CLASS`, `INTERFACE` or `ENUM` statement with its declared name.
    Known {
        name: String,
        kind: ClassKind,
        is_abstract: bool,
        is_final: bool,
    },
    /// An include reference or a directive comes before the header: the text
    /// the compiler reads is not the text of the file.
    Unknown,
    /// No header among the first statements.
    NotAClass,
}

/// The header of the class file `text`.
pub fn class_header(text: &str) -> ClassHeader {
    let bytes = text.as_bytes();
    let mut tokens = Lexer::new(text)
        .filter(|token| token.kind != Kind::Comment)
        .take(MAX_TOKENS);
    while let Some(token) = tokens.next() {
        match token.kind {
            Kind::Class | Kind::Interface | Kind::KwEnum => {
                let read = read_header(text, &mut tokens);
                return match read.name {
                    Some((from, to)) => ClassHeader::Known {
                        name: text[from as usize..to as usize].to_string(),
                        kind: kind_of(token.kind),
                        is_abstract: read.is_abstract,
                        is_final: read.is_final,
                    },
                    None => ClassHeader::NotAClass,
                };
            }
            Kind::Eof => return ClassHeader::NotAClass,
            kind if is_reference(kind) => return ClassHeader::Unknown,
            // `USING` and the other statements before the header.
            _ => {
                for token in tokens.by_ref() {
                    if is_reference(token.kind) {
                        return ClassHeader::Unknown;
                    }
                    if token.kind == Kind::Eof {
                        return ClassHeader::NotAClass;
                    }
                    if token.kind == Kind::Period && ends_statement(bytes, token) {
                        break;
                    }
                }
            }
        }
    }
    ClassHeader::NotAClass
}

/// The kind a header keyword declares.
pub(super) fn kind_of(keyword: Kind) -> ClassKind {
    match keyword {
        Kind::Interface => ClassKind::Interface,
        Kind::KwEnum => ClassKind::Enum,
        _ => ClassKind::Class,
    }
}

/// What a header says besides its keyword.
pub(super) struct HeaderRead {
    /// The byte range of the dotted name.
    pub name: Option<(u32, u32)>,
    pub is_abstract: bool,
    pub is_final: bool,
}

/// The declared name, `ABSTRACT` and `FINAL` of a header, from the tokens
/// after its keyword, with no comment among them.
pub(super) fn read_header(text: &str, tokens: &mut impl Iterator<Item = Token>) -> HeaderRead {
    let mut name: Option<(u32, u32)> = None;
    let mut is_abstract = false;
    let mut is_final = false;
    for token in tokens.take(HEADER_TOKENS) {
        match name {
            None => name = Some((token.start, token.end)),
            Some((from, to)) if token.start == to && is_name_part(text, token) => {
                name = Some((from, token.end));
            }
            Some(_) if token.kind == Kind::Colon => break,
            Some(_) => {
                is_abstract |= token.kind == Kind::Abstract;
                is_final |= token.kind == Kind::Final;
            }
        }
    }
    HeaderRead {
        name,
        is_abstract,
        is_final,
    }
}

/// Whether `token` is a part of a dotted name: a word or a `.`.
fn is_name_part(text: &str, token: Token) -> bool {
    let part = token.slice(text);
    !part.is_empty() && part.bytes().all(|b| is_word_byte(b) || b == b'.')
}

fn is_reference(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::IncludeReference | Kind::IncludeArgReference | Kind::Preprop
    ) || is_directive(kind)
}

/// A period that no part of a name follows ends a statement (`app.Util.`
/// holds periods that a word follows).
pub(super) fn ends_statement(bytes: &[u8], period: Token) -> bool {
    bytes
        .get(period.end as usize)
        .is_none_or(|b| !is_word_byte(*b) && *b != b'*')
}

#[cfg(test)]
mod tests {
    use super::*;

    fn known(name: &str, kind: ClassKind, is_abstract: bool) -> ClassHeader {
        ClassHeader::Known {
            name: name.to_string(),
            kind,
            is_abstract,
            is_final: false,
        }
    }

    #[test]
    fn the_header_gives_kind_name_and_abstract() {
        assert_eq!(
            class_header("CLASS app.Util:\nEND CLASS.\n"),
            known("app.Util", ClassKind::Class, false)
        );
        assert_eq!(
            class_header("class app.Shape abstract inherits app.Base:\n"),
            known("app.Shape", ClassKind::Class, true)
        );
        assert_eq!(
            class_header("INTERFACE app.IDraw:\n"),
            known("app.IDraw", ClassKind::Interface, false)
        );
        assert_eq!(
            class_header("ENUM app.Color:\n"),
            known("app.Color", ClassKind::Enum, false)
        );
    }

    #[test]
    fn statements_and_comments_before_the_header_are_skipped() {
        let text = "/* header */\nUSING app.*.\nUSING Foo.Bar.\nBLOCK-LEVEL ON ERROR UNDO, THROW.\n// c\nCLASS app.Util:\n";
        assert_eq!(
            class_header(text),
            known("app.Util", ClassKind::Class, false)
        );
    }

    #[test]
    fn the_header_says_final() {
        assert_eq!(
            class_header("CLASS app.Util FINAL:\n"),
            ClassHeader::Known {
                name: "app.Util".to_string(),
                kind: ClassKind::Class,
                is_abstract: false,
                is_final: true,
            }
        );
        assert_eq!(
            class_header("CLASS app.Util INHERITS app.Base IMPLEMENTS app.I FINAL:\n"),
            ClassHeader::Known {
                name: "app.Util".to_string(),
                kind: ClassKind::Class,
                is_abstract: false,
                is_final: true,
            }
        );
    }

    #[test]
    fn a_reference_before_the_header_has_no_known_kind() {
        assert_eq!(class_header("{inc.i}\nCLASS a.B:\n"), ClassHeader::Unknown);
        assert_eq!(
            class_header("&IF DEFINED(x) &THEN\nCLASS a.B:\n&ENDIF\n"),
            ClassHeader::Unknown
        );
        assert_eq!(
            class_header("USING {&pkg}.*.\nCLASS a.B:\n"),
            ClassHeader::Unknown
        );
    }

    #[test]
    fn a_file_with_no_header_is_not_a_class() {
        assert_eq!(class_header(""), ClassHeader::NotAClass);
        assert_eq!(class_header("x = 1.\n"), ClassHeader::NotAClass);
    }
}
