//! Source file encodings: reading a file's bytes into text and writing text back.
//!
//! UTF-8 is the default and the zero-cost path: the bytes are validated in place
//! and become the `String` without a copy. A single-byte encoding costs one scan
//! for non-ASCII bytes and a copy only when the file has some.

use std::fmt;
use std::io;
use std::path::Path;
use std::sync::Arc;

use encoding_rs::Encoding;
use oxabl_common::test_tally;
use schemars::JsonSchema;
use schemars::r#gen::SchemaGenerator;
use schemars::schema::{
    InstanceType, Metadata, Schema, SchemaObject, StringValidation, SubschemaValidation,
};
use serde::de::Error as _;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::code_page_tables;

const UTF8_BOM: [u8; 3] = [0xEF, 0xBB, 0xBF];

/// The character encoding of ABL source files on disk
/// (`[workspace.sources].encoding`).
///
/// Every encoding decodes to the same Unicode text in memory; spans and offsets
/// the tools report are byte offsets into that text.
///
/// Every encoding but UTF-8 is a single-byte code page whose lower half is
/// ASCII, the same as the OpenEdge code page of the same number. A byte that a
/// code page leaves undefined decodes to U+FFFD, and a text that holds U+FFFD
/// cannot be written back in that code page.
///
/// A new code page is a new variant, so a `match` outside this crate needs a
/// wildcard arm.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
#[non_exhaustive]
pub enum SourceEncoding {
    /// UTF-8. A file with invalid UTF-8 cannot be read.
    #[default]
    Utf8,
    /// ISO 8859-1 (Latin-1): every byte is the code point of the same value.
    Iso8859_1,
    Iso8859_2,
    Iso8859_3,
    Iso8859_4,
    Iso8859_5,
    Iso8859_6,
    Iso8859_7,
    Iso8859_8,
    Iso8859_9,
    Iso8859_10,
    Iso8859_15,
    Windows1250,
    Windows1251,
    /// Windows code page 1252. Every byte decodes; the five bytes the code page
    /// leaves undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) become the C1 control of
    /// the same value.
    Windows1252,
    Windows1253,
    Windows1254,
    Windows1255,
    Windows1256,
    Windows1257,
    Windows1258,
    /// Windows code page 874 (Thai), as WHATWG defines it: the bytes `0x80..=0x9F` the
    /// code page leaves undefined are the C1 controls, and `0xDB..=0xDE` and `0xFC..=0xFF` are
    /// undefined.
    Windows874,
    Ibm437,
    Ibm775,
    Ibm850,
    Ibm852,
    Ibm855,
    Ibm857,
    Ibm858,
    Ibm860,
    Ibm861,
    Ibm862,
    Ibm863,
    Ibm865,
    Ibm866,
    Koi8R,
    Koi8U,
    Roman8,
    Tis620,
}

/// The names of one encoding in `oxabl.toml`, and the text the schema shows for
/// it. The first name is the one oxabl writes.
struct Spec {
    encoding: SourceEncoding,
    names: &'static [&'static str],
    description: &'static str,
}

const fn spec(
    encoding: SourceEncoding,
    names: &'static [&'static str],
    description: &'static str,
) -> Spec {
    Spec {
        encoding,
        names,
        description,
    }
}

/// Every encoding, in the order the schema lists them. Each name appears once.
const SPECS: [Spec; 39] = {
    use SourceEncoding as E;
    [
        spec(
            E::Utf8,
            &["utf-8", "utf8"],
            "UTF-8. A file with invalid UTF-8 cannot be read.",
        ),
        spec(
            E::Iso8859_1,
            &["iso-8859-1", "latin1"],
            "ISO 8859-1 (Latin-1): every byte is the code point of the same value.",
        ),
        spec(
            E::Iso8859_2,
            &["iso-8859-2", "latin2"],
            "ISO 8859-2 (Latin-2, Central European).",
        ),
        spec(
            E::Iso8859_3,
            &["iso-8859-3", "latin3"],
            "ISO 8859-3 (Latin-3, South European).",
        ),
        spec(
            E::Iso8859_4,
            &["iso-8859-4", "latin4"],
            "ISO 8859-4 (Latin-4, North European).",
        ),
        spec(E::Iso8859_5, &["iso-8859-5"], "ISO 8859-5 (Cyrillic)."),
        spec(E::Iso8859_6, &["iso-8859-6"], "ISO 8859-6 (Arabic)."),
        spec(E::Iso8859_7, &["iso-8859-7"], "ISO 8859-7 (Greek)."),
        spec(E::Iso8859_8, &["iso-8859-8"], "ISO 8859-8 (Hebrew)."),
        spec(
            E::Iso8859_9,
            &["iso-8859-9", "latin5"],
            "ISO 8859-9 (Latin-5, Turkish).",
        ),
        spec(
            E::Iso8859_10,
            &["iso-8859-10", "latin6"],
            "ISO 8859-10 (Latin-6, Nordic).",
        ),
        spec(
            E::Iso8859_15,
            &["iso-8859-15", "latin9"],
            "ISO 8859-15 (Latin-9, Latin-1 with the euro sign).",
        ),
        spec(
            E::Windows1250,
            &["windows-1250", "cp1250"],
            "Windows code page 1250 (Central European).",
        ),
        spec(
            E::Windows1251,
            &["windows-1251", "cp1251"],
            "Windows code page 1251 (Cyrillic).",
        ),
        spec(
            E::Windows1252,
            &["windows-1252", "cp1252"],
            "Windows code page 1252. Every byte decodes; the five bytes the code page leaves \
             undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) become the C1 control of the same value.",
        ),
        spec(
            E::Windows1253,
            &["windows-1253", "cp1253"],
            "Windows code page 1253 (Greek).",
        ),
        spec(
            E::Windows1254,
            &["windows-1254", "cp1254"],
            "Windows code page 1254 (Turkish).",
        ),
        spec(
            E::Windows1255,
            &["windows-1255", "cp1255"],
            "Windows code page 1255 (Hebrew).",
        ),
        spec(
            E::Windows1256,
            &["windows-1256", "cp1256"],
            "Windows code page 1256 (Arabic).",
        ),
        spec(
            E::Windows1257,
            &["windows-1257", "cp1257"],
            "Windows code page 1257 (Baltic).",
        ),
        spec(
            E::Windows1258,
            &["windows-1258", "cp1258"],
            "Windows code page 1258 (Vietnamese).",
        ),
        spec(
            E::Windows874,
            &["windows-874", "cp874"],
            "Windows code page 874 (Thai). The bytes 0x80 to 0x9F that the code page leaves undefined are the C1 controls; 0xDB to 0xDE and 0xFC to 0xFF are undefined.",
        ),
        spec(
            E::Ibm437,
            &["ibm437", "cp437"],
            "IBM code page 437 (DOS, United States).",
        ),
        spec(
            E::Ibm775,
            &["ibm775", "cp775"],
            "IBM code page 775 (DOS, Baltic).",
        ),
        spec(
            E::Ibm850,
            &["ibm850", "cp850"],
            "IBM code page 850 (DOS, Western European).",
        ),
        spec(
            E::Ibm852,
            &["ibm852", "cp852"],
            "IBM code page 852 (DOS, Central European).",
        ),
        spec(
            E::Ibm855,
            &["ibm855", "cp855"],
            "IBM code page 855 (DOS, Cyrillic).",
        ),
        spec(
            E::Ibm857,
            &["ibm857", "cp857"],
            "IBM code page 857 (DOS, Turkish). The bytes 0xD5, 0xE7 and 0xF2 are undefined.",
        ),
        spec(
            E::Ibm858,
            &["ibm858", "cp858"],
            "IBM code page 858 (DOS, Western European with the euro sign).",
        ),
        spec(
            E::Ibm860,
            &["ibm860", "cp860"],
            "IBM code page 860 (DOS, Portuguese).",
        ),
        spec(
            E::Ibm861,
            &["ibm861", "cp861"],
            "IBM code page 861 (DOS, Icelandic).",
        ),
        spec(
            E::Ibm862,
            &["ibm862", "cp862"],
            "IBM code page 862 (DOS, Hebrew).",
        ),
        spec(
            E::Ibm863,
            &["ibm863", "cp863"],
            "IBM code page 863 (DOS, Canadian French).",
        ),
        spec(
            E::Ibm865,
            &["ibm865", "cp865"],
            "IBM code page 865 (DOS, Nordic).",
        ),
        spec(
            E::Ibm866,
            &["ibm866", "cp866"],
            "IBM code page 866 (DOS, Cyrillic).",
        ),
        spec(E::Koi8R, &["koi8-r"], "KOI8-R (Russian)."),
        spec(E::Koi8U, &["koi8-u"], "KOI8-U (Ukrainian)."),
        spec(
            E::Roman8,
            &["roman8", "hp-roman8"],
            "HP Roman-8 (HP-UX, Western European). The byte 0xFF is undefined.",
        ),
        spec(
            E::Tis620,
            &["tis-620", "620-2533"],
            "TIS-620 (Thai), with 0xA0 as the no-break space. The bytes 0xDB to 0xDE and 0xFC to 0xFF are undefined.",
        ),
    ]
};

/// The position of each encoding in `SPECS`. The match has no wildcard arm, so
/// a new variant does not compile until it is listed here.
const fn position(encoding: SourceEncoding) -> usize {
    use SourceEncoding as E;
    match encoding {
        E::Utf8 => 0,
        E::Iso8859_1 => 1,
        E::Iso8859_2 => 2,
        E::Iso8859_3 => 3,
        E::Iso8859_4 => 4,
        E::Iso8859_5 => 5,
        E::Iso8859_6 => 6,
        E::Iso8859_7 => 7,
        E::Iso8859_8 => 8,
        E::Iso8859_9 => 9,
        E::Iso8859_10 => 10,
        E::Iso8859_15 => 11,
        E::Windows1250 => 12,
        E::Windows1251 => 13,
        E::Windows1252 => 14,
        E::Windows1253 => 15,
        E::Windows1254 => 16,
        E::Windows1255 => 17,
        E::Windows1256 => 18,
        E::Windows1257 => 19,
        E::Windows1258 => 20,
        E::Windows874 => 21,
        E::Ibm437 => 22,
        E::Ibm775 => 23,
        E::Ibm850 => 24,
        E::Ibm852 => 25,
        E::Ibm855 => 26,
        E::Ibm857 => 27,
        E::Ibm858 => 28,
        E::Ibm860 => 29,
        E::Ibm861 => 30,
        E::Ibm862 => 31,
        E::Ibm863 => 32,
        E::Ibm865 => 33,
        E::Ibm866 => 34,
        E::Koi8R => 35,
        E::Koi8U => 36,
        E::Roman8 => 37,
        E::Tis620 => 38,
    }
}

// `SourceEncoding::spec` indexes `SPECS` by discriminant: a row that is
// missing, doubled or out of order fails the build.
const _: () = {
    let mut index = 0;
    while index < SPECS.len() {
        let encoding = SPECS[index].encoding;
        assert!(encoding as usize == index);
        assert!(position(encoding) == index);
        index += 1;
    }
    assert!(position(SourceEncoding::Tis620) + 1 == SPECS.len());
};

/// How the bytes of one encoding become text.
#[derive(Clone, Copy)]
enum Codec {
    Utf8,
    /// Every byte is the code point of the same value. WHATWG, and so
    /// `encoding_rs`, reads the label `iso-8859-1` as windows-1252.
    Latin1,
    Whatwg(&'static Encoding),
    /// The upper half of a code page that `encoding_rs` lacks.
    Table(&'static [char; 128]),
}

const TEXT_DESCRIPTION: &str = "The character encoding of ABL source files on disk \
     (`[workspace.sources].encoding`).\n\nEvery encoding decodes to the same Unicode text in \
     memory; spans and offsets the tools report are byte offsets into that text.";

const SPELLINGS_DESCRIPTION: &str = "Any other spelling of these names that oxabl reads: case, \
     `-`, `_`, spaces, tabs and line breaks do not count, and a bare number is the Windows or the IBM code page of \
     that number. This is how OpenEdge (`IBM866`, `ISO8859-5`, `ROMAN-8`, `620-2533`, `1251`) \
     and editors write them.";

/// The characters that [`fold_code_page`] removes: the separators of a code
/// page name, and the white space around it. It is the only such set: the
/// schema pattern is made from it too, as one class, so that no two classes
/// overlap and the pattern cannot backtrack.
const IGNORED: [char; 6] = ['-', '_', ' ', '\t', '\n', '\r'];

/// `IGNORED` as the body of a regular expression class (ECMAScript and Rust
/// syntax).
fn ignored_class() -> String {
    IGNORED
        .iter()
        .map(|&c| match c {
            '\t' => "\\t".to_string(),
            '\n' => "\\n".to_string(),
            '\r' => "\\r".to_string(),
            '-' => "\\-".to_string(),
            c => c.to_string(),
        })
        .collect()
}

/// A regular expression (ECMAScript and Rust syntax, with no flags) for every
/// string that [`SourceEncoding::from_code_page`] accepts: the folded names
/// with a run of `IGNORED` characters allowed before, between and after the
/// characters, a letter of either case, and the bare numbers. It is made from
/// `SPECS`, so it follows the table.
fn spellings_pattern() -> String {
    let mut folded: Vec<String> = Vec::new();
    for name in SPECS.iter().flat_map(|spec| spec.names) {
        let name = fold_code_page(name);
        for prefix in ["windows", "ibm"] {
            if let Some(number) = name.strip_prefix(prefix)
                && is_number(number)
                && !folded.iter().any(|f| f == number)
            {
                folded.push(number.to_string());
            }
        }
        if !folded.contains(&name) {
            folded.push(name);
        }
    }
    let separators = format!("[{}]*", ignored_class());
    let alternatives: Vec<String> = folded
        .iter()
        .map(|name| {
            name.chars()
                .map(|c| match c.is_ascii_lowercase() {
                    true => format!("[{c}{}]{separators}", c.to_ascii_uppercase()),
                    false => format!("{c}{separators}"),
                })
                .collect()
        })
        .collect();
    format!("^{separators}(?:{})$", alternatives.join("|"))
}

impl JsonSchema for SourceEncoding {
    fn schema_name() -> String {
        "SourceEncoding".to_string()
    }

    // Hand-written so that every accepted name is offered, from `SPECS`, the
    // table that `Deserialize` reads. The listed names give an editor its
    // completions and their descriptions; the last alternative is the pattern
    // of every other spelling that `Deserialize` accepts, so that the schema
    // flags exactly what the binary refuses.
    fn json_schema(_: &mut SchemaGenerator) -> Schema {
        let variant = |spec: &Spec| {
            Schema::Object(SchemaObject {
                metadata: Some(Box::new(Metadata {
                    description: Some(spec.description.to_string()),
                    ..Default::default()
                })),
                instance_type: Some(InstanceType::String.into()),
                enum_values: Some(spec.names.iter().map(|n| (*n).into()).collect()),
                ..Default::default()
            })
        };
        let spellings = Schema::Object(SchemaObject {
            metadata: Some(Box::new(Metadata {
                description: Some(SPELLINGS_DESCRIPTION.to_string()),
                ..Default::default()
            })),
            instance_type: Some(InstanceType::String.into()),
            string: Some(Box::new(StringValidation {
                pattern: Some(spellings_pattern()),
                ..Default::default()
            })),
            ..Default::default()
        });
        let mut alternatives: Vec<Schema> = SPECS.iter().map(variant).collect();
        alternatives.push(spellings);
        SchemaObject {
            metadata: Some(Box::new(Metadata {
                description: Some(TEXT_DESCRIPTION.to_string()),
                ..Default::default()
            })),
            subschemas: Some(Box::new(SubschemaValidation {
                any_of: Some(alternatives),
                ..Default::default()
            })),
            ..Default::default()
        }
        .into()
    }
}

impl Serialize for SourceEncoding {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.name())
    }
}

impl<'de> Deserialize<'de> for SourceEncoding {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let name = String::deserialize(deserializer)?;
        match SourceEncoding::from_code_page(&name) {
            Some(encoding) => Ok(encoding),
            None => Err(D::Error::custom(unknown_name(&name))),
        }
    }
}

/// The error for a name that `oxabl.toml` does not accept.
fn unknown_name(name: &str) -> String {
    let names: Vec<String> = SPECS
        .iter()
        .map(|spec| format!("`{}`", spec.names[0]))
        .collect();
    format!(
        "unknown encoding `{name}`, expected one of {} (`oxabl schema` lists the other \
         accepted names)",
        names.join(", ")
    )
}

impl SourceEncoding {
    /// Every encoding, in the order of the schema.
    pub const ALL: [SourceEncoding; SPECS.len()] = {
        let mut all = [SourceEncoding::Utf8; SPECS.len()];
        let mut index = 0;
        while index < SPECS.len() {
            all[index] = SPECS[index].encoding;
            index += 1;
        }
        all
    };

    fn spec(self) -> &'static Spec {
        &SPECS[self as usize]
    }

    /// The name `oxabl.toml` uses for this encoding.
    pub fn name(self) -> &'static str {
        self.spec().names[0]
    }

    /// The names `oxabl.toml` accepts for this encoding; the first is
    /// [`name`](Self::name).
    pub fn names(self) -> &'static [&'static str] {
        self.spec().names
    }

    /// The encoding of a code page name as `oxabl.toml` and other tools write
    /// it: OpenEdge (`-cpstream 1251`, `IBM866`, `ISO8859-5`, `KOI8-R`,
    /// `ROMAN-8`, `620-2533`), VS Code (`windows1251`, `cp866`, `koi8r`) or
    /// WHATWG. Case, `-`, `_`, spaces, tabs and line breaks do not count, and a bare number is a
    /// Windows or an IBM code page, or a name that is a number (`620-2533`).
    pub fn from_code_page(name: &str) -> Option<SourceEncoding> {
        let folded = fold_code_page(name);
        if folded.is_empty() {
            return None;
        }
        let candidates = if is_number(&folded) {
            vec![format!("windows{folded}"), format!("ibm{folded}"), folded]
        } else {
            vec![folded]
        };
        candidates.iter().find_map(|candidate| {
            SPECS
                .iter()
                .find(|spec| spec.names.iter().any(|n| fold_code_page(n) == *candidate))
                .map(|spec| spec.encoding)
        })
    }

    fn codec(self) -> Codec {
        use SourceEncoding as E;
        match self {
            E::Utf8 => Codec::Utf8,
            E::Iso8859_1 => Codec::Latin1,
            E::Iso8859_2 => Codec::Whatwg(encoding_rs::ISO_8859_2),
            E::Iso8859_3 => Codec::Whatwg(encoding_rs::ISO_8859_3),
            E::Iso8859_4 => Codec::Whatwg(encoding_rs::ISO_8859_4),
            E::Iso8859_5 => Codec::Whatwg(encoding_rs::ISO_8859_5),
            E::Iso8859_6 => Codec::Whatwg(encoding_rs::ISO_8859_6),
            E::Iso8859_7 => Codec::Whatwg(encoding_rs::ISO_8859_7),
            E::Iso8859_8 => Codec::Whatwg(encoding_rs::ISO_8859_8),
            E::Iso8859_9 => Codec::Table(&code_page_tables::ISO_8859_9),
            E::Iso8859_10 => Codec::Whatwg(encoding_rs::ISO_8859_10),
            E::Iso8859_15 => Codec::Whatwg(encoding_rs::ISO_8859_15),
            E::Windows1250 => Codec::Whatwg(encoding_rs::WINDOWS_1250),
            E::Windows1251 => Codec::Whatwg(encoding_rs::WINDOWS_1251),
            E::Windows1252 => Codec::Whatwg(encoding_rs::WINDOWS_1252),
            E::Windows1253 => Codec::Whatwg(encoding_rs::WINDOWS_1253),
            E::Windows1254 => Codec::Whatwg(encoding_rs::WINDOWS_1254),
            E::Windows1255 => Codec::Whatwg(encoding_rs::WINDOWS_1255),
            E::Windows1256 => Codec::Whatwg(encoding_rs::WINDOWS_1256),
            E::Windows1257 => Codec::Whatwg(encoding_rs::WINDOWS_1257),
            E::Windows1258 => Codec::Whatwg(encoding_rs::WINDOWS_1258),
            E::Windows874 => Codec::Whatwg(encoding_rs::WINDOWS_874),
            E::Ibm437 => Codec::Table(&code_page_tables::IBM437),
            E::Ibm775 => Codec::Table(&code_page_tables::IBM775),
            E::Ibm850 => Codec::Table(&code_page_tables::IBM850),
            E::Ibm852 => Codec::Table(&code_page_tables::IBM852),
            E::Ibm855 => Codec::Table(&code_page_tables::IBM855),
            E::Ibm857 => Codec::Table(&code_page_tables::IBM857),
            E::Ibm858 => Codec::Table(&code_page_tables::IBM858),
            E::Ibm860 => Codec::Table(&code_page_tables::IBM860),
            E::Ibm861 => Codec::Table(&code_page_tables::IBM861),
            E::Ibm862 => Codec::Table(&code_page_tables::IBM862),
            E::Ibm863 => Codec::Table(&code_page_tables::IBM863),
            E::Ibm865 => Codec::Table(&code_page_tables::IBM865),
            E::Ibm866 => Codec::Whatwg(encoding_rs::IBM866),
            E::Koi8R => Codec::Whatwg(encoding_rs::KOI8_R),
            E::Koi8U => Codec::Whatwg(encoding_rs::KOI8_U),
            E::Roman8 => Codec::Table(&code_page_tables::ROMAN_8),
            E::Tis620 => Codec::Table(&code_page_tables::TIS_620),
        }
    }

    fn decode(self, bytes: Vec<u8>) -> io::Result<String> {
        match self.codec() {
            Codec::Utf8 => String::from_utf8(bytes).map_err(|e| {
                io::Error::from(InvalidUtf8 {
                    offset: e.utf8_error().valid_up_to(),
                    byte_order_mark: false,
                    note: None,
                })
            }),
            _ if bytes.is_ascii() => Ok(ascii_to_string(bytes)),
            _ => Ok(self.decode_single_byte(&bytes)),
        }
    }

    /// The text of bytes in a single-byte encoding: one character for each
    /// byte, U+FFFD for a byte the code page leaves undefined.
    fn decode_single_byte(self, bytes: &[u8]) -> String {
        match self.codec() {
            Codec::Utf8 => String::from_utf8_lossy(bytes).into_owned(),
            Codec::Latin1 => bytes.iter().map(|&b| char::from(b)).collect(),
            Codec::Whatwg(encoding) => encoding.decode_without_bom_handling(bytes).0.into_owned(),
            Codec::Table(upper) => bytes.iter().map(|&b| table_char(upper, b)).collect(),
        }
    }

    fn encode(self, text: &str) -> io::Result<Vec<u8>> {
        let unmappable = |c: char| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                format!("`{c}` cannot be written as {}", self.name()),
            )
        };
        match self.codec() {
            Codec::Utf8 => Ok(text.as_bytes().to_vec()),
            Codec::Latin1 => text
                .chars()
                .map(|c| u8::try_from(u32::from(c)).map_err(|_| unmappable(c)))
                .collect(),
            Codec::Whatwg(encoding) => {
                let (bytes, _, had_unmappable) = encoding.encode(text);
                if had_unmappable {
                    let culprit = text
                        .chars()
                        .find(|c| {
                            let mut buf = [0; 4];
                            encoding.encode(c.encode_utf8(&mut buf)).2
                        })
                        .unwrap_or(char::REPLACEMENT_CHARACTER);
                    return Err(unmappable(culprit));
                }
                Ok(bytes.into_owned())
            }
            Codec::Table(upper) => text
                .chars()
                .map(|c| table_byte(upper, c).ok_or_else(|| unmappable(c)))
                .collect(),
        }
    }

    /// The text of `bytes` in this encoding, and whether a byte was invalid
    /// (not UTF-8, or undefined in the code page). Each such byte reads as
    /// U+FFFD. A byte order mark is not removed.
    pub fn decode_lossy(self, bytes: &[u8]) -> (String, bool) {
        if bytes.is_ascii() {
            return (String::from_utf8_lossy(bytes).into_owned(), false);
        }
        match self.codec() {
            Codec::Utf8 => match String::from_utf8_lossy(bytes) {
                std::borrow::Cow::Borrowed(text) => (text.to_string(), false),
                std::borrow::Cow::Owned(text) => (text, true),
            },
            Codec::Latin1 => (bytes.iter().map(|&b| char::from(b)).collect(), false),
            Codec::Whatwg(encoding) => {
                let (text, bad) = encoding.decode_without_bom_handling(bytes);
                (text.into_owned(), bad)
            }
            Codec::Table(upper) => {
                let text: String = bytes.iter().map(|&b| table_char(upper, b)).collect();
                let bad = text.contains(char::REPLACEMENT_CHARACTER);
                (text, bad)
            }
        }
    }

    /// The bytes of `text` in this encoding, and whether a character was lost.
    /// A character that the code page cannot hold, and U+FFFD, is written as
    /// `?`; the rest of the text is not damaged.
    pub fn encode_lossy(self, text: &str) -> (Vec<u8>, bool) {
        if matches!(self.codec(), Codec::Utf8) || text.is_ascii() {
            return (text.as_bytes().to_vec(), false);
        }
        let mut lost = false;
        let mut bytes = Vec::with_capacity(text.len());
        let mut buffer = [0; 4];
        for c in text.chars() {
            match self.byte_of(c, &mut buffer) {
                Some(byte) => bytes.push(byte),
                None => {
                    lost = true;
                    bytes.push(b'?');
                }
            }
        }
        (bytes, lost)
    }

    /// The byte of one character in a single-byte encoding, or `None`.
    fn byte_of(self, c: char, buffer: &mut [u8; 4]) -> Option<u8> {
        if c.is_ascii() {
            return u8::try_from(c).ok();
        }
        if c == char::REPLACEMENT_CHARACTER {
            return None;
        }
        match self.codec() {
            Codec::Utf8 => None,
            Codec::Latin1 => u8::try_from(u32::from(c)).ok(),
            Codec::Whatwg(encoding) => {
                let (bytes, _, unmappable) = encoding.encode(c.encode_utf8(buffer));
                match (unmappable, bytes.as_ref()) {
                    (false, [byte]) => Some(*byte),
                    _ => None,
                }
            }
            Codec::Table(upper) => table_byte(upper, c),
        }
    }
}

/// `name` in lower case with no `IGNORED` character.
fn fold_code_page(name: &str) -> String {
    name.chars()
        .filter(|c| !IGNORED.contains(c))
        .map(|c| c.to_ascii_lowercase())
        .collect()
}

fn is_number(folded: &str) -> bool {
    !folded.is_empty() && folded.bytes().all(|b| b.is_ascii_digit())
}

fn table_char(upper: &[char; 128], byte: u8) -> char {
    match byte.checked_sub(0x80) {
        Some(index) => upper[usize::from(index)],
        None => char::from(byte),
    }
}

fn table_byte(upper: &[char; 128], c: char) -> Option<u8> {
    if c.is_ascii() {
        return u8::try_from(c).ok();
    }
    // A byte that the code page leaves undefined reads as U+FFFD; the
    // character is not that byte.
    if c == char::REPLACEMENT_CHARACTER {
        return None;
    }
    let index = upper.iter().position(|&u| u == c)?;
    u8::try_from(index + 0x80).ok()
}

fn ascii_to_string(bytes: Vec<u8>) -> String {
    match String::from_utf8(bytes) {
        Ok(text) => text,
        Err(_) => unreachable!("ASCII is valid UTF-8"),
    }
}

/// How a run turns file bytes into text: the configured
/// [`encoding`](Self::encoding) and an optional [`fallback`](Self::fallback).
///
/// 1. A leading UTF-8 byte order mark (`EF BB BF`) means UTF-8, whatever
///    `encoding` says, and is removed from the text.
/// 2. Otherwise the bytes are decoded as `encoding`.
/// 3. If that fails, they are decoded as `fallback` when one is set. Only UTF-8
///    can fail, so a fallback matters when `encoding` is UTF-8.
///
/// Before all of that, a file that [looks encrypted](crate::looks_encrypted)
/// is an [`io::ErrorKind::InvalidData`] error that [`is_encrypted`](crate::is_encrypted)
/// names. A failure of every step is an [`io::ErrorKind::InvalidData`] error.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct SourceDecoding {
    pub encoding: SourceEncoding,
    pub fallback: Option<SourceEncoding>,
}

impl SourceDecoding {
    pub fn new(encoding: SourceEncoding, fallback: Option<SourceEncoding>) -> Self {
        SourceDecoding { encoding, fallback }
    }

    /// Decode `bytes` as the rules on [`SourceDecoding`] say.
    pub fn decode(&self, mut bytes: Vec<u8>) -> io::Result<DecodedSource> {
        if crate::encrypted::looks_encrypted(&bytes) {
            return Err(crate::encrypted::EncryptedSource.into());
        }
        if bytes.starts_with(&UTF8_BOM) {
            bytes.drain(..UTF8_BOM.len());
            return Ok(DecodedSource {
                text: SourceEncoding::Utf8
                    .decode(bytes)
                    .map_err(InvalidUtf8::after_byte_order_mark)?,
                encoding: SourceEncoding::Utf8,
                bom: true,
                undefined: None,
            });
        }
        let Some(fallback) = self.fallback else {
            return self.decoded(self.encoding, bytes);
        };
        match self.encoding {
            SourceEncoding::Utf8 => match String::from_utf8(bytes) {
                Ok(text) => Ok(DecodedSource {
                    text,
                    encoding: SourceEncoding::Utf8,
                    bom: false,
                    undefined: None,
                }),
                Err(e) => self.decoded(fallback, e.into_bytes()),
            },
            encoding => self.decoded(encoding, bytes),
        }
    }

    fn decoded(&self, encoding: SourceEncoding, bytes: Vec<u8>) -> io::Result<DecodedSource> {
        // A non-ASCII single-byte file is copied into its text anyway, so the
        // bytes are still there to name the first undefined one.
        if encoding != SourceEncoding::Utf8 && !bytes.is_ascii() {
            let text = encoding.decode_single_byte(&bytes);
            let undefined = UndefinedByte::find(&text, &bytes);
            return Ok(DecodedSource {
                text,
                encoding,
                bom: false,
                undefined,
            });
        }
        Ok(DecodedSource {
            text: encoding.decode(bytes)?,
            encoding,
            bom: false,
            undefined: None,
        })
    }

    /// Read and decode the file at `path`.
    pub fn read_file(&self, path: &Path) -> io::Result<DecodedSource> {
        test_tally::count_path(path, test_tally::FILE_READ);
        self.decode(std::fs::read(path)?)
    }
}

/// A file that is read as UTF-8 holds a byte that is not. It is the inner error
/// of an [`io::ErrorKind::InvalidData`] error.
#[derive(Debug, Clone)]
pub struct InvalidUtf8 {
    offset: usize,
    byte_order_mark: bool,
    note: Option<Arc<str>>,
}

impl InvalidUtf8 {
    /// `error` with `note` after its text, when it is this error. A caller that
    /// knows which configuration chose the encoding says so with it.
    pub fn with_note(error: io::Error, note: &Arc<str>) -> io::Error {
        match Self::of(&error) {
            Some(invalid) => InvalidUtf8 {
                note: Some(Arc::clone(note)),
                ..invalid.clone()
            }
            .into(),
            None => error,
        }
    }

    fn after_byte_order_mark(error: io::Error) -> io::Error {
        match Self::of(&error) {
            Some(invalid) => InvalidUtf8 {
                byte_order_mark: true,
                ..invalid.clone()
            }
            .into(),
            None => error,
        }
    }

    fn of(error: &io::Error) -> Option<&InvalidUtf8> {
        error.get_ref().and_then(|inner| inner.downcast_ref())
    }
}

impl fmt::Display for InvalidUtf8 {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "not valid UTF-8 (invalid byte at offset {})",
            self.offset
        )?;
        if self.byte_order_mark {
            f.write_str(" after a byte order mark, which always means UTF-8")?;
        } else {
            f.write_str("; set `[workspace.sources] encoding` for a single-byte source")?;
        }
        match &self.note {
            Some(note) => write!(f, "; {note}"),
            None => Ok(()),
        }
    }
}

impl std::error::Error for InvalidUtf8 {}

impl From<InvalidUtf8> for io::Error {
    fn from(error: InvalidUtf8) -> Self {
        io::Error::new(io::ErrorKind::InvalidData, error)
    }
}

/// A decoded source file, with what is needed to write text back the way the
/// file was stored.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DecodedSource {
    /// The file's text. Never starts with a byte order mark.
    pub text: String,
    /// The encoding the bytes were decoded as: the configured one, or the
    /// fallback when that was needed.
    pub encoding: SourceEncoding,
    /// Whether the file started with a UTF-8 byte order mark.
    pub bom: bool,
    /// The first byte that the code page leaves undefined, which reads as
    /// U+FFFD in `text`.
    undefined: Option<UndefinedByte>,
}

/// A byte of a file that its code page leaves undefined.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct UndefinedByte {
    byte: u8,
    /// The line of the byte, counted from 1.
    line: usize,
}

impl UndefinedByte {
    /// The first U+FFFD of `text` and the byte it stands for in `bytes`. A
    /// single-byte encoding makes one character of each byte, so the two have
    /// the same index.
    fn find(text: &str, bytes: &[u8]) -> Option<UndefinedByte> {
        let index = text
            .chars()
            .position(|c| c == char::REPLACEMENT_CHARACTER)?;
        let byte = *bytes.get(index)?;
        let line = 1 + bytes[..index].iter().filter(|&&b| b == b'\n').count();
        Some(UndefinedByte { byte, line })
    }
}

impl DecodedSource {
    /// `text` as bytes in this file's own encoding, with its byte order mark if
    /// it had one. Fails when `text` holds a character the encoding cannot
    /// represent. A file with a byte that its code page leaves undefined is
    /// never written back, and the error names the byte, its line and the code
    /// page.
    pub fn encode(&self, text: &str) -> io::Result<Vec<u8>> {
        if let Some(undefined) = self.undefined
            && text.contains(char::REPLACEMENT_CHARACTER)
        {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "byte {:#04X} at line {} is undefined in {}, so oxabl does not write this \
                     file back",
                    undefined.byte,
                    undefined.line,
                    self.encoding.name()
                ),
            ));
        }
        let mut bytes = self.encoding.encode(text)?;
        if self.bom {
            bytes.splice(0..0, UTF8_BOM);
        }
        Ok(bytes)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decoding(encoding: SourceEncoding, fallback: Option<SourceEncoding>) -> SourceDecoding {
        SourceDecoding::new(encoding, fallback)
    }

    #[test]
    fn utf8_is_the_default_and_rejects_invalid_bytes() {
        let d = SourceDecoding::default();
        assert_eq!(d.decode("caf\u{e9}".into()).unwrap().text, "caf\u{e9}");
        let err = d.decode(b"caf\xe9".to_vec()).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
        assert!(err.to_string().contains("encoding"), "{err}");
    }

    #[test]
    fn a_utf8_bom_is_removed_under_every_encoding() {
        for encoding in [
            SourceEncoding::Utf8,
            SourceEncoding::Iso8859_1,
            SourceEncoding::Windows1252,
        ] {
            let decoded = decoding(encoding, None)
                .decode(b"\xef\xbb\xbfx = \xc3\xa9.".to_vec())
                .unwrap();
            assert_eq!(decoded.text, "x = \u{e9}.");
            assert!(decoded.bom);
            assert_eq!(decoded.encoding, SourceEncoding::Utf8);
        }
    }

    #[test]
    fn windows_1252_maps_the_c1_range_to_punctuation() {
        let decoded = decoding(SourceEncoding::Windows1252, None)
            .decode(b"\x80 \x93q\x94 \xe9".to_vec())
            .unwrap();
        assert_eq!(decoded.text, "\u{20ac} \u{201c}q\u{201d} \u{e9}");
    }

    #[test]
    fn iso_8859_1_maps_every_byte_to_its_code_point() {
        let decoded = decoding(SourceEncoding::Iso8859_1, None)
            .decode(b"\x80\xe9".to_vec())
            .unwrap();
        assert_eq!(decoded.text, "\u{80}\u{e9}");
    }

    #[test]
    fn the_fallback_takes_over_when_utf8_fails() {
        let d = decoding(SourceEncoding::Utf8, Some(SourceEncoding::Windows1252));
        let latin = d.decode(b"caf\xe9".to_vec()).unwrap();
        assert_eq!(latin.text, "caf\u{e9}");
        assert_eq!(latin.encoding, SourceEncoding::Windows1252);
        let utf8 = d.decode("caf\u{e9}".into()).unwrap();
        assert_eq!(utf8.text, "caf\u{e9}");
        assert_eq!(utf8.encoding, SourceEncoding::Utf8);
    }

    #[test]
    fn encode_round_trips_the_stored_bytes() {
        for (encoding, bytes) in [
            (SourceEncoding::Windows1252, b"\x93caf\xe9\x94".to_vec()),
            (SourceEncoding::Iso8859_1, b"caf\xe9\x80".to_vec()),
            (SourceEncoding::Utf8, "caf\u{e9}".as_bytes().to_vec()),
        ] {
            let decoded = decoding(encoding, None).decode(bytes.clone()).unwrap();
            assert_eq!(decoded.encode(&decoded.text).unwrap(), bytes);
        }
        let bom = decoding(SourceEncoding::Utf8, None)
            .decode(b"\xef\xbb\xbfa".to_vec())
            .unwrap();
        assert_eq!(bom.encode("a").unwrap(), b"\xef\xbb\xbfa");
    }

    #[test]
    fn every_defined_byte_round_trips_in_every_single_byte_encoding() {
        for encoding in SourceEncoding::ALL {
            if encoding == SourceEncoding::Utf8 {
                continue;
            }
            let mut seen = std::collections::HashSet::new();
            for byte in 0..=u8::MAX {
                let text = encoding.decode(vec![byte]).unwrap();
                let mut chars = text.chars();
                let c = chars.next().unwrap();
                assert_eq!(chars.next(), None, "{} {byte:#x}", encoding.name());
                if c == char::REPLACEMENT_CHARACTER {
                    assert!(encoding.encode(&text).is_err(), "{}", encoding.name());
                    continue;
                }
                assert!(
                    seen.insert(c),
                    "{} decodes two bytes to {c:?}",
                    encoding.name()
                );
                assert_eq!(
                    encoding.encode(&text).unwrap(),
                    [byte],
                    "{} {byte:#x}",
                    encoding.name()
                );
            }
            // The ASCII fast path of `decode` holds only for code pages whose
            // lower half is ASCII.
            for byte in 0..0x80u8 {
                let text = encoding.decode(vec![byte, 0x80]).unwrap();
                assert_eq!(text.chars().next(), Some(char::from(byte)));
            }
        }
    }

    #[test]
    fn each_code_page_decodes_its_known_letters() {
        use SourceEncoding as E;
        let cases: [(E, u8, char); 53] = [
            (E::Ibm866, 0x80, '\u{410}'),
            (E::Ibm866, 0xA0, '\u{430}'),
            (E::Ibm866, 0xF0, '\u{401}'),
            (E::Koi8R, 0xE1, '\u{410}'),
            (E::Koi8R, 0xC1, '\u{430}'),
            (E::Koi8U, 0xA4, '\u{454}'),
            (E::Windows1251, 0xC0, '\u{410}'),
            (E::Windows1251, 0xA8, '\u{401}'),
            (E::Iso8859_5, 0xB0, '\u{410}'),
            (E::Windows1250, 0x8A, '\u{160}'),
            (E::Iso8859_2, 0xA9, '\u{160}'),
            (E::Iso8859_15, 0xA4, '\u{20ac}'),
            (E::Iso8859_9, 0xD0, '\u{11e}'),
            (E::Iso8859_9, 0xFD, '\u{131}'),
            (E::Iso8859_9, 0x80, '\u{80}'),
            (E::Windows1254, 0x80, '\u{20ac}'),
            (E::Ibm437, 0x80, '\u{c7}'),
            (E::Ibm437, 0xE1, '\u{df}'),
            (E::Ibm850, 0x9B, '\u{f8}'),
            (E::Ibm850, 0xD5, '\u{131}'),
            (E::Ibm852, 0x85, '\u{16f}'),
            (E::Windows1253, 0xC1, '\u{391}'),
            (E::Windows874, 0x80, '\u{20ac}'),
            (E::Windows874, 0xA1, '\u{e01}'),
            (E::Windows874, 0xA0, '\u{a0}'),
            (E::Windows874, 0x81, '\u{81}'),
            (E::Windows874, 0x9F, '\u{9f}'),
            (E::Ibm775, 0x80, '\u{106}'),
            (E::Ibm775, 0xA5, '\u{17a}'),
            (E::Ibm855, 0xA1, '\u{410}'),
            (E::Ibm855, 0xD6, '\u{43e}'),
            (E::Ibm857, 0x8D, '\u{131}'),
            (E::Ibm857, 0x98, '\u{130}'),
            (E::Ibm857, 0xA6, '\u{11e}'),
            (E::Ibm858, 0xD5, '\u{20ac}'),
            (E::Ibm858, 0x9B, '\u{f8}'),
            (E::Ibm860, 0x84, '\u{e3}'),
            (E::Ibm860, 0x8F, '\u{c2}'),
            (E::Ibm861, 0x8B, '\u{d0}'),
            (E::Ibm861, 0x95, '\u{fe}'),
            (E::Ibm862, 0x80, '\u{5d0}'),
            (E::Ibm862, 0x99, '\u{5e9}'),
            (E::Ibm863, 0x84, '\u{c2}'),
            (E::Ibm863, 0x8F, '\u{a7}'),
            (E::Ibm865, 0x9B, '\u{f8}'),
            (E::Ibm865, 0x9F, '\u{192}'),
            (E::Roman8, 0xB1, '\u{dd}'),
            (E::Roman8, 0xD0, '\u{c5}'),
            (E::Roman8, 0xA1, '\u{c0}'),
            (E::Tis620, 0xA0, '\u{a0}'),
            (E::Tis620, 0xA1, '\u{e01}'),
            (E::Tis620, 0xD1, '\u{e31}'),
            (E::Tis620, 0xF9, '\u{e59}'),
        ];
        for (encoding, byte, expected) in cases {
            let text = encoding.decode(vec![byte]).unwrap();
            assert_eq!(text, expected.to_string(), "{} {byte:#x}", encoding.name());
        }
    }

    #[test]
    fn an_undefined_byte_reads_as_a_replacement_and_cannot_be_written() {
        let decoded = decoding(SourceEncoding::Windows1253, None)
            .decode(b"a \xaa".to_vec())
            .unwrap();
        assert_eq!(decoded.text, "a \u{fffd}");
        let err = decoded.encode(&decoded.text).unwrap_err();
        assert!(err.to_string().contains("windows-1253"), "{err}");
    }

    /// A byte that a table leaves undefined reads as U+FFFD, and no text that
    /// holds U+FFFD can be written back. The first undefined byte of a table
    /// must not turn U+FFFD into itself.
    #[test]
    fn an_undefined_byte_of_a_table_is_a_replacement_that_no_code_page_writes() {
        use SourceEncoding as E;
        for (encoding, undefined) in [
            (E::Ibm857, [0xD5u8, 0xE7, 0xF2].as_slice()),
            (E::Roman8, &[0xFF]),
            (E::Tis620, &[0xDB, 0xDE, 0xFC, 0xFF]),
            (E::Windows874, &[0xDB, 0xDE, 0xFC, 0xFF]),
        ] {
            let name = encoding.name();
            for &byte in undefined {
                let decoded = decoding(encoding, None).decode(vec![b'a', byte]).unwrap();
                assert_eq!(decoded.text, "a\u{fffd}", "{name} {byte:#x}");
                assert!(decoded.encode(&decoded.text).is_err(), "{name} {byte:#x}");
                assert_eq!(
                    encoding.decode_lossy(&[b'a', byte]),
                    ("a\u{fffd}".into(), true),
                    "{name} {byte:#x}"
                );
            }
            assert!(encoding.encode("\u{fffd}").is_err(), "{name}");
            let mut buffer = [0; 4];
            assert_eq!(
                encoding.byte_of(char::REPLACEMENT_CHARACTER, &mut buffer),
                None,
                "{name}"
            );
            assert_eq!(
                encoding.encode_lossy("a\u{fffd}b"),
                (b"a?b".to_vec(), true),
                "{name}"
            );
        }
        // A defined byte of the same table still reads and writes.
        let decoded = decoding(E::Ibm857, None).decode(vec![0xD6]).unwrap();
        assert_eq!(decoded.text, "\u{cd}");
        assert_eq!(decoded.encode("\u{cd}").unwrap(), [0xD6]);
    }

    #[test]
    fn a_file_with_an_undefined_byte_names_it_when_it_is_not_written_back() {
        let decoded = decoding(SourceEncoding::Ibm857, None)
            .decode(b"DO:\r\nMESSAGE \"a\xd5b\".\r\nEND.\r\n".to_vec())
            .unwrap();
        let err = decoded.encode(&decoded.text).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
        let message = err.to_string();
        assert!(message.contains("0xD5"), "{message}");
        assert!(message.contains("line 2"), "{message}");
        assert!(message.contains("ibm857"), "{message}");
        // The first undefined byte is the one named, also in a code page that
        // `encoding_rs` decodes.
        let greek = decoding(SourceEncoding::Windows1253, None)
            .decode(b"a\n\xaa\n\xd2".to_vec())
            .unwrap();
        let message = greek.encode(&greek.text).unwrap_err().to_string();
        assert!(message.contains("0xAA at line 2"), "{message}");
        assert!(message.contains("windows-1253"), "{message}");
        // A text with no U+FFFD still writes, and a character the code page
        // lacks keeps the plain message.
        assert_eq!(decoded.encode("a\u{cd}").unwrap(), b"a\xd6");
        let plain = decoded.encode("\u{4e2d}").unwrap_err().to_string();
        assert!(!plain.contains("undefined"), "{plain}");
    }

    #[test]
    fn the_folded_names_are_unique_and_no_bare_number_names_two_encodings() {
        use std::collections::HashMap;
        let mut folded: HashMap<String, SourceEncoding> = HashMap::new();
        let mut numbers: HashMap<String, (SourceEncoding, &str)> = HashMap::new();
        for spec in &SPECS {
            for name in spec.names {
                let key = fold_code_page(name);
                // Two spellings of one encoding may fold alike (`utf-8`, `utf8`);
                // two encodings may not.
                if let Some(other) = folded.insert(key.clone(), spec.encoding)
                    && other != spec.encoding
                {
                    panic!("{name} folds to `{key}`, which {} has", other.name());
                }
                let mut bare = vec![(key.as_str(), "its own digits")];
                for prefix in ["windows", "ibm"] {
                    if let Some(number) = key.strip_prefix(prefix) {
                        bare.push((number, prefix));
                    }
                }
                for (number, how) in bare {
                    if !is_number(number) {
                        continue;
                    }
                    if let Some((other, other_how)) =
                        numbers.insert(number.to_string(), (spec.encoding, how))
                        && other != spec.encoding
                    {
                        panic!(
                            "`{number}` is {} ({other_how}) and {} ({how})",
                            other.name(),
                            spec.encoding.name()
                        );
                    }
                }
            }
        }
        // A bare number picks the one encoding that owns it.
        for (number, (encoding, _)) in &numbers {
            assert_eq!(SourceEncoding::from_code_page(number), Some(*encoding));
        }
    }

    #[test]
    fn the_names_ignore_exactly_the_characters_of_one_set() {
        for name in ["cp866", " cp 866 ", "\tcp866\r\n", "-cp_866-", "c\tp8\n66"] {
            assert_eq!(
                SourceEncoding::from_code_page(name),
                Some(SourceEncoding::Ibm866),
                "{name:?}"
            );
        }
        // Unicode white space is not in the set, whatever `char::is_whitespace`
        // says, and neither does the schema pattern match it.
        for edge in ['\u{feff}', '\u{85}', '\u{a0}', '\u{2003}'] {
            for name in [format!("{edge}cp866"), format!("cp866{edge}")] {
                assert_eq!(SourceEncoding::from_code_page(&name), None, "{name:?}");
            }
        }
    }

    /// A backtracking engine (ECMAScript, in an editor) takes quadratic time
    /// on a run of spaces when two classes that hold the space follow each
    /// other. The pattern has one class, after each character and once before
    /// the first.
    #[test]
    fn the_schema_pattern_has_no_two_classes_that_overlap() {
        let pattern = spellings_pattern();
        let separators = format!("[{}]*", ignored_class());
        assert!(!pattern.contains("\\s"), "{pattern}");
        assert!(
            !pattern.contains(&format!("{separators}{separators}")),
            "{pattern}"
        );
        assert!(
            pattern.starts_with(&format!("^{separators}(?:")),
            "{pattern}"
        );
        assert!(pattern.ends_with(")$"), "{pattern}");
    }

    #[test]
    fn every_name_is_unique_and_names_its_own_encoding() {
        let mut names = std::collections::HashSet::new();
        for spec in &SPECS {
            assert_eq!(spec.encoding.spec().names, spec.names);
            for name in spec.names {
                assert!(names.insert(*name), "{name} is listed twice");
                assert_eq!(SourceEncoding::from_code_page(name), Some(spec.encoding));
            }
        }
    }

    #[test]
    fn a_code_page_name_of_another_tool_finds_its_encoding() {
        use SourceEncoding as E;
        for (name, expected) in [
            ("1251", Some(E::Windows1251)),
            ("866", Some(E::Ibm866)),
            ("IBM866", Some(E::Ibm866)),
            ("ISO8859-5", Some(E::Iso8859_5)),
            ("iso8859_15", Some(E::Iso8859_15)),
            ("KOI8-R", Some(E::Koi8R)),
            ("koi8r", Some(E::Koi8R)),
            ("windows1251", Some(E::Windows1251)),
            (" UTF-8 ", Some(E::Utf8)),
            ("ibm-850", Some(E::Ibm850)),
            ("874", Some(E::Windows874)),
            ("857", Some(E::Ibm857)),
            ("858", Some(E::Ibm858)),
            ("775", Some(E::Ibm775)),
            ("437", Some(E::Ibm437)),
            ("1258", Some(E::Windows1258)),
            ("IBM857", Some(E::Ibm857)),
            ("cp874", Some(E::Windows874)),
            ("WINDOWS-874", Some(E::Windows874)),
            ("ROMAN-8", Some(E::Roman8)),
            ("roman8", Some(E::Roman8)),
            ("HP-ROMAN8", Some(E::Roman8)),
            ("hp_roman_8", Some(E::Roman8)),
            ("620-2533", Some(E::Tis620)),
            ("6202533", Some(E::Tis620)),
            ("TIS-620", Some(E::Tis620)),
            ("tis620", Some(E::Tis620)),
            ("620", None),
            ("2533", None),
            ("1", None),
            ("874x", None),
            ("8859", None),
            ("ebcdic", None),
            ("big-5", None),
            ("", None),
        ] {
            assert_eq!(SourceEncoding::from_code_page(name), expected, "{name}");
        }
    }

    #[test]
    fn a_name_round_trips_through_serde() {
        for encoding in SourceEncoding::ALL {
            let json = serde_json::to_string(&encoding).unwrap();
            assert_eq!(json, format!("\"{}\"", encoding.name()));
            assert_eq!(
                serde_json::from_str::<SourceEncoding>(&json).unwrap(),
                encoding
            );
        }
        // Another spelling reads as the encoding and is written back in the
        // canonical name.
        for (spelling, expected) in [
            ("1251", SourceEncoding::Windows1251),
            ("IBM866", SourceEncoding::Ibm866),
            ("ISO8859-5", SourceEncoding::Iso8859_5),
            ("UTF-8", SourceEncoding::Utf8),
            ("ROMAN-8", SourceEncoding::Roman8),
            ("620-2533", SourceEncoding::Tis620),
        ] {
            let encoding: SourceEncoding =
                serde_json::from_str(&format!("\"{spelling}\"")).unwrap();
            assert_eq!(encoding, expected, "{spelling}");
            let written = serde_json::to_string(&encoding).unwrap();
            assert_eq!(written, format!("\"{}\"", expected.name()), "{spelling}");
        }
    }

    #[test]
    fn an_unknown_name_is_an_error_that_lists_the_canonical_names() {
        for name in ["ebcdic", "big5", "8859", ""] {
            let err = serde_json::from_str::<SourceEncoding>(&format!("\"{name}\""))
                .unwrap_err()
                .to_string();
            assert!(err.contains(&format!("unknown encoding `{name}`")), "{err}");
            assert!(!err.contains("write it as"), "{err}");
            for encoding in SourceEncoding::ALL {
                assert!(err.contains(&format!("`{}`", encoding.name())), "{err}");
            }
        }
    }

    #[test]
    fn encode_refuses_a_character_the_encoding_lacks() {
        let decoded = decoding(SourceEncoding::Windows1252, None)
            .decode(b"a".to_vec())
            .unwrap();
        let err = decoded.encode("a \u{4e2d}").unwrap_err();
        assert!(err.to_string().contains('\u{4e2d}'), "{err}");
        let latin = decoding(SourceEncoding::Iso8859_1, None)
            .decode(b"a".to_vec())
            .unwrap();
        assert!(latin.encode("\u{20ac}").is_err());
    }

    #[test]
    fn a_lossy_decode_says_whether_a_byte_was_invalid() {
        use SourceEncoding as E;
        assert_eq!(E::Ibm852.decode_lossy(b"a\x85"), ("a\u{16f}".into(), false));
        assert_eq!(
            E::Windows1253.decode_lossy(b"a\xaa"),
            ("a\u{fffd}".into(), true)
        );
        assert_eq!(
            E::Utf8.decode_lossy(b"caf\xe9"),
            ("caf\u{fffd}".into(), true)
        );
        assert!(!E::Utf8.decode_lossy("caf\u{e9}".as_bytes()).1);
        // The C1 bytes are controls, not windows-125x punctuation.
        assert_eq!(E::Iso8859_1.decode_lossy(b"\x80"), ("\u{80}".into(), false));
        assert_eq!(E::Iso8859_9.decode_lossy(b"\x80"), ("\u{80}".into(), false));
    }

    #[test]
    fn a_lossy_encode_replaces_what_the_encoding_lacks_and_says_so() {
        use SourceEncoding as E;
        for encoding in [
            E::Iso8859_1,
            E::Windows1252,
            E::Ibm437,
            E::Iso8859_9,
            E::Ibm857,
            E::Roman8,
            E::Tis620,
            E::Windows874,
        ] {
            let (bytes, lost) = encoding.encode_lossy("a\u{263a}b\u{fffd}c");
            assert_eq!(bytes, b"a?b?c", "{}", encoding.name());
            assert!(lost, "{}", encoding.name());
        }
        assert_eq!(
            E::Ibm852.encode_lossy("\u{16f}x"),
            (vec![0x85, b'x'], false)
        );
        assert_eq!(
            E::Utf8.encode_lossy("\u{263a}"),
            ("\u{263a}".as_bytes().to_vec(), false)
        );
    }
}
