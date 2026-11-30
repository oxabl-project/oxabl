//! The stream code page of the worker (`-cpstream`): the code page in which the
//! compiler reads a source file and writes a listing, an XREF or a debug list.

use encoding_rs::Encoding;

/// The upper half (`0x80..=0xFF`) of code page 850, which `encoding_rs` lacks.
const CP850: [char; 128] = [
    'Ç', 'ü', 'é', 'â', 'ä', 'à', 'å', 'ç', 'ê', 'ë', 'è', 'ï', 'î', 'ì', 'Ä', 'Å', 'É', 'æ', 'Æ',
    'ô', 'ö', 'ò', 'û', 'ù', 'ÿ', 'Ö', 'Ü', 'ø', '£', 'Ø', '×', 'ƒ', 'á', 'í', 'ó', 'ú', 'ñ', 'Ñ',
    'ª', 'º', '¿', '®', '¬', '½', '¼', '¡', '«', '»', '░', '▒', '▓', '│', '┤', 'Á', 'Â', 'À', '©',
    '╣', '║', '╗', '╝', '¢', '¥', '┐', '└', '┴', '┬', '├', '─', '┼', 'ã', 'Ã', '╚', '╔', '╩', '╦',
    '╠', '═', '╬', '¤', 'ð', 'Ð', 'Ê', 'Ë', 'È', 'ı', 'Í', 'Î', 'Ï', '┘', '┌', '█', '▄', '¦', 'Ì',
    '▀', 'Ó', 'ß', 'Ô', 'Ò', 'õ', 'Õ', 'µ', 'þ', 'Þ', 'Ú', 'Û', 'Ù', 'ý', 'Ý', '¯', '´', '\u{ad}',
    '±', '‗', '¾', '¶', '§', '÷', '¸', '°', '¨', '·', '¹', '³', '²', '■', '\u{a0}',
];

#[derive(Clone, Copy)]
enum Codec {
    Label(&'static Encoding),
    Cp850,
}

/// The codec of an OpenEdge code page name (`SESSION:CPSTREAM`), or `None`.
/// OpenEdge says `1252` and `ISO8859-15`; WHATWG says `windows-1252` and
/// `iso-8859-15`.
fn codec_of(name: &str) -> Option<Codec> {
    let upper = name.trim().to_ascii_uppercase();
    if matches!(upper.as_str(), "IBM850" | "CP850" | "850") {
        return Some(Codec::Cp850);
    }
    let spellings = [
        upper.clone(),
        format!("windows-{upper}"),
        upper.replace("ISO8859-", "iso-8859-"),
    ];
    spellings
        .iter()
        .find_map(|label| Encoding::for_label(label.as_bytes()))
        .map(Codec::Label)
}

/// The `-cpstream` the worker reported.
pub(super) struct Stream {
    /// `None` when the worker reported a name that oxabl does not know.
    codec: Option<Codec>,
    name: String,
}

/// Text made into bytes for the compiler, with what was lost.
pub(super) struct Encoded {
    pub bytes: Vec<u8>,
    /// A note that the compiler does not read the text as written.
    pub note: Option<String>,
}

/// Text read from a file of the compiler.
pub(super) struct Decoded {
    pub text: String,
    /// A note when a byte was not valid in the code page and was replaced.
    pub note: Option<String>,
}

impl Codec {
    /// The bytes of `text`, and whether a character was not representable.
    fn encode(self, text: &str) -> (Vec<u8>, bool) {
        match self {
            Codec::Label(encoding) => {
                let (bytes, _, lost) = encoding.encode(text);
                (bytes.into_owned(), lost)
            }
            Codec::Cp850 => {
                let mut lost = false;
                let bytes = text
                    .chars()
                    .map(|character| match u8::try_from(character) {
                        Ok(byte) if byte < 0x80 => byte,
                        _ => match CP850
                            .iter()
                            .position(|c| *c == character)
                            .and_then(|at| u8::try_from(at + 0x80).ok())
                        {
                            Some(byte) => byte,
                            None => {
                                lost = true;
                                b'?'
                            }
                        },
                    })
                    .collect();
                (bytes, lost)
            }
        }
    }

    fn decode(self, bytes: &[u8]) -> (String, bool) {
        match self {
            Codec::Label(encoding) => {
                let (text, bad) = encoding.decode_without_bom_handling(bytes);
                (text.into_owned(), bad)
            }
            Codec::Cp850 => {
                let text = bytes
                    .iter()
                    .map(|byte| match byte.checked_sub(0x80) {
                        Some(at) => CP850[usize::from(at)],
                        None => char::from(*byte),
                    })
                    .collect();
                (text, false)
            }
        }
    }
}

impl Stream {
    pub(super) fn named(name: &str) -> Stream {
        Stream {
            codec: codec_of(name),
            name: name.trim().to_string(),
        }
    }

    /// The bytes of `text` in the stream code page. A character that the code
    /// page cannot hold becomes `?` and the note says so. With a code page that
    /// oxabl does not know, the bytes are UTF-8 and the note says that, unless
    /// the text is ASCII.
    pub(super) fn encode(&self, text: &str) -> Encoded {
        if text.is_ascii() {
            return Encoded {
                bytes: text.as_bytes().to_vec(),
                note: None,
            };
        }
        let Some(codec) = self.codec else {
            return Encoded {
                bytes: text.as_bytes().to_vec(),
                note: Some(format!(
                    "the stream code page `{}` is not known, so the text of the buffer went to the compiler as UTF-8",
                    self.name
                )),
            };
        };
        let (bytes, lost) = codec.encode(text);
        if !lost {
            return Encoded { bytes, note: None };
        }
        // Per character, so one bad character does not damage the rest.
        let mut bytes = Vec::with_capacity(text.len());
        let mut buffer = [0; 4];
        for character in text.chars() {
            let (one, lost) = codec.encode(character.encode_utf8(&mut buffer));
            match lost {
                true => bytes.push(b'?'),
                false => bytes.extend_from_slice(&one),
            }
        }
        Encoded {
            bytes,
            note: Some(format!(
                "the buffer has characters that the stream code page `{}` cannot hold; the compiler reads each as `?`",
                self.name
            )),
        }
    }

    /// The text of a file the compiler wrote.
    pub(super) fn decode(&self, bytes: &[u8]) -> Decoded {
        let codec = self.codec.unwrap_or(Codec::Label(encoding_rs::UTF_8));
        let (text, replaced) = codec.decode(bytes);
        let note = replaced.then(|| {
            format!(
                "the output of the compiler has bytes that are not valid in the stream code page `{}`; each shows as U+FFFD",
                self.name
            )
        });
        Decoded { text, note }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn text_goes_to_the_compiler_in_the_stream_code_page() {
        let latin1 = Stream::named("ISO8859-1");
        let encoded = latin1.encode("caf\u{e9}");
        assert_eq!(encoded.bytes, b"caf\xe9");
        assert!(encoded.note.is_none());
        assert_eq!(latin1.decode(b"caf\xe9").text, "caf\u{e9}");
        assert_eq!(
            Stream::named("UTF-8").encode("caf\u{e9}").bytes,
            "caf\u{e9}".as_bytes()
        );
    }

    #[test]
    fn what_the_code_page_cannot_hold_is_a_question_mark_and_a_note() {
        let encoded = Stream::named("ISO8859-1").encode("a\u{263a}b\u{e9}");
        assert_eq!(encoded.bytes, b"a?b\xe9");
        assert!(encoded.note.unwrap().contains("ISO8859-1"));
    }

    #[test]
    fn an_unknown_code_page_gives_utf8_and_a_note_for_non_ascii_text_only() {
        let unknown = Stream::named("NOPE-9");
        assert!(unknown.encode("plain").note.is_none());
        let encoded = unknown.encode("caf\u{e9}");
        assert_eq!(encoded.bytes, "caf\u{e9}".as_bytes());
        assert!(encoded.note.unwrap().contains("NOPE-9"));
    }

    #[test]
    fn the_names_openedge_uses_are_known() {
        for name in ["1252", "1250", "IBM850", "ISO8859-15", "ISO8859-1"] {
            let encoded = Stream::named(name).encode("caf\u{e9}");
            assert!(encoded.note.is_none(), "{name}");
            assert_ne!(encoded.bytes, "caf\u{e9}".as_bytes(), "{name}");
        }
        assert_eq!(Stream::named("1251").encode("\u{436}").bytes, [0xe6]);
        assert_eq!(
            Stream::named("IBM850").encode("\u{e9}\u{fc}").bytes,
            [0x82, 0x81]
        );
        assert_eq!(
            Stream::named("IBM850").decode(&[0x82, 0xe1]).text,
            "\u{e9}\u{df}"
        );
        assert_eq!(Stream::named("ISO8859-15").encode("\u{20ac}").bytes, [0xa4]);
        assert_eq!(Stream::named("1252").decode(b"\x80").text, "\u{20ac}");
    }

    #[test]
    fn bytes_that_are_not_valid_are_replaced_and_a_note_says_so() {
        let decoded = Stream::named("UTF-8").decode(b"caf\xe9");
        assert!(decoded.text.contains('\u{fffd}'));
        assert!(decoded.note.unwrap().contains("UTF-8"));
        assert!(Stream::named("UTF-8").decode(b"plain").note.is_none());
    }
}
