//! The stream code page of the worker (`-cpstream`): the code page in which the
//! compiler reads a source file and writes a listing, an XREF or a debug list.

use encoding_rs::Encoding;
use oxabl_workspace::SourceEncoding;

#[derive(Clone, Copy)]
enum Codec {
    /// A single-byte code page or UTF-8, read as the sources of a workspace are.
    Source(SourceEncoding),
    /// A code page that only a WHATWG label names (the multi-byte ones).
    Label(&'static Encoding),
}

/// The codec of an OpenEdge code page name (`SESSION:CPSTREAM`), or `None`.
/// `SourceEncoding` knows the OpenEdge spellings (`1252`, `ISO8859-15`,
/// `IBM850`); a name it lacks goes through the WHATWG labels (`shift-jis`).
fn codec_of(name: &str) -> Option<Codec> {
    if let Some(encoding) = SourceEncoding::from_code_page(name) {
        return Some(Codec::Source(encoding));
    }
    let upper = name.trim().to_ascii_uppercase();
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
            Codec::Source(encoding) => encoding.encode_lossy(text),
            Codec::Label(encoding) => {
                let (bytes, _, lost) = encoding.encode(text);
                if !lost {
                    return (bytes.into_owned(), false);
                }
                // Per character, so one bad character does not damage the rest.
                let mut bytes = Vec::with_capacity(text.len());
                let mut buffer = [0; 4];
                for character in text.chars() {
                    let (one, _, lost) = encoding.encode(character.encode_utf8(&mut buffer));
                    match lost {
                        true => bytes.push(b'?'),
                        false => bytes.extend_from_slice(&one),
                    }
                }
                (bytes, true)
            }
        }
    }

    fn decode(self, bytes: &[u8]) -> (String, bool) {
        match self {
            Codec::Source(encoding) => encoding.decode_lossy(bytes),
            Codec::Label(encoding) => {
                let (text, bad) = encoding.decode_without_bom_handling(bytes);
                (text.into_owned(), bad)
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
        let note = lost.then(|| {
            format!(
                "the buffer has characters that the stream code page `{}` cannot hold; the compiler reads each as `?`",
                self.name
            )
        });
        Encoded { bytes, note }
    }

    /// The text of a file the compiler wrote.
    pub(super) fn decode(&self, bytes: &[u8]) -> Decoded {
        let codec = self.codec.unwrap_or(Codec::Source(SourceEncoding::Utf8));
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

    #[test]
    fn the_code_pages_of_the_workspace_sources_are_known() {
        let cases: [(&str, &str, &[u8]); 8] = [
            ("IBM437", "\u{e7}\u{2591}", &[0x87, 0xb0]),
            ("IBM852", "\u{16f}\u{142}", &[0x85, 0x88]),
            ("IBM866", "\u{436}", &[0xa6]),
            ("ISO8859-9", "\u{11e}\u{131}", &[0xd0, 0xfd]),
            ("IBM857", "\u{130}\u{11e}", &[0x98, 0xa6]),
            ("ROMAN-8", "\u{dd}\u{c5}", &[0xb1, 0xd0]),
            ("620-2533", "\u{e01}\u{e59}", &[0xa1, 0xf9]),
            ("874", "\u{20ac}\u{e01}", &[0x80, 0xa1]),
        ];
        for (name, text, bytes) in cases {
            let stream = Stream::named(name);
            let encoded = stream.encode(text);
            assert_eq!(encoded.bytes, bytes, "{name}");
            assert!(encoded.note.is_none(), "{name}");
            let decoded = stream.decode(bytes);
            assert_eq!(decoded.text, text, "{name}");
            assert!(decoded.note.is_none(), "{name}");
        }
    }

    #[test]
    fn iso8859_9_is_not_windows_1254() {
        let stream = Stream::named("ISO8859-9");
        assert_eq!(stream.decode(b"\x80").text, "\u{80}");
        let encoded = stream.encode("\u{20ac}");
        assert_eq!(encoded.bytes, b"?");
        assert!(encoded.note.is_some());
        assert_eq!(Stream::named("1254").decode(b"\x80").text, "\u{20ac}");
    }

    #[test]
    fn iso8859_1_is_latin1_with_c1_controls() {
        let stream = Stream::named("ISO8859-1");
        assert_eq!(stream.decode(b"\x80").text, "\u{80}");
        assert!(stream.encode("\u{20ac}").note.is_some());
    }

    #[test]
    fn a_code_page_that_only_a_label_names_still_works() {
        for name in ["shift-jis", "GB2312", "big5", "euc-kr"] {
            let stream = Stream::named(name);
            let encoded = stream.encode("\u{4e2d}");
            assert!(encoded.note.is_none(), "{name}");
            assert_ne!(encoded.bytes, "\u{4e2d}".as_bytes(), "{name}");
            assert_eq!(stream.decode(&encoded.bytes).text, "\u{4e2d}", "{name}");
        }
        let lossy = Stream::named("shift-jis").encode("a\u{1f600}\u{3042}");
        assert_eq!(lossy.bytes, b"a?\x82\xa0");
        assert!(lossy.note.is_some());
    }
}
