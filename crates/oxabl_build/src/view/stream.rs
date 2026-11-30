//! The stream code page of the worker (`-cpstream`): the code page in which the
//! compiler reads a source file and writes a listing, an XREF or a debug list.

use encoding_rs::Encoding;

/// The `-cpstream` the worker reported.
pub(super) struct Stream {
    /// `None` when the worker reported a name that oxabl does not know.
    encoding: Option<&'static Encoding>,
    name: String,
}

/// Text made into bytes for the compiler, with what was lost.
pub(super) struct Encoded {
    pub bytes: Vec<u8>,
    /// A note that the compiler does not read the text as written.
    pub note: Option<String>,
}

impl Stream {
    pub(super) fn named(name: &str) -> Stream {
        Stream {
            encoding: Encoding::for_label(name.trim().as_bytes()),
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
        let Some(encoding) = self.encoding else {
            return Encoded {
                bytes: text.as_bytes().to_vec(),
                note: Some(format!(
                    "the stream code page `{}` is not known, so the text of the buffer went to the compiler as UTF-8",
                    self.name
                )),
            };
        };
        let (bytes, _, lost) = encoding.encode(text);
        if !lost {
            return Encoded {
                bytes: bytes.into_owned(),
                note: None,
            };
        }
        let mut bytes = Vec::with_capacity(text.len());
        let mut buffer = [0; 4];
        for character in text.chars() {
            let (one, _, lost) = encoding.encode(character.encode_utf8(&mut buffer));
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
    pub(super) fn decode(&self, bytes: &[u8]) -> String {
        let encoding = self.encoding.unwrap_or(encoding_rs::UTF_8);
        encoding.decode_without_bom_handling(bytes).0.into_owned()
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
        assert_eq!(latin1.decode(b"caf\xe9"), "caf\u{e9}");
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
}
