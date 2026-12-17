//! The code page the worker writes its strings in.

use encoding_rs::Encoding;
use oxabl_workspace::SourceEncoding;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Repr {
    /// UTF-8 or a single-byte code page that `SourceEncoding` knows.
    Source(SourceEncoding),
    /// A code page that only a WHATWG label names (the multi-byte ones).
    Label(&'static Encoding),
}

/// Converts between the worker's `-cpinternal` and Rust strings.
#[derive(Clone, Copy, Debug)]
pub struct Codec {
    repr: Repr,
}

impl Codec {
    /// The codec for the `cpinternal` a worker reported. `SourceEncoding` reads
    /// the OpenEdge spellings first (`1251`, `IBM850`, `ISO8859-1`, `ROMAN-8`),
    /// then the WHATWG labels.
    pub fn for_name(cpinternal: &str) -> Result<Codec, String> {
        let repr = match SourceEncoding::from_code_page(cpinternal) {
            Some(encoding) => Repr::Source(encoding),
            None => Encoding::for_label(cpinternal.trim().as_bytes())
                .map(Repr::Label)
                .ok_or_else(|| format!("unsupported cpinternal `{cpinternal}`"))?,
        };
        Ok(Codec { repr })
    }

    pub fn utf8() -> Codec {
        Codec {
            repr: Repr::Source(SourceEncoding::Utf8),
        }
    }

    fn name(&self) -> &'static str {
        match self.repr {
            Repr::Source(encoding) => encoding.name(),
            Repr::Label(encoding) => encoding.name(),
        }
    }

    /// Decodes worker bytes; bytes the code page cannot hold are an error.
    pub fn decode(&self, bytes: &[u8]) -> Result<String, String> {
        let not_valid = || format!("bytes are not valid {}", self.name());
        match self.repr {
            Repr::Source(encoding) => match encoding.decode_lossy(bytes) {
                (text, false) => Ok(text),
                (_, true) => Err(not_valid()),
            },
            Repr::Label(encoding) => encoding
                .decode_without_bom_handling_and_without_replacement(bytes)
                .map(|text| text.into_owned())
                .ok_or_else(not_valid),
        }
    }

    /// Encodes oxabl text for the worker. Outside UTF-8 only ASCII is safe.
    pub fn encode(&self, text: &str) -> Result<Vec<u8>, String> {
        if text.is_ascii() || self.repr == Repr::Source(SourceEncoding::Utf8) {
            Ok(text.as_bytes().to_vec())
        } else {
            Err(format!(
                "path-encoding: `{text}` is not ASCII and the worker uses {}",
                self.name()
            ))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_openedge_spelling_names_its_code_page() {
        for (name, byte, expected) in [
            ("1251", 0xC0u8, "\u{410}"),
            ("IBM850", 0x9B, "\u{f8}"),
            ("ROMAN-8", 0xB1, "\u{dd}"),
            ("ISO8859-5", 0xB0, "\u{410}"),
            ("620-2533", 0xA1, "\u{e01}"),
            ("UTF-8", b'a', "a"),
            // OpenEdge's ISO8859-1 has U+0080 at 0x80, not the euro sign.
            ("ISO8859-1", 0x80, "\u{80}"),
        ] {
            let codec = Codec::for_name(name).unwrap_or_else(|e| panic!("{name}: {e}"));
            assert_eq!(codec.decode(&[byte]).unwrap(), expected, "{name}");
        }
    }

    #[test]
    fn a_label_that_only_whatwg_knows_still_works() {
        let codec = Codec::for_name("shift_jis").unwrap();
        assert_eq!(codec.decode(&[0x82, 0xA0]).unwrap(), "\u{3042}");
        assert!(codec.decode(&[0x82]).is_err());
    }

    #[test]
    fn an_unknown_name_fails_the_handshake() {
        let err = Codec::for_name("ebcdic-9").unwrap_err();
        assert!(err.contains("unsupported cpinternal `ebcdic-9`"), "{err}");
    }

    #[test]
    fn a_byte_the_code_page_leaves_undefined_is_an_error() {
        let utf8 = Codec::for_name("UTF-8").unwrap();
        assert!(utf8.decode(b"caf\xe9").is_err());
        let ibm857 = Codec::for_name("IBM857").unwrap();
        assert_eq!(ibm857.decode(&[0xD6]).unwrap(), "\u{cd}");
        let err = ibm857.decode(&[b'a', 0xD5]).unwrap_err();
        assert!(err.contains("ibm857"), "{err}");
    }

    #[test]
    fn only_ascii_goes_to_a_worker_outside_utf8() {
        let cyrillic = Codec::for_name("1251").unwrap();
        assert_eq!(cyrillic.encode("a/b.p").unwrap(), b"a/b.p");
        let err = cyrillic.encode("caf\u{e9}.p").unwrap_err();
        assert!(err.starts_with("path-encoding:"), "{err}");
        assert!(err.contains("windows-1251"), "{err}");
        assert_eq!(
            Codec::utf8().encode("caf\u{e9}").unwrap(),
            "caf\u{e9}".as_bytes()
        );
    }
}
