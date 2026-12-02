//! XCODE-encrypted source.
//!
//! The XCODE utility encrypts ABL source, and `COMPILE ... XCODE key` compiles
//! it. A reader that has no key cannot judge such a file, so every oxabl client
//! skips it and says so once. This module is the one detector they share.
//!
//! XCODE writes one leading format byte (`0x11` or `0x13`, DC1 or DC3) followed
//! by the source encrypted byte by byte, so the bytes after the first depend on
//! the key and on the source text. There is no fixed multi-byte signature.
//!
//! A wrong "encrypted" hides a readable file from every check, and a wrong
//! "plain" only costs a parse error, so the detector is strict. A file is
//! encrypted only when both hold:
//!
//! * its first byte is `0x11` or `0x13` ([`MAGIC`]), which plain ABL source
//!   never starts with, and
//! * the rest of the first [`HEAD_LEN`] bytes does not read as plain text:
//!   * at least [`MIN_NON_TEXT_BYTES`] bytes and at least one byte in
//!     [`NON_TEXT_DENOMINATOR`] are non-text bytes (invalid UTF-8 bytes,
//!     Unicode replacement characters `U+FFFD` from an editor's lossy read, or
//!     non-whitespace control characters), or
//!   * it has the control-character profile of encrypted data decoded through a
//!     single-byte code page: at least [`MIN_DISTINCT_CONTROLS`] different
//!     non-whitespace control character values and at least one control
//!     character in [`MAX_CONTROL_GAP`] bytes.
//!
//! Plain text with stray control bytes, a UTF-8 BOM, UTF-16 text, Latin-1 text,
//! an empty file, and files that start with any other byte are read as source.
//!
//! Tab, line feed, form feed, carriage return and NUL do not count as control
//! characters: white space is plain, and NUL is what text in UTF-16 holds.
//!
//! `oxabl build` asks the opposite question. A compile of encrypted source
//! reports no `INCLUDE`, so a miss there gives a wrong key, and a false alarm
//! only costs a compile. It uses [`may_be_encrypted`]: any control byte, NUL
//! included, in the first block.

use std::fmt;
use std::io;
use std::path::Path;

/// The stable code of the diagnostic that reports an encrypted file.
pub const ENCRYPTED_CODE: &str = "SOURCE001";

/// How much of a file the detector reads.
pub const HEAD_LEN: usize = 512;

/// The leading format bytes of XCODE-encrypted files (DC1 and DC3).
const MAGIC: [u8; 2] = [0x11, 0x13];

/// Minimum non-text bytes in the body to classify a file by its non-text byte
/// ratio. Prevents a tiny file with one stray byte from matching.
const MIN_NON_TEXT_BYTES: usize = 4;

/// A body with at least one non-text byte in this many (20%) does not read as
/// plain text.
const NON_TEXT_DENOMINATOR: usize = 5;

/// Distinct non-whitespace control character values required by the
/// control-character profile.
const MIN_DISTINCT_CONTROLS: u32 = 6;

/// Maximum average bytes per control character for the control-character
/// profile.
const MAX_CONTROL_GAP: usize = 50;

const _: () = assert!(HEAD_LEN > 1);
const _: () = assert!(MIN_NON_TEXT_BYTES > 0);
const _: () = assert!(NON_TEXT_DENOMINATOR > 0);
const _: () = assert!(MIN_DISTINCT_CONTROLS > 0);
const _: () = assert!(MIN_DISTINCT_CONTROLS <= 64);
const _: () = assert!(MAX_CONTROL_GAP > 0);

/// Whether `head`, the first bytes of a file, are the start of encrypted
/// source, by the rules in the module documentation. Only the first
/// [`HEAD_LEN`] bytes are read. A file the rules do not name is plain.
pub fn looks_encrypted(head: &[u8]) -> bool {
    let head = &head[..head.len().min(HEAD_LEN)];
    let Some((&first, rest)) = head.split_first() else {
        return false;
    };
    if !MAGIC.contains(&first) {
        return false;
    }
    if rest.is_empty() {
        return false;
    }
    let body = scan_body(rest);
    assert!(body.non_text_bytes <= rest.len());
    assert!(body.control_chars <= rest.len());

    let has_non_text_ratio = body.non_text_bytes >= MIN_NON_TEXT_BYTES
        && body.non_text_bytes * NON_TEXT_DENOMINATOR >= rest.len();
    let has_control_profile = body.control_mask.count_ones() >= MIN_DISTINCT_CONTROLS
        && body.control_chars * MAX_CONTROL_GAP >= rest.len();
    has_non_text_ratio || has_control_profile
}

/// Whether `head` may be the start of encrypted source: a byte below `0x20`
/// other than tab, line feed, form feed and carriage return (NUL included) in
/// the first [`HEAD_LEN`] bytes. A superset of [`looks_encrypted`], for a caller
/// that must not miss one.
pub fn may_be_encrypted(head: &[u8]) -> bool {
    head[..head.len().min(HEAD_LEN)]
        .iter()
        .any(|&byte| byte < 0x20 && !matches!(byte, b'\t' | b'\n' | b'\r' | 0x0C))
}

/// Read the first [`HEAD_LEN`] bytes of the file at `path`.
pub fn read_head(path: &Path) -> io::Result<Vec<u8>> {
    use io::Read as _;
    let mut head = Vec::with_capacity(HEAD_LEN);
    std::fs::File::open(path)?
        .take(HEAD_LEN as u64)
        .read_to_end(&mut head)?;
    Ok(head)
}

/// The error a read returns for an encrypted file, as the payload of an
/// [`io::ErrorKind::InvalidData`] error. Test for it with [`is_encrypted`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncryptedSource;

impl fmt::Display for EncryptedSource {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("encrypted, not checked")
    }
}

impl std::error::Error for EncryptedSource {}

impl From<EncryptedSource> for io::Error {
    fn from(error: EncryptedSource) -> Self {
        io::Error::new(io::ErrorKind::InvalidData, error)
    }
}

/// The text of the finding for an include that is encrypted. The unit that
/// reaches it is not checked in full, and says so.
pub fn include_note(name: &str) -> String {
    format!(
        "include '{name}' is {EncryptedSource}: the unit is not fully checked and its findings are withheld"
    )
}

/// Whether `error` says that the file is encrypted.
pub fn is_encrypted(error: &io::Error) -> bool {
    error
        .get_ref()
        .is_some_and(|inner| inner.is::<EncryptedSource>())
}

struct BodyProfile {
    non_text_bytes: usize,
    control_chars: usize,
    control_mask: u64,
}

/// Scan the bytes after the leading XCODE format byte and count non-text bytes
/// and distinct non-whitespace control characters.
fn scan_body(rest: &[u8]) -> BodyProfile {
    assert!(!rest.is_empty());
    assert!(rest.len() < HEAD_LEN);
    let mut non_text_bytes = 0usize;
    let mut control_chars = 0usize;
    let mut control_mask = 0u64;

    for chunk in rest.utf8_chunks() {
        for ch in chunk.valid().chars() {
            if ch == '\u{FFFD}' {
                non_text_bytes += ch.len_utf8();
            } else if let Some(bit) = control_bit(ch) {
                non_text_bytes += ch.len_utf8();
                control_chars += 1;
                control_mask |= 1u64 << bit;
            }
        }
        non_text_bytes += chunk.invalid().len();
    }

    assert!(non_text_bytes <= rest.len());
    assert!(control_chars <= rest.len());
    BodyProfile {
        non_text_bytes,
        control_chars,
        control_mask,
    }
}

/// Unique bit position in a `u64` mask for a non-whitespace control character:
/// C0 (`0x01..=0x1F`, excluding whitespace) uses bits `1..=31`, DEL (`0x7F`)
/// uses bit `0` (free because NUL is excluded), and C1 (`0x80..=0x9F`) uses
/// bits `32..=63`.
fn control_bit(ch: char) -> Option<u32> {
    if matches!(ch, '\0' | '\t' | '\n' | '\r' | '\x0C') {
        return None;
    }
    let code = u32::from(ch);
    let bit = if code < 0x20 {
        code
    } else if code == 0x7F {
        0
    } else if (0x80..=0x9F).contains(&code) {
        32 + (code - 0x80)
    } else {
        return None;
    };
    assert!(bit < 64);
    Some(bit)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The 10 bytes the default key makes of a `/*****` banner; not a signature.
    const OLD_BANNER: [u8; 10] = [0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];

    /// Pseudo-random bytes, as encrypted text is.
    fn random(len: usize) -> Vec<u8> {
        let mut state = 0x9e37_79b9_7f4a_7c15_u64;
        (0..len)
            .map(|_| {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                (state >> 24).to_le_bytes()[0]
            })
            .collect()
    }

    /// A leading format byte, then random bytes: the shape of an encrypted file.
    fn encrypted_with(magic: u8, len: usize) -> Vec<u8> {
        let mut bytes = Vec::with_capacity(len);
        bytes.push(magic);
        bytes.extend(random(len - 1));
        bytes
    }

    #[test]
    fn the_magic_byte_and_random_bytes_are_encrypted() {
        for magic in MAGIC {
            for len in [25, 100, 200, 511, 512, 4096] {
                assert!(
                    looks_encrypted(&encrypted_with(magic, len)),
                    "magic {magic:#x} len {len}"
                );
            }
        }
    }

    #[test]
    fn a_short_encrypted_file_is_detected() {
        for magic in MAGIC {
            for len in [25, 30, 50, 90, 255] {
                for start in 0..20 {
                    let mut bytes = vec![magic];
                    bytes.extend(random(start * 97 + len - 1).into_iter().skip(start * 97));
                    assert!(
                        looks_encrypted(&bytes),
                        "magic {magic:#x} len {len} start {start}"
                    );
                }
            }
        }
    }

    #[test]
    fn a_file_with_the_magic_byte_and_plain_text_is_read_as_source() {
        let mut bytes = OLD_BANNER.to_vec();
        bytes.extend(b"MESSAGE 1.\n".repeat(30));
        assert!(!looks_encrypted(&bytes));
    }

    #[test]
    fn random_bytes_without_the_magic_byte_are_read_as_source() {
        for first in [0x00u8, 0x10, 0x12, 0x14, 0x41, 0x50, 0xFF] {
            let mut bytes = random(600);
            bytes[0] = first;
            assert!(!looks_encrypted(&bytes), "first {first:#x}");
        }
    }

    #[test]
    fn plain_source_is_not_encrypted() {
        assert!(!looks_encrypted(b"DEF VAR x AS INT.\r\n\tx = 1.\x0c\n"));
        assert!(!looks_encrypted("caf\u{e9} \u{4e2d}".as_bytes()));
        assert!(!looks_encrypted(b""));
    }

    #[test]
    fn plain_text_with_control_bytes_is_not_encrypted() {
        let escape = b"DEFINE VARIABLE x AS CHARACTER NO-UNDO.\nx = \"\x1bE\".\nPUT CONTROL x.\n";
        assert!(!looks_encrypted(escape));
        assert!(!looks_encrypted(b"MESSAGE 1.\x1a"));
        // A short include of printer codes: dense, but one value.
        let printer: Vec<u8> = (0..8)
            .flat_map(|i| {
                format!("&GLOBAL-DEFINE P{i} \"\x1b{}\"\n", char::from(65 + i)).into_bytes()
            })
            .collect();
        assert!(!looks_encrypted(&printer));
        // The magic byte, then plain text with repeated printer escapes.
        let mut marked = OLD_BANNER.to_vec();
        marked.extend(printer.iter().cycle().take(300));
        assert!(!looks_encrypted(&marked));
    }

    #[test]
    fn the_control_profile_needs_both_variety_and_density() {
        // Variety, but sparse in a full block.
        let mut sparse = OLD_BANNER.to_vec();
        sparse.resize(HEAD_LEN, b'a');
        for (at, value) in [1u8, 2, 3, 4, 5, 6, 8, 11].into_iter().enumerate() {
            sparse[20 + at * 50] = value;
        }
        assert!(!looks_encrypted(&sparse));
        for (at, value) in [1u8, 2, 3, 4, 5, 6, 8, 11].into_iter().enumerate() {
            sparse[21 + at * 50] = value;
            sparse[22 + at * 50] = value;
        }
        assert!(looks_encrypted(&sparse));

        // Above control-profile density (14%), below 20% non-text ratio, and too few values.
        let mut few = vec![0x13];
        few.extend(b"MESSAGE \"\x1b\x07\".\n".repeat(25));
        assert!(!looks_encrypted(&few));
    }

    #[test]
    fn utf_16_text_is_not_encrypted() {
        for (bom, wide) in [([0xFF, 0xFE], false), ([0xFE, 0xFF], true), ([0, 0], false)] {
            let mut bytes = bom.to_vec();
            for unit in "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n".encode_utf16() {
                bytes.extend(if wide {
                    unit.to_be_bytes()
                } else {
                    unit.to_le_bytes()
                });
            }
            assert!(!looks_encrypted(&bytes));
        }
        assert!(!looks_encrypted(&[0u8; 600]));
    }

    #[test]
    fn the_lenient_question_names_any_control_byte() {
        assert!(may_be_encrypted(b"MESSAGE \"\x1b\"."));
        assert!(may_be_encrypted(b"a\0b"));
        assert!(!may_be_encrypted(b"a\tb\r\n\x0c"));
        assert!(may_be_encrypted(&OLD_BANNER));
        let mut late = vec![b'a'; HEAD_LEN];
        late.push(0x07);
        assert!(!may_be_encrypted(&late));
    }

    #[test]
    fn control_bytes_after_the_first_block_are_not_read() {
        let mut bytes = OLD_BANNER.to_vec();
        bytes.resize(HEAD_LEN, b'a');
        bytes.extend(random(2000));
        assert!(!looks_encrypted(&bytes));
    }

    #[test]
    fn control_bit_maps_every_control_character_uniquely() {
        let mut used = 0u64;
        for code in 0u32..=0xFF {
            let ch = char::from_u32(code).unwrap();
            let expected_control = !matches!(ch, '\0' | '\t' | '\n' | '\r' | '\x0C')
                && (code < 0x20 || code == 0x7F || (0x80..=0x9F).contains(&code));
            match control_bit(ch) {
                Some(bit) => {
                    assert!(expected_control, "unexpected control {code:#x}");
                    assert_eq!(used & (1u64 << bit), 0, "duplicate bit {bit} for {code:#x}");
                    used |= 1u64 << bit;
                }
                None => assert!(!expected_control, "missed control {code:#x}"),
            }
        }
        assert_eq!(used.count_ones(), 60);
    }

    #[test]
    fn the_error_is_told_from_other_errors() {
        let error = io::Error::from(EncryptedSource);
        assert!(is_encrypted(&error));
        assert_eq!(error.to_string(), "encrypted, not checked");
        assert!(!is_encrypted(&io::Error::other("x")));
        assert!(!is_encrypted(&io::Error::from(io::ErrorKind::InvalidData)));
    }

    fn xcode_fixture_dir() -> std::path::PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/xcode")
    }

    #[test]
    fn every_real_xcode_fixture_is_detected() {
        let dir = xcode_fixture_dir();
        let keys = ["enc-default", "enc-alpha", "enc-k2-longer-key-123", "enc-Z"];
        let files = ["short.i", "main.p", "Sample.cls", "long.i"];

        for key in keys {
            for file in files {
                let path = dir.join(key).join(file);
                let raw = std::fs::read(&path).unwrap();
                assert!(looks_encrypted(&raw), "raw {key}/{file}");

                let lossy = String::from_utf8_lossy(&raw);
                assert!(looks_encrypted(lossy.as_bytes()), "utf8-lossy {key}/{file}");

                let mut v11 = raw.clone();
                v11[0] = 0x11;
                assert!(looks_encrypted(&v11), "0x11 raw {key}/{file}");
                let v11_lossy = String::from_utf8_lossy(&v11);
                assert!(
                    looks_encrypted(v11_lossy.as_bytes()),
                    "0x11 utf8-lossy {key}/{file}"
                );
            }
        }

        assert!(!looks_encrypted(
            &std::fs::read(dir.join("plain.i")).unwrap()
        ));
        for file in files {
            let plain = std::fs::read(dir.join("src").join(file)).unwrap();
            assert!(!looks_encrypted(&plain), "plain src/{file}");
        }
    }

    #[test]
    fn plain_text_near_misses_are_not_encrypted() {
        // Empty and single magic bytes.
        assert!(!looks_encrypted(b""));
        assert!(!looks_encrypted(&[0x11]));
        assert!(!looks_encrypted(&[0x13]));

        // UTF-8 BOM.
        let mut bom = vec![0xEF, 0xBB, 0xBF];
        bom.extend_from_slice(b"DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
        assert!(!looks_encrypted(&bom));

        // Latin-1 / Windows-1252 plain text, with and without a stray leading DC1/DC3.
        let latin1 = b"MESSAGE \"caf\xe9 r\xe9sum\xe9 na\xefve \xfcber\".\n";
        assert!(!looks_encrypted(latin1));
        for magic in MAGIC {
            let mut prefixed = vec![magic];
            prefixed.extend_from_slice(latin1);
            assert!(!looks_encrypted(&prefixed), "magic {magic:#x} + latin1");
        }

        // Plain UTF-8 (accented and CJK) with a stray leading DC1/DC3.
        let utf8 = "MESSAGE \"caf\u{e9} r\u{e9}sum\u{e9} \u{4e2d}\u{6587}\".\n".as_bytes();
        for magic in MAGIC {
            let mut prefixed = vec![magic];
            prefixed.extend_from_slice(utf8);
            assert!(!looks_encrypted(&prefixed), "magic {magic:#x} + utf8");
        }

        // Plain ASCII with a stray control byte and a leading DC1/DC3.
        for magic in MAGIC {
            let mut prefixed = vec![magic];
            prefixed.extend_from_slice(b"MESSAGE 1.\x1a");
            assert!(!looks_encrypted(&prefixed), "magic {magic:#x} + eof");
            let mut with_esc = vec![magic];
            with_esc.extend_from_slice(b"DEFINE VARIABLE x AS CHAR.\nx = \"\x1bE\".\n");
            assert!(!looks_encrypted(&with_esc), "magic {magic:#x} + esc");
        }

        // Short plain text after the old 10-byte banner is still plain text.
        let mut short_plain = OLD_BANNER.to_vec();
        short_plain.extend_from_slice(&b"MESSAGE 1.\n".repeat(10));
        assert!(!looks_encrypted(&short_plain));

        // UTF-16 LE starting with DC3 has NULs, not ciphertext.
        let mut utf16_dc3 = vec![0x13, 0x00];
        for unit in "MESSAGE 1.\n".encode_utf16() {
            utf16_dc3.extend(unit.to_le_bytes());
        }
        assert!(!looks_encrypted(&utf16_dc3));
    }
}
