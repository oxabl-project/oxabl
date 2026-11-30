//! Reads one file from a zip archive: the `oxabl.exe` of the Windows asset.
//!
//! It takes the central directory as the truth (a writer that streams puts the
//! sizes after the data), knows the methods "stored" and "deflate" only, and
//! refuses encryption, zip64, a duplicate name and a CRC that differs. The
//! archive is the release asset, checked against its SHA-256 before this runs;
//! the checks here keep a damaged or odd archive from reading outside itself.

const EOCD_SIGNATURE: u32 = 0x0605_4b50;
const EOCD_LEN: usize = 22;
const CENTRAL_SIGNATURE: u32 = 0x0201_4b50;
const CENTRAL_LEN: usize = 46;
const LOCAL_SIGNATURE: u32 = 0x0403_4b50;
const LOCAL_LEN: usize = 30;
const MAX_COMMENT: usize = 0xFFFF;
const STORED: u16 = 0;
const DEFLATED: u16 = 8;
const ENCRYPTED: u16 = 1;

fn u16_at(bytes: &[u8], offset: usize) -> Option<u16> {
    let field = bytes.get(offset..offset.checked_add(2)?)?;
    Some(u16::from_le_bytes([field[0], field[1]]))
}

fn u32_at(bytes: &[u8], offset: usize) -> Option<u32> {
    let field = bytes.get(offset..offset.checked_add(4)?)?;
    Some(u32::from_le_bytes([field[0], field[1], field[2], field[3]]))
}

/// Where the end-of-central-directory record is: the last signature whose
/// comment length reaches exactly the end of the archive.
fn find_end(archive: &[u8]) -> Option<usize> {
    let last = archive.len().checked_sub(EOCD_LEN)?;
    let first = last.saturating_sub(MAX_COMMENT);
    (first..=last).rev().find(|&at| {
        u32_at(archive, at) == Some(EOCD_SIGNATURE)
            && u16_at(archive, at + 20)
                .is_some_and(|comment| at + EOCD_LEN + comment as usize == archive.len())
    })
}

/// What the central directory says about one file.
struct Entry {
    flags: u16,
    method: u16,
    crc: u32,
    compressed: usize,
    size: usize,
    local: usize,
}

/// The entry called `name` in the central directory, or why there is none.
fn find_entry(archive: &[u8], name: &str) -> Result<Entry, String> {
    let damaged = || "the zip archive is damaged".to_string();
    let end = find_end(archive).ok_or_else(|| "the download is not a zip archive".to_string())?;
    let disk = u16_at(archive, end + 4).ok_or_else(damaged)?;
    let directory_disk = u16_at(archive, end + 6).ok_or_else(damaged)?;
    let on_disk = u16_at(archive, end + 8).ok_or_else(damaged)?;
    let count = u16_at(archive, end + 10).ok_or_else(damaged)?;
    let offset = u32_at(archive, end + 16).ok_or_else(damaged)?;
    if disk != 0 || directory_disk != 0 || on_disk != count {
        return Err("a zip archive in several parts is not supported".into());
    }
    if count == 0xFFFF || offset == 0xFFFF_FFFF {
        return Err("a zip64 archive is not supported".into());
    }
    let mut at = offset as usize;
    let mut found = None;
    for _ in 0..count {
        if u32_at(archive, at) != Some(CENTRAL_SIGNATURE) {
            return Err(damaged());
        }
        let field = |n: usize| u16_at(archive, at + n).map(usize::from).ok_or_else(damaged);
        let (name_len, extra_len, comment_len) = (field(28)?, field(30)?, field(32)?);
        let name_at = at + CENTRAL_LEN;
        let this = archive
            .get(name_at..name_at + name_len)
            .ok_or_else(damaged)?;
        if this == name.as_bytes() {
            if found.is_some() {
                return Err(format!("the zip archive holds {name} twice"));
            }
            let long = |n: usize| u32_at(archive, at + n).ok_or_else(damaged);
            found = Some(Entry {
                flags: u16_at(archive, at + 8).ok_or_else(damaged)?,
                method: u16_at(archive, at + 10).ok_or_else(damaged)?,
                crc: long(16)?,
                compressed: long(20)? as usize,
                size: long(24)? as usize,
                local: long(42)? as usize,
            });
        }
        at = name_at + name_len + extra_len + comment_len;
    }
    found.ok_or_else(|| format!("the zip archive holds no {name}"))
}

/// The bytes of the file `name`, at most `limit` of them.
pub fn read(archive: &[u8], name: &str, limit: usize) -> Result<Vec<u8>, String> {
    let entry = find_entry(archive, name)?;
    let damaged = || "the zip archive is damaged".to_string();
    if entry.flags & ENCRYPTED != 0 {
        return Err(format!("{name} in the zip archive is encrypted"));
    }
    if entry.compressed == 0xFFFF_FFFF || entry.size == 0xFFFF_FFFF {
        return Err("a zip64 archive is not supported".into());
    }
    if entry.size > limit {
        return Err(format!("{name} in the zip archive is too large"));
    }
    if u32_at(archive, entry.local) != Some(LOCAL_SIGNATURE) {
        return Err(damaged());
    }
    let name_len = u16_at(archive, entry.local + 26).ok_or_else(damaged)? as usize;
    let extra_len = u16_at(archive, entry.local + 28).ok_or_else(damaged)? as usize;
    let start = entry.local + LOCAL_LEN + name_len + extra_len;
    let packed = archive
        .get(start..start.checked_add(entry.compressed).ok_or_else(damaged)?)
        .ok_or_else(damaged)?;
    let body = match entry.method {
        STORED if entry.compressed == entry.size => packed.to_vec(),
        DEFLATED => inflate(packed, entry.size)?,
        STORED => return Err(damaged()),
        other => {
            return Err(format!(
                "{name} uses the zip method {other}, which is not supported"
            ));
        }
    };
    if body.len() != entry.size || crc32fast::hash(&body) != entry.crc {
        return Err(format!(
            "{name} in the zip archive does not match its checksum"
        ));
    }
    Ok(body)
}

/// Inflates `packed`, reading at most one byte more than `size`, so that a
/// stream that says less than it holds is caught and not followed.
fn inflate(packed: &[u8], size: usize) -> Result<Vec<u8>, String> {
    use std::io::Read;
    let mut body = Vec::with_capacity(size);
    flate2::read::DeflateDecoder::new(packed)
        .take(size as u64 + 1)
        .read_to_end(&mut body)
        .map_err(|e| format!("the zip archive does not inflate: {e}"))?;
    Ok(body)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::self_update::zip_writer::{DEFLATED, Member, STORED, build as build_zip};

    fn build(entries: &[(&str, &[u8], u16)]) -> Vec<u8> {
        let members: Vec<Member<'_>> = entries
            .iter()
            .map(|(name, body, method)| Member::new(name, body, *method))
            .collect();
        build_zip(&members)
    }

    const BODY: &[u8] = b"MZ pretend executable, repeated: abcabcabcabcabcabcabcabcabcabc";

    #[test]
    fn a_stored_and_a_deflated_entry_read_back() {
        for method in [STORED, DEFLATED] {
            let archive = build(&[("a.txt", b"other", method), ("oxabl.exe", BODY, method)]);
            assert_eq!(
                read(&archive, "oxabl.exe", 1 << 20).unwrap(),
                BODY,
                "{method}"
            );
            assert_eq!(
                read(&archive, "a.txt", 1 << 20).unwrap(),
                b"other",
                "{method}"
            );
        }
    }

    #[test]
    fn only_the_exact_name_matches() {
        for name in ["bin/oxabl.exe", "oxabl", "OXABL.EXE", "oxabl.exe/"] {
            let archive = build(&[(name, BODY, STORED)]);
            let error = read(&archive, "oxabl.exe", 1 << 20).unwrap_err();
            assert!(error.contains("holds no oxabl.exe"), "{name}: {error}");
        }
    }

    #[test]
    fn a_name_that_occurs_twice_is_refused() {
        let archive = build(&[("oxabl.exe", BODY, STORED), ("oxabl.exe", b"evil", STORED)]);
        assert!(
            read(&archive, "oxabl.exe", 1 << 20)
                .unwrap_err()
                .contains("twice")
        );
    }

    #[test]
    fn a_flipped_byte_fails_the_crc() {
        let mut archive = build(&[("oxabl.exe", BODY, STORED)]);
        let at = archive.windows(BODY.len()).position(|w| w == BODY).unwrap();
        archive[at + 3] ^= 1;
        assert!(
            read(&archive, "oxabl.exe", 1 << 20)
                .unwrap_err()
                .contains("checksum")
        );
    }

    #[test]
    fn an_entry_over_the_limit_is_refused_before_it_is_read() {
        let archive = build(&[("oxabl.exe", BODY, DEFLATED)]);
        let error = read(&archive, "oxabl.exe", BODY.len() - 1).unwrap_err();
        assert!(error.contains("too large"), "{error}");
    }

    #[test]
    fn a_size_that_understates_the_stream_is_refused() {
        // The central directory says 8 bytes; the deflate stream holds more.
        let mut archive = build(&[("oxabl.exe", BODY, DEFLATED)]);
        let central = archive
            .windows(4)
            .position(|w| w == CENTRAL_SIGNATURE.to_le_bytes())
            .unwrap();
        archive[central + 24..central + 28].copy_from_slice(&8u32.to_le_bytes());
        assert!(read(&archive, "oxabl.exe", 1 << 20).is_err());
    }

    #[test]
    fn a_truncated_or_foreign_download_is_refused_not_followed() {
        let archive = build(&[("oxabl.exe", BODY, DEFLATED)]);
        for cut in 0..archive.len() {
            assert!(
                read(&archive[..cut], "oxabl.exe", 1 << 20).is_err(),
                "{cut}"
            );
        }
        assert!(read(b"#!/bin/sh\necho oxabl\n", "oxabl.exe", 1 << 20).is_err());
        assert!(read(&[], "oxabl.exe", 1 << 20).is_err());
    }

    #[test]
    fn an_entry_that_points_past_the_archive_is_refused() {
        let mut archive = build(&[("oxabl.exe", BODY, STORED)]);
        let central = archive
            .windows(4)
            .position(|w| w == CENTRAL_SIGNATURE.to_le_bytes())
            .unwrap();
        archive[central + 42..central + 46].copy_from_slice(&0x00FF_FFF0u32.to_le_bytes());
        assert!(read(&archive, "oxabl.exe", 1 << 20).is_err());
    }
}
