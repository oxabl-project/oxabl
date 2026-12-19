//! The index of the local cache: the key, the bytes and the last use of each entry, in one
//! file, so that eviction reads it and does not walk `entries/`.
//!
//! The file is a header and fixed-size rows. A store or a hit appends rows under the cache
//! lock, and a later row of a key replaces the earlier one, so a write costs the rows of its
//! batch. Eviction reads the rows, keeps the last row of each key, and writes the file again
//! with one row for each entry that is left. The index is a hint about `entries/`, never the
//! truth: any row, or the header, that does not check, or a file of a wrong size, makes
//! [`load`] answer `None`, and the caller builds the index again from the manifests.
//!
//! Every function here needs the lock, and takes its [`Guard`] as proof.

use std::fs::{File, OpenOptions};
use std::io::{self, BufReader, BufWriter, Read, Seek, SeekFrom, Write};

use rustc_hash::FxHashMap;

use super::super::seam::CompileKey;
use super::layout::Layout;
use super::lock::Guard;
use super::replace::replace;

const MAGIC: [u8; 8] = *b"OXLIDX01";

/// The header: the magic, the rows of the file when it was written whole, the evictions
/// since the index was built from the manifests, the rows of the file now, and the check of
/// the 32 bytes before it. An append writes its rows and then the header, so a crash between
/// the two, and a file that lost its tail, show as a file that does not hold the rows its
/// header counts.
const HEADER: usize = 40;

/// A row: the key, the bytes of the entry, the last use in nanoseconds since the epoch, and
/// the check of the 48 bytes before it.
const ROW: usize = 56;

/// A file of more rows than this is not read; the index is built again. It is about 940 MB
/// of rows, and 13 times the entries of the default limit at 16 KB a set.
const MAX_ROWS: u64 = 1 << 24;

/// An append that brings the file to more than twice the rows of its last whole write plus
/// this many writes it whole again.
const SLACK_ROWS: u64 = 4096;

/// The `bytes` of a row that says its entry is gone.
const GONE: u64 = u64::MAX;

const READ_BUFFER: usize = 1 << 20;

/// The most entries that the map of a load holds before it has read a row. A header can
/// declare [`MAX_ROWS`], and the map grows as the rows read prove it needs the room.
const FIRST_ENTRIES: usize = 1 << 16;

fn first_capacity(rows: u64) -> usize {
    usize::try_from(rows).map_or(FIRST_ENTRIES, |rows| rows.min(FIRST_ENTRIES))
}

/// What the index knows about one entry.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Row {
    pub key: CompileKey,
    pub bytes: u64,
    /// Nanoseconds since the epoch.
    pub used: u64,
}

impl Row {
    /// The row that says `key` is gone.
    pub fn gone(key: CompileKey) -> Row {
        Row {
            key,
            bytes: GONE,
            used: 0,
        }
    }
}

/// The rows of a valid index, one for each entry, and the evictions since it was built from
/// the manifests.
pub struct Loaded {
    pub rows: Vec<Row>,
    pub since_rebuild: u64,
}

/// A hash that tells a torn or zeroed block from a written one. It does not authenticate:
/// every process of the user may write the cache.
fn check(bytes: &[u8]) -> u64 {
    let mut state: u64 = 0x9E37_79B9_7F4A_7C15;
    for chunk in bytes.chunks(8) {
        let mut word = [0u8; 8];
        word[..chunk.len()].copy_from_slice(chunk);
        state =
            (state.rotate_left(5) ^ u64::from_le_bytes(word)).wrapping_mul(0x517C_C1B7_2722_0A95);
    }
    state
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Header {
    /// The rows of the file when it was written whole.
    compacted: u64,
    /// The evictions since the index was built from the manifests.
    since_rebuild: u64,
    /// The rows of the file.
    rows: u64,
}

fn word(bytes: &[u8], at: usize) -> u64 {
    let mut out = [0u8; 8];
    out.copy_from_slice(&bytes[at..at + 8]);
    u64::from_le_bytes(out)
}

fn encode_header(header: Header) -> [u8; HEADER] {
    let mut out = [0u8; HEADER];
    out[..8].copy_from_slice(&MAGIC);
    out[8..16].copy_from_slice(&header.compacted.to_le_bytes());
    out[16..24].copy_from_slice(&header.since_rebuild.to_le_bytes());
    out[24..32].copy_from_slice(&header.rows.to_le_bytes());
    let sum = check(&out[..32]);
    out[32..].copy_from_slice(&sum.to_le_bytes());
    out
}

fn decode_header(bytes: &[u8; HEADER]) -> Option<Header> {
    if bytes[..8] != MAGIC || check(&bytes[..32]).to_le_bytes() != bytes[32..] {
        return None;
    }
    Some(Header {
        compacted: word(bytes, 8),
        since_rebuild: word(bytes, 16),
        rows: word(bytes, 24),
    })
}

fn encode_row(row: &Row, out: &mut Vec<u8>) {
    let mut bytes = [0u8; ROW];
    bytes[..32].copy_from_slice(&row.key.0);
    bytes[32..40].copy_from_slice(&row.bytes.to_le_bytes());
    bytes[40..48].copy_from_slice(&row.used.to_le_bytes());
    let sum = check(&bytes[..48]);
    bytes[48..].copy_from_slice(&sum.to_le_bytes());
    out.extend_from_slice(&bytes);
}

fn decode_row(bytes: &[u8; ROW]) -> Option<Row> {
    if check(&bytes[..48]).to_le_bytes() != bytes[48..] {
        return None;
    }
    let mut key = [0u8; 32];
    key.copy_from_slice(&bytes[..32]);
    Some(Row {
        key: CompileKey(key),
        bytes: word(bytes, 32),
        used: word(bytes, 40),
    })
}

/// The rows a file of `length` bytes holds, or `None` for a length that is no header and
/// whole rows, or holds more than [`MAX_ROWS`].
fn rows_in(length: u64) -> Option<u64> {
    let body = length.checked_sub(HEADER as u64)?;
    let rows = body / ROW as u64;
    (body % ROW as u64 == 0 && rows <= MAX_ROWS).then_some(rows)
}

/// Reads the index and keeps the last row of each key. `None` when the file is missing or
/// anything in it does not check.
pub fn load(_guard: &Guard, layout: &Layout) -> Option<Loaded> {
    let file = File::open(layout.index()).ok()?;
    let rows = rows_in(file.metadata().ok()?.len())?;
    let mut reader = BufReader::with_capacity(READ_BUFFER, file);
    let mut header = [0u8; HEADER];
    reader.read_exact(&mut header).ok()?;
    let header = decode_header(&header).filter(|header| header.rows == rows)?;
    let mut latest: FxHashMap<[u8; 32], (u64, u64)> =
        FxHashMap::with_capacity_and_hasher(first_capacity(rows), Default::default());
    let mut bytes = [0u8; ROW];
    for _ in 0..rows {
        reader.read_exact(&mut bytes).ok()?;
        let row = decode_row(&bytes)?;
        match row.bytes {
            GONE => latest.remove(&row.key.0),
            _ => latest.insert(row.key.0, (row.bytes, row.used)),
        };
    }
    let rows = latest
        .into_iter()
        .map(|(key, (bytes, used))| Row {
            key: CompileKey(key),
            bytes,
            used,
        })
        .collect();
    Some(Loaded {
        rows,
        since_rebuild: header.since_rebuild,
    })
}

fn write_rows(path: &std::path::Path, rows: &[Row], since_rebuild: u64) -> io::Result<()> {
    let mut out = BufWriter::with_capacity(READ_BUFFER, File::create(path)?);
    let count = u64::try_from(rows.len()).unwrap_or(u64::MAX);
    out.write_all(&encode_header(Header {
        compacted: count,
        since_rebuild,
        rows: count,
    }))?;
    let mut bytes = Vec::with_capacity(ROW);
    for row in rows {
        bytes.clear();
        encode_row(row, &mut bytes);
        out.write_all(&bytes)?;
    }
    out.flush()
}

/// Writes the index with one row for each of `rows`, through a temporary file and a rename,
/// so that a crash leaves the old file or the new one. `rows` hold no gone row. Returns
/// whether the index was written.
pub fn write(_guard: &Guard, layout: &Layout, rows: &[Row], since_rebuild: u64) -> bool {
    assert!(rows.iter().all(|row| row.bytes != GONE));
    replace(layout, &layout.index(), "index", |temp| {
        write_rows(temp, rows, since_rebuild)
    })
}

/// What an append found.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Appended {
    /// The index is missing or does not check: the rows were not written.
    Unusable,
    /// The rows were written.
    Done {
        /// The file has grown past what a whole write would hold: write it whole.
        compact: bool,
    },
}

/// Adds `rows` to the end of the index, and then writes the header again with the new count.
/// A missing index is not made: it would hold only these rows, and read as complete.
pub fn append(_guard: &Guard, layout: &Layout, rows: &[Row]) -> Appended {
    let Ok(mut file) = OpenOptions::new()
        .read(true)
        .write(true)
        .open(layout.index())
    else {
        return Appended::Unusable;
    };
    let mut bytes = [0u8; HEADER];
    let header = file
        .read_exact(&mut bytes)
        .ok()
        .and_then(|()| decode_header(&bytes));
    let Some(header) = header else {
        return Appended::Unusable;
    };
    let length = file.metadata().map_or(0, |meta| meta.len());
    if rows_in(length) != Some(header.rows) {
        return Appended::Unusable;
    }
    let mut added = Vec::with_capacity(rows.len() * ROW);
    for row in rows {
        encode_row(row, &mut added);
    }
    let count = header
        .rows
        .saturating_add(u64::try_from(rows.len()).unwrap_or(u64::MAX));
    let written = file
        .seek(SeekFrom::End(0))
        .and_then(|_| file.write_all(&added))
        .and_then(|()| file.seek(SeekFrom::Start(0)))
        .and_then(|_| {
            file.write_all(&encode_header(Header {
                rows: count,
                ..header
            }))
        });
    if written.is_err() {
        return Appended::Unusable;
    }
    let whole = header
        .compacted
        .saturating_add(SLACK_ROWS)
        .saturating_mul(2);
    Appended::Done {
        compact: count > whole,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(n: u8, bytes: u64, used: u64) -> Row {
        Row {
            key: CompileKey([n; 32]),
            bytes,
            used,
        }
    }

    #[test]
    fn a_row_and_the_header_read_back() {
        let mut bytes = Vec::new();
        encode_row(&row(7, 11, 13), &mut bytes);
        let bytes: [u8; ROW] = bytes.try_into().unwrap();
        assert_eq!(decode_row(&bytes), Some(row(7, 11, 13)));
        let header = Header {
            compacted: 5,
            since_rebuild: 6,
            rows: 7,
        };
        assert_eq!(decode_header(&encode_header(header)), Some(header));
    }

    #[test]
    fn a_zeroed_block_and_a_flipped_bit_do_not_check() {
        assert_eq!(decode_row(&[0u8; ROW]), None);
        assert_eq!(decode_header(&[0u8; HEADER]), None);
        let mut bytes = Vec::new();
        encode_row(&row(7, 11, 13), &mut bytes);
        for at in 0..ROW * 8 {
            let mut flipped: [u8; ROW] = bytes.clone().try_into().unwrap();
            flipped[at / 8] ^= 1 << (at % 8);
            assert_eq!(decode_row(&flipped), None, "bit {at} of a row");
        }
        let header = encode_header(Header {
            compacted: 5,
            since_rebuild: 6,
            rows: 7,
        });
        for at in 0..HEADER * 8 {
            let mut flipped = header;
            flipped[at / 8] ^= 1 << (at % 8);
            assert_eq!(decode_header(&flipped), None, "bit {at} of the header");
        }
    }

    #[test]
    fn a_length_that_is_not_whole_rows_is_refused() {
        assert_eq!(rows_in(HEADER as u64), Some(0));
        assert_eq!(rows_in((HEADER + 3 * ROW) as u64), Some(3));
        assert_eq!(rows_in((HEADER + 3 * ROW + 1) as u64), None);
        assert_eq!(rows_in(HEADER as u64 - 1), None);
        assert_eq!(rows_in(HEADER as u64 + (MAX_ROWS + 1) * ROW as u64), None);
    }

    #[test]
    fn the_map_of_a_load_is_not_sized_by_the_declared_rows() {
        assert_eq!(first_capacity(0), 0);
        assert_eq!(first_capacity(10), 10);
        assert_eq!(first_capacity(MAX_ROWS), FIRST_ENTRIES);
    }
}
