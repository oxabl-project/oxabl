//! The CLI metadata of an assembly (ECMA-335 II.24): the metadata root, the
//! streams, the heaps and the `#~` tables stream with its row layout.

use std::borrow::Cow;

use crate::bytes::{Reader, slice_at, to_usize};
use crate::error::MetadataError;
use crate::schema::{self, Column, MAX_COLUMNS, TABLE_COUNT};

/// The `BSJB` signature that starts the metadata root.
const METADATA_SIGNATURE: u32 = 0x424A_5342;
/// The most streams a metadata root may declare. Real assemblies have five or
/// six.
pub const MAX_STREAMS: u16 = 32;
/// The longest stream name, with its null, that the reader accepts.
const MAX_STREAM_NAME_BYTES: usize = 32;
/// The longest version string in the metadata root.
const MAX_VERSION_BYTES: u32 = 256;
/// The most rows that one table may claim. ECMA-335 allows 2^24; a real
/// assembly has far fewer rows than this in any table.
pub const MAX_TABLE_ROWS: u32 = 1 << 22;
/// The longest name this reader returns from the `#Strings` heap.
pub const MAX_STRING_BYTES: usize = 4096;
/// The heap-size flag bits of the tables header.
const WIDE_STRINGS: u8 = 0x01;
const WIDE_GUIDS: u8 = 0x02;
const WIDE_BLOBS: u8 = 0x04;
const EXTRA_DATA: u8 = 0x40;

const _: () = assert!(MAX_TABLE_ROWS <= 1 << 24);
const _: () = assert!(MAX_COLUMNS == 9);

/// The streams of one assembly's metadata.
#[derive(Debug)]
pub struct Metadata<'a> {
    strings: &'a [u8],
    blobs: &'a [u8],
    tables: Tables<'a>,
}

#[derive(Clone, Copy, Default)]
struct StreamRange {
    offset: usize,
    size: usize,
}

impl<'a> Metadata<'a> {
    /// Parse the metadata root in `root`: the bytes from the `BSJB` signature
    /// to the end of the metadata, as the CLR header describes them.
    pub fn parse(root: &'a [u8]) -> Result<Self, MetadataError> {
        let mut reader = Reader::new(root);
        if reader.u32() != Some(METADATA_SIGNATURE) {
            return Err(MetadataError::BadMetadataSignature);
        }
        let truncated = MetadataError::Truncated("metadata root");
        reader.skip(8).ok_or(truncated.clone())?; // Versions and reserved.
        let version_len = reader.u32().ok_or(truncated.clone())?;
        if version_len > MAX_VERSION_BYTES {
            return Err(MetadataError::LimitExceeded("metadata version length"));
        }
        reader
            .skip(to_usize(version_len))
            .ok_or(truncated.clone())?;
        reader.skip(2).ok_or(truncated.clone())?; // Flags.
        let stream_count = reader.u16().ok_or(truncated)?;
        if stream_count > MAX_STREAMS {
            return Err(MetadataError::LimitExceeded("stream count"));
        }
        let mut tables = None;
        let mut strings = StreamRange::default();
        let mut blobs = StreamRange::default();
        for _ in 0..stream_count {
            let (name, range) = read_stream_header(&mut reader, root.len())?;
            match name {
                b"#~" => tables = Some(range),
                b"#Strings" => strings = range,
                b"#Blob" => blobs = range,
                // `#-` is the uncompressed form, which has pointer tables that
                // this reader does not follow. `#GUID` and `#US` carry nothing
                // the catalog needs.
                b"#-" => return Err(MetadataError::BadStreams("uncompressed #- stream")),
                _ => {}
            }
        }
        let tables = tables.ok_or(MetadataError::MissingStream("#~"))?;
        let slice = |range: StreamRange, what| {
            slice_at(root, range.offset, range.size).ok_or(MetadataError::BadStreams(what))
        };
        Ok(Metadata {
            strings: slice(strings, "#Strings is out of range")?,
            blobs: slice(blobs, "#Blob is out of range")?,
            tables: Tables::parse(slice(tables, "#~ is out of range")?)?,
        })
    }

    pub(crate) fn tables(&self) -> &Tables<'a> {
        &self.tables
    }

    /// The name at `index` in the `#Strings` heap. The empty string for index
    /// 0, and `None` for an index outside the heap or a name with no end.
    pub(crate) fn string(&self, index: u32) -> Option<Cow<'a, str>> {
        let start = to_usize(index);
        let tail = self.strings.get(start..)?;
        let end = tail.iter().position(|&byte| byte == 0)?;
        if end > MAX_STRING_BYTES {
            return None;
        }
        Some(String::from_utf8_lossy(tail.get(..end)?))
    }

    /// The blob at `index` in the `#Blob` heap: a compressed length, then the
    /// bytes. `None` when the length runs past the heap.
    pub(crate) fn blob(&self, index: u32) -> Option<&'a [u8]> {
        let mut reader = Reader::at(self.blobs, to_usize(index))?;
        let len = to_usize(reader.compressed()?);
        reader.take(len)
    }
}

fn read_stream_header<'a>(
    reader: &mut Reader<'a>,
    root_len: usize,
) -> Result<(&'a [u8], StreamRange), MetadataError> {
    let truncated = MetadataError::Truncated("stream header");
    let offset = reader.u32().ok_or(truncated.clone())?;
    let size = reader.u32().ok_or(truncated.clone())?;
    // The name is null-terminated and padded to four bytes.
    let tail = reader.rest();
    let probe = tail
        .get(..MAX_STREAM_NAME_BYTES.min(tail.len()))
        .unwrap_or(tail);
    let name_len = probe
        .iter()
        .position(|&byte| byte == 0)
        .ok_or(MetadataError::BadStreams("stream name is too long"))?;
    let name = probe.get(..name_len).ok_or(truncated.clone())?;
    if name.is_empty() {
        return Err(MetadataError::BadStreams("stream name is empty"));
    }
    reader
        .skip((name_len + 1).next_multiple_of(4))
        .ok_or(truncated)?;
    let start = to_usize(offset);
    let end = start
        .checked_add(to_usize(size))
        .ok_or(MetadataError::BadStreams("stream range overflows"))?;
    if end > root_len {
        return Err(MetadataError::BadStreams("stream is past the metadata"));
    }
    Ok((
        name,
        StreamRange {
            offset: start,
            size: to_usize(size),
        },
    ))
}

/// The location of one table's rows in the tables stream.
#[derive(Debug, Clone, Copy, Default)]
struct Layout {
    rows: u32,
    start: usize,
    row_bytes: usize,
    offsets: [u8; MAX_COLUMNS],
    widths: [u8; MAX_COLUMNS],
}

/// The decoded `#~` stream: a layout for each table, and the bytes.
#[derive(Debug)]
pub(crate) struct Tables<'a> {
    data: &'a [u8],
    layouts: [Layout; TABLE_COUNT],
}

impl<'a> Tables<'a> {
    fn parse(data: &'a [u8]) -> Result<Self, MetadataError> {
        let truncated = MetadataError::Truncated("tables header");
        let mut reader = Reader::new(data);
        reader.skip(6).ok_or(truncated.clone())?; // Reserved and version.
        let heap_sizes = reader.u8().ok_or(truncated.clone())?;
        reader.skip(1).ok_or(truncated.clone())?;
        let valid = reader.u64().ok_or(truncated.clone())?;
        reader.skip(8).ok_or(truncated.clone())?; // Sorted.
        let mut row_counts = [0u32; TABLE_COUNT];
        for id in 0..64u8 {
            if valid & (1u64 << id) == 0 {
                continue;
            }
            let slot = row_counts
                .get_mut(usize::from(id))
                .ok_or(MetadataError::UnsupportedTable(id))?;
            let rows = reader.u32().ok_or(truncated.clone())?;
            if rows > MAX_TABLE_ROWS {
                return Err(MetadataError::LimitExceeded("table row count"));
            }
            *slot = rows;
        }
        if heap_sizes & EXTRA_DATA != 0 {
            reader.skip(4).ok_or(truncated)?;
        }
        let wide = Wide {
            strings: heap_sizes & WIDE_STRINGS != 0,
            guids: heap_sizes & WIDE_GUIDS != 0,
            blobs: heap_sizes & WIDE_BLOBS != 0,
        };
        let layouts = lay_out(&row_counts, wide, reader.position(), data.len())?;
        Ok(Tables { data, layouts })
    }

    /// The number of rows of table `id`.
    pub(crate) fn rows(&self, id: u8) -> u32 {
        self.layouts
            .get(usize::from(id))
            .map_or(0, |layout| layout.rows)
    }

    /// Column `column` of row `row` (1-based, as the metadata numbers rows) of
    /// table `id`. `None` for a row or column outside the table.
    pub(crate) fn cell(&self, id: u8, row: u32, column: usize) -> Option<u32> {
        let layout = self.layouts.get(usize::from(id))?;
        if row == 0 || row > layout.rows || column >= MAX_COLUMNS {
            return None;
        }
        let width = usize::from(*layout.widths.get(column)?);
        if width == 0 {
            return None;
        }
        let row_start = layout
            .start
            .checked_add(to_usize(row - 1).checked_mul(layout.row_bytes)?)?;
        let at = row_start.checked_add(usize::from(*layout.offsets.get(column)?))?;
        Reader::at(self.data, at)?.uint(width)
    }
}

#[derive(Clone, Copy)]
struct Wide {
    strings: bool,
    guids: bool,
    blobs: bool,
}

/// Place every table: compute its column widths from the row counts, then its
/// start from the end of the table before. Fails when a table runs past the
/// stream, so a lying row count never reaches a read.
fn lay_out(
    row_counts: &[u32; TABLE_COUNT],
    wide: Wide,
    first_table: usize,
    stream_len: usize,
) -> Result<[Layout; TABLE_COUNT], MetadataError> {
    let mut layouts = [Layout::default(); TABLE_COUNT];
    let mut start = first_table;
    for (id, rows) in row_counts.iter().enumerate() {
        let table = u8::try_from(id).map_err(|_| MetadataError::UnsupportedTable(u8::MAX))?;
        let columns = schema::columns(table).ok_or(MetadataError::UnsupportedTable(table))?;
        let mut layout = Layout {
            rows: *rows,
            start,
            ..Layout::default()
        };
        let mut offset = 0usize;
        for (slot, column) in columns.iter().enumerate() {
            let width = column_width(*column, row_counts, wide);
            *layout
                .offsets
                .get_mut(slot)
                .ok_or(MetadataError::BadTables("too many columns"))? =
                u8::try_from(offset).map_err(|_| MetadataError::BadTables("row too wide"))?;
            *layout
                .widths
                .get_mut(slot)
                .ok_or(MetadataError::BadTables("too many columns"))? = width;
            offset += usize::from(width);
        }
        layout.row_bytes = offset;
        let table_bytes = to_usize(*rows)
            .checked_mul(offset)
            .ok_or(MetadataError::BadTables("table size overflows"))?;
        start = start
            .checked_add(table_bytes)
            .ok_or(MetadataError::BadTables("table size overflows"))?;
        if start > stream_len {
            return Err(MetadataError::Truncated("tables stream"));
        }
        if let Some(slot) = layouts.get_mut(id) {
            *slot = layout;
        }
    }
    Ok(layouts)
}

fn column_width(column: Column, row_counts: &[u32; TABLE_COUNT], wide: Wide) -> u8 {
    let rows = |table: u8| row_counts.get(usize::from(table)).copied().unwrap_or(0);
    match column {
        Column::Fixed(bytes) => bytes,
        Column::Str => heap_width(wide.strings),
        Column::Guid => heap_width(wide.guids),
        Column::Blob => heap_width(wide.blobs),
        Column::Index(table) => index_width(rows(table), 16),
        Column::Coded(kind) => {
            let largest = kind
                .tables()
                .iter()
                .filter(|&&table| usize::from(table) < TABLE_COUNT)
                .map(|&table| rows(table))
                .max()
                .unwrap_or(0);
            index_width(largest, 16 - kind.tag_bits())
        }
    }
}

fn heap_width(wide: bool) -> u8 {
    if wide { 4 } else { 2 }
}

/// Two bytes when every row number fits in `bits`, else four.
fn index_width(largest_row: u32, bits: u32) -> u8 {
    assert!(bits <= 16);
    if u64::from(largest_row) < 1u64 << bits {
        2
    } else {
        4
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn index_width_switches_at_the_bit_limit() {
        assert_eq!(index_width(0, 16), 2);
        assert_eq!(index_width(65_535, 16), 2);
        assert_eq!(index_width(65_536, 16), 4);
        // A two-bit tag leaves 14 bits for the row: 16383 rows fit, 16384 do not.
        assert_eq!(index_width(16_383, 14), 2);
        assert_eq!(index_width(16_384, 14), 4);
    }
}
