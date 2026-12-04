//! The validation of a blob: every check of `docs/design/builtin-data-layout.md`, "Validation".
//! `decode` reads untrusted bytes, as the schema codec does, and gives `None` for any blob that
//! fails a check. It never panics and never allocates: the passes read the columns in place,
//! after the header and the lengths prove that each read is in range.

mod columns;
mod refs;
mod rows;
mod types;

use super::format::{
    COLUMN_COUNT, COLUMNS, Column, ENTRY_BYTES, FORMAT_VERSION, GROUP_COUNT, Group, HEADER_BYTES,
    Len, MAGIC, MAX_BLOB_BYTES, NAME_HASH_FNV1A, load_is_within_bound,
};
use super::kinds::BlobSource;
use super::view::Catalog;

/// `Some(())` when `condition` holds: a check that fails ends the validation with `None`.
pub(super) fn ensure(condition: bool) -> Option<()> {
    condition.then_some(())
}

/// Every check: the structure, then the content of the columns.
pub(super) fn decode(bytes: &[u8]) -> Option<Catalog<'_>> {
    let catalog = decode_trusted(bytes)?;
    check_content(&catalog)?;
    Some(catalog)
}

/// The content passes: each id, order, flag and layout rule of the columns.
fn check_content(catalog: &Catalog<'_>) -> Option<()> {
    #[cfg(test)]
    CONTENT_PASSES.with(|runs| runs.set(runs.get() + 1));
    columns::check(catalog)?;
    refs::check(catalog)?;
    types::check(catalog)?;
    rows::check(catalog)
}

// The runs of the content passes on this thread, for the test that shows that the load of the
// shipped catalog runs none.
#[cfg(test)]
thread_local! {
    pub(super) static CONTENT_PASSES: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// The structure checks only: the header, the columns (position, size, overlap), the counts, the
/// lengths and the UTF-8 of the pools. The content of the columns is not read, so a reader of a
/// blob that fails a content check can panic on an index (the code has no `unsafe`, so it never
/// reads outside the blob). For bytes whose full [`decode`] a test proved.
pub(super) fn decode_trusted(bytes: &[u8]) -> Option<Catalog<'_>> {
    ensure(bytes.len() <= MAX_BLOB_BYTES)?;
    let header = Header::read(bytes)?;
    let cols = read_columns(bytes)?;
    let counts = read_counts(&cols)?;
    check_lengths(&cols, &counts)?;
    let names = std::str::from_utf8(cols[Column::MnamePool.index()]).ok()?;
    let strs = std::str::from_utf8(cols[Column::StrPool.index()]).ok()?;
    Some(Catalog {
        cols,
        counts,
        names,
        strs,
        version: header.version,
        source: header.source,
    })
}

struct Header {
    version: (u16, u16),
    source: BlobSource,
}

impl Header {
    fn read(bytes: &[u8]) -> Option<Header> {
        ensure(bytes.get(..MAGIC.len())? == MAGIC)?;
        ensure(read_u32(bytes, 8)? == FORMAT_VERSION)?;
        let major = u16::from_le_bytes(bytes.get(12..14)?.try_into().ok()?);
        let minor = u16::from_le_bytes(bytes.get(14..16)?.try_into().ok()?);
        let source = BlobSource::from_bits(read_u32(bytes, 16)?)?;
        ensure(read_u32(bytes, 20)? == NAME_HASH_FNV1A)?;
        ensure(usize::try_from(read_u32(bytes, 24)?).ok()? == COLUMN_COUNT)?;
        Some(Header {
            version: (major, minor),
            source,
        })
    }
}

fn read_u32(bytes: &[u8], offset: usize) -> Option<u32> {
    let end = offset.checked_add(4)?;
    Some(u32::from_le_bytes(bytes.get(offset..end)?.try_into().ok()?))
}

/// The slice of each column. An id that is unknown or twice, a column that is not aligned, that
/// leaves the blob, that overlaps another, or whose length is not a multiple of its width gives
/// `None`. The count of entries is in the header and is checked there: a missing id leaves a
/// column out, so the count would be short.
fn read_columns(bytes: &[u8]) -> Option<[&[u8]; COLUMN_COUNT]> {
    let data_start = HEADER_BYTES + COLUMN_COUNT * ENTRY_BYTES;
    let mut cols: [&[u8]; COLUMN_COUNT] = [&[]; COLUMN_COUNT];
    let mut seen = [false; COLUMN_COUNT];
    let mut spans = [(0usize, 0usize); COLUMN_COUNT];
    for entry in 0..COLUMN_COUNT {
        let at = HEADER_BYTES + entry * ENTRY_BYTES;
        let column = Column::from_id(read_u32(bytes, at)?)?;
        ensure(!seen[column.index()])?;
        seen[column.index()] = true;
        let offset = usize::try_from(read_u32(bytes, at + 4)?).ok()?;
        let len = usize::try_from(read_u32(bytes, at + 8)?).ok()?;
        ensure(offset % 4 == 0)?;
        ensure(offset >= data_start)?;
        ensure(len % column.width() == 0)?;
        cols[column.index()] = bytes.get(offset..offset.checked_add(len)?)?;
        spans[column.index()] = (offset, offset + len);
    }
    ensure(no_overlap(&spans))?;
    Some(cols)
}

/// No two columns share a byte. Columns of length 0 share nothing.
fn no_overlap(spans: &[(usize, usize); COLUMN_COUNT]) -> bool {
    for (first, a) in spans.iter().enumerate() {
        for b in &spans[first + 1..] {
            let empty = a.0 == a.1 || b.0 == b.1;
            if !empty && a.0 < b.1 && b.0 < a.1 {
                return false;
            }
        }
    }
    true
}

/// The count of each group, from the columns that give it, and its bound.
fn read_counts(cols: &[&[u8]; COLUMN_COUNT]) -> Option<[u32; GROUP_COUNT]> {
    let mut counts = [0u32; GROUP_COUNT];
    for column in COLUMNS {
        let entries = u32::try_from(cols[column.index()].len() / column.width()).ok()?;
        let (group, count) = match column.len_rule() {
            Len::Defines(group) => (group, entries),
            Len::DefinesPlusOne(group) => (group, entries.checked_sub(1)?),
            _ => continue,
        };
        ensure(count <= group.max())?;
        counts[group.index()] = count;
    }
    Some(counts)
}

/// The length of each other column follows from the counts.
fn check_lengths(cols: &[&[u8]; COLUMN_COUNT], counts: &[u32; GROUP_COUNT]) -> Option<()> {
    for column in COLUMNS {
        let entries = u32::try_from(cols[column.index()].len() / column.width()).ok()?;
        let expected = match column.len_rule() {
            Len::Of(group) => counts[group.index()],
            Len::OfPlusOne(group) => counts[group.index()] + 1,
            Len::Fixed(count) => count,
            Len::Slots => {
                ensure(entries.is_power_of_two())?;
                ensure(load_is_within_bound(entries, counts[Group::Names.index()]))?;
                entries
            }
            Len::Defines(_) | Len::DefinesPlusOne(_) | Len::Bytes => entries,
        };
        ensure(entries == expected)?;
    }
    Some(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtin::format::{MAX_COUNT, MAX_SURFACE_ENTRIES};

    /// The columns that give a count, with one start entry each and no row.
    fn empty_counts(zeros: &[u8]) -> [&[u8]; COLUMN_COUNT] {
        let mut cols: [&[u8]; COLUMN_COUNT] = [&[]; COLUMN_COUNT];
        for column in COLUMNS {
            if matches!(column.len_rule(), Len::DefinesPlusOne(_)) {
                cols[column.index()] = &zeros[..column.width()];
            }
        }
        cols
    }

    #[test]
    fn a_count_over_its_bound_is_refused() {
        let zeros = vec![0u8; 2 * (MAX_SURFACE_ENTRIES as usize + 1)];
        let mut cols = empty_counts(&zeros);
        assert!(read_counts(&cols).is_some(), "the control: no rows");
        let at_bound = 2 * MAX_COUNT as usize;
        cols[Column::TypeName.index()] = &zeros[..at_bound];
        assert!(read_counts(&cols).is_some(), "the most that a kind holds");
        cols[Column::TypeName.index()] = &zeros[..at_bound + 2];
        assert!(read_counts(&cols).is_none(), "one more");
        cols[Column::TypeName.index()] = &[];
        cols[Column::SurfaceName.index()] = &zeros[..2 * MAX_SURFACE_ENTRIES as usize];
        assert!(
            read_counts(&cols).is_some(),
            "the most that the surfaces hold"
        );
        cols[Column::SurfaceName.index()] = &zeros[..2 * (MAX_SURFACE_ENTRIES as usize + 1)];
        assert!(read_counts(&cols).is_none(), "one more");
    }
}
