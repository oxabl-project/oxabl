//! A written blob that a test can damage: read and write one entry of a column, or one field
//! of the header table.

use oxabl_semantic::builtin::format::{Column, ENTRY_BYTES, HEADER_BYTES};
use oxabl_semantic::builtin::name_bucket;

#[derive(Clone)]
pub struct Blob(pub Vec<u8>);

/// A field of an entry of the header table.
#[derive(Clone, Copy)]
pub enum Field {
    Offset = 4,
    Len = 8,
}

impl Blob {
    fn entry(column: Column, field: Field) -> usize {
        HEADER_BYTES + column.index() * ENTRY_BYTES + field as usize
    }

    pub fn word(&self, at: usize) -> u32 {
        u32::from_le_bytes(self.0[at..at + 4].try_into().expect("four bytes"))
    }

    pub fn set_word(&mut self, at: usize, value: u32) {
        self.0[at..at + 4].copy_from_slice(&value.to_le_bytes());
    }

    pub fn field(&self, column: Column, field: Field) -> u32 {
        self.word(Self::entry(column, field))
    }

    pub fn set_field(&mut self, column: Column, field: Field, value: u32) {
        self.set_word(Self::entry(column, field), value);
    }

    /// The first byte of the column, and its length in bytes.
    pub fn span(&self, column: Column) -> (usize, usize) {
        (
            self.field(column, Field::Offset) as usize,
            self.field(column, Field::Len) as usize,
        )
    }

    pub fn entries(&self, column: Column) -> usize {
        self.span(column).1 / column.width()
    }

    /// The position in the blob of byte `byte` of entry `index` of a column: the bytes of an
    /// entry are together, or in planes for a planar column.
    fn byte_at(&self, column: Column, index: usize, byte: usize) -> usize {
        let (offset, len) = self.span(column);
        assert!(
            (index + 1) * column.width() <= len,
            "{column:?}[{index}] is in the column"
        );
        if column.is_planar() {
            offset + byte * (len / column.width()) + index
        } else {
            offset + index * column.width() + byte
        }
    }

    /// An entry of a column of any width, as a number.
    pub fn get(&self, column: Column, index: usize) -> u64 {
        let mut bytes = [0u8; 8];
        for (byte, out) in bytes.iter_mut().enumerate().take(column.width()) {
            *out = self.0[self.byte_at(column, index, byte)];
        }
        u64::from_le_bytes(bytes)
    }

    pub fn set(&mut self, column: Column, index: usize, value: u64) {
        let bytes = value.to_le_bytes();
        for (byte, value) in bytes.iter().enumerate().take(column.width()) {
            let at = self.byte_at(column, index, byte);
            self.0[at] = *value;
        }
    }

    /// An entry of a column of ids as an index.
    pub fn idx(&self, column: Column, index: usize) -> usize {
        usize::try_from(self.get(column, index)).expect("an index")
    }

    /// Move a column to the end of the blob, with room for `extra` more entries (zero).
    pub fn grow(&mut self, column: Column, extra: usize) {
        let (offset, len) = self.span(column);
        let data = self.0[offset..offset + len].to_vec();
        while !self.0.len().is_multiple_of(4) {
            self.0.push(0);
        }
        let at = u32::try_from(self.0.len()).expect("an offset");
        self.0.extend_from_slice(&data);
        self.0.resize(self.0.len() + extra * column.width(), 0);
        while !self.0.len().is_multiple_of(4) {
            self.0.push(0);
        }
        self.set_field(column, Field::Offset, at);
        let grown = u32::try_from(len + extra * column.width()).expect("a length");
        self.set_field(column, Field::Len, grown);
    }

    /// Add one entry at the end of the last list of an entry column, and count it in the last
    /// entry of its start column.
    pub fn push_to_last_list(&mut self, starts: Column, entries: Column, value: u64) {
        let at = self.entries(entries);
        self.grow(entries, 1);
        self.set(entries, at, value);
        let last = self.entries(starts) - 1;
        let end = self.get(starts, last);
        self.set(starts, last, end + 1);
    }

    /// The text of each member name.
    pub fn member_names(&self) -> Vec<String> {
        let (pool, _) = self.span(Column::MnamePool);
        (0..self.entries(Column::MnameStart) - 1)
            .map(|i| {
                let (from, to) = (
                    self.idx(Column::MnameStart, i),
                    self.idx(Column::MnameStart, i + 1),
                );
                String::from_utf8(self.0[pool + from..pool + to].to_vec()).expect("text")
            })
            .collect()
    }

    /// Write the buckets of the member names again from the names in the pool, as the writer
    /// does: the first name of each bucket, and last the count of names.
    pub fn rebuild_buckets(&mut self) {
        let names = self.member_names();
        let mut next = 0;
        for bucket in 0..self.entries(Column::MnameBucket) {
            let bucket32 = u32::try_from(bucket).expect("a bucket");
            while next < names.len() && name_bucket(names[next].as_bytes()) < bucket32 {
                next += 1;
            }
            self.set(
                Column::MnameBucket,
                bucket,
                u64::try_from(next).expect("a count"),
            );
        }
    }

    /// Swap two member rows, and make each entry of a surface point at the row that has its
    /// name now: the blob has the rows in another order and is otherwise consistent.
    pub fn swap_rows(&mut self, a: usize, b: usize) {
        for column in [
            Column::MemberName,
            Column::MemberOwner,
            Column::MemberFlags,
            Column::MemberType,
            Column::MemberParams,
        ] {
            let (x, y) = (self.get(column, a), self.get(column, b));
            self.set(column, a, y);
            self.set(column, b, x);
        }
        for entry in 0..self.entries(Column::SurfaceMember) {
            let row = self.get(Column::SurfaceMember, entry);
            if row == a as u64 {
                self.set(Column::SurfaceMember, entry, b as u64);
            } else if row == b as u64 {
                self.set(Column::SurfaceMember, entry, a as u64);
            }
        }
    }
}
