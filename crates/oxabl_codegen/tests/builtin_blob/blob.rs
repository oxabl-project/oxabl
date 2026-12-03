//! A written blob that a test can damage: read and write one entry of a column, or one field
//! of the header table.

use oxabl_semantic::builtin::format::{Column, ENTRY_BYTES, HEADER_BYTES};
use oxabl_semantic::builtin::{first_slot, name_hash, next_slot};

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

    /// An entry of a column of any width, as a number.
    pub fn get(&self, column: Column, index: usize) -> u64 {
        let (offset, len) = self.span(column);
        let at = offset + index * column.width();
        assert!(
            (index + 1) * column.width() <= len,
            "{column:?}[{index}] is in the column"
        );
        let mut bytes = [0u8; 8];
        bytes[..column.width()].copy_from_slice(&self.0[at..at + column.width()]);
        u64::from_le_bytes(bytes)
    }

    pub fn set(&mut self, column: Column, index: usize, value: u64) {
        let (offset, len) = self.span(column);
        let at = offset + index * column.width();
        assert!(
            (index + 1) * column.width() <= len,
            "{column:?}[{index}] is in the column"
        );
        let bytes = value.to_le_bytes();
        self.0[at..at + column.width()].copy_from_slice(&bytes[..column.width()]);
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

    /// Write the hash table of the member names again, with `slots` slots (at most the slots it
    /// has), as the writer does: linear probing, 0 for a free slot, else the id plus one.
    pub fn rebuild_hash(&mut self, slots: usize) {
        assert!(slots <= self.entries(Column::MnameHash));
        let slots32 = u32::try_from(slots).expect("slots");
        let mut table = vec![0u16; slots];
        for (id, name) in self.member_names().iter().enumerate() {
            let mut slot = first_slot(name_hash(name), slots32);
            while table[slot as usize] != 0 {
                slot = next_slot(slot, slots32);
            }
            table[slot as usize] = u16::try_from(id + 1).expect("an id");
        }
        let (offset, _) = self.span(Column::MnameHash);
        for (i, entry) in table.iter().enumerate() {
            self.0[offset + 2 * i..offset + 2 * i + 2].copy_from_slice(&entry.to_le_bytes());
        }
        self.set_field(
            Column::MnameHash,
            Field::Len,
            u32::try_from(slots * 2).expect("a length"),
        );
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
