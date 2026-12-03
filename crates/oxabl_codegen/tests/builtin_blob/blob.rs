//! A written blob that a test can damage: read and write one entry of a column, or one field
//! of the header table.

use oxabl_semantic::builtin::format::{Column, ENTRY_BYTES, HEADER_BYTES};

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
}
