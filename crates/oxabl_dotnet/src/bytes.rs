//! Bounded little-endian reads over a byte slice.
//!
//! Every read checks its range and answers `None` past the end. Nothing here
//! indexes a slice directly, so a damaged file cannot panic the reader.

/// A cursor over a slice.
#[derive(Clone, Copy)]
pub(crate) struct Reader<'a> {
    data: &'a [u8],
    position: usize,
}

impl<'a> Reader<'a> {
    pub(crate) fn new(data: &'a [u8]) -> Self {
        Reader { data, position: 0 }
    }

    /// A cursor at `offset`, or `None` when the offset is past the end.
    pub(crate) fn at(data: &'a [u8], offset: usize) -> Option<Self> {
        (offset <= data.len()).then_some(Reader {
            data,
            position: offset,
        })
    }

    pub(crate) fn position(&self) -> usize {
        self.position
    }

    /// The bytes from the position to the end, without moving the cursor.
    pub(crate) fn rest(&self) -> &'a [u8] {
        self.data.get(self.position..).unwrap_or(&[])
    }

    pub(crate) fn take(&mut self, count: usize) -> Option<&'a [u8]> {
        let end = self.position.checked_add(count)?;
        let slice = self.data.get(self.position..end)?;
        self.position = end;
        Some(slice)
    }

    pub(crate) fn skip(&mut self, count: usize) -> Option<()> {
        self.take(count).map(|_| ())
    }

    pub(crate) fn u8(&mut self) -> Option<u8> {
        self.take(1)?.first().copied()
    }

    pub(crate) fn u16(&mut self) -> Option<u16> {
        let bytes = self.take(2)?;
        Some(u16::from_le_bytes([*bytes.first()?, *bytes.get(1)?]))
    }

    pub(crate) fn u32(&mut self) -> Option<u32> {
        let bytes = self.take(4)?;
        let array: [u8; 4] = bytes.try_into().ok()?;
        Some(u32::from_le_bytes(array))
    }

    pub(crate) fn u64(&mut self) -> Option<u64> {
        let bytes = self.take(8)?;
        let array: [u8; 8] = bytes.try_into().ok()?;
        Some(u64::from_le_bytes(array))
    }

    /// An unsigned integer of `width` bytes, 1 to 4, widened to `u32`.
    pub(crate) fn uint(&mut self, width: usize) -> Option<u32> {
        match width {
            1 => self.u8().map(u32::from),
            2 => self.u16().map(u32::from),
            4 => self.u32(),
            _ => None,
        }
    }

    /// A compressed unsigned integer (ECMA-335 II.23.2): one, two or four
    /// bytes, by the high bits of the first.
    pub(crate) fn compressed(&mut self) -> Option<u32> {
        let first = self.u8()?;
        if first & 0x80 == 0 {
            return Some(u32::from(first));
        }
        if first & 0xC0 == 0x80 {
            let second = self.u8()?;
            return Some((u32::from(first & 0x3F) << 8) | u32::from(second));
        }
        if first & 0xE0 == 0xC0 {
            let rest = self.take(3)?;
            let a = u32::from(*rest.first()?);
            let b = u32::from(*rest.get(1)?);
            let c = u32::from(*rest.get(2)?);
            return Some((u32::from(first & 0x1F) << 24) | (a << 16) | (b << 8) | c);
        }
        None
    }
}

/// The `len` bytes at `offset`, or `None` when they are not all in `data`.
pub(crate) fn slice_at(data: &[u8], offset: usize, len: usize) -> Option<&[u8]> {
    let end = offset.checked_add(len)?;
    data.get(offset..end)
}

/// A `u32` as an index into a slice.
pub(crate) fn to_usize(value: u32) -> usize {
    // A `u32` always fits in `usize` on the 32-bit and 64-bit targets that this
    // workspace builds for; the saturation keeps the function total.
    usize::try_from(value).unwrap_or(usize::MAX)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_fixed_widths_little_endian() {
        let mut reader = Reader::new(&[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
        assert_eq!(reader.u8(), Some(1));
        assert_eq!(reader.u16(), Some(0x0302));
        assert_eq!(reader.u32(), Some(0x0706_0504));
        assert_eq!(reader.u64().map(|v| v & 0xFF), Some(8));
        assert_eq!(reader.position(), 15);
    }

    #[test]
    fn reads_past_the_end_give_none_and_keep_the_position() {
        let mut reader = Reader::new(&[1, 2, 3]);
        assert_eq!(reader.u32(), None);
        assert_eq!(reader.position(), 0);
        assert_eq!(reader.u16(), Some(0x0201));
        assert_eq!(reader.u16(), None);
        assert_eq!(reader.position(), 2);
    }

    #[test]
    fn compressed_integers_follow_ecma_335() {
        let cases: [(&[u8], Option<u32>); 8] = [
            (&[0x03], Some(3)),
            (&[0x7F], Some(0x7F)),
            (&[0x80, 0x80], Some(0x80)),
            (&[0xAE, 0x57], Some(0x2E57)),
            (&[0xBF, 0xFF], Some(0x3FFF)),
            (&[0xC0, 0x00, 0x40, 0x00], Some(0x4000)),
            (&[0xDF, 0xFF, 0xFF, 0xFF], Some(0x1FFF_FFFF)),
            (&[0xFF], None),
        ];
        for (bytes, expected) in cases {
            assert_eq!(Reader::new(bytes).compressed(), expected, "{bytes:02x?}");
        }
    }

    #[test]
    fn truncated_compressed_integers_give_none() {
        assert_eq!(Reader::new(&[0x80]).compressed(), None);
        assert_eq!(Reader::new(&[0xC0, 0, 0]).compressed(), None);
        assert_eq!(Reader::new(&[]).compressed(), None);
    }

    #[test]
    fn slice_at_refuses_overflow_and_overrun() {
        let data = [0u8; 8];
        assert!(slice_at(&data, 4, 4).is_some());
        assert!(slice_at(&data, 4, 5).is_none());
        assert!(slice_at(&data, usize::MAX, 2).is_none());
    }
}
