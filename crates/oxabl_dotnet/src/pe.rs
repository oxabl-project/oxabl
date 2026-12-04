//! The PE32 and PE32+ container of a .NET assembly (ECMA-335 II.25, and the
//! Microsoft PE format): the headers, the sections, and the CLR runtime header
//! that locates the metadata.

use crate::bytes::{Reader, slice_at, to_usize};
use crate::error::MetadataError;

/// The most sections a PE file may declare: the format allows 96.
pub const MAX_SECTIONS: u16 = 96;

/// The index of the CLR runtime header in the data directory table.
const CLR_DIRECTORY_INDEX: u32 = 14;
/// The size of one data directory entry.
const DIRECTORY_ENTRY_BYTES: u32 = 8;
/// The size of a section header.
const SECTION_HEADER_BYTES: usize = 40;
/// The size of the COFF file header, after the PE signature.
const COFF_HEADER_BYTES: usize = 20;
const PE32_MAGIC: u16 = 0x10B;
const PE32_PLUS_MAGIC: u16 = 0x20B;
/// The offset of the data directory count in the optional header.
const PE32_DIRECTORY_COUNT_OFFSET: usize = 92;
const PE32_PLUS_DIRECTORY_COUNT_OFFSET: usize = 108;
/// The size of `IMAGE_COR20_HEADER` that the runtime header names in `cb`.
const CLR_HEADER_MIN_BYTES: u32 = 72;

const _: () = assert!(PE32_DIRECTORY_COUNT_OFFSET < PE32_PLUS_DIRECTORY_COUNT_OFFSET);
const _: () = assert!(SECTION_HEADER_BYTES == 40);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Section {
    virtual_address: u32,
    virtual_size: u32,
    raw_offset: u32,
    raw_size: u32,
}

/// A parsed PE image: the bytes, the sections and the CLR header location.
#[derive(Debug)]
pub struct PeImage<'a> {
    data: &'a [u8],
    sections: Vec<Section>,
    metadata_rva: u32,
    metadata_size: u32,
}

impl<'a> PeImage<'a> {
    /// Parse the headers of `data`. Reads nothing past the end of `data`.
    pub fn parse(data: &'a [u8]) -> Result<Self, MetadataError> {
        let pe_offset = read_dos_header(data)?;
        let mut reader =
            Reader::at(data, pe_offset).ok_or(MetadataError::Truncated("PE signature"))?;
        if reader.take(4) != Some(b"PE\0\0".as_slice()) {
            return Err(MetadataError::BadPeSignature);
        }
        let coff = read_coff(&mut reader)?;
        let optional_start = reader.position();
        let optional_len = usize::from(coff.optional_header_bytes);
        let optional = slice_at(data, optional_start, optional_len)
            .ok_or(MetadataError::Truncated("optional header"))?;
        let clr = read_clr_directory(optional)?;
        let section_start = optional_start
            .checked_add(optional_len)
            .ok_or(MetadataError::Truncated("section table"))?;
        let sections = read_sections(data, section_start, coff.section_count)?;
        let mut image = PeImage {
            data,
            sections,
            metadata_rva: 0,
            metadata_size: 0,
        };
        let (metadata_rva, metadata_size) = image.read_clr_header(clr)?;
        image.metadata_rva = metadata_rva;
        image.metadata_size = metadata_size;
        assert!(image.sections.len() <= usize::from(MAX_SECTIONS));
        Ok(image)
    }

    /// The bytes of the metadata root, from the CLR header's `MetaData` entry.
    pub fn metadata(&self) -> Result<&'a [u8], MetadataError> {
        let start = self
            .rva_to_offset(self.metadata_rva)
            .ok_or(MetadataError::BadRva("metadata root"))?;
        let available = self.data.len().saturating_sub(start);
        let len = to_usize(self.metadata_size).min(available);
        slice_at(self.data, start, len).ok_or(MetadataError::Truncated("metadata root"))
    }

    /// The file offset of `rva`, or `None` when no section holds its byte.
    pub fn rva_to_offset(&self, rva: u32) -> Option<usize> {
        self.sections.iter().find_map(|section| {
            // A section that starts after `rva` is skipped, not an error: the
            // sections need not be sorted.
            let delta = rva.checked_sub(section.virtual_address)?;
            // The bytes past `raw_size` are zero fill that the file does not hold.
            if delta >= section.raw_size || delta >= section.virtual_size.max(section.raw_size) {
                return None;
            }
            let offset = to_usize(section.raw_offset).checked_add(to_usize(delta))?;
            (offset < self.data.len()).then_some(offset)
        })
    }

    fn read_clr_header(&self, clr: (u32, u32)) -> Result<(u32, u32), MetadataError> {
        let (rva, size) = clr;
        if rva == 0 || size < CLR_HEADER_MIN_BYTES {
            return Err(MetadataError::NotManaged);
        }
        let offset = self
            .rva_to_offset(rva)
            .ok_or(MetadataError::BadRva("CLR header"))?;
        let mut reader =
            Reader::at(self.data, offset).ok_or(MetadataError::BadRva("CLR header"))?;
        let cb = reader.u32().ok_or(MetadataError::Truncated("CLR header"))?;
        if cb < CLR_HEADER_MIN_BYTES {
            return Err(MetadataError::BadStreams("CLR header is too small"));
        }
        reader
            .skip(4)
            .ok_or(MetadataError::Truncated("CLR header"))?;
        let metadata_rva = reader.u32().ok_or(MetadataError::Truncated("CLR header"))?;
        let metadata_size = reader.u32().ok_or(MetadataError::Truncated("CLR header"))?;
        if metadata_rva == 0 || metadata_size == 0 {
            return Err(MetadataError::NotManaged);
        }
        Ok((metadata_rva, metadata_size))
    }
}

/// The offset of the PE header, from `e_lfanew`.
fn read_dos_header(data: &[u8]) -> Result<usize, MetadataError> {
    let mut reader = Reader::new(data);
    if reader.take(2) != Some(b"MZ".as_slice()) {
        return Err(MetadataError::BadDosHeader);
    }
    let mut at_lfanew = Reader::at(data, 0x3C).ok_or(MetadataError::BadDosHeader)?;
    let e_lfanew = at_lfanew.u32().ok_or(MetadataError::BadDosHeader)?;
    let offset = to_usize(e_lfanew);
    if offset >= data.len() {
        return Err(MetadataError::BadDosHeader);
    }
    Ok(offset)
}

struct Coff {
    section_count: u16,
    optional_header_bytes: u16,
}

fn read_coff(reader: &mut Reader<'_>) -> Result<Coff, MetadataError> {
    let truncated = MetadataError::Truncated("COFF header");
    let before = reader.position();
    reader.skip(2).ok_or(truncated.clone())?; // Machine.
    let section_count = reader.u16().ok_or(truncated.clone())?;
    reader.skip(12).ok_or(truncated.clone())?; // Time, symbol table, symbol count.
    let optional_header_bytes = reader.u16().ok_or(truncated.clone())?;
    reader.skip(2).ok_or(truncated)?; // Characteristics.
    assert!(reader.position() - before == COFF_HEADER_BYTES);
    if section_count > MAX_SECTIONS {
        return Err(MetadataError::LimitExceeded("section count"));
    }
    Ok(Coff {
        section_count,
        optional_header_bytes,
    })
}

/// The RVA and size of the CLR runtime header, from the optional header.
fn read_clr_directory(optional: &[u8]) -> Result<(u32, u32), MetadataError> {
    let mut reader = Reader::new(optional);
    let magic = reader.u16().ok_or(MetadataError::BadOptionalHeader)?;
    let (count_offset, directory_start) = match magic {
        PE32_MAGIC => (PE32_DIRECTORY_COUNT_OFFSET, PE32_DIRECTORY_COUNT_OFFSET + 4),
        PE32_PLUS_MAGIC => (
            PE32_PLUS_DIRECTORY_COUNT_OFFSET,
            PE32_PLUS_DIRECTORY_COUNT_OFFSET + 4,
        ),
        _ => return Err(MetadataError::BadOptionalHeader),
    };
    let mut at_count =
        Reader::at(optional, count_offset).ok_or(MetadataError::Truncated("optional header"))?;
    let directory_count = at_count
        .u32()
        .ok_or(MetadataError::Truncated("optional header"))?;
    if directory_count <= CLR_DIRECTORY_INDEX {
        return Err(MetadataError::NotManaged);
    }
    let entry_offset = directory_start + to_usize(CLR_DIRECTORY_INDEX * DIRECTORY_ENTRY_BYTES);
    let mut entry =
        Reader::at(optional, entry_offset).ok_or(MetadataError::Truncated("data directory"))?;
    let rva = entry
        .u32()
        .ok_or(MetadataError::Truncated("data directory"))?;
    let size = entry
        .u32()
        .ok_or(MetadataError::Truncated("data directory"))?;
    Ok((rva, size))
}

fn read_sections(data: &[u8], start: usize, count: u16) -> Result<Vec<Section>, MetadataError> {
    let truncated = MetadataError::Truncated("section table");
    let mut reader = Reader::at(data, start).ok_or(truncated.clone())?;
    let mut sections = Vec::with_capacity(usize::from(count));
    for _ in 0..count {
        let header = reader.take(SECTION_HEADER_BYTES).ok_or(truncated.clone())?;
        let mut fields = Reader::at(header, 8).ok_or(truncated.clone())?;
        let virtual_size = fields.u32().ok_or(truncated.clone())?;
        let virtual_address = fields.u32().ok_or(truncated.clone())?;
        let raw_size = fields.u32().ok_or(truncated.clone())?;
        let raw_offset = fields.u32().ok_or(truncated.clone())?;
        sections.push(Section {
            virtual_address,
            virtual_size,
            raw_offset,
            raw_size,
        });
    }
    Ok(sections)
}
