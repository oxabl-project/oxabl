//! The reader over damaged input. None of these may panic, and each damage
//! that has a name gets the error that names it.

use crate::assembly::read_assembly;
use crate::error::MetadataError;
use crate::synth::{
    AssemblySpec, FieldSpec, Image, MethodSpec, ParamSpec, SigType, TypeSpec, build,
};

use super::{sample_bytes, sample_spec};

fn sample_image() -> Image {
    build(&sample_spec())
}

fn patch(image: &Image, at: usize, bytes: &[u8]) -> Vec<u8> {
    let mut out = image.bytes.clone();
    out[at..at + bytes.len()].copy_from_slice(bytes);
    out
}

fn patch_cells(image: &Image, cells: &[(u8, u32, usize, u32)]) -> Vec<u8> {
    let mut bytes = image.bytes.clone();
    for &(table, row, column, value) in cells {
        let at = image.table_cell(table, row, column).unwrap();
        assert_eq!(at.len(), 2, "these fixtures use two-byte indexes");
        let value = u16::try_from(value).unwrap();
        bytes[at].copy_from_slice(&value.to_le_bytes());
    }
    bytes
}

/// Read `bytes` and ignore the answer: the test is that this returns.
fn survives(bytes: &[u8]) {
    match read_assembly(bytes) {
        Ok(_) | Err(_) => {}
    }
}

fn error_of(bytes: &[u8]) -> MetadataError {
    match read_assembly(bytes) {
        Ok(assembly) => panic!("expected an error, read {} types", assembly.types.len()),
        Err(error) => error,
    }
}

#[test]
fn input_that_is_not_a_pe_file() {
    assert_eq!(error_of(&[]), MetadataError::BadDosHeader);
    assert_eq!(error_of(b"M"), MetadataError::BadDosHeader);
    assert_eq!(error_of(b"MZ"), MetadataError::BadDosHeader);
    assert_eq!(error_of(&[0xFF; 4096]), MetadataError::BadDosHeader);
    assert_eq!(
        error_of(b"#include <stdio.h>\nint main(void) { return 0; }\n"),
        MetadataError::BadDosHeader
    );
}

#[test]
fn a_bad_dos_header_or_a_bad_pe_signature() {
    let image = sample_image();
    assert_eq!(
        error_of(&patch(&image, 0, b"ZM")),
        MetadataError::BadDosHeader
    );
    let past_the_end = u32::try_from(image.bytes.len()).unwrap().to_le_bytes();
    assert_eq!(
        error_of(&patch(&image, image.e_lfanew_field, &past_the_end)),
        MetadataError::BadDosHeader
    );
    assert_eq!(
        error_of(&patch(
            &image,
            image.e_lfanew_field,
            &u32::MAX.to_le_bytes()
        )),
        MetadataError::BadDosHeader
    );
    assert_eq!(
        error_of(&patch(&image, image.pe_offset, b"PX\0\0")),
        MetadataError::BadPeSignature
    );
    // `e_lfanew` that lands in the middle of the file, on bytes that are not `PE`.
    assert_eq!(
        error_of(&patch(
            &image,
            image.e_lfanew_field,
            &0x300u32.to_le_bytes()
        )),
        MetadataError::BadPeSignature
    );
}

#[test]
fn a_bad_optional_header() {
    let image = sample_image();
    assert_eq!(
        error_of(&patch(
            &image,
            image.optional_magic_field,
            &0x107u16.to_le_bytes()
        )),
        MetadataError::BadOptionalHeader
    );
}

#[test]
fn a_native_image_has_no_clr_header() {
    let image = sample_image();
    // Fewer data directories than the CLR entry's index.
    assert_eq!(
        error_of(&patch(
            &image,
            image.directory_count_field,
            &14u32.to_le_bytes()
        )),
        MetadataError::NotManaged
    );
    assert_eq!(
        error_of(&patch(&image, image.clr_directory_entry, &[0; 8])),
        MetadataError::NotManaged
    );
}

#[test]
fn section_counts_and_rvas_outside_the_file() {
    let image = sample_image();
    assert_eq!(
        error_of(&patch(
            &image,
            image.section_count_field,
            &u16::MAX.to_le_bytes()
        )),
        MetadataError::LimitExceeded("section count")
    );
    assert!(matches!(
        error_of(&patch(
            &image,
            image.section_count_field,
            &0u16.to_le_bytes()
        )),
        MetadataError::BadRva(_)
    ));
    // The CLR header RVA is outside every section.
    assert_eq!(
        error_of(&patch(
            &image,
            image.clr_directory_entry,
            &0x7FFF_0000u32.to_le_bytes()
        )),
        MetadataError::BadRva("CLR header")
    );
    // The metadata RVA, in the CLR header, is outside every section.
    assert_eq!(
        error_of(&patch(
            &image,
            image.clr_header + 8,
            &0x7FFF_0000u32.to_le_bytes()
        )),
        MetadataError::BadRva("metadata root")
    );
    // A section whose raw data starts past the end of the file.
    let mut moved = image.clone();
    let section_header = image.section_count_field + 2 + 12 + 2 + 2 + 240;
    moved.bytes[section_header + 20..section_header + 24].copy_from_slice(&u32::MAX.to_le_bytes());
    assert!(read_assembly(&moved.bytes).is_err());
}

#[test]
fn a_bad_metadata_root() {
    let image = sample_image();
    assert_eq!(
        error_of(&patch(&image, image.metadata_root, b"BSJC")),
        MetadataError::BadMetadataSignature
    );
    // A version string longer than the limit.
    assert_eq!(
        error_of(&patch(
            &image,
            image.metadata_root + 12,
            &10_000u32.to_le_bytes()
        )),
        MetadataError::LimitExceeded("metadata version length")
    );
    // A stream count over the limit.
    assert_eq!(
        error_of(&patch(
            &image,
            image.metadata_root + 16 + 12 + 2,
            &u16::MAX.to_le_bytes()
        )),
        MetadataError::LimitExceeded("stream count")
    );
}

#[test]
fn damaged_stream_headers() {
    let image = sample_image();
    let strings = image.stream_header("#Strings").unwrap();
    // A stream that runs past the end of the metadata.
    assert!(matches!(
        error_of(&patch(&image, strings + 4, &u32::MAX.to_le_bytes())),
        MetadataError::BadStreams(_)
    ));
    assert!(matches!(
        error_of(&patch(&image, strings, &u32::MAX.to_le_bytes())),
        MetadataError::BadStreams(_)
    ));
    // The uncompressed table stream is not supported.
    let tables = image.stream_header("#~").unwrap();
    assert!(matches!(
        error_of(&patch(&image, tables + 8, b"#-\0\0")),
        MetadataError::BadStreams(_)
    ));
    // No tables stream at all.
    assert_eq!(
        error_of(&patch(&image, tables + 8, b"#X\0\0")),
        MetadataError::MissingStream("#~")
    );
}

#[test]
fn empty_streams_do_not_panic() {
    let image = sample_image();
    for name in ["#~", "#Strings", "#Blob", "#GUID"] {
        let header = image.stream_header(name).unwrap();
        let emptied = patch(&image, header + 4, &0u32.to_le_bytes());
        // An empty `#~` is an error; the other empty streams make every name
        // and signature unreadable, so types and members are dropped, not read
        // wrong.
        match read_assembly(&emptied) {
            Err(_) => {}
            Ok(assembly) => assert!(assembly.types.iter().all(|t| t.members.len() < 100)),
        }
    }
    let tables = image.stream_header("#~").unwrap();
    assert!(read_assembly(&patch(&image, tables + 4, &0u32.to_le_bytes())).is_err());
}

#[test]
fn a_decreasing_type_def_field_list_is_refused() {
    let first =
        TypeSpec::interface("Lists", "First").with_field(FieldSpec::new("A", SigType::Int32));
    let second =
        TypeSpec::interface("Lists", "Second").with_field(FieldSpec::new("B", SigType::Int32));
    let image = build(&AssemblySpec::new("Lists", vec![first, second]));
    let bytes = patch_cells(&image, &[(0x02, 2, 4, 2), (0x02, 3, 4, 1)]);
    assert_eq!(
        error_of(&bytes),
        MetadataError::BadTables("decreasing list index")
    );
}

#[test]
fn a_decreasing_type_def_method_list_is_refused() {
    let first = TypeSpec::interface("Lists", "First").with_method(MethodSpec::new(
        "A",
        SigType::Void,
        vec![],
    ));
    let second = TypeSpec::interface("Lists", "Second").with_method(MethodSpec::new(
        "B",
        SigType::Void,
        vec![],
    ));
    let image = build(&AssemblySpec::new("Lists", vec![first, second]));
    let bytes = patch_cells(&image, &[(0x02, 2, 5, 2), (0x02, 3, 5, 1)]);
    assert_eq!(
        error_of(&bytes),
        MetadataError::BadTables("decreasing list index")
    );
}

#[test]
fn a_decreasing_method_def_param_list_is_refused() {
    let parameter = || ParamSpec::new("value", SigType::Int32);
    let first = TypeSpec::interface("Lists", "First").with_method(MethodSpec::new(
        "A",
        SigType::Void,
        vec![parameter()],
    ));
    let second = TypeSpec::interface("Lists", "Second").with_method(MethodSpec::new(
        "B",
        SigType::Void,
        vec![parameter()],
    ));
    let image = build(&AssemblySpec::new("Lists", vec![first, second]));
    let bytes = patch_cells(&image, &[(0x06, 1, 5, 2), (0x06, 2, 5, 1)]);
    assert_eq!(
        error_of(&bytes),
        MetadataError::BadTables("decreasing list index")
    );
}

#[test]
fn row_counts_over_the_limit_or_past_the_stream() {
    let image = sample_image();
    let type_def = image.row_count_field(0x02).unwrap();
    assert_eq!(
        error_of(&patch(&image, type_def, &u32::MAX.to_le_bytes())),
        MetadataError::LimitExceeded("table row count")
    );
    assert_eq!(
        error_of(&patch(&image, type_def, &(1u32 << 23).to_le_bytes())),
        MetadataError::LimitExceeded("table row count")
    );
    // A count under the limit that the stream cannot hold.
    assert_eq!(
        error_of(&patch(&image, type_def, &(1u32 << 21).to_le_bytes())),
        MetadataError::Truncated("tables stream")
    );
    // Every table claims many rows at once.
    let mut all = image.bytes.clone();
    for (_, at) in &image.row_count_fields {
        all[*at..*at + 4].copy_from_slice(&(1u32 << 20).to_le_bytes());
    }
    assert!(read_assembly(&all).is_err());
}

#[test]
fn a_table_the_reader_does_not_know_is_refused() {
    let image = sample_image();
    // Set the valid bit of table 0x30 (a portable PDB table).
    let valid = image.tables_stream + 8;
    let mut mask = u64::from_le_bytes(image.bytes[valid..valid + 8].try_into().unwrap());
    mask |= 1 << 0x30;
    assert_eq!(
        error_of(&patch(&image, valid, &mask.to_le_bytes())),
        MetadataError::UnsupportedTable(0x30)
    );
}

#[test]
fn heap_indexes_outside_the_heap_drop_the_name_and_not_the_process() {
    let image = sample_image();
    let type_def_rows = image.row_count_field(0x02).unwrap();
    assert!(type_def_rows > 0);
    // Point every byte of the tables at the far end of the heaps.
    let mut bytes = image.bytes.clone();
    let end = image.tables_stream + 600;
    for byte in &mut bytes[image.tables_stream + 120..end] {
        *byte = 0xFE;
    }
    survives(&bytes);
}

#[test]
fn nesting_cycles_end() {
    let a = TypeSpec::class("Cycle", "A").nested_in(1);
    let b = TypeSpec::class("Cycle", "B").nested_in(0);
    let selfish = TypeSpec::class("Cycle", "C").nested_in(2);
    let image = build(&AssemblySpec::new("Cycle", vec![a, b, selfish]));
    let assembly = read_assembly(&image.bytes).unwrap();
    assert!(
        assembly.types.is_empty(),
        "types in a nesting cycle have no name"
    );
}

#[test]
fn a_type_that_extends_itself_is_read() {
    let own = crate::synth::SigType::class("Loop.Self");
    let image = build(&AssemblySpec::new(
        "Loop",
        vec![TypeSpec::class("Loop", "Self").extending(own)],
    ));
    let assembly = read_assembly(&image.bytes).unwrap();
    assert_eq!(assembly.types[0].inherits.as_deref(), Some("Loop.Self"));
}

#[test]
fn every_truncation_of_an_assembly_is_handled() {
    let bytes = sample_bytes();
    for len in 0..bytes.len() {
        survives(&bytes[..len]);
    }
    // Cutting inside the headers or the metadata is an error. Only the zero
    // padding at the end may go without one.
    let image = sample_image();
    for len in 0..(image.metadata_root + 100) {
        assert!(read_assembly(&bytes[..len]).is_err(), "length {len}");
    }
}

#[test]
fn every_single_byte_damage_is_handled() {
    let bytes = sample_bytes();
    let mut damaged = bytes.clone();
    for at in 0..bytes.len() {
        for value in [0x00, 0x01, 0x7F, 0x80, 0xFF] {
            damaged[at] = value;
            survives(&damaged);
        }
        damaged[at] = bytes[at];
    }
}

/// A small deterministic generator, so a failure replays.
struct XorShift(u64);

impl XorShift {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }

    fn below(&mut self, bound: usize) -> usize {
        usize::try_from(self.next() % u64::try_from(bound).unwrap()).unwrap()
    }
}

#[test]
fn random_damage_is_handled() {
    let image = sample_image();
    let mut random = XorShift(0x9E37_79B9_7F4A_7C15);
    for _ in 0..4000 {
        let mut bytes = image.bytes.clone();
        for _ in 0..=random.below(8) {
            // Half of the damage lands in the headers and tables, where it
            // matters most.
            let limit = if random.below(2) == 0 {
                image.metadata_root + 700
            } else {
                bytes.len()
            };
            let at = random.below(limit.min(bytes.len()));
            bytes[at] = u8::try_from(random.below(256)).unwrap();
        }
        if random.below(8) == 0 {
            bytes.truncate(random.below(bytes.len()));
        }
        survives(&bytes);
    }
}

#[test]
fn damage_to_a_wide_and_to_a_pe32_image_is_handled() {
    for spec in [sample_spec().wide_heaps(), sample_spec().pe32()] {
        let image = build(&spec);
        let mut random = XorShift(0xD1B5_4A32_D192_ED03);
        for _ in 0..1500 {
            let mut bytes = image.bytes.clone();
            let at = random.below(image.metadata_root + 700);
            bytes[at] = u8::try_from(random.below(256)).unwrap();
            survives(&bytes);
        }
    }
}
