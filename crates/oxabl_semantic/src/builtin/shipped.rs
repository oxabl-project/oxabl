//! The catalog that ships with oxabl: `builtin_catalog.bin`, which `cargo run -p oxabl_codegen --
//! builtin-catalog-table` writes. The bytes are in the binary as static data.

use std::sync::OnceLock;

use super::lookup::Lookup;
use super::view::Catalog;

/// The bytes of the blob at a fixed place in a word. The text of a name is checked as UTF-8 a
/// word at a time, so the place of the blob decides what a read of a name costs: a fixed place
/// keeps that cost the same from one build to the next.
#[repr(C, align(8))]
struct Placed<const N: usize> {
    pad: [u8; BLOB_PAD],
    bytes: [u8; N],
}

/// The bytes before the blob in its word.
const BLOB_PAD: usize = 4;

static PLACED: Placed<{ include_bytes!("../builtin_catalog.bin").len() }> = Placed {
    pad: [0; BLOB_PAD],
    bytes: *include_bytes!("../builtin_catalog.bin"),
};

static BYTES: &[u8] = &PLACED.bytes;

/// The number of types of the shipped catalog, read at compile time from the length of its column
/// of type flags (one entry of two bytes for each type). The symbol of a built-in type has one
/// static slot for each (`SymbolId::builtin`).
pub(crate) const SHIPPED_TYPE_COUNT: usize = column_bytes(
    include_bytes!("../builtin_catalog.bin"),
    super::format::Column::TypeFlags,
) / 2;

/// The number of member names of the shipped catalog, read at compile time from the length of
/// the column of their starts (one entry of four bytes for each name, and one more for the end).
/// The atom of a member name has one static slot for each (`builtin_name_atom`).
pub(crate) const SHIPPED_NAME_COUNT: usize = column_bytes(
    include_bytes!("../builtin_catalog.bin"),
    super::format::Column::MnameStart,
) / 4
    - 1;

/// The length in bytes of the column `column` of `bytes`, from the column table of the header. A
/// blob without the column stops the build.
const fn column_bytes(bytes: &[u8], column: super::format::Column) -> usize {
    use super::format::{COLUMN_COUNT, ENTRY_BYTES, HEADER_BYTES};
    const fn read_u32(bytes: &[u8], at: usize) -> u32 {
        u32::from_le_bytes([bytes[at], bytes[at + 1], bytes[at + 2], bytes[at + 3]])
    }
    let id = column as u32;
    let mut entry = 0;
    while entry < COLUMN_COUNT {
        let at = HEADER_BYTES + entry * ENTRY_BYTES;
        if read_u32(bytes, at) == id {
            // A `u32` length fits a `usize` on every target that oxabl builds for.
            return read_u32(bytes, at + 8) as usize;
        }
        entry += 1;
    }
    panic!("the shipped catalog lacks a column")
}

static SHIPPED: OnceLock<Catalog<'static>> = OnceLock::new();

/// The tables of the lookups of the shipped catalog, made by its first call.
static LOOKUP: Lookup = Lookup::new();

impl Catalog<'static> {
    /// The catalog that ships with oxabl. The first call runs the structure checks of
    /// [`Catalog::decode_trusted`] (about 8 K instructions: the header, the column table and the
    /// lengths; it reads no pool and no column) and makes the tables of its lookups (the hash
    /// tables of the type names and of the member names, 8 KB and 32 KB, and the 570 type
    /// references decoded, 4.5 KB), once; later calls read the same value. No call and no read
    /// allocates after the first, and a call that finds the value ready takes no lock.
    ///
    /// The content passes (about 9 M instructions) do not run here: the test
    /// `the_shipped_catalog_is_valid` runs every check of [`Catalog::decode`] on the same bytes,
    /// so a build whose bytes fail one cannot pass CI. A build whose bytes fail the structure
    /// checks stops at the first call.
    pub fn shipped() -> &'static Catalog<'static> {
        SHIPPED.get_or_init(load)
    }
}

/// The value of [`Catalog::shipped`].
fn load() -> Catalog<'static> {
    match Catalog::decode_trusted(BYTES) {
        Some(catalog) => catalog.with_lookup(&LOOKUP),
        None => panic!("builtin_catalog.bin is not a valid catalog: run builtin-catalog-table"),
    }
}

/// The bytes that ship, for a test that decodes them again.
#[doc(hidden)]
pub fn shipped_bytes() -> &'static [u8] {
    BYTES
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtin::BlobSource;

    /// The size that the maintainer allows the shipped blob, in bytes.
    const BUDGET_BYTES: usize = 650_000;
    /// The current ceiling: the measured size, rounded up to the next 10 KB. A change that makes
    /// the blob larger must raise it on purpose, and never over the budget.
    const CEILING_BYTES: usize = 550_000;
    const _: () = assert!(CEILING_BYTES <= BUDGET_BYTES);

    #[test]
    fn the_shipped_catalog_is_valid() {
        let catalog = Catalog::decode(shipped_bytes()).expect("the shipped bytes decode");
        assert_eq!(catalog.source(), BlobSource::Shipped);
        assert_eq!(catalog.version(), (12, 8));
        assert!(catalog.type_count() > 1000);
        assert!(catalog.member_count() > 10_000);
        assert!(shipped_bytes().len() <= CEILING_BYTES);
        assert_eq!(
            SHIPPED_TYPE_COUNT,
            usize::try_from(catalog.type_count()).expect("a type count fits")
        );
        assert_eq!(
            SHIPPED_NAME_COUNT,
            usize::try_from(catalog.name_count()).expect("a name count fits")
        );
    }

    /// The load of the shipped catalog runs no content pass, and the full decode does: the
    /// counter is the one of `validate::check_content`. The catalog that `load` gives is the one
    /// that the full decode gives.
    #[test]
    fn the_load_of_the_shipped_catalog_runs_no_content_pass() {
        use super::super::validate::CONTENT_PASSES;
        let passes = || CONTENT_PASSES.with(std::cell::Cell::get);
        let before = passes();
        let loaded = load();
        assert_eq!(passes(), before, "the load ran a content pass");
        let full = Catalog::decode(shipped_bytes()).expect("the shipped bytes decode");
        assert_eq!(
            passes(),
            before + 1,
            "the full decode runs the content passes"
        );
        assert_eq!(loaded.version(), full.version());
        assert_eq!(loaded.source(), full.source());
        assert_eq!(loaded.type_count(), full.type_count());
        assert_eq!(loaded.member_count(), full.member_count());
        assert_eq!(loaded.name_count(), full.name_count());
    }

    #[test]
    fn shipped_is_decoded_once() {
        let first = Catalog::shipped();
        let second = Catalog::shipped();
        assert!(std::ptr::eq(first, second));
        assert_eq!(
            first.type_count(),
            Catalog::decode(shipped_bytes())
                .expect("valid")
                .type_count()
        );
    }
}
